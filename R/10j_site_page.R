# R/10j_site_page.R
# Step 10j: build the public /nfl page for merrittocracy.org from files the
# weekly run already wrote. Read-only on the scoring chain: it scores nothing
# and changes no output file.
#
# Reads (production files only -- never the *_fp1 shadow files):
#   output/10d_start_board_<tag>.csv    ranked players in games still to play
#   output/10c_scored_slate_<tag>.csv   report + practice status, thresholds
#   output/10c_scored_detail_<tag>.csv  team spread, implied team total
#   output/10b_game_slate_<tag>.csv     kickoff, roof, weather
#   output/10c_ledger_<tag>.csv         numbers as they stood before kickoff
#                                       for games that have already started
#   output/10d_receipts_<season>_w*.csv graded weeks (said vs happened)
#   site/nfl.template.html              page with the /*DATA*/null marker
# Writes:
#   site_build/nfl/index.html           (gitignored; scripts/site_publish.sh
#                                        copies it into the site repo)
#
# Left out on purpose: consensus ranks and gaps (10d_content_board, 10d_ecr_*),
# news-override reason text, the movers table, EPA intervals.
#
# Expectation, written before the first build (2026-12-12, week 14, Saturday
# 15:00 rescore): 15 games, 14 still to play and MIN at NE locked; 520 ranked
# players in open games (QB 82, RB 131, WR 191, TE 116) plus 35 locked from the
# Thursday game; 16 out or doubtful in open games; position leaders Goff 52,
# Irving 68, St. Brown 57, Bowers 56.
# Observed (2026-12-12): as expected. See the script's closing message.
#
# Live status overlay (added 2026-12-12): the model's boards carry the team
# reports as of the last model run. On game day teams name their inactive
# players 90 minutes before kickoff, long after the Sunday 08:00 rescore. So
# at build time this script also reads ESPN's public NFL injury feed and moves
# any ranked player it lists as out, doubtful or on a reserve list into the
# "not ranked" list. It changes no chance and re-scores nothing: teammates
# keep the numbers the model gave them. If the feed cannot be read the page
# is still built, and says the statuses are those of the model run.
# scripts/site_refresh.sh runs this build around each inactives deadline.
#
# Usage: Rscript R/10j_site_page.R [season] [week] [--no-live]
#        (no season/week: the newest start board in output/)

suppressPackageStartupMessages({
  library(tidyverse)
  library(jsonlite)
})

args <- commandArgs(trailingOnly = TRUE)
LIVE_STATUS <- !"--no-live" %in% args
args <- args[!grepl("^--", args)]
if (length(args) >= 2) {
  TARGET_SEASON <- as.integer(args[1])
  TARGET_WEEK   <- as.integer(args[2])
} else {
  boards <- list.files("output", "^10d_start_board_[0-9]{4}_w[0-9]{2}[.]csv$")
  if (!length(boards)) stop("no start board in output/")
  newest <- sort(boards, decreasing = TRUE)[1]
  TARGET_SEASON <- as.integer(substr(newest, 17, 20))
  TARGET_WEEK   <- as.integer(substr(newest, 23, 24))
}
WTAG <- sprintf("%d_w%02d", TARGET_SEASON, TARGET_WEEK)

TEMPLATE    <- "site/nfl.template.html"
OUT_FILE    <- "site_build/nfl/index.html"
MARKER      <- "/*DATA*/null"
UNAVAILABLE <- c("Out", "Doubtful")   # same rule as 10d: not ranked
DISPLAY_FLOOR <- 0.02                 # same display caps as 10d / 10g
DISPLAY_CEIL  <- 0.95
DEFAULT_CUT   <- 10L                  # start chance shown by default (Steve, 2026-12-12)
BAND_BREAKS <- c(0, 0.10, 0.25, 0.40, 0.55, 1)
MIN_BAND_N  <- 25L   # smaller groups are left off the page
BAND_LABELS <- c("under 10%", "10 to 25%", "25 to 40%", "40 to 55%", "55% or more")
PRACTICE_CODE <- c("Did Not Participate In Practice" = "dnp",
                   "Limited Participation in Practice" = "lim",
                   "Full Participation in Practice" = "full")

ESPN_INJURIES <- "https://site.api.espn.com/apis/site/v2/sports/football/nfl/injuries"
ESPN_TEAM     <- c(LAR = "LA", WSH = "WAS")     # ESPN code -> schedule code
ESPN_PLAYING  <- c("Active", "Questionable", "Probable", "Day-To-Day")

cap_pct <- function(p) as.integer(round(100 * pmin(pmax(p, DISPLAY_FLOOR), DISPLAY_CEIL)))
need <- function(path) {
  if (!file.exists(path)) stop("missing input: ", path)
  path
}
# Eastern wall-clock text -> UTC ISO stamp the page formats back to Eastern
et_to_utc <- function(x) {
  format(as.POSIXct(x, tz = "America/New_York"), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
}
chr <- cols(.default = col_character())

# -- inputs (all read as text, then typed, so no column is guessed) ----------
board  <- read_csv(need(sprintf("output/10d_start_board_%s.csv", WTAG)), col_types = chr)
slate  <- read_csv(need(sprintf("output/10c_scored_slate_%s.csv", WTAG)), col_types = chr)
detail <- read_csv(need(sprintf("output/10c_scored_detail_%s.csv", WTAG)), col_types = chr)
games  <- read_csv(need(sprintf("output/10b_game_slate_%s.csv", WTAG)), col_types = chr)
ledger <- read_csv(need(sprintf("output/10c_ledger_%s.csv", WTAG)), col_types = chr)

if (!nrow(board)) stop("start board is empty for ", WTAG)
if (anyDuplicated(board$player_id)) stop("duplicate players on the start board")
if (!all(board$player_id %in% slate$player_id)) stop("start board has players the scored slate lacks")
if (!all(slate$game_id %in% games$game_id)) stop("scored slate has a game the game slate lacks")

board <- board |>
  mutate(across(c(start_pct, boom_pct, disp_vol), as.integer),
         across(c(p_start_recal, p_boom_recal), as.numeric))
slate_key <- slate |>
  transmute(player_id, game_id, practice_status,
            slate_p = as.numeric(p_start_recal))
board <- board |> left_join(slate_key, by = "player_id")
if (any(abs(board$p_start_recal - board$slate_p) > 1e-9)) {
  stop("start board and scored slate disagree on a start chance: not the same run")
}

thresholds <- slate |>
  distinct(position, thresh_start, thresh_boom) |>
  mutate(across(c(thresh_start, thresh_boom), as.numeric))
if (nrow(thresholds) != 4 || anyDuplicated(thresholds$position)) {
  stop("expected one start/boom threshold pair per position")
}

# -- games ------------------------------------------------------------------
open_ids <- unique(slate$game_id)
lines <- detail |>
  distinct(game_id, posteam, team_spread, implied_total) |>
  mutate(across(c(team_spread, implied_total), as.numeric))
if (anyDuplicated(lines[c("game_id", "posteam")])) stop("two different lines for one team")
if (any(is.na(lines$team_spread) | is.na(lines$implied_total))) stop("a team is missing its spread or implied total")

team_map <- function(gid, col) {
  x <- lines |> filter(game_id == gid)
  if (!nrow(x)) return(NULL)
  as.list(setNames(x[[col]], x$posteam))
}
games <- games |>
  mutate(kick = et_to_utc(paste(gameday, substr(gametime, 1, 5))),
         locked = !game_id %in% open_ids) |>
  arrange(kick, game_id)
game_list <- lapply(seq_len(nrow(games)), function(i) {
  g <- games[i, ]
  indoor <- identical(toupper(g$is_indoor), "TRUE")
  list(id = g$game_id, away = g$away_team, home = g$home_team, k = g$kick,
       lk = g$locked, indoor = indoor,
       tf = if (indoor) NA else as.integer(round(as.numeric(g$temp_f))),
       wm = if (indoor) NA else as.integer(round(as.numeric(g$wind_mph))),
       fw = identical(toupper(g$flag_wind), "TRUE"),
       fc = identical(toupper(g$flag_cold), "TRUE"),
       sp = team_map(g$game_id, "team_spread"),
       it = team_map(g$game_id, "implied_total"))
})

# -- players in games still to play: the start board, as published -----------
open_players <- board |>
  transmute(position, player_id, n = player_name, t = posteam, o = defteam,
            g = game_id, s = start_pct, b = boom_pct, v = disp_vol,
            q = !is.na(report_status) & report_status == "Questionable",
            pr = unname(PRACTICE_CODE[practice_status]),
            raw = p_start_recal, fp = NA_real_, dnp = FALSE)

# -- players in games already started: last ledger row before kickoff --------
locked_all <- ledger |>
  filter(game_id %in% games$game_id[games$locked], run_ts < kickoff_et) |>
  group_by(player_id) |>
  slice_max(run_ts, n = 1, with_ties = FALSE) |>
  ungroup()
receipts_now <- sprintf("output/10d_receipts_%s.csv", WTAG)
graded <- if (file.exists(receipts_now)) {
  read_csv(receipts_now, col_types = chr) |>
    transmute(player_id, fp = as.numeric(fp_actual), dnp = toupper(dnp) == "TRUE")
} else {
  tibble(player_id = character(), fp = numeric(), dnp = logical())
}
locked_players <- locked_all |>
  filter(!report_status %in% UNAVAILABLE) |>
  left_join(graded, by = "player_id") |>
  transmute(position, player_id, n = player_name, t = posteam, o = defteam,
            g = game_id,
            s = cap_pct(as.numeric(p_start_recal)),
            b = cap_pct(as.numeric(p_boom_recal)),
            # the ledger has no dropback count, so a locked QB shows no volume
            v = if_else(position == "QB", NA_integer_, as.integer(round(as.numeric(pred_vol)))),
            q = !is.na(report_status) & report_status == "Questionable",
            pr = NA_character_,
            raw = as.numeric(p_start_recal),
            fp = round(fp, 1), dnp = coalesce(dnp, FALSE))

players <- bind_rows(open_players, locked_players) |>
  mutate(position = factor(position, levels = c("QB", "RB", "WR", "TE"))) |>
  arrange(position, desc(raw), n) |>
  transmute(id = player_id, n, p = as.character(position), t, o, g, s, b, v, q, pr, fp, dnp)
if (anyDuplicated(players$id)) stop("a player appears in both an open and a started game")

# -- live status overlay (ESPN), for games still to play ----------------------
name_key <- function(x) {
  x <- tolower(iconv(x, to = "ASCII//TRANSLIT", sub = ""))
  x <- gsub("[^a-z ]", "", x)
  x <- gsub(" (jr|sr|ii|iii|iv|v)$", "", x)
  gsub(" +", " ", trimws(x))
}
fetch_espn <- function() {
  resp <- httr2::request(ESPN_INJURIES) |>
    httr2::req_user_agent("Mozilla/5.0") |>
    httr2::req_timeout(30) |>
    httr2::req_retry(max_tries = 3) |>
    httr2::req_perform()
  teams <- httr2::resp_body_json(resp)$injuries
  map_dfr(teams, function(tm) {
    map_dfr(tm$injuries, function(x) {
      tibble(name = x$athlete$displayName %||% NA_character_,
             p = x$athlete$position$abbreviation %||% NA_character_,
             espn_team = x$athlete$team$abbreviation %||% NA_character_,
             espn_status = x$status %||% NA_character_,
             espn_date = x$date %||% NA_character_)
    })
  })
}
live <- NULL
if (LIVE_STATUS) {
  live <- tryCatch(fetch_espn(), error = function(e) {
    message("[10j] WARN: live status not read (", conditionMessage(e), ")")
    NULL
  })
  if (!is.null(live) && nrow(live) < 50) {
    message("[10j] WARN: live status feed looks empty (", nrow(live), " rows); ignored")
    live <- NULL
  }
}
live_moved <- 0L
if (!is.null(live)) {
  live <- live |>
    filter(!is.na(name), !is.na(espn_status), p %in% c("QB", "RB", "WR", "TE")) |>
    mutate(key = name_key(name),
           espn_team = coalesce(unname(ESPN_TEAM[espn_team]), espn_team)) |>
    arrange(desc(espn_date)) |>
    distinct(key, p, espn_team, .keep_all = TRUE) |>
    add_count(key, p, name = "n_same")
  open_game <- games$game_id[!games$locked]
  hit <- players |>
    filter(g %in% open_game) |>
    mutate(key = name_key(n)) |>
    inner_join(live |> select(key, p, espn_team, espn_status, n_same), by = c("key", "p")) |>
    # two players with one name and position: only the same-team row counts
    filter(n_same == 1 | espn_team == t) |>
    distinct(id, .keep_all = TRUE) |>
    mutate(moved = !is.na(espn_team) & espn_team != t,
           gone = moved | !espn_status %in% ESPN_PLAYING,
           st = case_when(moved ~ paste("now with", espn_team),
                          espn_status == "Injured Reserve" ~ "injured reserve",
                          TRUE ~ espn_status))
  drop <- hit |> filter(gone)
  live_moved <- nrow(drop)
  not_ranked_live <- drop |> transmute(n, p, t, g, st)
  players <- players |>
    filter(!id %in% drop$id) |>
    left_join(hit |> filter(!gone) |> select(id, espn_status), by = "id") |>
    mutate(q = if_else(is.na(espn_status), q, espn_status == "Questionable")) |>
    select(-espn_status)
} else {
  not_ranked_live <- tibble(n = character(), p = character(), t = character(),
                            g = character(), st = character())
}

not_ranked <- bind_rows(
  slate |> filter(report_status %in% UNAVAILABLE),
  locked_all |> filter(report_status %in% UNAVAILABLE)
) |>
  transmute(n = player_name, p = position, t = posteam, g = game_id, st = report_status) |>
  bind_rows(not_ranked_live) |>
  distinct(n, p, t, g, .keep_all = TRUE) |>
  arrange(g, t, n)

# -- how the chances have held up: every graded week this season -------------
receipt_files <- list.files("output", sprintf("^10d_receipts_%d_w[0-9]{2}[.]csv$", TARGET_SEASON),
                            full.names = TRUE)
receipt_weeks <- as.integer(sub(".*_w([0-9]{2})[.]csv$", "\\1", receipt_files))
keep <- receipt_weeks <= TARGET_WEEK
receipts <- map_dfr(receipt_files[keep], \(f) read_csv(f, col_types = chr)) |>
  filter(toupper(dnp) != "TRUE", !is.na(hit_start), !is.na(hit_boom)) |>
  mutate(across(c(p_start_recal, p_boom_recal), as.numeric),
         across(c(hit_start, hit_boom), \(x) toupper(x) == "TRUE"))
band_table <- function(p, hit) {
  tibble(p = p, hit = hit) |>
    mutate(band = cut(p, BAND_BREAKS, labels = BAND_LABELS, right = FALSE, include.lowest = TRUE)) |>
    group_by(band) |>
    summarise(n = n(), said = as.integer(round(100 * mean(p))),
              hit = as.integer(round(100 * mean(hit))), .groups = "drop") |>
    mutate(band = as.character(band)) |>
    filter(n >= MIN_BAND_N)
}
cal <- list(weeks = if (nrow(receipts)) range(receipt_weeks[keep]) else c(NA, NA),
            n = nrow(receipts), min_n = MIN_BAND_N,
            start = band_table(receipts$p_start_recal, receipts$hit_start),
            boom = band_table(receipts$p_boom_recal, receipts$hit_boom))

# -- assemble, escape to ASCII, write ----------------------------------------
made <- max(ledger$run_ts)   # Eastern wall-clock text, written by 10c
data <- list(
  built = format(Sys.time(), "%Y-%m-%dT%H:%M:%SZ", tz = "UTC"),
  season = TARGET_SEASON, week = TARGET_WEEK,
  made = et_to_utc(made),
  live = !is.null(live),   # statuses checked against ESPN at build time
  cut = DEFAULT_CUT,
  floor = as.integer(100 * DISPLAY_FLOOR), ceil = as.integer(100 * DISPLAY_CEIL),
  thr = lapply(split(thresholds, thresholds$position),
               \(x) c(x$thresh_start, x$thresh_boom)),
  games = game_list, players = players, out = not_ranked, cal = cal
)
json <- toJSON(data, auto_unbox = TRUE, na = "null", null = "null", digits = NA)
# ASCII only in the file, and no "<" inside the script block
ascii_json <- function(x) {
  cp <- utf8ToInt(enc2utf8(as.character(x)))
  esc <- cp > 126L | cp == 60L
  if (any(cp[esc] > 65535L)) stop("character outside the basic plane in the data")
  out <- intToUtf8(cp, multiple = TRUE)
  out[esc] <- sprintf("\\u%04x", cp[esc])
  paste(out, collapse = "")
}
json <- ascii_json(json)

page <- read_file(need(TEMPLATE))
at <- regexpr(MARKER, page, fixed = TRUE)
if (at < 0) stop("data marker not found in ", TEMPLATE)
page <- paste0(substr(page, 1, at - 1), json, substr(page, at + nchar(MARKER), nchar(page)))
if (grepl(MARKER, page, fixed = TRUE)) stop("more than one data marker in ", TEMPLATE)
if (any(utf8ToInt(page) > 126L)) stop("non-ASCII character in the built page")

dir.create(dirname(OUT_FILE), recursive = TRUE, showWarnings = FALSE)
write_file(page, OUT_FILE)

cat(sprintf(
  "[10j] %s: %d games (%d open, %d started), %d ranked players (%d locked), %d not ranked (%d moved by the live status check%s), %d graded player-weeks, made %s ET -> %s (%d bytes)\n",
  WTAG, nrow(games), sum(!games$locked), sum(games$locked), nrow(players),
  nrow(locked_players), nrow(not_ranked), live_moved,
  if (is.null(live)) ": NOT READ" else "", cal$n, made,
  OUT_FILE, nchar(page)))
