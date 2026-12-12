# R/10b_roster_helpers.R
# Shared ex-ante roster construction for the 10b slate builders.
#
# The ex-ante roster for a target week is the UNION of:
#   (a) players with a played game this season (rolling features exist);
#       team = current roster team when available (trade handling),
#       else most recent posteam
#   (b) players on the POINT-IN-TIME weekly roster at the position with
#       active status but no played game yet (rookies, new signings,
#       week 1) -- these get cold-start rows: rolling features NA,
#       baselines from the prior/tier machinery
# restricted to teams playing in the target week, with the depth-chart
# override hook (data/overrides/depth_overrides.csv) applied last.
#
# Weekly rosters (load_rosters_weekly) are historically archived, so the
# same construction is point-in-time honest in hindcast validation. For a
# future week beyond the archive, the latest available week is the
# current roster -- which is exactly the as-of-lock state.

# ---------------------------------------------------------------------------
# Team-code normalization (added 2026-08-09).
#
# WHY: the 2026 weekly-roster release codes Arizona "AZ" while schedules
# code it "ARI" (2024 and 2025 rosters both used "ARI", so this is new
# upstream drift, not a longstanding quirk). The roster team feeds
# `posteam`, which inner_joins to schedule-derived games_long -- so a code
# mismatch SILENTLY drops every player on that team from the slate. Found
# when all 28 Arizona skill players vanished from a 2026 week 1 build.
# nflreadr::clean_team_abbrs() does not fix this (it returns "AZ").
#
# The alias map handles known variants; the real protection is the caller's
# unmatched-code warning below, which makes any FUTURE drift loud instead
# of silent. A dropped team is a data bug, never a legitimate empty.
TEAM_CODE_ALIASES <- c(
  AZ = "ARI", ARZ = "ARI",
  LAR = "LA",  STL = "LA",
  JAC = "JAX",
  WSH = "WAS", WFT = "WAS",
  SD  = "LAC", OAK = "LV",  LVR = "LV",
  KAN = "KC",  SFO = "SF",  TAM = "TB",
  NWE = "NE",  NOR = "NO",  GNB = "GB"
)

# Map roster team codes onto the schedule's vocabulary. Aliases are applied
# only when the alias TARGET is actually a valid schedule code and the
# original is not -- so this can never rewrite a code the schedule already
# uses (e.g. seasons where "LAR" is itself the schedule code).
normalize_team_codes <- function(x, valid_codes) {
  hit <- !is.na(x) & !(x %in% valid_codes) & (x %in% names(TEAM_CODE_ALIASES))
  mapped <- TEAM_CODE_ALIASES[x[hit]]
  ok <- !is.na(mapped) & mapped %in% valid_codes
  x[which(hit)[ok]] <- mapped[ok]
  x
}

# Weekly-roster statuses that keep a player on the slate (see the
# availability filter in build_exante_roster).
ROSTER_AVAILABLE <- c("ACT", "INA")

# known_ids: player_ids that belong to this position under the FROZEN
# layer's definition ("ever rostered at pos, any season") -- catches
# position converts (e.g. a WR-table player currently listed TE) whose
# current-week roster position no longer matches.
build_exante_roster <- function(pos, target_season, target_week,
                                games_long, season_hist,
                                known_ids = character(),
                                overrides_file = "data/overrides/depth_overrides.csv") {

  played <- season_hist |>
    arrange(player_id, week) |>
    group_by(player_id) |>
    summarise(posteam_hist = last(posteam), .groups = "drop")

  wk_rosters <- tryCatch(
    nflreadr::load_rosters_weekly(seasons = target_season),
    error = function(e) NULL
  )

  roster_now <- NULL
  # Current roster position per player, used below to keep each player on
  # exactly ONE slate. known_ids / season_hist pull in position converts
  # (old WR history, now listed TE), and without this the same player was
  # scored by two position models with different probabilities (2026 W4:
  # Waller/J.Johnson on both WR and TE slates; 10 cross-slate dupes total).
  pos_now <- tibble::tibble(player_id = character(), roster_pos = character())
  # Current roster status per player (any position). NULL = weekly rosters
  # unavailable, in which case the availability filter below is skipped.
  status_now <- NULL
  if (!is.null(wk_rosters) && nrow(wk_rosters)) {
    wks <- sort(unique(wk_rosters$week))
    use_wk <- if (any(wks <= target_week)) max(wks[wks <= target_week]) else min(wks)
    pos_now <- wk_rosters |>
      filter(week == use_wk, !is.na(gsis_id)) |>
      distinct(gsis_id, .keep_all = TRUE) |>
      select(player_id = gsis_id, roster_pos = position)
    status_now <- wk_rosters |>
      filter(week == use_wk, !is.na(gsis_id)) |>
      distinct(gsis_id, .keep_all = TRUE) |>
      select(player_id = gsis_id, status_now = status, team_now = team)
    roster_now <- wk_rosters |>
      filter(week == use_wk, position == pos | gsis_id %in% known_ids,
             !is.na(gsis_id), status %in% c("ACT", "A01")) |>
      distinct(gsis_id, .keep_all = TRUE) |>
      select(player_id = gsis_id, posteam_now = team)
    cli::cli_alert_info("Point-in-time roster: {target_season} week {use_wk} ({nrow(roster_now)} active {pos}s)")
  } else {
    # Season-level fallback (e.g. weekly archive unavailable offline)
    roster_now <- tryCatch(
      nflreadr::load_rosters(seasons = target_season) |>
        filter(position == pos | gsis_id %in% known_ids, !is.na(gsis_id)) |>
        distinct(gsis_id, .keep_all = TRUE) |>
        select(player_id = gsis_id, posteam_now = team),
      error = function(e) tibble::tibble(player_id = character(),
                                         posteam_now = character())
    )
    cli::cli_alert_warning("Weekly rosters unavailable; season-level roster fallback ({nrow(roster_now)} {pos}s)")
  }

  # Validate against the SEASON's team vocabulary, not this week's games:
  # a team on bye is legitimately absent from games_long and must not trip
  # the drift warning. Falls back to the week's codes if schedules are
  # unavailable (offline hindcast).
  valid_codes <- tryCatch({
    s <- nflreadr::load_schedules(target_season) |>
      dplyr::filter(game_type == "REG")
    unique(c(s$home_team, s$away_team))
  }, error = function(e) unique(games_long$posteam))

  combined <- played |>
    full_join(roster_now, by = "player_id") |>
    mutate(
      posteam = coalesce(posteam_now, posteam_hist),
      posteam = normalize_team_codes(posteam, valid_codes),
      source  = case_when(
        !is.na(posteam_hist) ~ "played",
        TRUE                 ~ "roster_cold"
      )
    ) |>
    select(player_id, posteam, source)

  # Availability filter (added 2026-12-12). Branch (a) above used to keep
  # every player with a played game this season no matter what the roster
  # said, so players on injured reserve, on a practice squad, released or
  # retired stayed on the slate at full workload all season (2026 W14:
  # De'Von Achane and Alec Pierce on IR, Daniel Jones on Atlanta's practice
  # squad still listed as a Colt). They never reach the injury report, so
  # the Out/Doubtful rule in 10d did not catch them either.
  # Rule: when the weekly roster is available, a player is on the slate only
  # if his row for the roster week is ACT, or INA (a game-day inactive from
  # a completed week, still on the 53). No row that week means no team.
  # His team is the roster's team, which also handles trades and signings.
  if (!is.null(status_now)) {
    combined <- combined |>
      select(player_id, source) |>
      left_join(played, by = "player_id") |>
      left_join(roster_now, by = "player_id") |>
      left_join(status_now, by = "player_id") |>
      mutate(available = !is.na(status_now) & status_now %in% ROSTER_AVAILABLE)
    gone <- combined |> filter(!available)
    if (nrow(gone)) {
      why <- gone |> count(status = coalesce(status_now, "no roster row"), sort = TRUE)
      cli::cli_alert_info("{nrow(gone)} {pos} row(s) dropped as not on an active roster: {paste0(why$status, ' (', why$n, ')', collapse = ', ')}")
    }
    combined <- combined |>
      filter(available) |>
      mutate(posteam = normalize_team_codes(coalesce(posteam_now, team_now, posteam_hist),
                                            valid_codes)) |>
      select(player_id, posteam, source)
  }

  # One slate per player: if this week's roster lists a player at a
  # DIFFERENT modeled position, that position's slate owns him. Roster
  # positions outside the four modeled ones (FB, etc.) keep the old
  # known_ids/history behavior.
  other_pos <- pos_now |>
    filter(roster_pos %in% c("QB", "RB", "WR", "TE"), roster_pos != pos)
  n_moved <- sum(combined$player_id %in% other_pos$player_id)
  if (n_moved > 0) {
    cli::cli_alert_info("{n_moved} {pos} row(s) dropped: current roster lists them at another modeled position (scored on that slate instead)")
  }
  combined <- combined |> filter(!player_id %in% other_pos$player_id)

  # Loud on unmatched codes. The inner_join below drops these rows; without
  # this warning that drop is invisible (the 2026 "AZ" regression cost a
  # full team's slate rows and produced no diagnostic at all).
  unmatched <- combined |>
    filter(!is.na(posteam), !posteam %in% valid_codes) |>
    count(posteam, sort = TRUE)
  if (nrow(unmatched)) {
    cli::cli_alert_warning(
      "{sum(unmatched$n)} {pos} row(s) on team code(s) not in this week's schedule: {paste0(unmatched$posteam, ' (', unmatched$n, ')', collapse = ', ')} -- these are being DROPPED. Add to TEAM_CODE_ALIASES if this is upstream drift."
    )
  }

  combined <- combined |>
    inner_join(games_long, by = "posteam")

  overrides <- if (file.exists(overrides_file)) {
    readr::read_csv(overrides_file, show_col_types = FALSE)
  } else tibble::tibble(player_id = character(), action = character(), note = character())
  if (nrow(overrides)) {
    cli::cli_alert_info("Applying {nrow(overrides)} depth-chart override(s)")
    combined <- combined |>
      filter(!player_id %in% overrides$player_id[overrides$action == "drop"])
    adds <- overrides |> filter(action == "add") |>
      inner_join(games_long, by = "posteam") |>
      mutate(source = "override")
    combined <- bind_rows(combined, adds |> select(any_of(names(combined)))) |>
      distinct(player_id, .keep_all = TRUE)
  }

  combined |> filter(!is.na(player_id))
}

# ---------------------------------------------------------------------------
# Vegas slate lines (rung 2, 2026-07-26). Returns one row per slated
# (game_id, posteam) with team_spread + implied_total.
#
# HINDCAST: read the opener sidecar (data/vegas_open_lines.rds) -- the
# exact source the deployed models trained on; the slate Vegas gate then
# asserts identity trivially and honestly.
# FUTURE (live week): current lines from load_schedules at build time --
# the "Tuesday line". Trained-on-opener vs served-on-Tuesday skew is
# bounded above by the open->close movement (spread sd 1.9 pts, 13d0
# receipt) and sized in output/13g; the recal layer absorbs the residue
# (pred-vol seam precedent). Falls back to the sidecar when schedules
# lines are not yet posted.
# ---------------------------------------------------------------------------
vegas_slate_lines <- function(games_long, target_season, hindcast) {
  sidecar <- readRDS("data/vegas_open_lines.rds")

  if (hindcast) {
    out <- games_long |>
      select(game_id, posteam) |>
      left_join(sidecar, by = c("game_id", "posteam"))
    cli::cli_alert_info("Vegas lines (hindcast, opener sidecar): {sum(!is.na(out$team_spread))}/{nrow(out)} team-games")
    return(out)
  }

  sched <- nflreadr::load_schedules(target_season) |>
    dplyr::filter(game_type == "REG")
  live <- dplyr::bind_rows(
    sched |> dplyr::transmute(game_id, posteam = home_team,
                              team_spread =  spread_line, total_line),
    sched |> dplyr::transmute(game_id, posteam = away_team,
                              team_spread = -spread_line, total_line)
  ) |>
    dplyr::mutate(implied_total = (total_line + team_spread) / 2) |>
    dplyr::select(game_id, posteam, team_spread, implied_total)

  out <- games_long |>
    select(game_id, posteam) |>
    left_join(live, by = c("game_id", "posteam")) |>
    left_join(sidecar, by = c("game_id", "posteam"), suffix = c("", "_sidecar")) |>
    mutate(
      team_spread   = coalesce(team_spread, team_spread_sidecar),
      implied_total = coalesce(implied_total, implied_total_sidecar)
    ) |>
    select(game_id, posteam, team_spread, implied_total)
  n_na <- sum(is.na(out$team_spread))
  cli::cli_alert_info("Vegas lines (live, schedules-at-build): {nrow(out) - n_na}/{nrow(out)} team-games{if (n_na > 0) cli::format_inline(' ({n_na} unposted -> NA features)') else ''}")
  out
}

# Pre-season loader guard (2026 rollover): nflverse per-season loaders
# (snap_counts, injuries) hard-error via `seasons <= most_recent_season()`
# until the target season is served, and can still fail before the release
# asset exists. Return zero rows with the PRIOR season's schema so
# downstream joins stay shape-stable -- a future-week slate has no
# target-season rows anyway (cold-start / no-designation semantics).
#
# FIXED 2026-09-09 (GitHub #1 follow-on -- the same root cause broke a
# second script, R/10b2_player_slate.R, on production: "object 'game_type'
# not found"). The original tryCatch(error=...) only catches a HARD R
# error (e.g. nflreadr's own "seasons <= most_recent_season()" assertion,
# which is what this laptop hits). On Earnest's actual machine, a 404 for
# a not-yet-released season doesn't always throw a catchable error -- it
# can warn and return a malformed/schema-less frame instead, which then
# silently poisoned every downstream filter() built on the assumption the
# real columns existed. Now fetches the prior season's schema as a
# reference FIRST and validates the target season's columns against it --
# a missing column is treated the same as a hard error, regardless of
# which way the underlying fetch actually failed.
load_season_or_empty <- function(loader, season) {
  ref <- loader(seasons = season - 1L)
  primary <- tryCatch(loader(seasons = season), error = function(e) NULL)
  if (is.null(primary) || !all(names(ref) %in% names(primary))) {
    return(ref |> dplyr::filter(FALSE))
  }
  primary
}

# Injury report for the slate builders, with the live status file applied
# (added 2026-12-12). R/10b0_live_status.R writes
# data/live_status_<season>_w<week>.csv at the start of every run from ESPN's
# feed; here it can only ESCALATE a player's status for the target week
# (-> Doubtful or Out), never clear one. That is what gets a game-day
# inactive, or a player ruled out on Saturday, off the slate and into the
# "player above him is out" features without waiting for nflverse.
# live = FALSE (hindcast) or no file: the plain report, unchanged.
LIVE_STATUS_MAX_AGE_MIN <- 60   # an older file belongs to an earlier run
INJ_SEVERITY <- c(Questionable = 1L, Doubtful = 2L, Out = 3L)

load_injuries_live <- function(season, week, live = TRUE) {
  inj <- load_season_or_empty(nflreadr::load_injuries, season)
  path <- sprintf("data/live_status_%d_w%02d.csv", season, week)
  if (!live || !file.exists(path)) return(inj)
  age_min <- as.numeric(difftime(Sys.time(), file.mtime(path), units = "mins"))
  if (age_min > LIVE_STATUS_MAX_AGE_MIN) {
    cli::cli_alert_warning("Live status file is {round(age_min)} min old; ignored")
    return(inj)
  }
  out <- tryCatch({
    ls <- readr::read_csv(path, col_types = readr::cols(.default = readr::col_character())) |>
      dplyr::filter(report_status %in% c("Doubtful", "Out")) |>
      dplyr::distinct(player_id, .keep_all = TRUE)
    sev <- function(x) dplyr::coalesce(unname(INJ_SEVERITY[x]), 0L)
    live_status <- setNames(ls$report_status, ls$player_id)
    hit <- !is.na(inj$gsis_id) & inj$week == week & inj$gsis_id %in% ls$player_id
    new_status <- unname(live_status[inj$gsis_id[hit]])
    raise <- sev(new_status) > sev(inj$report_status[hit])
    inj$report_status[which(hit)[raise]] <- new_status[raise]
    add <- ls |> dplyr::filter(!player_id %in% inj$gsis_id[inj$week == week])
    if (nrow(add)) {
      rows <- inj[rep(NA_integer_, nrow(add)), , drop = FALSE]
      rows$season <- season
      rows$week <- week
      rows$game_type <- "REG"
      rows$gsis_id <- add$player_id
      rows$report_status <- add$report_status
      if ("team" %in% names(rows)) rows$team <- add$team
      if ("position" %in% names(rows)) rows$position <- add$position
      if ("full_name" %in% names(rows)) rows$full_name <- add$player_name
      if ("date_modified" %in% names(rows) && inherits(rows$date_modified, "POSIXct")) {
        rows$date_modified <- Sys.time()
      }
      inj <- dplyr::bind_rows(inj, rows)
    }
    cli::cli_alert_info("Live status applied: {sum(raise)} report row(s) escalated, {nrow(add)} player(s) added as Out/Doubtful")
    inj
  }, error = function(e) {
    cli::cli_alert_warning("Live status file unreadable ({conditionMessage(e)}); ignored")
    NULL
  })
  if (is.null(out)) inj else out
}

# Robust PBP fetch with a longer timeout + retry (2026-09-09). DIFFERENT
# root cause from load_season_or_empty above: play_by_play files are
# large, and the base R default download timeout (options("timeout"),
# 60s) can time out on a real, ALREADY-PLAYED season's file -- not a
# "not yet released" gap. Confirmed on production: R/10b5_te_slate.R
# (and identically R/10b2/10b3) fetch TARGET_SEASON - 1L (a real, needed
# season) via nflreadr::load_pbp(), a play_by_play_2025.rds download hit
# the 60s timeout, and the resulting malformed/empty frame silently
# poisoned the downstream filter(season_type == "REG", ...) the same way
# every other empty-frame bug did today -- "object 'season_type' not
# found". Unlike the current-season gaps elsewhere in this file, this
# case SHOULD retry (a transient network blip, not a genuine
# unavailability) and MUST fail loudly if every attempt fails --
# already-played PBP is required data, silently dropping it would be
# worse than crashing.
#
# Accepts a single season or a vector (2026-09-09 follow-on -- same
# timeout exposure applies to the multi-year batched load_pbp(PBP_SEASONS)
# calls in build_rb_feature_layer.R/04a/08a/12a, a BIGGER download, not
# yet actually hit but hardened proactively before it is). Fetches and
# retries PER SEASON, not as one batched multi-year call -- mirrors the
# per-season pattern already proven today for load_snap_counts/
# load_injuries: one flaky year no longer forces re-fetching the whole
# range. A season that fails all its own retries is dropped with a
# warning, not immediately fatal -- the function only aborts if EVERY
# requested season failed, so a single required season (the 10b2/10b3/
# 10b5 case) still fails loudly exactly as before, while a wide
# historical range tolerates one bad year the way the other fixes do.
load_pbp_retry <- function(seasons, max_tries = 3, timeout_s = 300) {
  old_timeout <- getOption("timeout")
  on.exit(options(timeout = old_timeout), add = TRUE)
  options(timeout = timeout_s)
  req_cols <- c("season_type", "epa", "play", "posteam", "game_id")

  fetch_one <- function(season) {
    last_err <- "unknown"
    for (attempt in seq_len(max_tries)) {
      out <- tryCatch(nflreadr::load_pbp(season), error = function(e) e)
      ok <- !inherits(out, "error") && all(req_cols %in% names(out)) && nrow(out) > 0
      if (ok) return(out)
      last_err <- if (inherits(out, "error")) conditionMessage(out) else "returned empty/malformed frame (missing required columns)"
      if (attempt < max_tries) {
        cli::cli_alert_warning("load_pbp({season}) attempt {attempt}/{max_tries} failed ({last_err}) -- retrying")
        Sys.sleep(2 * attempt)
      }
    }
    cli::cli_alert_warning("load_pbp({season}) failed after {max_tries} attempts ({last_err}) -- skipping this season (acceptable only if it's genuinely unavailable, e.g. not yet released; the caller aborts below if EVERY season failed)")
    NULL
  }

  out <- lapply(seasons, fetch_one) |> purrr::compact() |> dplyr::bind_rows()
  if (nrow(out) == 0) {
    cli::cli_abort("load_pbp() failed for every season in {paste(range(seasons), collapse='-')} after {max_tries} attempts each -- this is a real failure (network/nflreadr issue), not an expected pre-Week-1 gap")
  }
  out
}

# ---------------------------------------------------------------------------
# Current depth-chart resolver (added 2026-09-10, RB/WR/TE role-signal
# audit -- see R/archive/oneoff/depth_chart_role_audit.R). Used by the QB
# depth-chart starter floor/ceiling in R/10c_weekly_score.R too eventually;
# not yet retrofitted there since it never actually broke QB in practice
# (see below).
#
# Resolves each team's CURRENT depth chart from nflreadr::load_depth_charts(),
# point-in-time as of `as_of`. Filters to each team's OWN latest submission
# date FIRST, then reads ranks from that one consistent snapshot -- NOT each
# player's own latest appearance across all history. The latter (what the
# QB fix in R/10c:509 does) can keep a since-released player's stale row
# alive if he no longer appears in the team's current chart at all, or mix
# one player's fresh row with a teammate's stale one if they were last
# updated on different dates. Found auditing RB/WR (2026-09-10): KC showed
# two "RB2"s from different snapshot dates (one player released, one
# current); PHI carried a June A.J. Brown row next to a September DeVonta
# Smith row. Every team happened to share one identical dt when the QB fix
# was built (2026-09-09), so per-player-latest didn't visibly break it --
# it will if teams desync in a later week, so this is built correctly here.
#
# position: nflverse pos_abb, e.g. "QB"/"RB"/"WR"/"TE".
# Returns: tibble(gsis_id, team, pos_rank, pos_slot) -- one row per player on
#   each team's CURRENT chart at that position, as of `as_of`. WR carries
#   three simultaneous lanes via pos_slot (1=X, 2=Z, 8=slot); pos_rank
#   interleaves them (rank 1 = all three slot-1s, rank 2 = all three
#   slot-2s, ...), so "starter" at WR means pos_rank <= 3, not pos_rank==1.
load_current_depth_chart <- function(season, position, as_of) {
  dc <- nflreadr::load_depth_charts(season) |>
    dplyr::filter(pos_abb == position) |>
    dplyr::mutate(dt_parsed = as.POSIXct(dt, format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")) |>
    dplyr::filter(!is.na(dt_parsed), dt_parsed <= as_of)
  team_latest <- dc |>
    dplyr::group_by(team) |>
    dplyr::summarise(team_dt = max(dt_parsed), .groups = "drop")
  dc |>
    dplyr::inner_join(team_latest, by = "team") |>
    dplyr::filter(dt_parsed == team_dt) |>
    dplyr::select(gsis_id, team, pos_rank, pos_slot) |>
    dplyr::distinct()
}
