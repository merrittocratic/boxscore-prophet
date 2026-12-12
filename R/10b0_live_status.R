# R/10b0_live_status.R
# Step 10b0: live player status for a rescore. Reads ESPN's injury feed,
# matches each listed QB/RB/WR/TE to a gsis id on the current weekly roster,
# and writes data/live_status_<season>_w<week>.csv. The four slate builders
# read that file through load_injuries_live() (R/10b_roster_helpers.R) and
# let it escalate the report status, so a player ruled out or named inactive
# after the Friday report is Out before anything is scored: he leaves the
# boards, and the "player above him is out" features see it.
#
# Never blocks a run: on any failure it REMOVES the status file (a stale
# one must not be applied) and exits 0; the builders then use the plain
# injury report, exactly as before this step existed.
#
# The file is a same-run intermediate (gitignored), like the news-override
# candidates: its effect is captured in report_status in the tracked ledger.
#
# Expectation, written before the first run (2026-12-12, Saturday evening):
# about 75 QB/RB/WR/TE rows not expected to play (Out, Doubtful, injured
# reserve), nearly all matched to a gsis id; Alec Pierce and Quinshon
# Judkins among them, De'Von Achane not (ESPN drops long-term IR; the
# roster filter handles him).
#
# Usage: Rscript R/10b0_live_status.R [season] [week]

suppressPackageStartupMessages({
  library(tidyverse)
  library(cli)
})
source("R/10b0_live_status_fns.R")
source("R/10b_roster_helpers.R")

args <- commandArgs(trailingOnly = TRUE)
TARGET_SEASON <- if (length(args) >= 1) as.integer(args[1]) else 2026L
TARGET_WEEK   <- if (length(args) >= 2) as.integer(args[2]) else 15L
OUT_FILE <- sprintf("data/live_status_%d_w%02d.csv", TARGET_SEASON, TARGET_WEEK)

result <- tryCatch({
  live <- fetch_espn_status() |>
    as_tibble() |>
    filter(p %in% c("QB", "RB", "WR", "TE"))

  rosters <- nflreadr::load_rosters_weekly(seasons = TARGET_SEASON) |>
    as_tibble() |>
    filter(!is.na(gsis_id), position %in% c("QB", "RB", "WR", "TE"))
  wks <- sort(unique(rosters$week))
  use_wk <- if (any(wks <= TARGET_WEEK)) max(wks[wks <= TARGET_WEEK]) else min(wks)
  valid <- unique(nflreadr::load_schedules(TARGET_SEASON)$home_team)
  roster <- rosters |>
    filter(week == use_wk) |>
    distinct(gsis_id, .keep_all = TRUE) |>
    transmute(player_id = gsis_id, player_name = full_name, p = position,
              team = normalize_team_codes(team, valid), key = name_key(full_name)) |>
    add_count(key, p, name = "n_same")

  matched <- live |>
    inner_join(roster, by = c("key", "p"), relationship = "many-to-many") |>
    # two players with one name and position: only the same-team row counts
    filter(n_same == 1 | espn_team == team) |>
    distinct(player_id, .keep_all = TRUE) |>
    mutate(report_status = case_when(
      espn_status == "Doubtful"      ~ "Doubtful",
      espn_status == "Questionable"  ~ "Questionable",
      espn_status %in% ESPN_PLAYING  ~ NA_character_,
      TRUE                           ~ "Out"     # Out, injured reserve, suspension ...
    )) |>
    transmute(player_id, player_name, position = p, team, espn_team,
              espn_status, report_status, espn_date,
              fetched_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S", tz = "America/New_York"))

  listed_gone <- sum(!live$espn_status %in% ESPN_PLAYING)
  write_csv(matched, OUT_FILE)
  cli_alert_success("Live status: {nrow(live)} QB/RB/WR/TE listed by ESPN, {nrow(matched)} matched to a roster id; not expected to play: {listed_gone} listed, {sum(matched$report_status %in% c('Out', 'Doubtful'))} matched -> {OUT_FILE}")
  TRUE
}, error = function(e) {
  cli_alert_warning("Live status NOT read ({conditionMessage(e)}); slates will use the injury report alone")
  if (file.exists(OUT_FILE)) file.remove(OUT_FILE)
  FALSE
})
