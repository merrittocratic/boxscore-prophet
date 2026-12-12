# R/10b2_player_slate.R
# Step 10b (part 2): Player slate -- ex-ante feature rows for a target week.
# RB implementation; WR/QB clones follow once the validation gate passes.
#
# DESIGN: every feature in the frozen layer is strictly backward-looking,
# so a week-W row is the "next value" of each rolling series computed from
# games through W-1. This script rebuilds those next values STANDALONE
# (frozen feature scripts untouched), using:
#   - the frozen rolling helpers copied VERBATIM (roll_wt_mean_prior etc.)
#   - season-constant features (baseline/prior/draft_tier/is_cold_start)
#     LIFTED from the player's most recent frozen-table row -- constant per
#     player-season, so lifting is drift-free by construction
#   - the defense chain recomputed from saved raw inputs (data/rb_plays.rds)
#     with the exact step-9 logic of build_rb_feature_layer.R
#
# VALIDATION GATE (the whole point): the frozen table's week-W rows were
# themselves computed ex-ante, so hindcasting a played week must reproduce
# them EXACTLY. Gate: max |diff| < 1e-9 across all feature columns for all
# shared player rows. A mismatch is a STOP (clone drifted from frozen
# logic), not a tolerance to widen.
#
# MODES:
#   hindcast (target week exists in feature table): build from priors,
#     run the gate, emit slate + comparison report
#   future (target week beyond table): same machinery, no gate available;
#     roster = ex-ante rule (played this season, team plays this week)
#     + cold-start additions from current rosters -- future mode gains
#     trust from the hindcast gate passing
#
# Slate extras: injury report join (load_injuries: report + practice
# status -- context columns; the DNP-progression FEATURE family is ladder
# rung 1, separate build), game-slate weather join (10b part 1 output),
# and the depth-chart override hook (data/overrides/depth_overrides.csv:
# player_id, action add/drop, note -- Earnest's X-monitoring feeds this).
#
# Usage: Rscript R/10b2_player_slate.R [season] [week]
#   Default 2025 15 (hindcast validation run).

suppressPackageStartupMessages({
  library(tidyverse)
  library(nflreadr)
  library(cli)
})

source("R/10b_roster_helpers.R")

args <- commandArgs(trailingOnly = TRUE)
TARGET_SEASON <- if (length(args) >= 1) as.integer(args[1]) else 2026L
TARGET_WEEK   <- if (length(args) >= 2) as.integer(args[2]) else 15L

# Frozen constants -- copied from build_rb_feature_layer.R v1.5
ROLLING_WINDOW     <- 5L
DECAY_RATE         <- 0.85
DEF_WINDOW         <- 6L
FALLBACK_MIN_GAMES <- 3L
ANCHOR_SEASONS     <- 2013L:2025L
PREDICTION_SEASONS <- 2014L:2026L

# Frozen helpers -- copied VERBATIM from build_rb_feature_layer.R
exp_weights <- function(n, decay = DECAY_RATE) {
  if (n == 0L) return(numeric(0))
  w <- decay ^ seq(n - 1L, 0L)
  w / sum(w)
}
wt_mean <- function(x, w) {
  if (length(x) == 0L || all(is.na(x))) return(NA_real_)
  valid <- !is.na(x)
  if (!any(valid)) return(NA_real_)
  sum(x[valid] * w[valid]) / sum(w[valid])
}
roll_wt_mean_prior <- function(x, window = ROLLING_WINDOW, decay = DECAY_RATE) {
  n   <- length(x)
  out <- rep(NA_real_, n)
  for (i in seq_len(n)) {
    if (i == 1L) next
    vals   <- x[max(1L, i - window):(i - 1L)]
    out[i] <- wt_mean(vals, exp_weights(length(vals), decay))
  }
  out
}

# Next value of a rolling series: what roll_wt_mean_prior would emit at
# position n+1. Appending a placeholder row reuses the frozen function
# unchanged rather than reimplementing its window arithmetic.
next_roll <- function(x, window, decay) {
  roll_wt_mean_prior(c(x, NA_real_), window, decay)[length(x) + 1L]
}

cli_h1("Step 10b (part 2): RB player slate -- {TARGET_SEASON} week {TARGET_WEEK}")

# ===========================================================================
# 1. LOAD FROZEN ARTIFACTS + TARGET-WEEK GAMES
# ===========================================================================

cli_h1("Step 1: Load artifacts and target-week games")

rb_outcomes <- readRDS("data/rb_outcomes.rds") |> filter(!is.na(player_id))
rb_plays    <- readRDS("data/rb_plays.rds")
ft          <- readRDS("data/rb_feature_table.rds")
def_saved   <- readRDS("data/def_rolling_final.rds")

games <- nflreadr::load_schedules(seasons = TARGET_SEASON) |>
  filter(game_type == "REG", week == TARGET_WEEK) |>
  select(game_id, season, week, home_team, away_team, result)
games_long <- bind_rows(
  games |> transmute(game_id, season, week, posteam = home_team, defteam = away_team),
  games |> transmute(game_id, season, week, posteam = away_team, defteam = home_team)
)

# Hindcast means "this whole week is already in the past" -- ALL games must
# be final, not just one. The old `any(ft$...)` check went true the moment
# a single game's real stats landed in the feature table mid-week (e.g. a
# Thursday game, rebuilt Friday morning while the rest of the week hasn't
# played), collapsing the roster to just that one game's players. `result`
# is nflreadr's own final-score field (NA until the game posts a result),
# so this is a deterministic read of actual completion, not a side effect
# of feature-layer rebuild timing. Found + fixed 2026-09-18 (same incident
# as the 10c ledger kickoff_et fix).
hindcast <- all(!is.na(games$result))
cli_alert_info("{nrow(games)} games | mode: {if (hindcast) 'HINDCAST (gate available)' else 'FUTURE'}")

# History = strictly before the target week
hist_outcomes <- rb_outcomes |>
  filter(season < TARGET_SEASON |
         (season == TARGET_SEASON & week < TARGET_WEEK))
season_hist <- hist_outcomes |> filter(season == TARGET_SEASON)

# ===========================================================================
# 2. ROSTER
# ===========================================================================

cli_h1("Step 2: Slate roster")

# Ex-ante roster: played-this-season UNION point-in-time weekly roster
# (cold starts: rookies, new signings, week 1) + override hook -- shared
# construction in R/10b_roster_helpers.R
roster_exante <- build_exante_roster("RB", TARGET_SEASON, TARGET_WEEK,
                                     games_long, season_hist,
                                     known_ids = unique(rb_outcomes$player_id))

# Gate mode uses the frozen table's rows (exact-match comparison);
# FORCE_FUTURE=1 exercises the ex-ante path on a past week for validation
force_future <- Sys.getenv("FORCE_FUTURE", "0") == "1"
roster <- if (hindcast && !force_future) {
  ft |> filter(season == TARGET_SEASON, week == TARGET_WEEK) |>
    select(player_id, posteam, defteam, game_id)
} else {
  roster_exante |> select(player_id, posteam, defteam, game_id, source)
}
cli_alert_success("Slate roster: {nrow(roster)} players (ex-ante: {nrow(roster_exante)}; cold adds: {sum(roster_exante$source == 'roster_cold')})")

# ===========================================================================
# 3. PLAYER ROLLING FEATURES (next value from season history)
# ===========================================================================

cli_h1("Step 3: Player rolling features")

player_roll <- season_hist |>
  semi_join(roster, by = "player_id") |>
  arrange(player_id, week) |>
  group_by(player_id) |>
  summarise(
    rolling_epa_per_opp = next_roll(epa_per_opp_obs,  ROLLING_WINDOW, DECAY_RATE),
    wt_carry_share      = next_roll(carry_share_obs,  ROLLING_WINDOW, DECAY_RATE),
    wt_target_share     = next_roll(target_share_obs, ROLLING_WINDOW, DECAY_RATE),
    .groups = "drop"
  )

# Season-constant features RECOMPUTED exactly from saved raw plays (the
# table-lift shortcut left NAs for players whose games all fell under the
# 5-opp output floor -- the frozen script computes priors from unfiltered
# plays, so we do the same; step-6 logic of build_rb_feature_layer.R)
MIN_PRIOR_OPP <- 10L

rosters_all <- nflreadr::load_rosters(
  seasons = sort(unique(c(PREDICTION_SEASONS, TARGET_SEASON))))
draft_raw   <- nflreadr::load_draft_picks()

draft_meta <- draft_raw |>
  filter(position %in% c("RB", "FB"), !is.na(gsis_id)) |>
  distinct(gsis_id, .keep_all = TRUE) |>
  select(gsis_id, draft_round = round)

rb_draft <- rosters_all |>
  filter(position == "RB") |>
  distinct(gsis_id) |>
  left_join(draft_meta, by = "gsis_id") |>
  mutate(draft_tier = case_when(
    is.na(draft_round) ~ "udfa",
    draft_round == 1   ~ "r1",
    draft_round <= 3   ~ "r2_3",
    draft_round <= 5   ~ "r4_5",
    TRUE               ~ "r6_udfa"
  )) |>
  select(player_id = gsis_id, draft_tier)

prior_stats <- rb_plays |>
  filter(season == TARGET_SEASON - 1L) |>
  group_by(player_id) |>
  summarise(prior_opp = n(), prior_epa = sum(epa, na.rm = TRUE), .groups = "drop") |>
  mutate(prior_epa_per_opp = if_else(prior_opp >= MIN_PRIOR_OPP,
                                     prior_epa / prior_opp, NA_real_))

tier_prior <- prior_stats |>
  left_join(rb_draft, by = "player_id") |>
  filter(!is.na(prior_epa_per_opp), !is.na(draft_tier)) |>
  group_by(draft_tier) |>
  summarise(tier_epa_per_opp = median(prior_epa_per_opp, na.rm = TRUE), .groups = "drop")

pos_prior <- median(prior_stats$prior_epa_per_opp[!is.na(prior_stats$prior_epa_per_opp)],
                    na.rm = TRUE)

season_const <- rb_draft |>
  left_join(prior_stats |> select(player_id, prior_epa_per_opp), by = "player_id") |>
  left_join(tier_prior, by = "draft_tier") |>
  mutate(
    is_cold_start        = is.na(prior_epa_per_opp),
    baseline_epa_per_opp = if_else(is_cold_start,
                                   coalesce(tier_epa_per_opp, pos_prior),
                                   prior_epa_per_opp)
  ) |>
  select(player_id, prior_epa_per_opp, baseline_epa_per_opp,
         is_cold_start, draft_tier)

# ===========================================================================
# 3b. VOLUME BASELINE FEATURES (prior-season carryforward -- mirrors
#     build_rb_feature_layer.R v1.6 Step 7b: real prior-season share ->
#     draft-tier median -> league median, same MIN_PRIOR_OPP gate as the
#     efficiency prior above. team_rb_carries/team_rb_targets recomputed
#     from rb_plays.rds (already loaded, RB-only plays, all seasons) --
#     exact structural mirror of the frozen script's team_rb_opp, no new
#     data pull needed.
# ===========================================================================

cli_h1("Step 3b: Volume baseline features (prior-season carryforward)")

team_rb_opp <- rb_plays |>
  group_by(game_id, season, week, posteam) |>
  summarise(
    team_rb_carries = sum(play_cat == "rush"),
    team_rb_targets = sum(play_cat != "rush"),
    .groups = "drop"
  )

prior_vol_stats <- rb_plays |>
  filter(season == TARGET_SEASON - 1L) |>
  group_by(game_id, season, week, posteam, player_id) |>
  summarise(
    carries = sum(play_cat == "rush"),
    targets = sum(play_cat != "rush"),
    .groups = "drop"
  ) |>
  left_join(team_rb_opp, by = c("game_id", "season", "week", "posteam")) |>
  group_by(player_id) |>
  summarise(
    prior_carries         = sum(carries, na.rm = TRUE),
    prior_targets         = sum(targets, na.rm = TRUE),
    prior_team_rb_carries = sum(team_rb_carries, na.rm = TRUE),
    prior_team_rb_targets = sum(team_rb_targets, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    prior_opp = prior_carries + prior_targets,
    prior_carry_share  = if_else(prior_opp >= MIN_PRIOR_OPP & prior_team_rb_carries > 0,
                                 prior_carries / prior_team_rb_carries, NA_real_),
    prior_target_share = if_else(prior_opp >= MIN_PRIOR_OPP & prior_team_rb_targets > 0,
                                 prior_targets / prior_team_rb_targets, NA_real_)
  ) |>
  select(player_id, prior_carry_share, prior_target_share)

tier_vol_prior <- prior_vol_stats |>
  left_join(rb_draft, by = "player_id") |>
  filter(!is.na(draft_tier)) |>
  group_by(draft_tier) |>
  summarise(
    tier_carry_share  = median(prior_carry_share,  na.rm = TRUE),
    tier_target_share = median(prior_target_share, na.rm = TRUE),
    .groups = "drop"
  )

pos_carry_share  <- median(prior_vol_stats$prior_carry_share,  na.rm = TRUE)
pos_target_share <- median(prior_vol_stats$prior_target_share, na.rm = TRUE)

vol_const <- rb_draft |>
  left_join(prior_vol_stats, by = "player_id") |>
  left_join(tier_vol_prior,  by = "draft_tier") |>
  mutate(
    baseline_carry_share  = coalesce(prior_carry_share,  tier_carry_share,  pos_carry_share),
    baseline_target_share = coalesce(prior_target_share, tier_target_share, pos_target_share)
  ) |>
  select(player_id, baseline_carry_share, baseline_target_share)

# Team-level baseline_team_total_plays -- exact structural mirror of
# build_rb_feature_layer.R's Step 5 team_plays_obs (ALL scrimmage plays
# from raw pbp, position-agnostic) + Step 7b's prior_team_plays_vol.
# rb_outcomes is RB-presence-filtered (one row per RB carry/target); a
# team-game where RBs went scoreless on touches would be silently missing
# from it -- rare for RB but the same structural gap that's real and
# documented for TE (see 10b5). A single-season pbp pull avoids that gap
# entirely; TARGET_SEASON-1 is always a completed season.
pbp_prior_rb <- load_pbp_retry(TARGET_SEASON - 1L) |>
  filter(season_type == "REG", !is.na(epa), play == 1, !is.na(posteam))
team_plays_obs_prior <- pbp_prior_rb |>
  group_by(game_id, posteam) |>
  summarise(team_total_plays_obs = n(), .groups = "drop")

prior_team_plays_vol <- team_plays_obs_prior |>
  group_by(posteam) |>
  summarise(prior_team_total_plays = mean(team_total_plays_obs, na.rm = TRUE), .groups = "drop")

lg_team_plays_scalar <- mean(team_plays_obs_prior$team_total_plays_obs, na.rm = TRUE)

team_vol_const <- games_long |>
  distinct(posteam) |>
  left_join(prior_team_plays_vol, by = "posteam") |>
  mutate(baseline_team_total_plays = coalesce(prior_team_total_plays, lg_team_plays_scalar)) |>
  select(posteam, baseline_team_total_plays)

n_na_bcs <- sum(is.na(vol_const$baseline_carry_share))
cli_alert_success(
  "baseline_carry_share/baseline_target_share/baseline_team_total_plays built | NA baseline_carry_share: {n_na_bcs} of {nrow(vol_const)}"
)

player_names <- rosters_all |>
  filter(season == TARGET_SEASON, !is.na(gsis_id)) |>
  distinct(gsis_id, .keep_all = TRUE) |>
  select(player_id = gsis_id, player_name = full_name)

# ===========================================================================
# 4. TEAM + SNAP ROLLING
# ===========================================================================

cli_h1("Step 4: Team plays and snap-share rolling")

team_roll <- hist_outcomes |>
  filter(season == TARGET_SEASON) |>
  distinct(game_id, week, posteam, team_total_plays_obs) |>
  arrange(posteam, week) |>
  group_by(posteam) |>
  summarise(wt_team_total_plays = next_roll(team_total_plays_obs, ROLLING_WINDOW, DECAY_RATE),
            .groups = "drop")

id_xwalk <- rosters_all |>
  filter(!is.na(gsis_id), !is.na(pfr_id)) |>
  arrange(desc(season)) |>
  distinct(pfr_id, .keep_all = TRUE) |>
  select(gsis_id, pfr_id)

snaps_raw <- load_season_or_empty(nflreadr::load_snap_counts, TARGET_SEASON)
snap_pct_divisor <- if (max(snaps_raw$offense_pct, na.rm = TRUE) > 1.5) 100 else 1
snap_roll <- snaps_raw |>
  filter(game_type == "REG", week < TARGET_WEEK,
         !is.na(pfr_player_id), !is.na(offense_pct)) |>
  mutate(snap_pct = offense_pct / snap_pct_divisor) |>
  left_join(id_xwalk, by = c("pfr_player_id" = "pfr_id")) |>
  filter(!is.na(gsis_id)) |>
  arrange(gsis_id, week) |>
  group_by(gsis_id) |>
  summarise(wt_snap_share = next_roll(snap_pct, ROLLING_WINDOW, DECAY_RATE),
            .groups = "drop")

# Prior-season snap-share carryforward -- same fallback ladder as
# baseline_carry_share above (real prior-season value -> tier median ->
# league median). Needs TARGET_SEASON-1 snap data, which the TARGET_SEASON
# -only snaps_raw pull above doesn't have; TARGET_SEASON-1 is always a
# completed season so this pull can't hit the pre-season loader guard for
# real, but load_season_or_empty is used anyway for defensive consistency.
snaps_prior_raw   <- load_season_or_empty(nflreadr::load_snap_counts, TARGET_SEASON - 1L)
snap_pct_divisor_prior <- if (max(snaps_prior_raw$offense_pct, na.rm = TRUE) > 1.5) 100 else 1
snaps_prior_clean <- snaps_prior_raw |>
  filter(game_type == "REG", !is.na(pfr_player_id), !is.na(offense_pct)) |>
  mutate(snap_pct = offense_pct / snap_pct_divisor_prior) |>
  left_join(id_xwalk, by = c("pfr_player_id" = "pfr_id")) |>
  filter(!is.na(gsis_id)) |>
  select(gsis_id, snap_pct)

prior_snap_stats <- snaps_prior_clean |>
  group_by(gsis_id) |>
  summarise(prior_snap_share = mean(snap_pct, na.rm = TRUE), .groups = "drop") |>
  select(player_id = gsis_id, prior_snap_share)

tier_snap_prior <- prior_snap_stats |>
  left_join(rb_draft, by = "player_id") |>
  filter(!is.na(draft_tier), !is.na(prior_snap_share)) |>
  group_by(draft_tier) |>
  summarise(tier_snap_share = median(prior_snap_share, na.rm = TRUE), .groups = "drop")

pos_snap_share <- median(prior_snap_stats$prior_snap_share, na.rm = TRUE)

snap_vol_const <- rb_draft |>
  left_join(prior_snap_stats, by = "player_id") |>
  left_join(tier_snap_prior,  by = "draft_tier") |>
  mutate(baseline_snap_share = coalesce(prior_snap_share, tier_snap_share, pos_snap_share)) |>
  select(player_id, baseline_snap_share)

n_na_bss <- sum(is.na(snap_vol_const$baseline_snap_share))
cli_alert_success("baseline_snap_share built | NA: {n_na_bss} of {nrow(snap_vol_const)}")

# ===========================================================================
# 5. DEFENSE CHAIN (frozen step-9 logic, recomputed from saved raw plays)
# ===========================================================================

cli_h1("Step 5: Defense features (recomputed from data/rb_plays.rds)")

game_teams <- rb_plays |> distinct(game_id, season, week, posteam, defteam)

def_per_game <- rb_plays |>
  group_by(game_id, season, week, defteam, play_cat) |>
  summarise(epa_sum = sum(epa, na.rm = TRUE), n_plays = n(), .groups = "drop") |>
  mutate(epa_per_play = epa_sum / n_plays)

off_per_game <- rb_plays |>
  group_by(game_id, season, week, posteam, play_cat) |>
  summarise(off_epa = sum(epa, na.rm = TRUE), off_n = n(), .groups = "drop") |>
  mutate(off_epa_per_play = off_epa / off_n)

off_rolling_strength <- off_per_game |>
  arrange(posteam, play_cat, season, week) |>
  group_by(posteam, play_cat) |>
  mutate(rolling_off_strength = roll_wt_mean_prior(off_epa_per_play, DEF_WINDOW, DECAY_RATE)) |>
  ungroup() |>
  select(game_id, posteam, play_cat, rolling_off_strength)

lg_avg_off <- off_per_game |>
  group_by(play_cat) |>
  summarise(lg_avg = mean(off_epa_per_play, na.rm = TRUE), .groups = "drop")

def_adj <- def_per_game |>
  left_join(game_teams |> select(game_id, defteam, opponent = posteam) |> distinct(),
            by = c("game_id", "defteam")) |>
  left_join(off_rolling_strength, by = c("game_id", "opponent" = "posteam", "play_cat")) |>
  left_join(lg_avg_off, by = "play_cat") |>
  mutate(
    opp_strength     = coalesce(rolling_off_strength, lg_avg),
    adj_factor       = opp_strength - lg_avg,
    epa_per_play_adj = epa_per_play - adj_factor
  ) |>
  select(game_id, season, week, defteam, play_cat, epa_per_play_adj)

def_prior <- def_adj |>
  filter(season %in% ANCHOR_SEASONS) |>
  group_by(defteam, season, play_cat) |>
  summarise(ps_epa = mean(epa_per_play_adj, na.rm = TRUE), .groups = "drop") |>
  pivot_wider(names_from = play_cat, values_from = ps_epa, names_prefix = "ps_") |>
  mutate(prediction_season = season + 1L) |>
  select(defteam, prediction_season, starts_with("ps_"))

lg_scalar <- function(cat) {
  mean(def_adj$epa_per_play_adj[def_adj$play_cat == cat &
                                def_adj$season %in% ANCHOR_SEASONS], na.rm = TRUE)
}

def_wide <- def_adj |>
  filter(season == TARGET_SEASON, week < TARGET_WEEK) |>
  pivot_wider(names_from = play_cat, values_from = epa_per_play_adj,
              values_fill = list(epa_per_play_adj = 0))
for (cat in c("rush", "short_pass", "deep_pass")) {
  if (!cat %in% names(def_wide)) def_wide[[cat]] <- 0
}

# All slated defenses get a row: teams with no played games this season
# (week 1, or a bye-heavy early slate) fall through to the prior-season
# fallback below instead of silently producing NA features
def_next <- games_long |>
  distinct(defteam) |>
  left_join(
    def_wide |>
      arrange(defteam, week) |>
      group_by(defteam) |>
      summarise(
        games_played_so_far    = n(),
        def_rush_epa_adj       = next_roll(rush,       DEF_WINDOW, DECAY_RATE),
        def_short_pass_epa_adj = next_roll(short_pass, DEF_WINDOW, DECAY_RATE),
        def_deep_pass_epa_adj  = next_roll(deep_pass,  DEF_WINDOW, DECAY_RATE),
        .groups = "drop"
      ),
    by = "defteam"
  ) |>
  mutate(games_played_so_far = coalesce(games_played_so_far, 0L)) |>
  left_join(def_prior |> filter(prediction_season == TARGET_SEASON), by = "defteam") |>
  mutate(
    def_used_fallback = games_played_so_far < FALLBACK_MIN_GAMES,
    def_rush_epa_adj       = if_else(def_used_fallback, coalesce(ps_rush, lg_scalar("rush")), def_rush_epa_adj),
    def_short_pass_epa_adj = if_else(def_used_fallback, coalesce(ps_short_pass, lg_scalar("short_pass")), def_short_pass_epa_adj),
    def_deep_pass_epa_adj  = if_else(def_used_fallback, coalesce(ps_deep_pass, lg_scalar("deep_pass")), def_deep_pass_epa_adj)
  ) |>
  select(defteam, games_played_so_far, def_used_fallback,
         def_rush_epa_adj, def_short_pass_epa_adj, def_deep_pass_epa_adj)

# ===========================================================================
# 6. ASSEMBLE SLATE
# ===========================================================================

cli_h1("Step 6: Assemble slate rows")

slate <- roster |>
  left_join(player_roll,  by = "player_id") |>
  left_join(season_const, by = "player_id") |>
  left_join(vol_const,    by = "player_id") |>
  left_join(player_names, by = "player_id") |>
  mutate(form_residual = rolling_epa_per_opp - baseline_epa_per_opp) |>
  left_join(team_roll, by = "posteam") |>
  left_join(team_vol_const, by = "posteam") |>
  left_join(snap_roll, by = c("player_id" = "gsis_id")) |>
  left_join(snap_vol_const, by = "player_id") |>
  left_join(def_next,  by = "defteam") |>
  mutate(season = TARGET_SEASON, week = TARGET_WEEK) |>
  left_join(vegas_slate_lines(games_long, TARGET_SEASON, hindcast && !force_future),
            by = c("game_id", "posteam"))

# Injury context (report + practice status; the DNP-progression FEATURE
# family is ablation ladder rung 1, built separately)
inj <- tryCatch(
  load_injuries_live(TARGET_SEASON, TARGET_WEEK, live = !hindcast) |>
    filter(week == TARGET_WEEK) |>
    select(player_id = gsis_id, report_status, practice_status) |>
    distinct(player_id, .keep_all = TRUE),
  error = function(e) {
    cli_alert_warning("Injury data unavailable: {conditionMessage(e)}")
    tibble(player_id = character(), report_status = character(), practice_status = character())
  }
)
slate <- slate |> left_join(inj, by = "player_id")
cli_alert_success("Slate: {nrow(slate)} rows | injuries matched: {sum(!is.na(slate$report_status))}")

# --- Rung-1 injury STATE features (shipped 2026-07-18): computed with the
# SAME shared core as the training layer (R/11b_injury_state_fns.R); the
# injury gate in step 7 proves the two call sites agree exactly.
# Hindcast applies the Friday-lock mask (reproduce training); live pulls
# are pre-lock by nature and run unmasked.
source("R/11b_injury_state_fns.R")

inj_slim_states <- clean_injury_reports(
  load_injuries_live(TARGET_SEASON, TARGET_WEEK, live = !hindcast),
  lock_table = if (hindcast) build_lock_table(TARGET_SEASON) else NULL,
  mask = hindcast
)

state_base <- bind_rows(
  ft |> filter(!is.na(player_id),
               !(season == TARGET_SEASON & week == TARGET_WEEK)) |>
    select(player_id, season, week, posteam, share = wt_carry_share),
  slate |> transmute(player_id, season = TARGET_SEASON, week = TARGET_WEEK,
                     posteam, share = wt_carry_share)
)

inj_states_slate <- build_injury_states(state_base, inj_slim_states, above = TRUE) |>
  filter(season == TARGET_SEASON, week == TARGET_WEEK)

slate <- slate |>
  left_join(inj_states_slate |> select(-season, -week), by = "player_id")
cli_alert_success("Injury states: return={sum(slate$return_from_absence)} | above_new_out>0: {sum(slate$above_new_out_share > 0)} | own Q: {sum(slate$own_q_int)}")

# ===========================================================================
# 7. VALIDATION GATE (hindcast only): exact match vs frozen table
# ===========================================================================

if (hindcast) {
  cli_h1("Step 7: VALIDATION GATE -- slate vs frozen table, exact match")

  truth <- ft |> filter(season == TARGET_SEASON, week == TARGET_WEEK)
  feat_cols <- c("prior_epa_per_opp", "baseline_epa_per_opp", "rolling_epa_per_opp",
                 "form_residual", "wt_carry_share", "wt_target_share", "wt_snap_share",
                 "wt_team_total_plays", "def_rush_epa_adj", "def_short_pass_epa_adj",
                 "def_deep_pass_epa_adj", "games_played_so_far",
                 "baseline_carry_share", "baseline_target_share", "baseline_snap_share",
                 "baseline_team_total_plays")

  cmp <- truth |>
    select(player_id, all_of(feat_cols), def_used_fallback, is_cold_start) |>
    inner_join(slate |> select(player_id, all_of(feat_cols),
                               def_used_fallback, is_cold_start),
               by = "player_id", suffix = c("_truth", "_slate"))

  gate <- map_dfr(feat_cols, function(cl) {
    a <- cmp[[paste0(cl, "_truth")]]; b <- cmp[[paste0(cl, "_slate")]]
    both_na <- is.na(a) & is.na(b)
    d <- abs(a - b)
    tibble(feature = cl,
           n = nrow(cmp),
           na_mismatch = sum(is.na(a) != is.na(b)),
           max_abs_diff = if (all(both_na)) 0 else max(d, na.rm = TRUE))
  })
  gate$flag_mismatch <- c(
    sum(cmp$def_used_fallback_truth != cmp$def_used_fallback_slate),
    rep(NA, nrow(gate) - 1)
  )
  print(as.data.frame(gate), digits = 4)

  worst  <- max(gate$max_abs_diff, na.rm = TRUE)
  na_bad <- sum(gate$na_mismatch)
  if (worst < 1e-9 && na_bad == 0) {
    cli_alert_success("GATE PASSED: max |diff| = {format(worst, scientific = TRUE)} across {nrow(cmp)} players x {length(feat_cols)} features")
  } else {
    cli_abort("GATE FAILED: max |diff| = {worst}, NA mismatches = {na_bad} -- carry-forward drifted from frozen logic, DO NOT PROCEED")
  }

  # Injury-state gate: slate-side states must reproduce the training layer
  # (data/injury_states_rb.rds) exactly for shared players
  inj_truth <- readRDS("data/injury_states_rb.rds") |>
    filter(season == TARGET_SEASON, week == TARGET_WEEK)
  inj_cols <- c("own_q_int", "own_practice_int", "weeks_missed",
                "return_from_absence", "above_new_out_share",
                "above_q_share", "above_long_out_share")
  icmp <- inj_truth |> select(player_id, all_of(inj_cols)) |>
    inner_join(slate |> select(player_id, all_of(inj_cols)),
               by = "player_id", suffix = c("_truth", "_slate"))
  imax <- max(map_dbl(inj_cols, ~ max(abs(icmp[[paste0(.x, "_truth")]] -
                                            icmp[[paste0(.x, "_slate")]]))))
  if (imax < 1e-9) {
    cli_alert_success("INJURY GATE PASSED: max |diff| = {format(imax, scientific = TRUE)} across {nrow(icmp)} players x {length(inj_cols)} features")
  } else {
    cli_abort("INJURY GATE FAILED: max |diff| = {imax} -- slate injury states drifted from the training layer, DO NOT PROCEED")
  }
}

# ===========================================================================
# 8. SAVE
# ===========================================================================

cli_h1("Step 8: Save")

out_file <- sprintf("output/10b2_rb_slate_%d_w%02d.csv", TARGET_SEASON, TARGET_WEEK)
readr::write_csv(slate, out_file)
cli_alert_success("{out_file} ({nrow(slate)} rows)")

cli_h1("Step 10b2 complete (RB) -- WR/QB clones next")
