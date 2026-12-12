#!/usr/bin/env bash
# scripts/site_refresh.sh -- game-day refresh of the public /nfl page.
#
# Rebuilds the page from the boards already in output/ (no model run, no
# re-score) with a fresh read of ESPN's injury feed, then publishes it. Its
# job is the inactives deadline: teams name their inactive players 90 minutes
# before kickoff, hours after the Sunday 08:00 rescore. A player listed as
# out by then leaves the ranked list; nobody's chance is recomputed.
#
# Runs from launchd (deploy/launchd/com.merritt.boxscore-prophet.site-refresh.plist)
# shortly after each inactives deadline. Does nothing unless the machine is
# armed with a .site_publish_armed file in the repo root (same flag as the
# hook in earnest_cron.sh). Touches no tracked file and makes no commit in
# this repo, so it cannot dirty the tree the production runs need clean.
#
# Usage: scripts/site_refresh.sh [--no-push]

set -euo pipefail
export PATH="/opt/homebrew/bin:/usr/local/bin:$PATH"
cd "$(dirname "$0")/.."

stamp() { date '+%Y-%m-%d %H:%M:%S'; }
if [ ! -f .site_publish_armed ]; then
  echo "[site_refresh] $(stamp) not armed (.site_publish_armed missing); nothing done"
  exit 0
fi
echo "[site_refresh] $(stamp) start"
Rscript R/10j_site_page.R || { echo "[site_refresh] FAIL: page build" >&2; exit 1; }
# Always publish: the page shows when the statuses were last checked.
SITE_ALWAYS=1 scripts/site_publish.sh "$@"
echo "[site_refresh] $(stamp) done"
