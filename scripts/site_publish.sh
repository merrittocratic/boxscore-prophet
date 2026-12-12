#!/usr/bin/env bash
# scripts/site_publish.sh -- publish the built /nfl page: copy it into a clone
# of the site repo (merrittocracy.org, GitHub Pages) and push.
#
# Same rules as nba-props' nbaprops.sitepublish, for the one page this repo
# owns (nfl/index.html). Nothing else in the site repo is touched: CNAME, the
# landing page and the NBA page stay as they are.
#
# In order:
#   1. Stops (exit 1) when the built page is missing, still holds the empty
#      data marker or has a non-ASCII byte; when the site repo is not a git
#      clone; when another publisher holds the lock; when the clone has
#      uncommitted changes.
#   2. git pull --ff-only, so a change made to the site repo elsewhere is kept.
#   3. When the page differs from the committed one only by its "built" time
#      stamp: no copy, no commit, exit 0 (after pushing any earlier commit
#      that never reached the remote).
#   4. Otherwise copies the page, commits "NFL build <UTC time>" and pushes.
#      With --no-push the commit is made and not pushed (first look on the Mini).
#
# Lock: both publishers (this one and nba-props) share one clone. This script
# holds <clone>.publish.lock (a folder beside the clone, made with mkdir, removed
# on exit) while it works. A lock older than 15 minutes is taken as left by a
# crashed run and removed. Until nba-props takes the same lock, a collision
# is still caught by the dirty-clone check on either side.
#
# Uses whatever git access the machine already has for the clone's remote. It
# holds no secret, reads none and prints none. Git never prompts
# (GIT_TERMINAL_PROMPT=0): without working access the push fails with exit 1.
#
# Usage: scripts/site_publish.sh [--no-push]
#   SITE_REPO  clone of the site repo   (default: $HOME/merrittocratic.github.io)
#   SITE_PAGE  built page to publish    (default: site_build/nfl/index.html)
#   SITE_ALWAYS=1  publish even when only the build time changed. The
#              game-day refresh sets it, so the "checked at" time a reader
#              sees is the latest check, not the last time something changed.
#
# Expectation, written before the first run (2026-12-12): against a scratch
# clone of a local bare repo, a first publish makes one commit holding only
# nfl/index.html and leaves CNAME and index.html alone; the same page with a
# later "built" stamp makes no commit; a changed page makes a second commit; a
# dirty clone, a held lock, a missing page or an unfilled template stops with
# exit 1 before anything is copied.
# Observed (2026-12-12, scratch run on the laptop): as expected.

set -euo pipefail
export PATH="/opt/homebrew/bin:/usr/local/bin:$PATH"
export GIT_TERMINAL_PROMPT=0
cd "$(dirname "$0")/.."

PUSH=1
[ "${1:-}" = "--no-push" ] && PUSH=0
SITE_REPO="${SITE_REPO:-$HOME/merrittocratic.github.io}"
SITE_REPO="${SITE_REPO%/}"
SITE_PAGE="${SITE_PAGE:-site_build/nfl/index.html}"
TARGET="nfl/index.html"
LOCK="${SITE_REPO}.publish.lock"
LOCK_HELD=0

fail() { echo "[site_publish] FAIL: $1" >&2; exit 1; }
cleanup() { if [ "$LOCK_HELD" = 1 ]; then rmdir "$LOCK" 2>/dev/null || true; fi; }
trap cleanup EXIT
sgit() { git -C "$SITE_REPO" -c http.lowSpeedLimit=1000 -c http.lowSpeedTime=60 "$@"; }
no_stamp() { sed 's/"built":"[^"]*"//' "$1"; }

# 1. The built page
[ -s "$SITE_PAGE" ] || fail "missing built page $SITE_PAGE"
if grep -q -F '/*DATA*/null' "$SITE_PAGE"; then fail "$SITE_PAGE still holds the empty data marker"; fi
if LC_ALL=C grep -q '[^[:print:][:space:]]' "$SITE_PAGE"; then fail "$SITE_PAGE has a non-ASCII byte"; fi

# 2. The clone, and the lock on it
[ -d "$SITE_REPO/.git" ] || fail "$SITE_REPO is not a git clone of the site repo"
if [ -d "$LOCK" ] && [ -n "$(find "$LOCK" -maxdepth 0 -mmin +15 2>/dev/null)" ]; then
  echo "[site_publish] removing a lock older than 15 minutes" >&2
  rmdir "$LOCK" 2>/dev/null || true
fi
for attempt in 1 2 3; do
  if mkdir "$LOCK" 2>/dev/null; then LOCK_HELD=1; break; fi
  [ "$attempt" = 3 ] || sleep 5
done
[ "$LOCK_HELD" = 1 ] || fail "another publisher holds $LOCK"

[ -z "$(sgit status --porcelain)" ] || fail "$SITE_REPO has uncommitted changes; not touching it"
HAS_REMOTE=0
[ -n "$(sgit remote)" ] && HAS_REMOTE=1
if [ "$HAS_REMOTE" = 1 ]; then
  sgit pull --ff-only --quiet || fail "git pull --ff-only failed in $SITE_REPO"
fi

# 3. Anything new to show?
if [ "${SITE_ALWAYS:-0}" != 1 ] && [ -f "$SITE_REPO/$TARGET" ] && [ "$(no_stamp "$SITE_PAGE")" = "$(no_stamp "$SITE_REPO/$TARGET")" ]; then
  # An earlier commit that never reached the remote (--no-push, or a push
  # that failed) goes out now.
  if [ "$PUSH" = 1 ] && [ "$HAS_REMOTE" = 1 ] && [ -n "$(sgit log --oneline '@{u}..HEAD' 2>/dev/null)" ]; then
    sgit push --quiet origin HEAD || fail "git push failed; the commit is local in $SITE_REPO"
    echo "[site_publish] page unchanged; pushed an earlier unpushed commit"
    exit 0
  fi
  echo "[site_publish] no change apart from the build time; nothing published"
  exit 0
fi

# 4. Copy, commit, push
mkdir -p "$SITE_REPO/$(dirname "$TARGET")"
cp "$SITE_PAGE" "$SITE_REPO/$TARGET"
STAMP=$(date -u '+%Y-%m-%d %H:%M UTC')
sgit add -- "$TARGET"
sgit commit --quiet -m "NFL build ${STAMP}" -- "$TARGET" || fail "git commit failed in $SITE_REPO"
if [ "$PUSH" = 0 ]; then
  echo "[site_publish] committed 'NFL build ${STAMP}', not pushed (--no-push)"
  exit 0
fi
[ "$HAS_REMOTE" = 1 ] || fail "$SITE_REPO has no remote to push to"
sgit push --quiet origin HEAD || fail "git push failed; the commit is local in $SITE_REPO"
echo "[site_publish] published 'NFL build ${STAMP}'"
