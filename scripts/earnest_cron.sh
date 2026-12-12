#!/usr/bin/env bash
# scripts/earnest_cron.sh -- compatibility shim, safe to delete once the Mini
# has been re-armed. The entrypoint was renamed to scripts/earnest_run.sh on
# 2026-12-12 (nothing here runs under cron; the Mini is launchd-only). The
# launchd agents installed before the rename still call this path, so it
# hands straight over. After `bash scripts/earnest_setup.sh --arm` on the
# Mini regenerates the agents, they call earnest_run.sh directly.
exec /bin/bash "$(dirname "$0")/earnest_run.sh" "$@"
