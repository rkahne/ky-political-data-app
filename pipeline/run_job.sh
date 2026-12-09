#!/usr/bin/env bash
# run_job.sh <CHECK_VAR> <command...>
# Runs one pipeline job and reports it to healthchecks.io: /start when it begins,
# then /<exit code> with the tail of the output, so a failed run's email shows
# what went wrong. CHECK_VAR names the env var holding the check's ping URL
# (set in /etc/kpd-pipeline.env); if it's empty the job just runs.
set -uo pipefail
HC="${!1:-}"
shift
ping() { [ -n "$HC" ] && curl -fsS -m 15 --retry 3 -o /dev/null "$@" || true; }

ping "$HC/start"
LOG="$(mktemp)"
trap 'rm -f "$LOG"' EXIT
"$@" 2>&1 | tee "$LOG"
rc=${PIPESTATUS[0]}
[ -n "$HC" ] && tail -c 90000 "$LOG" | ping --data-binary @- "$HC/$rc"
exit "$rc"
