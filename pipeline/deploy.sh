#!/usr/bin/env bash
# Ship the data-pull pipeline to the droplet. Run from Git Bash in the repo root:
#   pipeline/deploy.sh root@68.183.30.165 -i ~/.ssh/home_desktop_25
#   pipeline/deploy.sh --seed-kref root@68.183.30.165 -i ~/.ssh/home_desktop_25
# Deploys the committed HEAD of pipeline/ plus the loaders it shares with
# data-raw/ (and R/utils_office.R), then runs pipeline/server/install.sh.
# --seed-kref (first deploy only) also copies the desktop's KREF RAW files and
# processed CSVs, so the server's incremental scrape doesn't start from zero.
set -euo pipefail

SEED=0
if [ "${1:-}" = "--seed-kref" ]; then SEED=1; shift; fi
TARGET="${1:?usage: pipeline/deploy.sh [--seed-kref] <user>@<server> [ssh options...]}"
shift
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
cd "$ROOT"
PATHS=(pipeline data-raw/_live_db.R data-raw/load_kref.R data-raw/load_kref_ie.R R/utils_office.R)

if [ -n "$(git status --porcelain -- "${PATHS[@]}")" ]; then
	echo "Uncommitted changes in ${PATHS[*]} - commit them first so the release matches a commit." >&2
	exit 1
fi

REL="$(date +%Y%m%d-%H%M%S)-$(git rev-parse --short HEAD)"
echo "== uploading $REL"
git archive --prefix="$REL/" HEAD "${PATHS[@]}" |
	ssh "$@" "$TARGET" "mkdir -p /opt/kpd-pipeline/releases && tar -x -C /opt/kpd-pipeline/releases && bash /opt/kpd-pipeline/releases/$REL/pipeline/server/install.sh"

if [ "$SEED" = 1 ]; then
	KREF="${KPD_KREF_DIR:-/f/robert_kahne/kentucky-political-data/FUNDRAISING/processing-scripts/claude_scrape}"
	echo "== seeding KREF data from $KREF ($(du -sh "$KREF/RAW" | cut -f1) RAW)"
	tar -czf - -C "$KREF" RAW $(cd "$KREF" && ls *.csv) |
		ssh "$@" "$TARGET" "tar -xzf - -C /var/lib/kpd-pipeline/kref && chown -R kpd_pipeline:kpd_pipeline /var/lib/kpd-pipeline/kref"
fi
echo "== done"
