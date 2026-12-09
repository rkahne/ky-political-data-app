#!/usr/bin/env bash
# Pull KREF campaign finance and load it: candidate committees first, then
# independent-expenditure (outside) groups. Run from the release root.
# Each scraper is incremental (keeps RAW/ files, re-pulls elections within 90
# days); the loaders refuse to shrink a table by more than 5%.
# Needs KPD_KREF_DIR (work dir with RAW/) and the DB env (see data-raw/_live_db.R).
set -euo pipefail
: "${KPD_KREF_DIR:?set KPD_KREF_DIR}"
step() { echo; echo "== $(date '+%F %T') $*"; Rscript "$@"; }

step pipeline/fundraising/scrape_kref.R
step pipeline/fundraising/process_kref_scraped.R
step data-raw/load_kref.R --write

step pipeline/fundraising/scrape_kref_ie.R
step pipeline/fundraising/process_kref_ie.R
step pipeline/fundraising/scrape_kref_ie_committees.R
step pipeline/fundraising/process_kref_ie_committees.R
step data-raw/load_kref_ie.R --write
echo; echo "== $(date '+%F %T') done"
