#!/usr/bin/env bash
# Install a pipeline release on the droplet (run as root by pipeline/deploy.sh).
# Idempotent: the first run sets everything up, later runs just switch code.
#   - OS user + DB role kpd_pipeline (peer auth over the local socket)
#   - system packages, Java for tabulapdf, missing R packages (Posit binaries)
#   - /etc/kpd-pipeline.env for the healthchecks.io ping URLs
#   - systemd timers: kpd-legislation, kpd-fundraising, kpd-backup
set -euo pipefail
REL_DIR="$(cd "$(dirname "$0")/../.." && pwd)"
ROOT=/opt/kpd-pipeline
DATA=/var/lib/kpd-pipeline

echo "== user and directories"
id kpd_pipeline >/dev/null 2>&1 ||
	useradd --system --home-dir "$DATA" --shell /usr/sbin/nologin kpd_pipeline
install -d -o kpd_pipeline -g kpd_pipeline "$DATA" "$DATA/kref" "$DATA/kref/RAW" "$DATA/lrc"
install -d -o postgres -g postgres -m 700 /var/backups/kpd
chmod +x "$REL_DIR"/pipeline/*.sh "$REL_DIR"/pipeline/server/*.sh

echo "== system packages"
need=()
for p in default-jdk-headless libcurl4-openssl-dev libssl-dev libxml2-dev libpq-dev libfontconfig1-dev \
	libharfbuzz-dev libfribidi-dev libfreetype6-dev libpng-dev libtiff5-dev libjpeg-dev r-base-dev; do
	dpkg -s "$p" >/dev/null 2>&1 || need+=("$p")
done
if [ ${#need[@]} -gt 0 ]; then
	apt-get update -qq
	DEBIAN_FRONTEND=noninteractive apt-get install -y -qq "${need[@]}"
	R CMD javareconf >/dev/null
fi

echo "== R packages"
Rscript - <<'EOF'
pk <- c("tidyverse", "rvest", "curl", "furrr", "janitor", "httr", "jsonlite", "fs", "glue",
        "DBI", "RPostgres", "rJava", "tabulapdf")
miss <- setdiff(pk, rownames(installed.packages()))
if (length(miss)) {
  codename <- sub("VERSION_CODENAME=", "", grep("^VERSION_CODENAME=", readLines("/etc/os-release"), value = TRUE))
  options(HTTPUserAgent = sprintf("R/%s R (%s)", getRversion(),
                                  paste(getRversion(), R.version$platform, R.version$arch, R.version$os)))
  repo <- sprintf("https://packagemanager.posit.co/cran/__linux__/%s/latest", codename)
  message("installing: ", paste(miss, collapse = ", "))
  install.packages(miss, repos = repo, lib = .Library.site[1], Ncpus = 2)
}
still <- setdiff(pk, rownames(installed.packages()))
if (length(still)) stop("could not install: ", paste(still, collapse = ", "))
EOF

echo "== database role"
sudo -u postgres psql -q -v ON_ERROR_STOP=1 -f "$REL_DIR/pipeline/server/db_role.sql"

echo "== config"
if [ ! -f /etc/kpd-pipeline.env ]; then
	cat >/etc/kpd-pipeline.env <<'EOF'
# healthchecks.io ping URLs (https://hc-ping.com/<uuid>). Empty = no alerts.
HC_LEGISLATION=
HC_FUNDRAISING=
HC_BACKUP=
EOF
fi
chown root:kpd_pipeline /etc/kpd-pipeline.env
chmod 640 /etc/kpd-pipeline.env

echo "== switch release"
ln -sfn "$REL_DIR" "$ROOT/current"
ls -1dt "$ROOT"/releases/* | tail -n +6 | xargs -r rm -rf  # keep the last 5

echo "== systemd"
cp "$REL_DIR"/pipeline/server/kpd-*.service "$REL_DIR"/pipeline/server/kpd-*.timer /etc/systemd/system/
systemctl daemon-reload
systemctl enable --now kpd-legislation.timer kpd-fundraising.timer kpd-backup.timer
systemctl list-timers 'kpd-*' --no-pager
echo
echo "Installed $(basename "$REL_DIR")."
grep -q '^HC_LEGISLATION=$' /etc/kpd-pipeline.env &&
	echo "Next: put the healthchecks.io ping URLs in /etc/kpd-pipeline.env"
exit 0
