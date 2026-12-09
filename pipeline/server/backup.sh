#!/usr/bin/env bash
# Nightly logical backup of the kypolitics database (runs as postgres).
# The home-server replica copies mistakes within seconds, so it isn't a backup;
# these dumps are what you restore from after a bad load:
#   pg_restore -d kypolitics --clean --if-exists -t <table> /var/backups/kpd/kypolitics-YYYYMMDD.dump
set -euo pipefail
DIR=/var/backups/kpd
KEEP="${KPD_BACKUP_KEEP:-7}"  # dumps are ~350 MB; the droplet disk is 24 GB
out="$DIR/kypolitics-$(date +%Y%m%d).dump"
pg_dump -Fc -d kypolitics -f "$out.part"
mv "$out.part" "$out"
ls -1t "$DIR"/kypolitics-*.dump | tail -n +"$((KEEP + 1))" | xargs -r rm -f
echo "wrote $out ($(du -h "$out" | cut -f1)); keeping $(ls "$DIR"/kypolitics-*.dump | wc -l) dumps"
