#!/usr/bin/env bash
# Nightly logical backup of the kypolitics database (runs as postgres).
# The home-server replica copies mistakes within seconds, so it isn't a backup;
# these dumps are what you restore from after a bad load:
#   pg_restore -d kypolitics --clean --if-exists -t <table> /var/backups/kpd/kypolitics-YYYYMMDD.dump
set -euo pipefail
DIR=/var/backups/kpd
KEEP_DAYS="${KPD_BACKUP_KEEP_DAYS:-21}"
out="$DIR/kypolitics-$(date +%Y%m%d).dump"
pg_dump -Fc -d kypolitics -f "$out.part"
mv "$out.part" "$out"
find "$DIR" -name 'kypolitics-*.dump' -mtime +"$KEEP_DAYS" -delete
echo "wrote $out ($(du -h "$out" | cut -f1)); keeping $(ls "$DIR"/kypolitics-*.dump | wc -l) dumps"
