# Scheduled data pulls

Runs on the droplet (68.183.30.165) as systemd timers, loading straight into
the local PostgreSQL as role `kpd_pipeline` (peer auth, no password). Each run
reports to healthchecks.io, which emails when a run fails or doesn't happen.

| Timer | When (ET) | What |
|---|---|---|
| `kpd-legislation` | 06:30 daily, Jan–Apr | `legislation/run_legislation.R`: scrape the current regular session from LRC and replace its rows in `legislative_*` |
| `kpd-fundraising` | 04:15 Mondays | `run_fundraising.sh`: KREF candidate + outside-group scrapes, then `data-raw/load_kref.R` and `load_kref_ie.R` |
| `kpd-backup` | 03:30 daily | `server/backup.sh`: `pg_dump` to `/var/backups/kpd`, newest 7 kept |

## Deploy

From Git Bash in the repo root (commit first):

    pipeline/deploy.sh root@68.183.30.165 -i ~/.ssh/home_desktop_25
    pipeline/deploy.sh --seed-kref root@...   # first time: copies the desktop's KREF RAW files

Ping URLs go in `/etc/kpd-pipeline.env` (`HC_LEGISLATION`, `HC_FUNDRAISING`, `HC_BACKUP`).

## On the server

    systemctl list-timers 'kpd-*'
    systemctl start kpd-legislation        # run now
    journalctl -u kpd-legislation -n 200   # last run's output

Work files: `/var/lib/kpd-pipeline/{kref,lrc}`. Code: `/opt/kpd-pipeline/current`.

## When the legislature job fails

* **Exit 3, "roll-call names that don't match"**: a new or renamed member.
  If they're new this session, run (desktop, data repo)
  `Rscript LEGISLATION/scraping-scripts/make_new_legislators.R --session <year> --write --write-db`.
  Otherwise add the name to `legislation/name_maps.R`, commit, deploy, and run
  `systemctl start kpd-legislation`. Nothing is loaded until the names match.
* **Exit 3, "STOP: votes credited to ..."**: a name matched the wrong person
  (a former member, the other chamber, or two printed names resolving to one
  person). Fix `vote_id_overrides` / the name maps. A roll call with *fewer*
  names than seats only warns: absent members are listed as NOT VOTING, so a
  short roll call means a vacancy or a dropped name.
* **"No legislators flagged ga_YY"**: same fix, start of a new session.
* **"Refusing to shrink the session"**: LRC returned fewer bills than are loaded; usually transient.

The fundraising loaders likewise refuse a load that is >5% smaller than what's
in the table (`KPD_ALLOW_SHRINK=1` overrides).

## Running by hand on the desktop

Everything also runs locally over the SSH tunnel with the R keyring (see
`kpd_connect()` in `data-raw/_live_db.R`):

    Rscript pipeline/legislation/run_legislation.R --session 2027 --dry-run
    KPD_KREF_DIR=... Rscript pipeline/fundraising/scrape_kref.R

These replace `kentucky-political-data/LEGISLATION/scraping-scripts/scraper.R`,
`LEGISLATION/analysis/leg_app_data.R` and `FUNDRAISING/processing-scripts/claude_scrape/*.R`.
Special sessions (`24ss` etc.) aren't covered.
