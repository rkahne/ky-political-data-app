# Kentucky Political Data — web app

The replacement for the Shiny app in `R/`. The Shiny app keeps running in
production until each tab here reaches parity.

```
web/
  api/       FastAPI (Python) — JSON + vector tiles straight from Postgres/PostGIS
  frontend/  SvelteKit 3 + MapLibre GL — static SPA, talks only to /api
```

R stays responsible for **data prep** (`data-raw/`, `R/utils_office.R`). The API
reads the tables it builds (`race_lookup`, `primary_party_lookup`, ...) and never
re-implements the office classification.

## Status

| Tab | Status |
| --- | --- |
| Elections | ported — precinct maps statewide (no 1,000-precinct limit), shareable URLs, CSV export |
| Legislation | ported — bill explorer with search/filters, bill pages (votes by party, member list, actions), legislator pages, daily actions; every view has its own URL |
| Fundraising | ported — elections → office leaderboard → candidate page (summary tiles, money over time, donor size, top contributors, giving by county / out of state, itemized contributions & expenditures with CSV) |
| Redistricting, Candidates 2026 | dropped from the new app |

## Run locally

Open the SSH tunnel first (Postgres on `127.0.0.1:5433`):

```sh
# live PG17 primary (kypol-pg17). 157.245.254.28 is the retired PG13 server.
ssh -L 127.0.0.1:5433:127.0.0.1:5432 -i ~/.ssh/home_desktop_25 root@68.183.30.165 -N
```

API (reads the same Windows keyring entry as the R app, `kypolitics_db`):

```sh
cd web/api
python -m venv .venv
.venv/Scripts/pip install -r requirements.txt -r requirements-dev.txt
.venv/Scripts/uvicorn app.main:app --port 8000      # http://127.0.0.1:8000/docs
.venv/Scripts/python -m pytest                       # unit tests (no DB needed)
```

Frontend (Node 22+; dev server proxies `/api` to port 8000):

```sh
cd web/frontend
npm install
npm run dev        # http://localhost:5173
npm run check      # type-check
npm run build      # static site -> build/
```

## Configuration (API)

Environment variables, or `web/api/.env`:

| Variable | Default | Notes |
| --- | --- | --- |
| `KPD_DATABASE_URL` | unset | Production: e.g. `postgresql:///kypolitics?host=/var/run/postgresql&user=shiny_app`. Unset = dev tunnel + keyring. |
| `KPD_CORS_ORIGINS` | Vite dev origins | Only needed if the frontend is served from another origin. |

## Production (planned)

nginx serves `web/frontend/build/` (SPA fallback `200.html`) and proxies `/api/`
to uvicorn (systemd service, `127.0.0.1:8000`). Tiles and county GeoJSON are sent
with `Cache-Control: public, max-age=86400`, so nginx can cache them.

## Notes

- Legislation data quirks handled in the API (`app/legislation.py`,
  `app/routers/legislation.py`): scraped vote codes are normalized; bills
  flagged `passed` imply both chamber flags (the per-chamber flags are 0 on 60
  passed 2026 bills); members whose `img_src` holds a profile URL get their
  thumbnail derived as `house{district}` / `senate{100+district}`.
- `legislative_legislators` should hold every member since 2017. The 2026 roster
  refresh dropped former members; `data-raw/restore_former_legislators.R` adds
  them back (run as the table owner). Ids still missing show as "Unknown member".
- Fundraising data: KREF is scraped and cleaned in kentucky-political-data
  (`FUNDRAISING/processing-scripts/claude_scrape/`), then loaded with
  `data-raw/load_kref.R` (dry run by default; `--write` as the table owner). The
  loader also writes `fundraising_office_lookup` (office grouping, classified by
  `R/utils_office.R`) and indexes the tables.
- LRC thumbnails and profile links are per seat, not per person, so only
  current members get a photo / LRC link.
- LRC returns 403 to the `HeadlessChrome` user agent, so legislator photos are
  blank in headless browser tests; they load in normal browsers.

- SvelteKit 3: config lives in `vite.config.ts` (no `svelte.config.js`), and
  `$lib` is replaced by the `#lib/*` subpath import in `package.json`.
- Basemap: OpenFreeMap (free, keyless). Carto's raster basemaps, used by the
  Shiny app, now require an API key.
- Colors are computed server-side (`app/colors.py`, a port of `pol_pal_xl`) and
  tested against R's `colorRamp` output.
