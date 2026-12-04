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
| Legislation, Redistricting, Fundraising, Candidates 2026 | not yet ported (still in Shiny) |

## Run locally

Open the SSH tunnel first (Postgres on `127.0.0.1:5433`):

```sh
ssh -L 127.0.0.1:5433:127.0.0.1:5432 robert@157.245.254.28 -N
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

- SvelteKit 3: config lives in `vite.config.ts` (no `svelte.config.js`), and
  `$lib` is replaced by the `#lib/*` subpath import in `package.json`.
- Basemap: OpenFreeMap (free, keyless). Carto's raster basemaps, used by the
  Shiny app, now require an API key.
- Colors are computed server-side (`app/colors.py`, a port of `pol_pal_xl`) and
  tested against R's `colorRamp` output.
