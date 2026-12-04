"""Boundaries: county GeoJSON and precinct vector tiles straight from PostGIS."""

import json
from functools import lru_cache

from fastapi import APIRouter, HTTPException, Response
from psycopg import sql

from .. import lookups
from ..db import fetch_all

router = APIRouter(prefix="/api", tags=["geo"])

# Static data: let browsers and nginx cache aggressively.
CACHE = {"Cache-Control": "public, max-age=86400"}

# Precinct code expression per table: the pre-2022 TIGER table stores VTDST
# ("00A101"); later tables store the 4-char SBE code in PRECINCT.
_PRECINCT_CODE = {"precincts": sql.SQL('substr(t."VTDST", 3)')}


@lru_cache(maxsize=1)
def _counties_geojson() -> bytes:
    rows = fetch_all(
        'SELECT lower("NAME") AS county, "COUNTYFP" AS countyfp, '
        "ST_AsGeoJSON(ST_SimplifyPreserveTopology(geometry, 0.0005), 5) AS geom "
        "FROM counties ORDER BY 1"
    )
    features = [{"type": "Feature", "id": r["countyfp"],
                 "properties": {"county": r["county"], "countyfp": r["countyfp"]},
                 "geometry": json.loads(r["geom"])} for r in rows]
    return json.dumps({"type": "FeatureCollection", "features": features}).encode()


@router.get("/geo/counties")
def counties() -> Response:
    return Response(_counties_geojson(), media_type="application/geo+json", headers=CACHE)


@lru_cache(maxsize=4096)
def _precinct_tile(table: str, z: int, x: int, y: int) -> bytes:
    code = _PRECINCT_CODE.get(table, sql.SQL('t."PRECINCT"'))
    q = sql.SQL("""
        WITH bounds AS (SELECT ST_TileEnvelope(%(z)s, %(x)s, %(y)s) AS geom),
        mvt AS (
          SELECT ST_AsMVTGeom(ST_Transform(t.geometry, 3857), bounds.geom) AS geom,
                 t."COUNTYFP" || '-' || {code} AS key,
                 t."NAME" AS name
          FROM {table} t, bounds
          WHERE t.geometry && ST_Transform(bounds.geom, 4269)
        )
        SELECT ST_AsMVT(mvt.*, 'precincts', 4096, 'geom') AS tile FROM mvt
    """).format(code=code, table=sql.Identifier(table))
    rows = fetch_all(q, {"z": z, "x": x, "y": y})
    return bytes(rows[0]["tile"] or b"")


@router.get("/tiles/precincts/{year}/{z}/{x}/{y}.pbf")
def precinct_tile(year: int, z: int, x: int, y: int) -> Response:
    if not (0 <= z <= 16 and 0 <= x < 2 ** z and 0 <= y < 2 ** z):
        raise HTTPException(400, "Bad tile coordinates")
    tile = _precinct_tile(lookups.precinct_layer(year), z, x, y)
    return Response(tile, media_type="application/vnd.mapbox-vector-tile", headers=CACHE)
