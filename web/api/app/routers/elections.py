from functools import lru_cache
from typing import Annotated, Literal

from fastapi import APIRouter, HTTPException, Query

from .. import lookups
from ..db import fetch_all
from ..offices import ALL, UNLABELED, contests_by_race, general_choices, primary_choices, split_by_contest
from ..results import summarize

router = APIRouter(prefix="/api/elections", tags=["elections"])

Election = Literal["general", "primary"]


@router.get("/years")
def years() -> list[dict]:
    """Years with data, newest first, and the election types each one has."""
    rows = fetch_all("SELECT DISTINCT year, election FROM election_data")
    out: dict[int, list[str]] = {}
    for r in rows:
        out.setdefault(int(r["year"]), []).append(r["election"])
    return [{"year": y, "elections": sorted(e)} for y, e in sorted(out.items(), reverse=True)]


@lru_cache(maxsize=32)
def _contests(year: int, election: str) -> dict[str, list[list[str]]]:
    rows = fetch_all(
        "SELECT DISTINCT race, lower(county) AS county, candidate FROM election_data WHERE year = %s AND election = %s",
        (year, election))
    return contests_by_race(rows)


@router.get("/{year}/{election}/races")
def races(year: int, election: Election) -> list[dict]:
    """Grouped, sorted picker choices. Primaries are split by party, and races that
    reuse one name for separate county elections (school boards, county offices)
    are split into one choice per contest, carrying that contest's counties."""
    if election == "primary" and lookups.primary_party.get(year):
        groups = primary_choices(lookups.primary_party[year], lookups.race_lookup)
    else:
        rows = fetch_all("SELECT DISTINCT race FROM election_data WHERE year = %s AND election = %s",
                         (year, election))
        groups = general_choices([r["race"] for r in rows], lookups.race_lookup)
    return split_by_contest(groups, _contests(year, election))


@router.get("/{year}/{election}/results")
def results(
    year: int,
    election: Election,
    race: str,
    party: str | None = None,
    county: Annotated[list[str] | None, Query()] = None,
) -> dict:
    """Totals and per-county / per-precinct winners for one election.

    party (primaries): DEM | REP | __UNLABELED__ | __ALL__.
    county: restrict to these counties (repeatable); default = all.
    """
    rows = fetch_all(
        'SELECT lower(county) AS county, "Precinct", candidate, party, '
        "COALESCE(votes, 0)::bigint AS votes FROM election_data "
        "WHERE year = %s AND election = %s AND race = %s",
        (year, election, race),
    )
    if not rows:
        raise HTTPException(404, "No results for that election")
    all_counties = sorted({r["county"] for r in rows})
    if county:
        keep = {c.lower() for c in county}
        rows = [r for r in rows if r["county"] in keep]

    primary = election == "primary"
    if primary and party not in (None, ALL):
        cand_party = {r["candidate"]: r["party"] for r in lookups.primary_party.get(year, [])
                      if r["race"] == race}
        if party == UNLABELED:
            rows = [r for r in rows if cand_party.get(r["candidate"]) is None]
        else:
            rows = [r for r in rows if cand_party.get(r["candidate"]) == party]

    out = summarize(rows, primary, lookups.county_fips)
    out.update(year=year, election=election, race=race, party=party,
               all_counties=all_counties, precinct_layer=lookups.precinct_layer(year))
    return out
