"""Districts (sign-in required): Jefferson County election results and ACS
demographics for one Metro Council / State Senate / State House / School Board
district. Ported from the kpd_shiny app.

Every endpoint checks both the feature (district_elections /
district_demographics) and that the user may see that specific district.
"""

import json
from functools import lru_cache

from fastapi import APIRouter, Depends, HTTPException

from .. import lookups
from ..auth import DISTRICT_TYPES
from ..db import fetch_all
from ..offices import ALL, UNLABELED, general_choices, primary_choices
from ..results import summarize
from .auth import User, require_user

router = APIRouter(prefix="/api/districts", tags=["districts"])

JEFFERSON = "jefferson"
JEFFERSON_FIPS = "21111"

# Precinct boundary vintages: table, precinct column, district-column suffix, geometry column.
# jeff_2026 has lowercase columns + `geom`; older tables uppercase + `geometry`.
VINTAGES = {
    "2026": {"table": "jeff_2026", "precinct": "precinct", "geom": "geom", "lower": True, "suffix": ""},
    "2022": {"table": "jeff_2023", "precinct": "PRECINCT", "geom": "geometry", "lower": False, "suffix": ""},
    "2020": {"table": "jeff_2020_cur_dist", "precinct": "PRECINCT", "geom": "geometry", "lower": False, "suffix": "_24"},
    "2016": {"table": "jeff_2016_cur_dist", "precinct": "precinct", "geom": "geometry", "lower": False, "suffix": "_24"},
}


def vintage_for(year: int) -> str:
    return "2026" if year >= 2026 else "2022" if year >= 2022 else "2020" if year == 2020 else "2016"


# Chamber names used by blockgroup_to_district (demographics crosswalk)
CHAMBER = {"Council District": "metro council", "Senate District": "senate",
           "House District": "house", "School Board District": "school board"}

# Presidential / U.S. House benchmarks (national two-party-ish D share, from kpd_shiny)
NATIONAL = {
    "president": {2016: 0.4818, 2020: 0.5131, 2024: 0.4836},
    # 2026: national figure not filled in yet; the chart shows district + county and skips national
    "house": {2016: 0.4695, 2018: 0.5183, 2020: 0.4990, 2022: 0.4685, 2024: 0.4719, 2026: None},
}


@lru_cache(maxsize=1)
def district_numbers() -> dict[str, list[str]]:
    """Every district number by type (current 2026 lines). School board = SB4 divisions 1-5."""
    out: dict[str, list[str]] = {}
    for dtype, col in DISTRICT_TYPES.items():
        if dtype == "School Board District":
            out[dtype] = [str(i) for i in range(1, 6)]
            continue
        rows = fetch_all(f"SELECT DISTINCT {col.lower()}::text AS d FROM jeff_2026 WHERE {col.lower()} IS NOT NULL")
        out[dtype] = sorted((r["d"] for r in rows), key=lambda n: (len(n), n))
    return out


def _district_where(dtype: str, vintage: str) -> str:
    """SQL condition selecting a district's precincts in one vintage (param: %(n)s)."""
    v = VINTAGES[vintage]
    if dtype == "School Board District":
        # SB4 divisions were assigned spatially to each vintage; 2016 lines reuse 2020's
        return "sb4_division::text = %(n)s"
    col = DISTRICT_TYPES[dtype] + v["suffix"]
    return f"{col.lower() if v['lower'] else chr(34) + col + chr(34)}::text = %(n)s"


@lru_cache(maxsize=512)
def precincts(dtype: str, number: str, vintage: str) -> tuple[str, ...]:
    v = VINTAGES["2020" if (dtype == "School Board District" and vintage == "2016") else vintage]
    vint = "2020" if (dtype == "School Board District" and vintage == "2016") else vintage
    pcol = v["precinct"] if v["lower"] else f'"{v["precinct"]}"'
    rows = fetch_all(f'SELECT DISTINCT {pcol}::text AS p FROM "{v["table"]}" WHERE {_district_where(dtype, vint)}',
                     {"n": number})
    return tuple(sorted(r["p"] for r in rows if r["p"]))


def _check(dtype: str, number: str, user: User, feature: str) -> None:
    if dtype not in DISTRICT_TYPES:
        raise HTTPException(404, "Unknown district type")
    if number not in district_numbers().get(dtype, []):
        raise HTTPException(404, f"{dtype} {number} doesn't exist")
    if not user.can(feature):
        raise HTTPException(403, "Your account doesn't have access to this section.")
    if not user.can_see_district(dtype, number):
        raise HTTPException(403, f"Your account doesn't have access to {dtype} {number}.")


def elections_user(dtype: str, number: str, user: User = Depends(require_user)) -> User:
    _check(dtype, number, user, "district_elections")
    return user


def demographics_user(dtype: str, number: str, user: User = Depends(require_user)) -> User:
    _check(dtype, number, user, "district_demographics")
    return user


@router.get("/options")
def options(user: User = Depends(require_user)) -> dict:
    """District types/numbers and sections this user may open."""
    all_numbers = district_numbers()
    allowed = all_numbers if user.is_admin else {
        t: [n for n in nums if n in user.districts.get(t, set())] for t, nums in all_numbers.items()}
    return {
        "districts": {t: n for t, n in allowed.items() if n},
        "sections": [f for f in ("district_elections", "district_demographics") if user.can(f)],
    }


# ---- elections -------------------------------------------------------------------------

@router.get("/{dtype}/{number}/elections")
def election_years(dtype: str, number: str, _: User = Depends(elections_user)) -> list[dict]:
    """Years (and election types) with results in this district's precincts."""
    found: dict[int, set[str]] = {}
    years = fetch_all("SELECT DISTINCT year FROM election_data WHERE county = %s AND year >= 2016", (JEFFERSON,))
    by_vintage: dict[str, list[int]] = {}
    for r in years:
        by_vintage.setdefault(vintage_for(int(r["year"])), []).append(int(r["year"]))
    for vint, yrs in by_vintage.items():
        precs = list(precincts(dtype, number, vint))
        if not precs:
            continue
        for r in fetch_all('SELECT DISTINCT year, election FROM election_data WHERE county = %s '
                           'AND year = ANY(%s) AND "Precinct" = ANY(%s)', (JEFFERSON, yrs, precs)):
            found.setdefault(int(r["year"]), set()).add(r["election"])
    return [{"year": y, "elections": sorted(e)} for y, e in sorted(found.items(), reverse=True)]


@router.get("/{dtype}/{number}/races")
def races(dtype: str, number: str, year: int, election: str, _: User = Depends(elections_user)) -> list[dict]:
    precs = list(precincts(dtype, number, vintage_for(year)))
    names = [r["race"] for r in fetch_all(
        'SELECT DISTINCT race FROM election_data WHERE county = %s AND year = %s AND election = %s '
        'AND "Precinct" = ANY(%s)', (JEFFERSON, year, election, precs))]
    if election == "primary" and lookups.primary_party.get(year):
        present = set(names)
        return primary_choices([r for r in lookups.primary_party[year] if r["race"] in present], lookups.race_lookup)
    return general_choices(names, lookups.race_lookup)


@router.get("/{dtype}/{number}/results")
def results(dtype: str, number: str, year: int, election: str, race: str, party: str | None = None,
            _: User = Depends(elections_user)) -> dict:
    vint = vintage_for(year)
    precs = list(precincts(dtype, number, vint))
    rows = fetch_all(
        'SELECT lower(county) AS county, "Precinct", candidate, party, COALESCE(votes, 0)::bigint AS votes '
        'FROM election_data WHERE county = %s AND year = %s AND election = %s AND race = %s AND "Precinct" = ANY(%s)',
        (JEFFERSON, year, election, race, precs))
    if not rows:
        raise HTTPException(404, "No results for that race in this district")
    primary = election == "primary"
    if primary and party not in (None, ALL):
        cand_party = {r["candidate"]: r["party"] for r in lookups.primary_party.get(year, []) if r["race"] == race}
        rows = [r for r in rows if (cand_party.get(r["candidate"]) is None) == (party == UNLABELED)
                and (party == UNLABELED or cand_party.get(r["candidate"]) == party)]
    out = summarize(rows, primary, {JEFFERSON: JEFFERSON_FIPS})
    out["shapes"] = precinct_shapes(dtype, number, vint)
    return out


@lru_cache(maxsize=256)
def _shapes(dtype: str, number: str, vintage: str) -> str:
    v = VINTAGES[vintage]
    pcol = v["precinct"] if v["lower"] else f'"{v["precinct"]}"'
    vint = vintage
    if dtype == "School Board District" and vintage == "2016":
        v, vint = VINTAGES["2020"], "2020"
        pcol = f'"{v["precinct"]}"'
    rows = fetch_all(
        f'SELECT {pcol}::text AS p, ST_AsGeoJSON(ST_Transform({v["geom"]}, 4326), 6) AS g '
        f'FROM "{v["table"]}" WHERE {_district_where(dtype, vint)}', {"n": number})
    feats = [{"type": "Feature", "id": f"111-{r['p']}", "properties": {"precinct": r["p"]},
              "geometry": json.loads(r["g"])} for r in rows if r["g"]]
    return json.dumps({"type": "FeatureCollection", "features": feats})


def precinct_shapes(dtype: str, number: str, vintage: str) -> dict:
    return json.loads(_shapes(dtype, number, vintage))


def _dem_share(years: list[int], race_sql: str, precinct_fn=None) -> dict[int, float]:
    out: dict[int, float] = {}
    for y in years:
        params: list = [JEFFERSON, y]
        prec = ""
        if precinct_fn:
            precs = list(precinct_fn(y))
            if not precs:
                continue
            prec, params = ' AND "Precinct" = ANY(%s)', params + [precs]
        r = fetch_all(
            "SELECT sum(votes) FILTER (WHERE party = 'DEM') AS d, sum(votes) AS t FROM election_data "
            f"WHERE county = %s AND year = %s AND election = 'general' AND party IN ('DEM','REP') AND {race_sql}{prec}",
            tuple(params))[0]
        if r["t"]:
            out[y] = float(r["d"] or 0) / float(r["t"])
    return out


@lru_cache(maxsize=4)
def _county_trend() -> dict:
    return {"president": _dem_share(sorted(NATIONAL["president"]), "upper(race) = 'PRESIDENT AND VICE PRESIDENT OF THE UNITED STATES'"),
            "house": _dem_share(sorted(NATIONAL["house"]), "upper(race) LIKE '%%REPRESENTATIVE%%CONGRESS%%'")}


@router.get("/{dtype}/{number}/trend")
def trend(dtype: str, number: str, _: User = Depends(elections_user)) -> dict:
    """Democratic share (DEM / DEM+REP) for president and U.S. House: district vs county vs nation."""
    fn = lambda y: precincts(dtype, number, vintage_for(y))  # noqa: E731
    district = {
        "president": _dem_share(sorted(NATIONAL["president"]), "upper(race) = 'PRESIDENT AND VICE PRESIDENT OF THE UNITED STATES'", fn),
        "house": _dem_share(sorted(NATIONAL["house"]), "upper(race) LIKE '%%REPRESENTATIVE%%CONGRESS%%'", fn),
    }
    county = _county_trend()
    return {k: [{"year": y, "national": NATIONAL[k].get(y), "county": county[k].get(y), "district": district[k].get(y)}
                for y in sorted(NATIONAL[k])] for k in ("president", "house")}


# ---- demographics ---------------------------------------------------------------------

RACE = {"B02001_001": "Total population", "B02001_002": "White", "B02001_003": "Black",
        "B02001_004": "American Indian / Alaska Native", "B02001_005": "Asian",
        "B02001_006": "Native Hawaiian / Pacific Islander", "B02001_007": "Other race",
        "B02001_008": "Two or more races", "B03002_012": "Hispanic / Latino (any race)"}
EDU = {"B15003_001": "Population 25+", "B15003_017": "High school diploma", "B15003_018": "GED",
       "B15003_021": "Associate's degree", "B15003_022": "Bachelor's degree", "B15003_023": "Master's degree",
       "B15003_024": "Professional degree", "B15003_025": "Doctorate"}
MEDIAN = {"B01002_001": "Median age", "B19013_001": "Median household income"}


@lru_cache(maxsize=1)
def _statewide() -> dict[str, float]:
    counts = fetch_all("SELECT variable, sum(estimate) AS v FROM acs_2023 WHERE variable = ANY(%s) GROUP BY 1",
                       (list(RACE) + list(EDU),))
    medians = fetch_all(
        "SELECT a.variable, sum(a.estimate * p.estimate) / NULLIF(sum(p.estimate), 0) AS v FROM acs_2023 a "
        "JOIN acs_2023 p ON a.geoid = p.geoid AND p.variable = 'B02001_001' "
        "WHERE a.variable = ANY(%s) AND a.estimate IS NOT NULL AND p.estimate > 0 GROUP BY 1", (list(MEDIAN),))
    return {r["variable"]: float(r["v"]) for r in counts + medians if r["v"] is not None}


@router.get("/{dtype}/{number}/demographics")
def demographics(dtype: str, number: str, _: User = Depends(demographics_user)) -> dict:
    """ACS 2023 estimates apportioned to the district by block-group overlap share."""
    bgs = {r["geoid"]: float(r["pct"]) for r in fetch_all(
        "SELECT geoid, pct FROM blockgroup_to_district WHERE chamber = %s AND district::text = %s",
        (CHAMBER[dtype], number))}
    if not bgs:
        raise HTTPException(404, "No census block groups linked to this district")
    acs = fetch_all("SELECT geoid, variable, estimate FROM acs_2023 WHERE geoid = ANY(%s) AND variable = ANY(%s) "
                    "AND estimate IS NOT NULL", (list(bgs), list(RACE) + list(EDU) + list(MEDIAN)))
    by_bg: dict[str, dict[str, float]] = {}
    for r in acs:
        by_bg.setdefault(r["geoid"], {})[r["variable"]] = float(r["estimate"])

    # Counts: sum(estimate * share of the block group inside the district)
    totals: dict[str, float] = {}
    for g, vals in by_bg.items():
        for var, est in vals.items():
            if var in RACE or var in EDU:
                totals[var] = totals.get(var, 0.0) + est * bgs[g]
    # Medians: population-weighted average of block-group medians
    for var in MEDIAN:
        num = den = 0.0
        for g, vals in by_bg.items():
            pop = vals.get("B02001_001", 0) * bgs[g]
            if var in vals and pop > 0:
                num += vals[var] * pop
                den += pop
        if den:
            totals[var] = num / den

    state = _statewide()

    def table(spec: dict[str, str], total_var: str) -> list[dict]:
        t, st = totals.get(total_var, 0), state.get(total_var, 0)
        return [{"label": label, "count": totals.get(var, 0), "share": totals.get(var, 0) / t if t else None,
                 "kentucky": state.get(var, 0) / st if st else None}
                for var, label in list(spec.items())[1:]]

    # Per-block-group map values (all variables, so the page can switch without refetching)
    geoms = {r["g"]: json.loads(r["geom"]) for r in fetch_all(
        'SELECT "GEOID" AS g, ST_AsGeoJSON(ST_Transform(geometry, 4326), 6) AS geom FROM ky_blockgroups '
        'WHERE "GEOID" = ANY(%s)', (list(bgs),))}

    def ratio(v: dict, *nums: str, den: str) -> float | None:
        return sum(v.get(n, 0) for n in nums) / v[den] if v.get(den) else None

    feats = []
    for g, v in by_bg.items():
        if g not in geoms:
            continue
        feats.append({"type": "Feature", "id": g, "geometry": geoms[g], "properties": {
            "geoid": g, "share_in_district": bgs[g], "population": v.get("B02001_001"),
            "pct_white": ratio(v, "B02001_002", den="B02001_001"),
            "pct_black": ratio(v, "B02001_003", den="B02001_001"),
            "pct_asian": ratio(v, "B02001_005", den="B02001_001"),
            "pct_hispanic": ratio(v, "B03002_012", den="B02001_001"),
            "pct_bachelors_plus": ratio(v, "B15003_022", "B15003_023", "B15003_024", "B15003_025", den="B15003_001"),
            "median_age": v.get("B01002_001"), "median_income": v.get("B19013_001"),
        }})
    return {
        "population": totals.get("B02001_001"),
        "median_age": totals.get("B01002_001"),
        "median_income": totals.get("B19013_001"),
        "kentucky": {"median_age": state.get("B01002_001"), "median_income": state.get("B19013_001")},
        "race": table(RACE, "B02001_001"),
        "education": table(EDU, "B15003_001"),
        "blockgroups": {"type": "FeatureCollection", "features": feats},
    }
