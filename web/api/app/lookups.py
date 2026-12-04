"""Small static tables loaded once at startup (as app_server.R does)."""

from collections import defaultdict

from .db import fetch_all

race_lookup: dict[str, dict] = {}
county_fips: dict[str, str] = {}  # "adair" -> "21001"
primary_party: dict[int, list[dict]] = defaultdict(list)  # year -> rows


def load() -> None:
    race_lookup.clear()
    for r in fetch_all("SELECT race, office_level, office, district FROM race_lookup"):
        race_lookup[r["race"]] = r
    county_fips.clear()
    for r in fetch_all("SELECT county, fips FROM fips"):
        county_fips[r["county"].lower()] = str(int(r["fips"]))  # stored as double
    primary_party.clear()
    for r in fetch_all("SELECT year, race, candidate, party, office, office_level FROM primary_party_lookup"):
        primary_party[int(r["year"])].append(r)


def precinct_layer(year: int) -> str:
    """Precinct boundary table for an election year (mirrors mod_elections.R)."""
    if year < 2022:
        return "precincts"
    return {2022: "precincts_22", 2023: "precincts_24", 2024: "precincts_general_24"}.get(
        year, "precincts_general_26")
