from app.colors import NO_COLOR
from app.results import TIE, summarize

FIPS = {"adair": "21001", "allen": "21003"}


def row(county, prec, cand, party, votes):
    return {"county": county, "Precinct": prec, "candidate": cand, "party": party, "votes": votes}


GENERAL = [
    row("adair", "A101", "Barr", "REP", 60), row("adair", "A101", "Booker", "DEM", 40),
    row("adair", "A102", "Barr", "REP", 30), row("adair", "A102", "Booker", "DEM", 30),
    row("allen", "B101", "Barr", "REP", 10), row("allen", "B101", "Booker", "DEM", 90),
    row("allen", "county", "Barr", "REP", 5),  # county-level-only row: totals, not precincts
]


def test_candidate_totals_sorted_with_share():
    out = summarize(GENERAL, primary=False, county_fips=FIPS)
    assert [(c["candidate"], c["votes"]) for c in out["candidates"]] == [("Booker", 160), ("Barr", 105)]
    assert abs(sum(c["pct"] for c in out["candidates"]) - 1) < 1e-9


def test_county_winners_and_fips():
    out = summarize(GENERAL, primary=False, county_fips=FIPS)
    adair, allen = out["counties"]
    assert (adair["winner"], adair["code"], adair["share"]) == ("Barr", "REP", 90 / 160)
    assert (allen["winner"], allen["countyfp"], allen["total"]) == ("Booker", "003", 105)


def test_precinct_keys_ties_and_county_rows():
    out = summarize(GENERAL, primary=False, county_fips=FIPS)
    by_id = {p["id"]: p for p in out["precincts"]}
    assert set(by_id) == {"001-A101", "001-A102", "003-B101"}  # 'county' row excluded
    assert by_id["001-A102"]["winner"] == TIE and by_id["001-A102"]["fill"] == NO_COLOR
    assert by_id["001-A101"]["share"] == 0.6


def test_primary_colors_by_rank_not_party():
    rows = [row("adair", "A101", "Smith", "primary", 10), row("adair", "A101", "Jones", "primary", 30),
            row("adair", "A101", "Lee", "primary", 20)]
    out = summarize(rows, primary=True, county_fips=FIPS)
    assert {c["candidate"]: c["code"] for c in out["candidates"]} == {"Jones": "IND1", "Lee": "IND2", "Smith": "IND3"}
    assert out["counties"][0]["code"] == "IND1"
