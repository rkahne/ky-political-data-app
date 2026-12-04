from datetime import date

from app import fundraising as fr


def c(amount, first=None, last=None, org=None, addr="1 Main", state="KY", zip_="40202", ctype="INDIVIDUAL", d=None):
    return {"amount": amount, "contributor_first_name": first, "contributor_last_name": last,
            "from_organization_name": org, "address1": addr, "state": state, "zip": zip_,
            "contribution_type": ctype, "receipt_date": d, "city": "X"}


def e(amount, d=None):
    return {"disbursement_amount": amount, "disbursement_date": d}


CONTRIBS = [
    c(1500, "Ann", "Lee", d=date(2026, 1, 5)),
    c(600, "Ann", "Lee", d=date(2026, 2, 1)),          # same donor -> $2,100 total
    c(50, "Bob", "Ray", state="OH", zip_="45202", d=date(2026, 1, 5)),
    c(1000, org="Teachers PAC", ctype="KYPAC", zip_="40601-1234", d=None),
]


def test_summary_matches_r_definitions():
    s = fr.summary(CONTRIBS, [e(500, date(2026, 1, 10))])
    assert s["raised"] == 3150 and s["spent"] == 500 and s["cash_on_hand"] == 2650
    assert s["unique_contributors"] == 3           # Ann counted once
    assert s["from_kentucky"] == 3100
    assert s["max_donors"] == 1                    # Ann reaches $2,000
    assert s["pac"] == 1000


def test_distribution_buckets_individual_totals():
    d = {b["min"]: b for b in fr.distribution(CONTRIBS)}
    assert d[2000]["donors"] == 1 and d[2000]["amount"] == 2100
    assert d[0]["donors"] == 1                     # Bob, $50
    assert sum(b["donors"] for b in d.values()) == 2   # PAC is not an individual


def test_timeline_cumulative_with_undated_rows_at_start():
    t = fr.timeline(CONTRIBS, [e(500, date(2026, 1, 10))])
    assert t[0] == {"date": date(2026, 1, 5), "raised": 1500 + 50 + 1000, "spent": 0}
    assert t[-1]["raised"] == 3150 and t[-1]["spent"] == 500
    assert [x["date"] for x in t] == sorted(x["date"] for x in t)


def test_by_county_uses_zip5_and_reports_unmatched():
    out = fr.by_county(CONTRIBS + [c(10, "Z", "Z", zip_="99999")], {"40202": "Jefferson", "40601": "Franklin"})
    assert {x["county"]: x["amount"] for x in out["counties"]} == {"jefferson": 2100, "franklin": 1000}
    assert out["unmatched"] == 10


def test_by_state_excludes_kentucky():
    assert fr.by_state(CONTRIBS) == [{"state": "OH", "amount": 50, "contributions": 1}]


def test_labels_and_title_case():
    assert fr.election_label(date(2026, 11, 3), ["GENERAL", "UNEXPIRED - GENERAL"]) == "General 2026"
    assert fr.election_label(date(2025, 12, 16), ["SPECIAL"]) == "Special Dec 2025"
    assert fr.title_case("MAGISTRATE/JUSTICE OF THE PEACE") == "Magistrate/Justice of the Peace"
    assert fr.title_case("MAYOR (J2)") == "Mayor (J2)"


def test_ie_candidate_name_matching():
    assert fr.matches_candidate("David W. Osborne", "OSBORNE_DAVID")
    assert fr.matches_candidate("Killian Timoney", "TIMONEY_KILLIAN")
    assert fr.matches_candidate("Julie Raque Adams", "RAQUE ADAMS_JULIE")
    assert fr.matches_candidate("George Brown Jr.", "BROWN_GEORGE")
    assert fr.matches_candidate("Ken Fleming", "FLEMING_KENNETH")
    assert not fr.matches_candidate("Diane Osborne", "OSBORNE_DAVID")
    assert not fr.matches_candidate("", "OSBORNE_DAVID")


def test_ie_by_candidate_sums_by_position():
    rows = [{"candidate_name": "A B", "office": "X", "election_date": date(2026, 11, 3), "support_oppose": "Supported", "amount": 10},
            {"candidate_name": "A B", "office": "X", "election_date": date(2026, 11, 3), "support_oppose": "Supported", "amount": 5},
            {"candidate_name": "A B", "office": "X", "election_date": date(2026, 11, 3), "support_oppose": "Opposed", "amount": 1}]
    out = fr.ie_by_candidate(rows)
    assert [(o["position"], o["amount"], o["reports"]) for o in out] == [("Supported", 15, 2), ("Opposed", 1, 1)]
