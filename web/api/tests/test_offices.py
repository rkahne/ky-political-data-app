from app.offices import ALL, UNLABELED, general_choices, primary_choices

LOOKUP = {
    "STATE REPRESENTATIVE 10th District": {"office_level": "state_leg", "office": "State House", "district": "10"},
    "STATE REPRESENTATIVE 9th District": {"office_level": "state_leg", "office": "State House", "district": "9"},
    "UNITED STATES SENATOR": {"office_level": "federal", "office": "U.S. Senate", "district": None},
    "MAYOR City of Allen": {"office_level": "local", "office": "Mayor", "district": None},
}


def test_general_groups_in_level_order_and_numeric_district_sort():
    races = list(LOOKUP) + ["MYSTERY RACE"]
    out = general_choices(races, LOOKUP)
    assert [g["group"] for g in out] == ["Federal", "State Legislature", "Local"]
    leg = [o["race"] for o in out[1]["options"]]
    assert leg == ["STATE REPRESENTATIVE 9th District", "STATE REPRESENTATIVE 10th District"]
    # unmatched race falls back to Local
    assert "MYSTERY RACE" in [o["race"] for o in out[2]["options"]]


def test_primary_split_by_party():
    ppl = [
        {"race": "UNITED STATES SENATOR", "party": "REP", "office": "U.S. Senate", "office_level": "federal"},
        {"race": "UNITED STATES SENATOR", "party": "DEM", "office": "U.S. Senate", "office_level": "federal"},
        {"race": "UNITED STATES SENATOR", "party": None, "office": "U.S. Senate", "office_level": "federal"},
        {"race": "MAYOR City of Allen", "party": None, "office": "Mayor", "office_level": "local"},
    ]
    out = primary_choices(ppl, LOOKUP)
    fed = {(o["party"], o["label"]) for o in out[0]["options"]}
    assert fed == {("REP", "UNITED STATES SENATOR (Republican)"),
                   ("DEM", "UNITED STATES SENATOR (Democratic)"),
                   (UNLABELED, "UNITED STATES SENATOR (Unlabeled)")}
    assert out[1]["options"] == [{"race": "MAYOR City of Allen", "party": ALL, "label": "MAYOR City of Allen"}]


from app.offices import contest_label, contests_by_race, split_by_contest


def _rows(race, county, *cands):
    return [{"race": race, "county": county, "candidate": c} for c in cands]


def test_contests_split_same_name_races_but_keep_multicounty_ones():
    rows = (_rows("BOE 2", "adair", "Ann", "Bob", "Write-In") + _rows("BOE 2", "allen", "Cy", "Write-In")
            + _rows("JUDGE", "adair", "Dee", "Eve") + _rows("JUDGE", "allen", "Dee", "Eve")
            + _rows("AMENDMENT 1", "adair", "Yes", "No") + _rows("AMENDMENT 1", "allen", "Yes", "No"))
    c = contests_by_race(rows)
    assert c["BOE 2"] == [["adair"], ["allen"]]          # shared Write-In doesn't link them
    assert c["JUDGE"] == [["adair", "allen"]]            # same candidates -> one contest
    assert c["AMENDMENT 1"] == [["adair", "allen"]]      # Yes/No only -> statewide question
    spelled = _rows("DJ 28", "pulaski", 'Benjamin "B. J." HARDY', "Write-In") + _rows("DJ 28", "rockcastle", 'Benjamin "B.J." HARDY')
    assert contests_by_race(spelled)["DJ 28"] == [["pulaski", "rockcastle"]]


def test_split_by_contest_labels_and_counties():
    groups = [{"group": "Local", "options": [{"race": "BOE 2", "party": None, "label": "BOE 2"},
                                             {"race": "JUDGE", "party": None, "label": "JUDGE"}]}]
    out = split_by_contest(groups, {"BOE 2": [["adair"], ["allen"]], "JUDGE": [["adair", "allen"]]})
    opts = out[0]["options"]
    assert [(o["label"], o["counties"]) for o in opts] == [
        ("BOE 2 — Adair County", ["adair"]), ("BOE 2 — Allen County", ["allen"]), ("JUDGE", None)]
    assert contest_label("X", ["a", "b", "c", "d"]) == "X — A, B & 2 more counties"
