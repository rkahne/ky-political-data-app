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
