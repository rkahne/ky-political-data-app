"""Grouped / sorted race choices -- a port of group_office_choices(),
build_election_choices() and build_primary_choices() (R/utils_office.R,
R/mod_elections.R).

Classification itself is NOT re-implemented here: races are classified offline
by R/utils_office.R into the `race_lookup` table, which this module joins to.
"""

from dataclasses import dataclass

OFFICE_LEVEL_ORDER = ["federal", "state_exec", "state_leg", "county", "judicial", "ballot", "local"]
OFFICE_LEVEL_LABEL = {
    "federal": "Federal", "state_exec": "Statewide (Executive)",
    "state_leg": "State Legislature", "county": "County Offices",
    "judicial": "Judicial", "ballot": "Ballot Questions", "local": "Local",
}
PARTISAN_LEVELS = {"federal", "state_exec", "state_leg", "county"}
PARTY_LABEL = {"DEM": "Democratic", "REP": "Republican"}

# Primary party tokens (besides DEM / REP)
UNLABELED = "__UNLABELED__"  # partisan race, candidates without a resolved party
ALL = "__ALL__"              # nonpartisan primary: everyone on one ballot


@dataclass
class Choice:
    race: str
    label: str
    office_level: str | None
    office: str | None
    district: str | None
    party: str | None = None


def _district_num(d: str | None) -> float:
    try:
        return int(d)  # type: ignore[arg-type]
    except (TypeError, ValueError):
        return float("inf")  # NA sorts last, like dplyr::arrange


def group_choices(choices: list[Choice]) -> list[dict]:
    """Group by office level (fixed order), sort by office, district, label."""
    groups: dict[str, list[Choice]] = {lv: [] for lv in OFFICE_LEVEL_ORDER}
    for c in choices:
        lv = c.office_level if c.office_level in groups else "local"
        groups[lv].append(c)
    out = []
    for lv in OFFICE_LEVEL_ORDER:
        items = sorted(groups[lv], key=lambda c: (c.office or c.race, _district_num(c.district), c.label.lower()))
        if items:
            out.append({
                "group": OFFICE_LEVEL_LABEL[lv],
                "options": [{"race": c.race, "party": c.party, "label": c.label} for c in items],
            })
    return out


def general_choices(races: list[str], lookup: dict[str, dict]) -> list[dict]:
    """build_election_choices(): one entry per race; unmatched races -> Local."""
    out = []
    for r in dict.fromkeys(races):
        lk = lookup.get(r, {})
        out.append(Choice(race=r, label=r, office_level=lk.get("office_level"),
                          office=lk.get("office") or r, district=lk.get("district")))
    return group_choices(out)


def primary_choices(ppl_rows: list[dict], lookup: dict[str, dict]) -> list[dict]:
    """build_primary_choices(): split partisan races into one entry per party.

    ppl_rows: primary_party_lookup rows for one year (race, party, office, office_level).
    """
    seen: set[tuple[str, str]] = set()
    out = []

    def add(race: str, party: str, label: str, row: dict) -> None:
        if (race, party) in seen:
            return
        seen.add((race, party))
        out.append(Choice(race=race, label=label, office_level=row.get("office_level"),
                          office=row.get("office"), district=lookup.get(race, {}).get("district"),
                          party=party))

    for row in ppl_rows:
        race, party, level = row["race"], row["party"], row.get("office_level")
        if party is not None:
            add(race, party, f"{race} ({PARTY_LABEL.get(party, party)})", row)
        if level in PARTISAN_LEVELS and party is None:
            add(race, UNLABELED, f"{race} (Unlabeled)", row)
        if level not in PARTISAN_LEVELS:
            add(race, ALL, race, row)
    return group_choices(out)
