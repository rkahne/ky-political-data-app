"""Grouped / sorted race choices -- a port of group_office_choices(),
build_election_choices() and build_primary_choices() (R/utils_office.R,
R/mod_elections.R).

Classification itself is NOT re-implemented here: races are classified offline
by R/utils_office.R into the `race_lookup` table, which this module joins to.
"""

import re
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


# ---- contests ------------------------------------------------------------------------
# Many local races reuse one name across counties ("MEMBER BOARD of EDUCATION 2nd
# Educational District" is a separate election in 61 counties). A contest is the
# set of counties of a race whose ballots share candidates; real multi-county
# races (judges, legislature) keep the same candidates everywhere and stay whole.

GENERIC_CHOICES = {"WRITEIN", "YES", "NO", "FOR", "AGAINST", ""}


def contests_by_race(rows: list[dict]) -> dict[str, list[list[str]]]:
    """rows: (race, county, candidate). Returns race -> sorted list of county groups."""
    by_race: dict[str, dict[str, set[str]]] = {}
    for r in rows:
        # Link on a normalized name: counties spell the same person differently
        # ('Benjamin "B. J." HARDY' vs 'Benjamin "B.J." HARDY').
        name = re.sub(r"[^A-Z0-9]", "", (r["candidate"] or "").upper())
        by_race.setdefault(r["race"], {}).setdefault(r["county"], set()).add(name)
    out: dict[str, list[list[str]]] = {}
    for race, counties in by_race.items():
        parent = {c: c for c in counties}

        def find(c: str) -> str:
            while parent[c] != c:
                parent[c] = parent[parent[c]]
                c = parent[c]
            return c

        owner: dict[str, str] = {}
        real = False
        for county, cands in counties.items():
            for cand in cands:
                if cand in GENERIC_CHOICES:
                    continue
                real = True
                if cand in owner:
                    parent[find(county)] = find(owner[cand])
                else:
                    owner[cand] = county
        if not real:  # ballot question with only Yes/No everywhere: keep it whole
            out[race] = [sorted(counties)]
            continue
        groups: dict[str, list[str]] = {}
        for c in counties:
            groups.setdefault(find(c), []).append(c)
        out[race] = sorted((sorted(g) for g in groups.values()), key=lambda g: g[0])
    return out


def contest_label(race_label: str, counties: list[str]) -> str:
    names = [c.title() for c in counties]
    if len(names) == 1:
        where = f"{names[0]} County"
    elif len(names) <= 3:
        where = f"{', '.join(names[:-1])} & {names[-1]} Counties"
    else:
        where = f"{names[0]}, {names[1]} & {len(names) - 2} more counties"
    return f"{race_label} — {where}"


def split_by_contest(groups: list[dict], contests: dict[str, list[list[str]]]) -> list[dict]:
    """Expand each option whose race has several contests into one option per contest."""
    out = []
    for g in groups:
        options = []
        for o in g["options"]:
            cs = contests.get(o["race"], [])
            if len(cs) <= 1:
                options.append({**o, "counties": None})
            else:
                options.extend({**o, "label": contest_label(o["label"], c), "counties": c} for c in cs)
        out.append({**g, "options": options})
    return out
