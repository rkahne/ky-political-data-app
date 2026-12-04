"""Turn raw election_data rows into candidate totals and per-unit winners.

Ports the draw / table logic of R/mod_elections.R:
  * winner per unit (county or precinct) = top vote-getter; an exact tie for
    first is reported as "Tie" and left uncolored
  * winning share = winner's votes / all votes in the unit
  * color code: the candidate's party (general) or, in primaries, IND<rank>
    by total votes across the selection (so every primary gets per-candidate
    colors, as in commit d1ea30e)
"""

from collections import defaultdict
from collections.abc import Iterable

from .colors import RAMPS, fill_color, ramp

TIE = "Tie"


def candidate_codes(rows: list[dict], primary: bool) -> dict[str, str]:
    """Color code per candidate."""
    if not primary:
        codes: dict[str, str] = {}
        for r in rows:
            codes.setdefault(r["candidate"], r["party"])
        return codes
    totals: dict[str, int] = defaultdict(int)
    for r in rows:
        totals[r["candidate"]] += r["votes"] or 0
    ranked = sorted(totals, key=lambda c: -totals[c])
    return {c: f"IND{i + 1}" for i, c in enumerate(ranked)}


def candidate_totals(rows: list[dict], codes: dict[str, str]) -> list[dict]:
    totals: dict[str, int] = defaultdict(int)
    for r in rows:
        totals[r["candidate"]] += r["votes"] or 0
    grand = sum(totals.values()) or 1
    out = []
    for cand, votes in sorted(totals.items(), key=lambda kv: -kv[1]):
        code = codes.get(cand)
        out.append({
            "candidate": cand, "code": code, "votes": votes, "pct": votes / grand,
            "color": ramp(code, 1.0) if code in RAMPS else None,
        })
    return out


def unit_winners(groups: Iterable[tuple[str, dict[str, int]]], codes: dict[str, str]) -> list[dict]:
    """groups: (unit id, {candidate: votes}). Returns winner/share/fill per unit."""
    out = []
    for unit, votes in groups:
        total = sum(votes.values())
        top = max(votes.values(), default=0)
        leaders = [c for c, v in votes.items() if v == top]
        if total <= 0 or len(leaders) != 1:
            winner, code, share = (TIE if total > 0 else None), None, None
        else:
            winner = leaders[0]
            code, share = codes.get(winner), top / total
        out.append({"id": unit, "total": total, "winner": winner, "code": code,
                    "share": share, "fill": fill_color(code, share), "votes": votes})
    return out


def summarize(rows: list[dict], primary: bool, county_fips: dict[str, str]) -> dict:
    """rows: county, Precinct, candidate, party, votes for one selected election."""
    codes = candidate_codes(rows, primary)

    by_county: dict[str, dict[str, int]] = defaultdict(lambda: defaultdict(int))
    by_precinct: dict[str, dict[str, int]] = defaultdict(lambda: defaultdict(int))
    precinct_meta: dict[str, dict] = {}
    for r in rows:
        v = r["votes"] or 0
        by_county[r["county"]][r["candidate"]] += v
        prec = r["Precinct"]
        fips = county_fips.get(r["county"])
        if prec and prec.lower() != "county" and fips:
            key = f"{fips[2:]}-{prec}"  # COUNTYFP-PRECINCT, the tile feature id
            by_precinct[key][r["candidate"]] += v
            precinct_meta[key] = {"county": r["county"], "precinct": prec}

    counties = unit_winners(((c, dict(v)) for c, v in sorted(by_county.items())), codes)
    for c in counties:
        c["county"] = c["id"]
        c["countyfp"] = (county_fips.get(c["id"]) or "")[2:] or None
    precincts = unit_winners(((k, dict(v)) for k, v in sorted(by_precinct.items())), codes)
    for p in precincts:
        p.update(precinct_meta[p["id"]])

    return {"candidates": candidate_totals(rows, codes), "counties": counties, "precincts": precincts}
