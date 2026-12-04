"""Pure helpers for the Fundraising endpoints (no DB access; unit-tested).

Ports the summary / chart logic of R/mod_fundraising.R.
"""

import re
from collections import defaultdict
from datetime import date
from itertools import accumulate

# R: individual contributors whose total reaches this are counted as "max" donors
MAX_DONOR = 2000
# Histogram buckets for individual contributors' total giving (lower bounds)
BUCKETS = [0, 100, 250, 500, 1000, 2000]


_SMALL = {"of", "and", "the", "at", "for"}
_WORD = re.compile(r"[A-Za-z]+")


def title_case(s: str) -> str:
    """"MAGISTRATE/JUSTICE OF THE PEACE" -> "Magistrate/Justice of the Peace"; keeps codes like "(J2)"."""
    def fix(m: re.Match) -> str:
        w = m.group(0)
        nxt = s[m.end():m.end() + 1]
        if nxt.isdigit():  # part of a code like J2
            return w
        if m.start() > 0 and w.lower() in _SMALL:
            return w.lower()
        return w[0].upper() + w[1:].lower()
    return _WORD.sub(fix, s)


def election_label(d: date, types: list[str]) -> str:
    t = {x.upper() for x in types}
    if "GENERAL" in t:
        return f"General {d.year}"
    if "PRIMARY" in t:
        return f"Primary {d.year}"
    return f"Special {d.strftime('%b')} {d.year}"


def contributor_name(r: dict) -> str | None:
    if r.get("from_organization_name"):
        return r["from_organization_name"]
    names = " ".join(x for x in (r.get("contributor_first_name"), r.get("contributor_last_name")) if x)
    return names or None


def contributor_key(r: dict) -> str | None:
    """Identity for counting unique donors (R: org name, else name + address1)."""
    if r.get("from_organization_name"):
        return r["from_organization_name"].upper()
    name = contributor_name(r)
    return f"{name} {r.get('address1') or ''}".upper().strip() if name else None


def recipient_name(r: dict) -> str | None:
    if r.get("organization_name"):
        return r["organization_name"]
    names = " ".join(x for x in (r.get("recipient_first_name"), r.get("recipient_last_name")) if x)
    return names or None


def zip5(z: str | None) -> str | None:
    z = (z or "").strip()
    return z[:5] if len(z) >= 5 and z[:5].isdigit() else None


def summary(contribs: list[dict], expends: list[dict]) -> dict:
    raised = sum(r["amount"] or 0 for r in contribs)
    spent = sum(r["disbursement_amount"] or 0 for r in expends)
    donors = {k for r in contribs if (k := contributor_key(r))}
    indiv = individual_totals(contribs)
    return {
        "raised": raised,
        "spent": spent,
        "cash_on_hand": raised - spent,
        "contributions": len(contribs),
        "unique_contributors": len(donors),
        "average_contribution": raised / len(contribs) if contribs else None,
        "from_kentucky": sum(r["amount"] or 0 for r in contribs if r.get("state") == "KY"),
        "max_donors": sum(1 for v in indiv.values() if v >= MAX_DONOR),
        "pac": sum(r["amount"] or 0 for r in contribs if r.get("contribution_type") == "KYPAC"),
    }


def individual_totals(contribs: list[dict]) -> dict[str, float]:
    out: dict[str, float] = defaultdict(float)
    for r in contribs:
        if r.get("contribution_type") == "INDIVIDUAL" and (k := contributor_key(r)):
            out[k] += r["amount"] or 0
    return out


def distribution(contribs: list[dict]) -> list[dict]:
    """Individual donors bucketed by their total giving: [{min, max, donors, amount}]."""
    rows = [{"min": lo, "max": hi, "donors": 0, "amount": 0.0}
            for lo, hi in zip(BUCKETS, BUCKETS[1:] + [None])]
    for total in individual_totals(contribs).values():
        b = next(b for b in reversed(rows) if total >= b["min"])
        b["donors"] += 1
        b["amount"] += total
    return rows


def timeline(contribs: list[dict], expends: list[dict]) -> list[dict]:
    """Cumulative raised / spent by day. Undated rows count from the first date (as in R)."""
    raised: dict[date | None, float] = defaultdict(float)
    spent: dict[date | None, float] = defaultdict(float)
    for r in contribs:
        raised[r.get("receipt_date")] += r["amount"] or 0
    for r in expends:
        spent[r.get("disbursement_date")] += r["disbursement_amount"] or 0
    days = sorted(d for d in set(raised) | set(spent) if d is not None)
    if not days:
        return []
    raised[days[0]] += raised.pop(None, 0)
    spent[days[0]] += spent.pop(None, 0)
    cum_r = accumulate(raised.get(d, 0) for d in days)
    cum_s = accumulate(spent.get(d, 0) for d in days)
    return [{"date": d, "raised": r, "spent": s} for d, r, s in zip(days, cum_r, cum_s)]


def by_county(contribs: list[dict], zip_county: dict[str, str]) -> dict:
    """Kentucky giving by county, via contributor zip code."""
    counties: dict[str, dict] = {}
    unmatched = 0.0
    for r in contribs:
        if r.get("state") != "KY":
            continue
        county = zip_county.get(zip5(r.get("zip")) or "")
        if county is None:
            unmatched += r["amount"] or 0
            continue
        c = counties.setdefault(county.lower(), {"county": county.lower(), "amount": 0.0, "contributions": 0})
        c["amount"] += r["amount"] or 0
        c["contributions"] += 1
    return {"counties": sorted(counties.values(), key=lambda c: -c["amount"]), "unmatched": unmatched}


def by_state(contribs: list[dict]) -> list[dict]:
    """Out-of-state giving by state."""
    states: dict[str, dict] = {}
    for r in contribs:
        st = r.get("state")
        if not st or st == "KY":
            continue
        s = states.setdefault(st, {"state": st, "amount": 0.0, "contributions": 0})
        s["amount"] += r["amount"] or 0
        s["contributions"] += 1
    return sorted(states.values(), key=lambda s: -s["amount"])


def top_contributors(contribs: list[dict], n: int = 15) -> list[dict]:
    totals: dict[str, dict] = {}
    for r in contribs:
        name = contributor_name(r)
        k = contributor_key(r)
        if not k or r.get("contribution_type") in ("UNITEMIZED", "ANONYMOUS", "INTEREST"):
            continue
        t = totals.setdefault(k, {"name": name, "type": r.get("contribution_type"), "amount": 0.0,
                                  "contributions": 0, "city": r.get("city"), "state": r.get("state")})
        t["amount"] += r["amount"] or 0
        t["contributions"] += 1
    return sorted(totals.values(), key=lambda t: -t["amount"])[:n]
