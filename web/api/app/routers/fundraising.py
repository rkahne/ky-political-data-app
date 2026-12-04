"""Fundraising: KREF contributions and expenditures by election, office and candidate."""

import datetime as dt

from fastapi import APIRouter, HTTPException
from psycopg import errors

from .. import fundraising as fr
from ..db import fetch_all
from ..offices import OFFICE_LEVEL_LABEL, OFFICE_LEVEL_ORDER

router = APIRouter(prefix="/api/fundraising", tags=["fundraising"])

_zip_county: dict[str, str] = {}


def _zip_lookup() -> dict[str, str]:
    if not _zip_county:
        for r in fetch_all("SELECT zip_code::text AS z, county FROM ky_zip_county"):
            _zip_county[r["z"].zfill(5)] = r["county"]
    return _zip_county


def _office_levels() -> dict[str, dict]:
    """office_sought -> {office_level, office}; built by data-raw/load_kref.R."""
    try:
        rows = fetch_all("SELECT office_sought, office_level, office FROM fundraising_office_lookup")
    except errors.UndefinedTable:
        return {}
    return {r["office_sought"]: r for r in rows}


@router.get("/elections")
def elections() -> list[dict]:
    rows = fetch_all(
        """SELECT election_date, array_agg(DISTINCT election_type) AS types,
                  count(DISTINCT candidate)::int AS candidates, sum(amount) AS raised
           FROM fundraising_contrib WHERE election_date IS NOT NULL
           GROUP BY 1 ORDER BY 1 DESC"""
    )
    for r in rows:
        r["label"] = fr.election_label(r["election_date"], r["types"])
    return rows


def _ie_rows(sql: str, params: dict) -> list[dict]:
    """Query an IE table; empty if data-raw/load_kref_ie.R hasn't created it yet."""
    try:
        return fetch_all(sql, params)
    except errors.UndefinedTable:
        return []


@router.get("/outside")
def outside_groups(year: int | None = None) -> list[dict]:
    """Independent-expenditure groups with money raised / spent (optionally in one year)."""
    if year is None:
        return _ie_rows("SELECT * FROM ie_committees ORDER BY raised + spent DESC", {})
    return _ie_rows(
        """WITH c AS (SELECT committee_key, sum(amount) AS raised, count(*)::int AS contributions
                      FROM ie_committee_contrib WHERE extract(year FROM receipt_date) = %(y)s GROUP BY 1),
                e AS (SELECT committee_key, sum(amount) AS spent, count(*)::int AS expenditures
                      FROM ie_committee_expend WHERE extract(year FROM disbursement_date) = %(y)s GROUP BY 1),
                i AS (SELECT committee_key,
                             sum(amount) FILTER (WHERE support_oppose = 'Supported') AS ie_support,
                             sum(amount) FILTER (WHERE support_oppose = 'Opposed') AS ie_oppose
                      FROM ie_expenditures WHERE extract(year FROM expenditure_date) = %(y)s GROUP BY 1)
           SELECT g.committee_key, g.committee, g.committee_type,
                  COALESCE(c.raised, 0) AS raised, COALESCE(e.spent, 0) AS spent,
                  COALESCE(c.contributions, 0) AS contributions, COALESCE(e.expenditures, 0) AS expenditures,
                  COALESCE(i.ie_support, 0) AS ie_support, COALESCE(i.ie_oppose, 0) AS ie_oppose
           FROM ie_committees g
           LEFT JOIN c USING (committee_key) LEFT JOIN e USING (committee_key) LEFT JOIN i USING (committee_key)
           WHERE c.committee_key IS NOT NULL OR e.committee_key IS NOT NULL OR i.committee_key IS NOT NULL
           ORDER BY 4 + 5 DESC""",
        {"y": year},
    )


@router.get("/outside/{committee_key}")
def outside_group(committee_key: str) -> dict:
    """One outside group: who funds it, what it spends on, which candidates it targeted."""
    p = {"k": committee_key}
    group = _ie_rows("SELECT * FROM ie_committees WHERE committee_key = %(k)s", p)
    if not group:
        raise HTTPException(404, "Group not found")
    contribs = _ie_rows("SELECT * FROM ie_committee_contrib WHERE committee_key = %(k)s", p)
    expends = _ie_rows("SELECT * FROM ie_committee_expend WHERE committee_key = %(k)s", p)
    ies = _ie_rows("SELECT * FROM ie_expenditures WHERE committee_key = %(k)s", p)

    # Reuse the candidate helpers: map to the field names they expect
    as_contrib = [{"amount": r["amount"], "receipt_date": r["receipt_date"], "state": r["state"],
                   "from_organization_name": r["contributor"] if r["contributor_is_org"] else None,
                   "contributor_first_name": None if r["contributor_is_org"] else r["contributor"],
                   "contributor_last_name": None, "address1": r["address1"], "city": r["city"],
                   "contribution_type": r["contribution_type"]} for r in contribs]
    as_expend = [{"disbursement_amount": r["amount"], "disbursement_date": r["disbursement_date"]} for r in expends]
    raised = sum(r["amount"] or 0 for r in contribs)

    recipients: dict[str, dict] = {}
    for r in expends:
        k = r["recipient"] or "(unnamed)"
        x = recipients.setdefault(k, {"recipient": k, "amount": 0.0, "payments": 0})
        x["amount"] += r["amount"] or 0
        x["payments"] += 1

    return {
        **group[0],
        "summary": {
            "raised": raised,
            "spent": sum(r["amount"] or 0 for r in expends),
            "contributions": len(contribs),
            "unique_contributors": len({fr.contributor_key(c) for c in as_contrib if fr.contributor_key(c)}),
            "from_kentucky": sum(r["amount"] or 0 for r in contribs if r["state"] == "KY"),
            "from_organizations": sum(r["amount"] or 0 for r in contribs if r["contributor_is_org"]),
            "ie_support": sum(r["amount"] or 0 for r in ies if r["support_oppose"] == "Supported"),
            "ie_oppose": sum(r["amount"] or 0 for r in ies if r["support_oppose"] == "Opposed"),
        },
        "timeline": fr.timeline(as_contrib, as_expend),
        "top_contributors": fr.top_contributors(as_contrib),
        "by_state": fr.by_state(as_contrib),
        "targets": fr.ie_by_candidate(ies),
        "top_recipients": sorted(recipients.values(), key=lambda x: -x["amount"])[:15],
        "contributions": sorted(
            ({"contributor": r["contributor"], "amount": r["amount"], "date": r["receipt_date"], "city": r["city"],
              "state": r["state"], "occupation": r["occupation"], "employer": r["employer"],
              "type": r["contribution_type"]} for r in contribs),
            key=lambda r: (r["date"] or dt.date.min), reverse=True),
        "expenditures": sorted(
            ({"recipient": r["recipient"], "amount": r["amount"], "date": r["disbursement_date"],
              "purpose": r["purpose"], "ie": r["is_independent_expenditure"], "code": r["disbursement_code"]}
             for r in expends),
            key=lambda r: (r["date"] or dt.date.min), reverse=True),
        "ie_reports": sorted(
            ({"candidate": r["candidate_name"], "office": r["office"], "position": r["support_oppose"],
              "amount": r["amount"], "date": r["expenditure_date"], "paid_to": r["paid_to"],
              "election_date": r["election_date"]} for r in ies),
            key=lambda r: (r["date"] or dt.date.min), reverse=True),
    }


@router.get("/{election_date}/offices")
def offices(election_date: dt.date) -> list[dict]:
    """Offices with money raised for this election, grouped like the elections picker."""
    rows = fetch_all(
        """SELECT office_sought, count(DISTINCT candidate)::int AS candidates, sum(amount) AS raised
           FROM fundraising_contrib WHERE election_date = %s AND office_sought IS NOT NULL
           GROUP BY 1""",
        (election_date,),
    )
    if not rows:
        raise HTTPException(404, "No fundraising data for that election")
    levels = _office_levels()
    groups: dict[str, list[dict]] = {lv: [] for lv in OFFICE_LEVEL_ORDER}
    for r in rows:
        lk = levels.get(r["office_sought"], {})
        lv = lk.get("office_level") if lk.get("office_level") in groups else "local"
        if not levels:
            lv = "local"
        groups[lv].append({**r, "label": fr.title_case(r["office_sought"]), "office": lk.get("office")})
    out = []
    for lv in OFFICE_LEVEL_ORDER:
        if groups[lv]:
            items = sorted(groups[lv], key=lambda o: (o["office"] or o["label"], o["label"]))
            out.append({"group": OFFICE_LEVEL_LABEL[lv] if levels else "Offices", "options": items})
    return out


@router.get("/{election_date}/candidates")
def candidates(election_date: dt.date, office: str) -> list[dict]:
    """Every candidate for the office with totals raised and spent."""
    rows = fetch_all(
        """WITH c AS (
             SELECT candidate, max(recipient_first_name) AS first, max(recipient_last_name) AS last,
                    string_agg(DISTINCT location, '; ') AS location,
                    sum(amount) AS raised, count(*)::int AS contributions
             FROM fundraising_contrib
             WHERE election_date = %(d)s AND office_sought = %(o)s GROUP BY candidate),
           e AS (
             SELECT candidate, max(from_candidate_first_name) AS first, max(from_candidate_last_name) AS last,
                    sum(disbursement_amount) AS spent
             FROM fundraising_expend
             WHERE election_date = %(d)s AND office_sought = %(o)s GROUP BY candidate)
           SELECT COALESCE(c.candidate, e.candidate) AS candidate,
                  COALESCE(c.first, e.first) AS first, COALESCE(c.last, e.last) AS last,
                  c.location, COALESCE(c.raised, 0) AS raised, COALESCE(e.spent, 0) AS spent,
                  COALESCE(c.contributions, 0) AS contributions
           FROM c FULL JOIN e ON c.candidate = e.candidate
           ORDER BY 5 DESC""",
        {"d": election_date, "o": office},
    )
    if not rows:
        raise HTTPException(404, "No candidates for that office")
    for r in rows:
        r["name"] = " ".join(x for x in (r.pop("first"), r.pop("last")) if x) or r["candidate"]
    return rows


@router.get("/{election_date}/candidate")
def candidate(election_date: dt.date, office: str, candidate: str) -> dict:
    """Everything for one candidate's campaign: summary, charts, and itemized rows."""
    params = {"d": election_date, "o": office, "c": candidate}
    contribs = fetch_all(
        """SELECT from_organization_name, contributor_first_name, contributor_last_name, address1,
                  city, state, zip, amount, receipt_date, occupation, employer,
                  contribution_mode, contribution_type, recipient_first_name, recipient_last_name, location
           FROM fundraising_contrib
           WHERE election_date = %(d)s AND office_sought = %(o)s AND candidate = %(c)s""",
        params,
    )
    expends = fetch_all(
        """SELECT organization_name, recipient_first_name, recipient_last_name, purpose, occupation,
                  disbursement_code, disbursement_amount, disbursement_date,
                  from_candidate_first_name, from_candidate_last_name
           FROM fundraising_expend
           WHERE election_date = %(d)s AND office_sought = %(o)s AND candidate = %(c)s""",
        params,
    )
    if not contribs and not expends:
        raise HTTPException(404, "Candidate not found")

    ie_rows = [r for r in _ie_rows(
        """SELECT i.*, g.committee AS group_name FROM ie_expenditures i
           LEFT JOIN ie_committees g USING (committee_key) WHERE i.election_date = %(d)s""", {"d": election_date})
        if fr.matches_candidate(r["candidate_name"], candidate)]
    outside: dict[tuple, dict] = {}
    for r in ie_rows:
        k = (r["committee_key"], r["support_oppose"])
        o = outside.setdefault(k, {"committee_key": r["committee_key"], "group": r["group_name"] or r["committee"],
                                   "position": r["support_oppose"], "amount": 0.0, "reports": 0})
        o["amount"] += r["amount"] or 0
        o["reports"] += 1

    first = (contribs or [{}])[0]
    efirst = (expends or [{}])[0]
    name = " ".join(x for x in (first.get("recipient_first_name") or efirst.get("from_candidate_first_name"),
                                first.get("recipient_last_name") or efirst.get("from_candidate_last_name")) if x)
    return {
        "candidate": candidate,
        "name": name or candidate,
        "office": office,
        "location": first.get("location"),
        "election_date": election_date,
        "summary": fr.summary(contribs, expends),
        "timeline": fr.timeline(contribs, expends),
        "distribution": fr.distribution(contribs),
        "by_county": fr.by_county(contribs, _zip_lookup()),
        "by_state": fr.by_state(contribs),
        "top_contributors": fr.top_contributors(contribs),
        "outside": sorted(outside.values(), key=lambda o: -o["amount"]),
        "contributions": sorted(
            ({"contributor": fr.contributor_name(r), "amount": r["amount"], "date": r["receipt_date"],
              "city": r["city"], "state": r["state"], "zip": r["zip"], "occupation": r["occupation"],
              "employer": r["employer"], "mode": r["contribution_mode"], "type": r["contribution_type"]}
             for r in contribs),
            key=lambda r: (r["date"] or dt.date.min), reverse=True),
        "expenditures": sorted(
            ({"recipient": fr.recipient_name(r), "amount": r["disbursement_amount"], "date": r["disbursement_date"],
              "purpose": r["purpose"], "occupation": r["occupation"], "code": r["disbursement_code"]}
             for r in expends),
            key=lambda r: (r["date"] or dt.date.min), reverse=True),
    }
