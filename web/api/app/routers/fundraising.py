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
