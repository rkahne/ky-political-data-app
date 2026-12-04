"""Legislation: bills, votes, sponsors, legislators and daily actions by session.

Sessions are addressed by year ("2026" -> "2026 General Assembly").
"""

import datetime as dt

from fastapi import APIRouter, HTTPException
from psycopg import sql

from ..db import fetch_all
from ..legislation import (
    bill_sort_key, bill_type, image_url, lrc_bill_url, normalize_vote, session_name, vote_summary,
)

router = APIRouter(prefix="/api/legislation", tags=["legislation"])

_FLAG_TRUE = ("1", "1.0", "true")  # ga_* columns are double in older years, boolean later


def _session(year: int) -> str:
    s = session_name(year)
    if not fetch_all("SELECT 1 FROM legislative_metadata WHERE session = %s LIMIT 1", (s,)):
        raise HTTPException(404, f"No data for the {s}")
    return s


def _sponsors(session: str, bill_num: str | None = None) -> dict[str, list[dict]]:
    rows = fetch_all(
        """SELECT s.bill_num, s.legislator_id::int AS id, l.name, l.party,
                  COALESCE(s.chief_sponsor = 1, false) AS chief
           FROM legislative_sponsors s
           LEFT JOIN legislative_legislators l USING (legislator_id)
           WHERE s.session = %s AND (%s::text IS NULL OR s.bill_num = %s)
           ORDER BY s.bill_num, s.chief_sponsor DESC NULLS LAST, l.name""",
        (session, bill_num, bill_num),
    )
    out: dict[str, list[dict]] = {}
    for r in rows:
        out.setdefault(r.pop("bill_num"), []).append(r)
    return out


@router.get("/sessions")
def sessions() -> list[dict]:
    rows = fetch_all("SELECT session, count(*)::int AS bills FROM legislative_metadata GROUP BY 1")
    updated = fetch_all("SELECT max(update_day) AS d FROM legislative_update_day")[0]["d"]
    out = sorted(
        ({"year": int(r["session"][:4]), "session": r["session"], "bills": r["bills"]} for r in rows),
        key=lambda s: -s["year"],
    )
    if out:
        out[0]["updated"] = updated  # the scrape date applies to the current session only
    return out


# The scraped per-chamber flags are 0 on some bills marked as passed both
# chambers (60 in 2026, e.g. HB 3), so "passed" implies both chamber steps.


@router.get("/{year}/bills")
def bills(year: int) -> list[dict]:
    """Every bill and resolution in the session, both chambers."""
    session = _session(year)
    rows = fetch_all(
        """SELECT bill_num, title, bill_summary AS summary, last_action,
                  (passed_house = '1' OR passed = '1') AS passed_house,
                  (passed_senate = '1' OR passed = '1') AS passed_senate,
                  passed = '1' AS passed, COALESCE(veto = 1, false) AS veto
           FROM legislative_metadata WHERE session = %s""",
        (session,),
    )
    sponsors = _sponsors(session)
    for r in rows:
        sp = sponsors.get(r["bill_num"], [])
        r["sponsors"] = sp
        r["dem"] = sum(s["party"] == "Democratic" for s in sp)
        r["rep"] = sum(s["party"] == "Republican" for s in sp)
        r["chamber"] = "House" if r["bill_num"].startswith("h") else "Senate"
        r["type"] = bill_type(r["bill_num"])
    rows.sort(key=lambda r: bill_sort_key(r["bill_num"]))
    return rows


@router.get("/{year}/bills/{bill_num}")
def bill(year: int, bill_num: str) -> dict:
    session = _session(year)
    b = bill_num.lower()
    meta = fetch_all(
        """SELECT bill_num, title, bill_summary AS summary, last_action, index_headings,
                  (passed_house = '1' OR passed = '1') AS passed_house,
                  (passed_senate = '1' OR passed = '1') AS passed_senate,
                  passed = '1' AS passed, COALESCE(veto = 1, false) AS veto
           FROM legislative_metadata WHERE session = %s AND bill_num = %s""",
        (session, b),
    )
    if not meta:
        raise HTTPException(404, f"{bill_num.upper()} not found in the {session}")
    out = meta[0]
    out["sponsors"] = _sponsors(session, b).get(b, [])
    # Same-day actions keep their scraped order (physical order = insertion order).
    out["actions"] = fetch_all(
        """SELECT date, action FROM legislative_actions
           WHERE session = %s AND bill_num = %s ORDER BY date DESC, ctid DESC""",
        (session, b),
    )
    votes = fetch_all(
        """SELECT v.chamber, v.vote, v.legislator_id::int AS id, l.name, l.party, l.district::int AS district
           FROM legislative_votes v LEFT JOIN legislative_legislators l USING (legislator_id)
           WHERE v.session = %s AND v.bill_num = %s
           ORDER BY l.name NULLS LAST""",
        (session, b),
    )
    out["votes"] = {}
    for chamber in ("house", "senate"):
        vs = [{**v, "vote": normalize_vote(v["vote"])} for v in votes if v["chamber"] == chamber]
        if vs:
            out["votes"][chamber] = {"summary": vote_summary(vs), "members": vs}
    out["lrc_url"] = lrc_bill_url(year, b)
    return out


def _ga_col(year: int) -> sql.Identifier | None:
    """Session-membership flag column for a year (ga_26), if the table has it."""
    col = f"ga_{year % 100:02d}"
    ok = fetch_all("SELECT 1 FROM information_schema.columns "
                   "WHERE table_name = 'legislative_legislators' AND column_name = %s", (col,))
    return sql.Identifier(col) if ok else None


def _current_col() -> sql.Identifier | None:
    latest = fetch_all("SELECT max(left(session, 4))::int AS y FROM legislative_metadata")[0]["y"]
    return _ga_col(latest)


def _member_select(where: sql.Composable) -> sql.Composed:
    # LRC thumbnails are per seat (house94.jpg), not per person, so only current
    # members get a photo; a former member's would show whoever holds the seat now.
    cur = _current_col()
    is_current = sql.SQL("{c}::text = ANY(%(flags)s)").format(c=cur) if cur else sql.SQL("false")
    return sql.SQL("""SELECT legislator_id::int AS id, name, full_name, party, chamber,
                             district::int AS district, img_src, lrc_link, {cur} AS current
                      FROM legislative_legislators WHERE {where}""").format(cur=is_current, where=where)


def _finish_member(r: dict) -> dict:
    img = r.pop("img_src")
    r["image"] = image_url(img, r["chamber"], r["district"]) if r["current"] else None
    if not r["current"]:
        r["lrc_link"] = None  # LRC profile links are per district too
    return r


@router.get("/{year}/legislators")
def legislators(year: int) -> list[dict]:
    """Members flagged as serving in that session (ga_YY column)."""
    _session(year)
    col = _ga_col(year)
    if col is None:
        return []
    q = sql.SQL("{base} ORDER BY chamber, district").format(
        base=_member_select(sql.SQL("{c}::text = ANY(%(flags)s)").format(c=col)))
    return [_finish_member(r) for r in fetch_all(q, {"flags": list(_FLAG_TRUE)})]


@router.get("/{year}/legislators/{legislator_id}")
def legislator(year: int, legislator_id: int) -> dict:
    session = _session(year)
    rows = fetch_all(_member_select(sql.SQL("legislator_id = %(id)s")),
                     {"flags": list(_FLAG_TRUE), "id": legislator_id})
    if not rows:
        raise HTTPException(404, "Legislator not found")
    out = _finish_member(rows[0])
    votes = fetch_all(
        """SELECT v.bill_num, v.vote, m.title
           FROM legislative_votes v
           LEFT JOIN legislative_metadata m ON m.session = v.session AND m.bill_num = v.bill_num
           WHERE v.session = %s AND v.legislator_id = %s""",
        (session, legislator_id),
    )
    for v in votes:
        v["vote"] = normalize_vote(v["vote"])
    out["votes"] = sorted(votes, key=lambda v: bill_sort_key(v["bill_num"]))
    sponsored = fetch_all(
        """SELECT s.bill_num, COALESCE(s.chief_sponsor = 1, false) AS chief, m.title,
                  m.passed = '1' AS passed, m.last_action
           FROM legislative_sponsors s
           LEFT JOIN legislative_metadata m ON m.session = s.session AND m.bill_num = s.bill_num
           WHERE s.session = %s AND s.legislator_id = %s""",
        (session, legislator_id),
    )
    out["sponsored"] = sorted(sponsored, key=lambda s: bill_sort_key(s["bill_num"]))
    # Chief-sponsor flags only exist from 2022 on
    out["has_chief_flags"] = any(s["chief"] for s in sponsored) or year >= 2022
    return out


@router.get("/{year}/action-dates")
def action_dates(year: int) -> list[dt.date]:
    """Days with recorded actions within the session year (excludes pre-filing)."""
    session = _session(year)
    rows = fetch_all(
        """SELECT DISTINCT date FROM legislative_actions
           WHERE session = %s AND extract(year FROM date) = %s ORDER BY date DESC""",
        (session, year),
    )
    return [r["date"] for r in rows]


@router.get("/{year}/actions")
def actions(year: int, date: dt.date) -> list[dict]:
    """All actions on one day, grouped by bill (bill order, then scraped order)."""
    session = _session(year)
    rows = fetch_all(
        """SELECT a.bill_num, a.action, m.title
           FROM legislative_actions a
           LEFT JOIN legislative_metadata m ON m.session = a.session AND m.bill_num = a.bill_num
           WHERE a.session = %s AND a.date = %s ORDER BY a.ctid""",
        (session, date),
    )
    grouped: dict[str, dict] = {}
    for r in rows:
        g = grouped.setdefault(r["bill_num"], {"bill_num": r["bill_num"], "title": r["title"], "actions": []})
        g["actions"].append(r["action"])
    return sorted(grouped.values(), key=lambda g: bill_sort_key(g["bill_num"]))
