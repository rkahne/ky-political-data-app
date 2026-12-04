"""Pure helpers for the Legislation endpoints (no DB access; unit-tested)."""

import re

LRC_BASE = "https://legislature.ky.gov"

# Display order of bill types within a chamber: bills first, then resolutions.
_TYPE_ORDER = {"b": 0, "jr": 1, "cr": 2, "r": 3}
_BILL_RE = re.compile(r"^([hs])([a-z]*?)(\d+)$")

VOTE_ORDER = ["YEA", "NAY", "PASS", "NV", "OTH"]


def session_name(year: int) -> str:
    return f"{year} General Assembly"


def bill_sort_key(bill_num: str) -> tuple:
    """hb2 < hb10 < hjr1 < hr5 < sb1 ... (chamber, type, number)."""
    m = _BILL_RE.match(bill_num.lower())
    if not m:
        return ("z", 9, 0, bill_num)
    chamber, kind, num = m.groups()
    return (chamber, _TYPE_ORDER.get(kind, 8), int(num), bill_num)


def bill_type(bill_num: str) -> str:
    """'bill' or 'resolution'."""
    m = _BILL_RE.match(bill_num.lower())
    return "bill" if m and m.group(2) == "b" else "resolution"


def lrc_bill_url(year: int, bill_num: str) -> str:
    return f"https://apps.legislature.ky.gov/record/{year % 100:02d}rs/{bill_num.upper()}.html"


def image_url(img_src: str | None, chamber: str | None = None, district: int | None = None) -> str | None:
    """LRC thumbnail for a member.

    img_src is normally a site-relative thumbnail path, but for some newer members
    the scraper stored their profile-page URL instead. LRC names thumbnails
    house{district}.jpg and senate{100 + district}.jpg, so derive it in that case.
    """
    if img_src and "Thumbnail" in img_src:
        return img_src if img_src.startswith("http") else LRC_BASE + img_src
    if chamber in ("House", "Senate") and district:
        n = district if chamber == "House" else 100 + district
        return f"{LRC_BASE}/Legislators%20Thumbnail%20Images/{chamber.lower()}{n}.jpg"
    return None


def normalize_vote(raw: str | None) -> str:
    """Collapse scrape artifacts ('YEAHB  FINAL PASSAGE', 'NAYPASS') to clean codes."""
    v = (raw or "").strip().upper()
    if v.startswith("YEA"):
        return "YEA"
    if v.startswith("NAY"):
        return "NAY"
    if v in ("PASS", "NV"):
        return v
    return "OTH" if v else "NV"


def vote_summary(votes: list[dict]) -> list[dict]:
    """Counts per vote code by party: [{vote, Democratic, Republican, Other, total}]."""
    counts: dict[str, dict[str, int]] = {}
    for v in votes:
        row = counts.setdefault(v["vote"], {"Democratic": 0, "Republican": 0, "Other": 0})
        party = v.get("party") if v.get("party") in ("Democratic", "Republican") else "Other"
        row[party] += 1
    order = {k: i for i, k in enumerate(VOTE_ORDER)}
    return [
        {"vote": k, **c, "total": sum(c.values())}
        for k, c in sorted(counts.items(), key=lambda kv: order.get(kv[0], 99))
    ]
