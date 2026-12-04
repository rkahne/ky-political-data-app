from app.legislation import bill_sort_key, bill_type, image_url, lrc_bill_url, normalize_vote, vote_summary


def test_bill_sort_numeric_and_by_type():
    bills = ["sb1", "hr5", "hb10", "hjr1", "hb2", "hcr3"]
    assert sorted(bills, key=bill_sort_key) == ["hb2", "hb10", "hjr1", "hcr3", "hr5", "sb1"]


def test_bill_type():
    assert bill_type("hb12") == "bill" and bill_type("SJR3") == "resolution"


def test_lrc_url_two_digit_year():
    assert lrc_bill_url(2026, "hb1") == "https://apps.legislature.ky.gov/record/26rs/HB1.html"


def test_image_url_relative_and_absolute_thumbnails():
    rel = "/Legislators%20Thumbnail%20Images/house87.jpg"
    assert image_url(rel) == "https://legislature.ky.gov" + rel
    abs_url = "https://legislature.ky.gov/Legislators%20Thumbnail%20Images/senate101.jpg"
    assert image_url(abs_url, "Senate", 1) == abs_url
    assert image_url(None) is None


def test_image_url_derived_when_img_src_is_a_profile_page():
    profile = "https://legislature.ky.gov/Legislators/Pages/Legislator-Profile.aspx?DistrictNumber=2"
    assert image_url(profile, "House", 2).endswith("/house2.jpg")
    assert image_url(None, "Senate", 5).endswith("/senate105.jpg")


def test_normalize_vote_scrape_artifacts():
    assert [normalize_vote(v) for v in ["YEA", "YEAHB  FINAL PASSAGE", "NAYPASS", "PASS", "ABSTAIN", None]] == \
        ["YEA", "YEA", "NAY", "PASS", "OTH", "NV"]


def test_vote_summary_order_and_party_split():
    votes = [{"vote": "NAY", "party": "Democratic"}, {"vote": "YEA", "party": "Republican"},
             {"vote": "YEA", "party": "Democratic"}, {"vote": "YEA", "party": None}]
    s = vote_summary(votes)
    assert [r["vote"] for r in s] == ["YEA", "NAY"]
    assert s[0] == {"vote": "YEA", "Democratic": 1, "Republican": 1, "Other": 1, "total": 3}
