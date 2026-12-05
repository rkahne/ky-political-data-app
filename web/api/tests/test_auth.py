from app.auth import (
    LoginLimiter, check_password, hash_password, make_token, password_problem, read_token,
)

SECRET = "test-secret"


def test_password_hash_roundtrip_and_r_compatible_prefix():
    h = hash_password("Correct Horse 9!")
    assert h.startswith("$2a$12$")          # same scheme as R's bcrypt::hashpw
    assert check_password("Correct Horse 9!", h)
    assert not check_password("correct horse 9!", h)


def test_check_password_unknown_user_and_bad_hash():
    assert not check_password("anything", None)
    assert not check_password("anything", "not-a-bcrypt-hash")


def test_token_roundtrip_expiry_and_tamper():
    t = make_token(SECRET, 7, "$2a$12$hash", ttl_seconds=60, now=1000)
    assert read_token(SECRET, t, now=1030)["uid"] == 7
    assert read_token(SECRET, t, now=1061) is None             # expired
    assert read_token("other-secret", t, now=1030) is None     # wrong key
    body, sig = t.split(".")
    forged = make_token(SECRET, 1, "$2a$12$hash", 60, now=1000).split(".")[0]
    assert read_token(SECRET, f"{forged}.{sig}", now=1030) is None  # swapped payload
    assert read_token(SECRET, "garbage", now=1030) is None
    assert read_token(SECRET, None) is None


def test_token_tied_to_password_hash():
    a = read_token(SECRET, make_token(SECRET, 7, "$2a$12$old", 60, now=1000), now=1001)
    b = read_token(SECRET, make_token(SECRET, 7, "$2a$12$new", 60, now=1000), now=1001)
    assert a["pwv"] != b["pwv"]


def test_password_rules():
    assert password_problem("short") is not None
    assert password_problem("rkahne12345", "RKAHNE12345") is not None
    assert password_problem("a good long passphrase") is None


def test_login_limiter_blocks_then_expires():
    lim = LoginLimiter(limit=3, window=60)
    for i in range(3):
        assert not lim.blocked("user:bob", "ip:1", now=100 + i)
        lim.fail("user:bob", "ip:1", now=100 + i)
    assert lim.blocked("user:bob", now=105)
    assert lim.blocked("ip:1", now=105)
    assert not lim.blocked("user:bob", now=200)               # window passed
    lim.fail("user:amy", now=300)
    lim.reset("user:amy")
    assert not lim.blocked("user:amy", now=301)
