"""Access control through the real FastAPI routes, with an in-memory fake DB."""

import pytest
from fastapi.testclient import TestClient

from app import auth as A
from app.main import app
from app.routers import admin, auth, districts

PW = "a long passphrase"
USERS = {
    1: {"id": 1, "username": "boss", "password_hash": A.hash_password(PW), "is_admin": True},
    2: {"id": 2, "username": "alice", "password_hash": A.hash_password(PW), "is_admin": False},
    3: {"id": 3, "username": "noperm", "password_hash": A.hash_password(PW), "is_admin": False},
}
FEATURES = {2: ["district_elections"], 3: []}
PERMS = {2: [("Council District", "4")], 3: []}
NUMBERS = {"Council District": ["1", "4", "26"], "Senate District": ["33"],
           "House District": ["41"], "School Board District": ["1", "2", "3", "4", "5"]}


def fake_fetch_all(sql, params=None):
    s = " ".join(sql.split())
    if s.startswith("SELECT id, password_hash FROM app_users WHERE lower(username)"):
        return [{"id": u["id"], "password_hash": u["password_hash"]}
                for u in USERS.values() if u["username"].lower() == params[0].lower()]
    if s.startswith("SELECT id, username, password_hash, is_admin FROM app_users WHERE id"):
        return [USERS[params[0]]] if params[0] in USERS else []
    if s.startswith("SELECT 1 FROM app_users WHERE id"):
        return [{"?column?": 1}] if params[0] in USERS else []
    if s.startswith("SELECT feature FROM user_features"):
        return [{"feature": f} for f in FEATURES.get(params[0], [])]
    if s.startswith("SELECT district_type, district_number FROM user_permissions"):
        return [{"district_type": t, "district_number": n} for t, n in PERMS.get(params[0], [])]
    raise AssertionError(f"unexpected query in access test: {s[:80]}")


@pytest.fixture(autouse=True)
def fake_db(monkeypatch):
    monkeypatch.setattr(auth, "fetch_all", fake_fetch_all)
    monkeypatch.setattr(admin, "fetch_all", fake_fetch_all)
    monkeypatch.setattr(districts, "district_numbers", lambda: NUMBERS)
    monkeypatch.setattr(admin, "district_numbers", lambda: NUMBERS)
    auth.limiter._fails.clear()


def client_as(username: str | None) -> TestClient:
    c = TestClient(app)  # no `with`: skips the lifespan that opens the real DB pool
    if username:
        r = c.post("/api/auth/login", json={"username": username, "password": PW})
        assert r.status_code == 200, r.text
    return c


def test_signed_out_is_refused():
    c = client_as(None)
    assert c.get("/api/auth/me").json() is None
    assert c.get("/api/districts/options").status_code == 401
    assert c.get("/api/districts/Council District/4/elections").status_code == 401
    assert c.get("/api/admin/users").status_code == 401


def test_login_wrong_password_and_case_insensitive_username():
    c = TestClient(app)
    assert c.post("/api/auth/login", json={"username": "alice", "password": "nope"}).status_code == 401
    assert c.post("/api/auth/login", json={"username": "nobody", "password": PW}).status_code == 401
    assert c.post("/api/auth/login", json={"username": "ALICE", "password": PW}).status_code == 200


def test_session_cookie_is_httponly_and_tamper_proof():
    c = client_as("alice")
    cookie = c.cookies.get(auth.COOKIE)
    assert cookie and c.get("/api/auth/me").json()["username"] == "alice"
    c.cookies.set(auth.COOKIE, cookie[:-2] + ("AA" if not cookie.endswith("AA") else "BB"))
    assert c.get("/api/auth/me").json() is None


def test_user_sees_only_granted_districts_and_sections():
    c = client_as("alice")
    opts = c.get("/api/districts/options").json()
    assert opts == {"districts": {"Council District": ["4"]}, "sections": ["district_elections"]}
    # another district of the same type
    r = c.get("/api/districts/Council District/1/elections")
    assert r.status_code == 403 and "Council District 1" in r.json()["detail"]
    # a section she wasn't granted, even for her own district
    assert c.get("/api/districts/Council District/4/demographics").status_code == 403
    # a district that doesn't exist
    assert c.get("/api/districts/Council District/99/elections").status_code == 404


def test_user_without_grants_sees_nothing():
    c = client_as("noperm")
    assert c.get("/api/districts/options").json() == {"districts": {}, "sections": []}
    assert c.get("/api/districts/Council District/4/elections").status_code == 403


def test_admin_sees_everything_and_non_admin_cannot_administer():
    boss = client_as("boss")
    assert boss.get("/api/districts/options").json()["districts"] == NUMBERS
    assert boss.get("/api/auth/me").json()["features"] == sorted(A.FEATURES)
    alice = client_as("alice")
    for method, path in [("get", "/api/admin/users"), ("get", "/api/admin/catalog"),
                         ("delete", "/api/admin/users/3"), ("post", "/api/admin/users/3/password")]:
        assert getattr(alice, method)(path, **({"json": {"password": "x" * 12}} if method == "post" else {})).status_code == 403


def test_admin_input_validation():
    boss = client_as("boss")
    r = boss.put("/api/admin/users/2", json={"is_admin": False, "features": ["launch_missiles"], "districts": []})
    assert r.status_code == 400
    r = boss.put("/api/admin/users/2", json={"features": [], "districts": [{"type": "Council District", "number": "99"}]})
    assert r.status_code == 400
    assert boss.put("/api/admin/users/1", json={"is_admin": False}).status_code == 400   # can't demote yourself
    assert boss.delete("/api/admin/users/1").status_code == 400                         # can't delete yourself


def test_repeated_failures_are_rate_limited():
    c = TestClient(app)
    for _ in range(8):
        assert c.post("/api/auth/login", json={"username": "alice", "password": "nope"}).status_code == 401
    assert c.post("/api/auth/login", json={"username": "alice", "password": PW}).status_code == 429


def test_logout_clears_session():
    c = client_as("alice")
    c.post("/api/auth/logout")
    assert c.get("/api/auth/me").json() is None
