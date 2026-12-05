"""Sign in / out, the current user, and the permission checks other routers use."""

import logging
from dataclasses import dataclass, field

from fastapi import APIRouter, Depends, HTTPException, Request, Response
from pydantic import BaseModel

from .. import auth
from ..db import fetch_all, transaction
from ..settings import settings

log = logging.getLogger(__name__)
router = APIRouter(prefix="/api/auth", tags=["auth"])

COOKIE = "kpd_session"
SECRET = settings.session_secret or auth.new_secret()
if not settings.session_secret:
    log.warning("KPD_SESSION_SECRET not set: using a random key; sessions end when the API restarts")

limiter = auth.LoginLimiter()


@dataclass
class User:
    id: int
    username: str
    is_admin: bool
    features: set[str] = field(default_factory=set)
    # district_type -> allowed numbers (as strings)
    districts: dict[str, set[str]] = field(default_factory=dict)

    def can(self, feature: str) -> bool:
        return self.is_admin or feature in self.features

    def can_see_district(self, district_type: str, number: str) -> bool:
        return self.is_admin or str(number) in self.districts.get(district_type, set())

    def public(self) -> dict:
        return {
            "id": self.id,
            "username": self.username,
            "is_admin": self.is_admin,
            "features": sorted(auth.FEATURES if self.is_admin else self.features),
            "districts": None if self.is_admin else {t: sorted(n, key=_num_key) for t, n in self.districts.items()},
        }


def _num_key(n: str):
    return (int(n), n) if n.isdigit() else (10**6, n)


def _load_user(user_id: int, pwv: str | None = None) -> User | None:
    rows = fetch_all("SELECT id, username, password_hash, is_admin FROM app_users WHERE id = %s", (user_id,))
    if not rows or (pwv is not None and auth.password_fingerprint(rows[0]["password_hash"]) != pwv):
        return None
    r = rows[0]
    user = User(id=r["id"], username=r["username"], is_admin=bool(r["is_admin"]))
    if not user.is_admin:
        user.features = {f["feature"] for f in fetch_all(
            "SELECT feature FROM user_features WHERE user_id = %s", (user_id,))}
        for p in fetch_all("SELECT district_type, district_number FROM user_permissions WHERE user_id = %s", (user_id,)):
            user.districts.setdefault(p["district_type"], set()).add(str(p["district_number"]))
    return user


def current_user(request: Request) -> User | None:
    payload = auth.read_token(SECRET, request.cookies.get(COOKIE))
    return _load_user(payload["uid"], payload["pwv"]) if payload else None


def require_user(user: User | None = Depends(current_user)) -> User:
    if user is None:
        raise HTTPException(401, "Please sign in.")
    return user


def require_admin(user: User = Depends(require_user)) -> User:
    if not user.is_admin:
        raise HTTPException(403, "Administrators only.")
    return user


def require_feature(feature: str):
    def dep(user: User = Depends(require_user)) -> User:
        if not user.can(feature):
            raise HTTPException(403, "Your account doesn't have access to this section.")
        return user
    return dep


def _set_cookie(response: Response, user_id: int, password_hash: str) -> None:
    ttl = settings.session_hours * 3600
    response.set_cookie(COOKIE, auth.make_token(SECRET, user_id, password_hash, ttl), max_age=ttl,
                        httponly=True, secure=settings.cookie_secure, samesite="lax", path="/")


class Login(BaseModel):
    username: str
    password: str


@router.post("/login")
def login(body: Login, request: Request, response: Response) -> dict:
    username = body.username.strip()
    keys = (f"user:{username.lower()}", f"ip:{request.client.host if request.client else '?'}")
    if limiter.blocked(*keys):
        raise HTTPException(429, "Too many failed sign-in attempts. Try again in 15 minutes.")
    rows = fetch_all("SELECT id, password_hash FROM app_users WHERE lower(username) = lower(%s)", (username,))
    if not auth.check_password(body.password, rows[0]["password_hash"] if rows else None):
        limiter.fail(*keys)
        raise HTTPException(401, "Incorrect username or password.")
    limiter.reset(*keys)
    _set_cookie(response, rows[0]["id"], rows[0]["password_hash"])
    return _load_user(rows[0]["id"]).public()


@router.post("/logout")
def logout(response: Response) -> dict:
    response.delete_cookie(COOKIE, path="/")
    return {"ok": True}


@router.get("/me")
def me(user: User | None = Depends(current_user)) -> dict | None:
    """The signed-in user (null when signed out)."""
    return user.public() if user else None


class PasswordChange(BaseModel):
    current_password: str
    new_password: str


@router.post("/password")
def change_password(body: PasswordChange, response: Response, user: User = Depends(require_user)) -> dict:
    row = fetch_all("SELECT password_hash FROM app_users WHERE id = %s", (user.id,))[0]
    if not auth.check_password(body.current_password, row["password_hash"]):
        raise HTTPException(400, "Current password is incorrect.")
    if problem := auth.password_problem(body.new_password, user.username):
        raise HTTPException(400, problem)
    new_hash = auth.hash_password(body.new_password)
    with transaction() as cur:
        cur.execute("UPDATE app_users SET password_hash = %s WHERE id = %s", (new_hash, user.id))
    _set_cookie(response, user.id, new_hash)  # keep this session; others are invalidated
    return {"ok": True}
