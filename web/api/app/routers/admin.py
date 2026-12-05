"""Account administration: create users, reset passwords, assign features and districts.

Admins only. Writes need the API's DB role to have write access to the three
auth tables (data-raw/auth_schema.sql).
"""

from functools import wraps

from fastapi import APIRouter, Depends, HTTPException
from psycopg import errors
from pydantic import BaseModel, Field

from .. import auth
from ..db import fetch_all, transaction
from .auth import User, require_admin
from .districts import district_numbers

router = APIRouter(prefix="/api/admin", tags=["admin"])


class District(BaseModel):
    type: str
    number: str


class Access(BaseModel):
    is_admin: bool = False
    features: list[str] = Field(default_factory=list)
    districts: list[District] = Field(default_factory=list)


class NewUser(Access):
    username: str
    password: str


class NewPassword(BaseModel):
    password: str


def _validate(access: Access) -> None:
    bad = set(access.features) - set(auth.FEATURES)
    if bad:
        raise HTTPException(400, f"Unknown feature(s): {', '.join(sorted(bad))}")
    for d in access.districts:
        if d.type not in auth.DISTRICT_TYPES:
            raise HTTPException(400, f"Unknown district type: {d.type}")
        if d.number not in district_numbers().get(d.type, []):
            raise HTTPException(400, f"{d.type} {d.number} doesn't exist")


def _write_access(cur, user_id: int, access: Access) -> None:
    cur.execute("UPDATE app_users SET is_admin = %s WHERE id = %s", (access.is_admin, user_id))
    cur.execute("DELETE FROM user_features WHERE user_id = %s", (user_id,))
    cur.execute("DELETE FROM user_permissions WHERE user_id = %s", (user_id,))
    for f in sorted(set(access.features)):
        cur.execute("INSERT INTO user_features (user_id, feature) VALUES (%s, %s)", (user_id, f))
    for d in {(d.type, d.number) for d in access.districts}:
        cur.execute("INSERT INTO user_permissions (user_id, district_type, district_number) VALUES (%s, %s, %s)",
                    (user_id, *d))


def _writable(fn):
    """Turn a missing-privilege DB error into an actionable message."""
    @wraps(fn)  # keeps the signature FastAPI reads for parameters/dependencies
    def wrapper(*args, **kwargs):
        try:
            return fn(*args, **kwargs)
        except errors.InsufficientPrivilege:
            raise HTTPException(503, "The database account can't modify users yet. "
                                     "Apply data-raw/auth_schema.sql as the table owner.")
    return wrapper


@router.get("/catalog")
def catalog(_: User = Depends(require_admin)) -> dict:
    """What can be granted: features and every district number by type."""
    return {
        "features": [{"key": k, "label": v} for k, v in auth.FEATURES.items()],
        "districts": district_numbers(),
        "min_password_length": auth.MIN_PASSWORD_LENGTH,
    }


@router.get("/users")
def users(_: User = Depends(require_admin)) -> list[dict]:
    rows = fetch_all("SELECT id, username, is_admin, created_at FROM app_users ORDER BY lower(username)")
    feats: dict[int, list[str]] = {}
    for r in fetch_all("SELECT user_id, feature FROM user_features ORDER BY feature"):
        feats.setdefault(r["user_id"], []).append(r["feature"])
    dists: dict[int, list[dict]] = {}
    for r in fetch_all("SELECT user_id, district_type, district_number FROM user_permissions "
                       "ORDER BY district_type, length(district_number), district_number"):
        dists.setdefault(r["user_id"], []).append({"type": r["district_type"], "number": str(r["district_number"])})
    return [{**r, "is_admin": bool(r["is_admin"]), "features": feats.get(r["id"], []),
             "districts": dists.get(r["id"], [])} for r in rows]


@router.post("/users", status_code=201)
@_writable
def create_user(body: NewUser, _: User = Depends(require_admin)) -> dict:
    username = body.username.strip()
    if not username or len(username) > 100:
        raise HTTPException(400, "Username is required (100 characters max).")
    if fetch_all("SELECT 1 FROM app_users WHERE lower(username) = lower(%s)", (username,)):
        raise HTTPException(409, f"User '{username}' already exists.")
    if problem := auth.password_problem(body.password, username):
        raise HTTPException(400, problem)
    _validate(body)
    with transaction() as cur:
        cur.execute("INSERT INTO app_users (username, password_hash, is_admin) VALUES (%s, %s, %s) RETURNING id",
                    (username, auth.hash_password(body.password), body.is_admin))
        user_id = cur.fetchone()["id"]
        _write_access(cur, user_id, body)
    return {"id": user_id}


@router.put("/users/{user_id}")
@_writable
def update_access(user_id: int, body: Access, admin: User = Depends(require_admin)) -> dict:
    if not fetch_all("SELECT 1 FROM app_users WHERE id = %s", (user_id,)):
        raise HTTPException(404, "User not found.")
    if user_id == admin.id and not body.is_admin:
        raise HTTPException(400, "You can't remove your own admin access.")
    _validate(body)
    with transaction() as cur:
        _write_access(cur, user_id, body)
    return {"ok": True}


@router.post("/users/{user_id}/password")
@_writable
def reset_password(user_id: int, body: NewPassword, _: User = Depends(require_admin)) -> dict:
    rows = fetch_all("SELECT username FROM app_users WHERE id = %s", (user_id,))
    if not rows:
        raise HTTPException(404, "User not found.")
    if problem := auth.password_problem(body.password, rows[0]["username"]):
        raise HTTPException(400, problem)
    with transaction() as cur:  # the new hash also signs the user out everywhere
        cur.execute("UPDATE app_users SET password_hash = %s WHERE id = %s", (auth.hash_password(body.password), user_id))
    return {"ok": True}


@router.delete("/users/{user_id}")
@_writable
def delete_user(user_id: int, admin: User = Depends(require_admin)) -> dict:
    if user_id == admin.id:
        raise HTTPException(400, "You can't delete your own account.")
    with transaction() as cur:  # features and districts cascade
        cur.execute("DELETE FROM app_users WHERE id = %s", (user_id,))
    return {"ok": True}
