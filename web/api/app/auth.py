"""Authentication primitives (no DB access; unit-tested).

Users and passwords live in the existing `app_users` table shared with the
kpd_shiny app. Passwords are bcrypt ($2a$, interchangeable with R's bcrypt
package), so accounts work in both apps.

Sessions are stateless signed cookies: base64(payload).base64(HMAC-SHA256).
The payload carries the user id, an expiry, and a fingerprint of the user's
password hash, so changing a password invalidates that user's other sessions.
Every request re-reads the user, so deleting a user or changing permissions
takes effect immediately.
"""

import base64
import hashlib
import hmac
import json
import secrets
import time
from collections import defaultdict, deque

import bcrypt

# The protected pieces of the app. Admins get all of them; other users only
# the features granted in `user_features`. Add new protected sections here.
FEATURES: dict[str, str] = {
    "district_elections": "Districts: election results",
    "district_demographics": "Districts: demographics",
}

# District types (as stored in user_permissions.district_type) -> column in the
# Jefferson County precinct shapes. Matches kpd_shiny's district_types.
DISTRICT_TYPES: dict[str, str] = {
    "Council District": "COUNDIST",
    "Senate District": "SENDIST",
    "House District": "LEGISDIST",
    "School Board District": "SCHOOLDIST",
}

MIN_PASSWORD_LENGTH = 10
# Runs when the username doesn't exist, so response time doesn't reveal which
# usernames are valid.
_DUMMY_HASH = bcrypt.hashpw(b"not-a-real-password", bcrypt.gensalt(rounds=12, prefix=b"2a"))


def hash_password(password: str) -> str:
    return bcrypt.hashpw(password.encode(), bcrypt.gensalt(rounds=12, prefix=b"2a")).decode()


def check_password(password: str, password_hash: str | None) -> bool:
    if not password_hash:
        bcrypt.checkpw(password.encode(), _DUMMY_HASH)
        return False
    try:
        return bcrypt.checkpw(password.encode(), password_hash.encode())
    except ValueError:  # malformed hash in the table
        return False


def password_problem(password: str, username: str = "") -> str | None:
    """Reason a new password is unacceptable, or None."""
    if len(password) < MIN_PASSWORD_LENGTH:
        return f"Password must be at least {MIN_PASSWORD_LENGTH} characters."
    if username and password.lower() == username.lower():
        return "Password can't be the same as the username."
    return None


def _b64(data: bytes) -> str:
    return base64.urlsafe_b64encode(data).rstrip(b"=").decode()


def _unb64(s: str) -> bytes:
    return base64.urlsafe_b64decode(s + "=" * (-len(s) % 4))


def password_fingerprint(password_hash: str) -> str:
    return hashlib.sha256(password_hash.encode()).hexdigest()[:16]


def make_token(secret: str, user_id: int, password_hash: str, ttl_seconds: int, now: float | None = None) -> str:
    payload = {"uid": user_id, "pwv": password_fingerprint(password_hash),
               "exp": int((now or time.time()) + ttl_seconds)}
    body = _b64(json.dumps(payload, separators=(",", ":")).encode())
    sig = _b64(hmac.new(secret.encode(), body.encode(), hashlib.sha256).digest())
    return f"{body}.{sig}"


def read_token(secret: str, token: str | None, now: float | None = None) -> dict | None:
    """Payload if the token is authentic and unexpired, else None."""
    if not token or token.count(".") != 1:
        return None
    body, sig = token.split(".")
    expected = _b64(hmac.new(secret.encode(), body.encode(), hashlib.sha256).digest())
    if not hmac.compare_digest(sig, expected):
        return None
    try:
        payload = json.loads(_unb64(body))
    except (ValueError, json.JSONDecodeError):
        return None
    if not isinstance(payload, dict) or payload.get("exp", 0) < (now or time.time()):
        return None
    return payload


def new_secret() -> str:
    return secrets.token_urlsafe(32)


class LoginLimiter:
    """At most `limit` failed logins per key (username / IP) per `window` seconds."""

    def __init__(self, limit: int = 8, window: float = 15 * 60):
        self.limit, self.window = limit, window
        self._fails: dict[str, deque[float]] = defaultdict(deque)

    def _prune(self, key: str, now: float) -> deque[float]:
        q = self._fails[key]
        while q and q[0] < now - self.window:
            q.popleft()
        return q

    def blocked(self, *keys: str, now: float | None = None) -> bool:
        t = now or time.time()
        return any(len(self._prune(k, t)) >= self.limit for k in keys)

    def fail(self, *keys: str, now: float | None = None) -> None:
        t = now or time.time()
        for k in keys:
            self._prune(k, t).append(t)

    def reset(self, *keys: str) -> None:
        for k in keys:
            self._fails.pop(k, None)
