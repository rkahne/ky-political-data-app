"""Postgres connection pool.

Production: set KPD_DATABASE_URL. Dev: leave it unset and open the SSH tunnel
(127.0.0.1:5433); the password is read from the same Windows Credential Manager
entry the R app uses (`keyring::key_set("kypolitics_db", username = ...)`).
"""

import sys
from contextlib import contextmanager
from urllib.parse import quote

from psycopg.rows import dict_row
from psycopg_pool import ConnectionPool

from .settings import settings


def _r_keyring_password(service: str, username: str) -> str:
    """Read a password stored by R's keyring package (wincred backend).

    R stores generic credentials under the target name ":<service>:<username>"
    with the password as raw UTF-8 bytes.
    """
    if sys.platform != "win32":
        raise RuntimeError("Set KPD_DATABASE_URL (keyring fallback is Windows-only)")
    import ctypes
    from ctypes import wintypes

    class CREDENTIAL(ctypes.Structure):
        _fields_ = [
            ("Flags", wintypes.DWORD), ("Type", wintypes.DWORD),
            ("TargetName", wintypes.LPWSTR), ("Comment", wintypes.LPWSTR),
            ("LastWritten", wintypes.FILETIME), ("CredentialBlobSize", wintypes.DWORD),
            ("CredentialBlob", ctypes.POINTER(ctypes.c_ubyte)), ("Persist", wintypes.DWORD),
            ("AttributeCount", wintypes.DWORD), ("Attributes", ctypes.c_void_p),
            ("TargetAlias", wintypes.LPWSTR), ("UserName", wintypes.LPWSTR),
        ]

    advapi32 = ctypes.WinDLL("advapi32", use_last_error=True)
    pcred = ctypes.POINTER(CREDENTIAL)()
    target = f":{service}:{username}"
    if not advapi32.CredReadW(target, 1, 0, ctypes.byref(pcred)):  # 1 = CRED_TYPE_GENERIC
        raise RuntimeError(f"No keyring entry {target!r}; set KPD_DATABASE_URL instead")
    try:
        blob = ctypes.string_at(pcred.contents.CredentialBlob, pcred.contents.CredentialBlobSize)
    finally:
        advapi32.CredFree(pcred)
    return blob.decode("utf-8")


def _conninfo() -> str:
    if settings.database_url:
        return settings.database_url
    pw = _r_keyring_password(settings.keyring_service, settings.keyring_user)
    return (f"postgresql://{quote(settings.keyring_user)}:{quote(pw, safe='')}"
            f"@{settings.db_host}:{settings.db_port}/{settings.db_name}")


pool: ConnectionPool | None = None


def open_pool() -> None:
    global pool
    pool = ConnectionPool(
        conninfo=_conninfo(), open=True, min_size=1, max_size=8,
        kwargs={"row_factory": dict_row, "autocommit": True},
    )


def close_pool() -> None:
    if pool is not None:
        pool.close()


@contextmanager
def cursor():
    assert pool is not None, "open_pool() not called"
    with pool.connection() as conn, conn.cursor() as cur:
        yield cur


def fetch_all(sql: str, params: dict | tuple | None = None) -> list[dict]:
    with cursor() as cur:
        cur.execute(sql, params)
        return cur.fetchall()


@contextmanager
def transaction():
    """Cursor whose statements commit together (or roll back on error)."""
    assert pool is not None, "open_pool() not called"
    with pool.connection() as conn:
        with conn.transaction(), conn.cursor() as cur:
            yield cur
