"""Manage app accounts from the command line (shared with kpd_shiny).

Run from web/api with the SSH tunnel to the live server open:
    .venv/Scripts/python manage_users.py list
    .venv/Scripts/python manage_users.py set-password <username>
    .venv/Scripts/python manage_users.py create-admin <username>

Passwords are typed at a hidden prompt (never on the command line, so they stay
out of shell history) and stored as bcrypt hashes that both apps accept.
Everything else (sections, districts) is easier in the web app's Admin page.
"""

import getpass
import sys

from app import auth, db


def prompt_password(username: str) -> str:
    while True:
        pw = getpass.getpass(f"New password for {username}: ")
        if problem := auth.password_problem(pw, username):
            print(problem)
            continue
        if getpass.getpass("Repeat it: ") != pw:
            print("Those didn't match; try again.")
            continue
        return pw


def main(argv: list[str]) -> int:
    if not argv or argv[0] not in ("list", "set-password", "create-admin") or (argv[0] != "list" and len(argv) != 2):
        print(__doc__)
        return 2
    db.open_pool()
    try:
        version = db.fetch_all("SHOW server_version")[0]["server_version"]
        if not version.startswith("17."):
            print(f"Connected to PostgreSQL {version}, not the live PG17 server. Check the SSH tunnel.")
            return 1
        cmd = argv[0]
        if cmd == "list":
            for r in db.fetch_all("SELECT username, is_admin FROM app_users ORDER BY is_admin DESC, lower(username)"):
                print(f"{'ADMIN' if r['is_admin'] else 'user '}  {r['username']}")
            return 0
        username = argv[1]
        rows = db.fetch_all("SELECT id FROM app_users WHERE lower(username) = lower(%s)", (username,))
        if cmd == "set-password":
            if not rows:
                print(f"No user named '{username}'. Run `manage_users.py list`.")
                return 1
            pw = prompt_password(username)
            with db.transaction() as cur:
                cur.execute("UPDATE app_users SET password_hash = %s WHERE id = %s", (auth.hash_password(pw), rows[0]["id"]))
            print(f"Password updated for {username}. Any existing sessions for that account are signed out.")
            return 0
        if rows:
            print(f"'{username}' already exists; use set-password.")
            return 1
        pw = prompt_password(username)
        with db.transaction() as cur:
            cur.execute("INSERT INTO app_users (username, password_hash, is_admin) VALUES (%s, %s, TRUE)",
                        (username, auth.hash_password(pw)))
        print(f"Created admin '{username}'.")
        return 0
    finally:
        db.close_pool()


if __name__ == "__main__":
    sys.exit(main(sys.argv[1:]))
