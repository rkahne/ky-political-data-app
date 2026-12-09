-- Accounts and access control for the web app's protected sections.
-- Safe to re-run. Apply as the table owner:
--   KPD_DB_KEYRING=kypolitics_db_owner Rscript data-raw/apply_auth_schema.R
--
-- app_users / user_permissions already exist (created for kpd_shiny, see
-- kpd_shiny/setup_auth_tables.sql) and are shared with it unchanged: the same
-- bcrypt hashes and district permissions work in both apps.

CREATE TABLE IF NOT EXISTS app_users (
    id SERIAL PRIMARY KEY,
    username VARCHAR(100) NOT NULL UNIQUE,
    password_hash VARCHAR(255) NOT NULL,
    is_admin BOOLEAN NOT NULL DEFAULT FALSE,
    created_at TIMESTAMP WITH TIME ZONE DEFAULT NOW()
);

-- Which districts a user may see. district_type is one of 'Council District',
-- 'Senate District', 'House District', 'School Board District'.
CREATE TABLE IF NOT EXISTS user_permissions (
    id SERIAL PRIMARY KEY,
    user_id INTEGER NOT NULL REFERENCES app_users(id) ON DELETE CASCADE,
    district_type VARCHAR(50) NOT NULL,
    district_number VARCHAR(10) NOT NULL,
    UNIQUE (user_id, district_type, district_number)
);

-- NEW: which protected pieces of the web app a user may open (feature keys are
-- defined in kpd-web repo: api/app/auth.py FEATURES). Admins implicitly have all of them.
CREATE TABLE IF NOT EXISTS user_features (
    user_id INTEGER NOT NULL REFERENCES app_users(id) ON DELETE CASCADE,
    feature VARCHAR(50) NOT NULL,
    PRIMARY KEY (user_id, feature)
);

-- First run only: existing kpd_shiny users keep what they can do today
-- (district elections + demographics). Skipped once any features exist.
INSERT INTO user_features (user_id, feature)
SELECT u.id, f.feature
FROM app_users u
CROSS JOIN (VALUES ('district_elections'), ('district_demographics')) AS f(feature)
WHERE NOT u.is_admin
  AND NOT EXISTS (SELECT 1 FROM user_features)
ON CONFLICT DO NOTHING;

-- The web API manages accounts from its admin page, so its role needs write
-- access to these three tables (and nothing else). Dev uses kypolitics_dev;
-- grant the same to the production API role when it is deployed.
GRANT SELECT, INSERT, UPDATE, DELETE ON app_users, user_permissions, user_features TO kypolitics_dev;
GRANT USAGE, SELECT ON SEQUENCE app_users_id_seq, user_permissions_id_seq TO kypolitics_dev;

-- Free-tier personal lists (any signed-in user; kpd-web api/app/routers/me.py).
-- Bills a user tracks, per session year (bill_num as in legislative_metadata, e.g. 'hb15').
CREATE TABLE IF NOT EXISTS user_tracked_bills (
    user_id INTEGER NOT NULL REFERENCES app_users(id) ON DELETE CASCADE,
    year INTEGER NOT NULL,
    bill_num VARCHAR(20) NOT NULL,
    created_at TIMESTAMP WITH TIME ZONE NOT NULL DEFAULT NOW(),
    PRIMARY KEY (user_id, year, bill_num)
);

-- Races a user starred in the Elections picker. Identity is race + primary party
-- + county split (counties, comma-joined; '' when the race isn't split), so a star
-- carries over to every year that race appears. year/election = where it was
-- starred, for the Account page link.
CREATE TABLE IF NOT EXISTS user_starred_races (
    id SERIAL PRIMARY KEY,
    user_id INTEGER NOT NULL REFERENCES app_users(id) ON DELETE CASCADE,
    race TEXT NOT NULL,
    party VARCHAR(20) NOT NULL DEFAULT '',
    counties TEXT NOT NULL DEFAULT '',
    label TEXT NOT NULL,
    year INTEGER NOT NULL,
    election VARCHAR(20) NOT NULL,
    created_at TIMESTAMP WITH TIME ZONE NOT NULL DEFAULT NOW(),
    UNIQUE (user_id, race, party, counties)
);

GRANT SELECT, INSERT, UPDATE, DELETE ON user_tracked_bills, user_starred_races TO kypolitics_dev;
GRANT USAGE, SELECT ON SEQUENCE user_starred_races_id_seq TO kypolitics_dev;
-- Production API role (deploy/db_role.sql in kpd-web)
GRANT SELECT, INSERT, UPDATE, DELETE ON user_tracked_bills, user_starred_races TO kpdweb;
GRANT USAGE, SELECT ON SEQUENCE user_starred_races_id_seq TO kpdweb;
