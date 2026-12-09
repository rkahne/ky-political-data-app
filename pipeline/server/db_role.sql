-- Database role for the scheduled data pulls (run as postgres; install.sh does this).
-- Connects over the local socket with peer auth as OS user "kpd_pipeline": no password.
-- Can replace rows in the tables the pipeline loads, and nothing else.

SELECT 'CREATE ROLE kpd_pipeline LOGIN'
WHERE NOT EXISTS (SELECT FROM pg_roles WHERE rolname = 'kpd_pipeline') \gexec

GRANT CONNECT ON DATABASE kypolitics TO kpd_pipeline;
\c kypolitics
GRANT USAGE ON SCHEMA public TO kpd_pipeline;

-- Legislature (pipeline/legislation/run_legislation.R)
GRANT SELECT ON legislative_legislators TO kpd_pipeline;
GRANT SELECT, INSERT, DELETE ON legislative_metadata, legislative_actions, legislative_sponsors,
  legislative_votes, legislative_update_day TO kpd_pipeline;

-- Campaign finance (data-raw/load_kref.R, data-raw/load_kref_ie.R)
GRANT SELECT, INSERT, DELETE ON fundraising_contrib, fundraising_expend, fundraising_office_lookup,
  ie_committees, ie_committee_contrib, ie_committee_expend, ie_expenditures TO kpd_pipeline;
GRANT MAINTAIN ON fundraising_contrib, fundraising_expend TO kpd_pipeline;  -- ANALYZE after loads
