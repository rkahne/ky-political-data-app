# Apply data-raw/auth_schema.sql (accounts + access control for the web app).
#
# Usage:
#   Rscript data-raw/apply_auth_schema.R            # DRY RUN: show current state
#   Rscript data-raw/apply_auth_schema.R --write    # apply (as the table owner)
#
# --write needs the owner role: KPD_DB_KEYRING (default "kypolitics_db_owner").
# Requires the SSH tunnel to the LIVE primary (kypol-pg17) on 127.0.0.1:5433.

suppressMessages(library(DBI))

write_db <- "--write" %in% commandArgs(trailingOnly = TRUE)
svc <- if (write_db) Sys.getenv("KPD_DB_KEYRING", "kypolitics_db_owner") else "kypolitics_db"
u <- keyring::key_list(svc)$username[1]
con <- dbConnect(RPostgres::Postgres(), dbname = "kypolitics", host = "127.0.0.1", port = 5433,
                 user = u, password = keyring::key_get(svc, username = u))
on.exit(dbDisconnect(con), add = TRUE)
source(file.path("data-raw", "_live_db.R")); assert_live_db(con)  # refuse the retired PG13 server

state <- function() {
  have <- dbGetQuery(con, "SELECT table_name FROM information_schema.tables
                           WHERE table_name IN ('app_users','user_permissions','user_features',
                                                  'user_tracked_bills','user_starred_races')")$table_name
  cat("Tables present:", paste(sort(have), collapse = ", "), "\n")
  if ("app_users" %in% have)
    print(dbGetQuery(con, "SELECT count(*) AS users, count(*) FILTER (WHERE is_admin) AS admins FROM app_users"))
  if ("user_features" %in% have)
    print(dbGetQuery(con, "SELECT feature, count(*) AS users FROM user_features GROUP BY 1 ORDER BY 1"))
  print(dbGetQuery(con, "SELECT has_table_privilege('kypolitics_dev', 'app_users', 'INSERT') AS api_can_write_users,
                          (SELECT count(*) FROM app_users u WHERE NOT is_admin AND NOT EXISTS
                             (SELECT 1 FROM user_features f WHERE f.user_id = u.id)) AS free_users"))
}
state()

if (!write_db) {
  cat("\nDRY RUN -- nothing changed. Re-run with --write (as the table owner) to apply.\n")
  quit(save = "no")
}

sql <- paste(readLines(file.path("data-raw", "auth_schema.sql")), collapse = "\n")
dbWithTransaction(con, {
  # Split on statement terminators; the file has no semicolons inside strings.
  for (stmt in trimws(strsplit(gsub("--[^\n]*", "", sql), ";")[[1]])) {
    if (nzchar(stmt)) dbExecute(con, stmt)
  }
})
cat("\nApplied.\n")
state()
