# Guard used by every data-raw script that connects to the database.
#
# The SSH tunnel on 127.0.0.1:5433 can point at either server, and both answer
# to the same logins:
#   - LIVE:    kypol-pg17 (68.183.30.165), PostgreSQL 17, since 2026-07-13
#   - RETIRED: 157.245.254.28, PostgreSQL 13, frozen at 2026-07-12
# In Dec 2026 a week of loads went to the retired server by mistake. Through a
# tunnel both look like 127.0.0.1, so the server version is what tells them apart.
#
# If the live server is upgraded again, change LIVE_PG_MAJOR here (one place).

LIVE_PG_MAJOR <- "17"

is_live_version <- function(ver) startsWith(ver, paste0(LIVE_PG_MAJOR, "."))

assert_live_db <- function(con) {
  ver <- DBI::dbGetQuery(con, "SHOW server_version")[[1]]
  if (!is_live_version(ver)) {
    stop("Connected to PostgreSQL ", ver, ", not the live PostgreSQL ", LIVE_PG_MAJOR,
         " primary.\nThe SSH tunnel probably points at the retired server (157.245.254.28). Reopen it with:\n",
         "  ssh -L 127.0.0.1:5433:127.0.0.1:5432 -i ~/.ssh/home_desktop_25 root@68.183.30.165 -N",
         call. = FALSE)
  }
  message("Connected to the live primary (PostgreSQL ", ver, ").")
  invisible(ver)
}

# Connect to the live database, from a desktop or on the server itself.
#   * Desktop: SSH tunnel on 127.0.0.1:5433 + an R keyring entry. Read-only work
#     uses "kypolitics_db"; write = TRUE uses KPD_DB_KEYRING (default the owner).
#   * Server (the pipeline jobs): set KPD_DB_SOCKET=/var/run/postgresql and the
#     job connects over the local socket with peer auth as the OS user (or
#     KPD_DB_USER): no password, no tunnel.
kpd_connect <- function(write = FALSE) {
  sock <- Sys.getenv("KPD_DB_SOCKET")
  con <- if (nzchar(sock)) {
    DBI::dbConnect(RPostgres::Postgres(), dbname = Sys.getenv("KPD_DB_NAME", "kypolitics"), host = sock,
                   user = Sys.getenv("KPD_DB_USER", Sys.info()[["user"]]))
  } else {
    svc <- if (write) Sys.getenv("KPD_DB_KEYRING", "kypolitics_db_owner") else "kypolitics_db"
    u <- keyring::key_list(svc)$username[1]
    DBI::dbConnect(RPostgres::Postgres(), dbname = "kypolitics", host = "127.0.0.1", port = 5433,
                   user = u, password = keyring::key_get(svc, username = u))
  }
  assert_live_db(con)
  con
}

# Replace a table's rows in one transaction. Unlike dbWriteTable(overwrite =
# TRUE), this keeps the table, its owner and its grants, and needs no CREATE
# privilege on the schema (PostgreSQL 15+ revokes that from ordinary roles).
# Creates the table only if it doesn't exist yet.
replace_rows <- function(con, table, df) {
  df <- as.data.frame(df)
  if (DBI::dbExistsTable(con, table)) {
    DBI::dbWithTransaction(con, {
      DBI::dbExecute(con, sprintf('DELETE FROM "%s"', table))
      DBI::dbAppendTable(con, table, df)
    })
  } else {
    DBI::dbWriteTable(con, table, df, row.names = FALSE)
  }
  invisible(nrow(df))
}

# CREATE INDEX IF NOT EXISTS still requires CREATE on the schema even when the
# index already exists, so only issue it when the index is actually missing.
ensure_index <- function(con, index_name, create_sql) {
  have <- DBI::dbGetQuery(con, "SELECT 1 FROM pg_indexes WHERE indexname = $1", params = list(index_name))
  if (!nrow(have)) DBI::dbExecute(con, create_sql)
  invisible(nrow(have) == 0)
}
