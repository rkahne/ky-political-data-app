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
