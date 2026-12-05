# Restore former members to `legislative_legislators`.
#
# The table should hold every legislator since 2017 (with ga_17 ... ga_26
# session flags), but the 2026 roster refresh replaced it with only the 138
# current members, so votes / sponsorships by former members no longer match a
# name (e.g. only 41 of 138 voters matched in 2017).
#
# The last full roster is LEGISLATION/legislators_01082025.csv in the
# kentucky-political-data repo (268 members, flags through ga_25). Its ids and
# names agree exactly with the current table for the 137 members in both.
# This script INSERTS the members missing from the table (ga_26 = FALSE). It
# never updates or deletes existing rows, and a re-run inserts nothing.
#
# Usage:
#   Rscript data-raw/restore_former_legislators.R          # DRY RUN: show what would be added
#   Rscript data-raw/restore_former_legislators.R --write  # insert them
#
# The table is owned by `robert`; the app roles can't write it. Store that
# role's password in keyring and point the script at it:
#   keyring::key_set("kypolitics_db_owner", username = "robert")
#   KPD_DB_KEYRING=kypolitics_db_owner Rscript data-raw/restore_former_legislators.R --write
#
# Requires the dev SSH tunnel (Postgres on 127.0.0.1:5433).
#
# To keep this from recurring: make_new_legislators.R (kentucky-political-data)
# should start from the full roster and APPEND the new session, not from a
# current-members-only file.

suppressMessages({
  library(DBI); library(RPostgres); library(dplyr); library(readr)
})

write_table <- "--write" %in% commandArgs(trailingOnly = TRUE)

SRC <- Sys.getenv(
  "KY_FULL_ROSTER_CSV",
  "F:/robert_kahne/kentucky-political-data/LEGISLATION/legislators_01082025.csv"
)
svc <- Sys.getenv("KPD_DB_KEYRING", "kypolitics_db")

# ---- connect -----------------------------------------------------------------
u  <- keyring::key_list(svc)$username[1]
pw <- keyring::key_get(svc, username = u)
con <- dbConnect(Postgres(), dbname = "kypolitics",
                 host = "127.0.0.1", port = 5433, user = u, password = pw)
on.exit(dbDisconnect(con), add = TRUE)
source(file.path("data-raw", "_live_db.R")); assert_live_db(con)  # refuse the retired PG13 server

# ---- build the rows to add ---------------------------------------------------
roster  <- read_csv(SRC, show_col_types = FALSE)
current <- dbGetQuery(con, "SELECT * FROM legislative_legislators")
cols    <- names(current)

# Same person must have the same id in both sources
both <- inner_join(roster, current, by = "legislator_id", suffix = c("_file", "_db"))
mismatch <- filter(both, name_file != name_db | full_name_file != full_name_db)
if (nrow(mismatch)) {
  print(select(mismatch, legislator_id, name_file, name_db))
  stop("Roster file and table disagree on who some ids are; not restoring.")
}

former <- roster %>%
  anti_join(current, by = "legislator_id") %>%
  mutate(ga_25 = as.logical(ga_25), ga_26 = FALSE)
missing_cols <- setdiff(cols, names(former))
if (length(missing_cols)) stop("Roster file lacks columns: ", paste(missing_cols, collapse = ", "))
former <- former %>%
  select(all_of(cols)) %>%
  mutate(across(any_of(paste0("ga_", 17:24)), as.double))

# ---- report ------------------------------------------------------------------
cat("Table now:", nrow(current), "members | roster file:", nrow(roster),
    "| former members to add:", nrow(former), "\n\n")
print(former %>% count(chamber, party))

ids_after <- c(current$legislator_id, former$legislator_id)
cov <- dbGetQuery(con, "SELECT session, legislator_id FROM legislative_votes
                        WHERE legislator_id IS NOT NULL GROUP BY 1, 2") %>%
  group_by(session) %>%
  summarize(voters = n(),
            named_now = sum(legislator_id %in% current$legislator_id),
            named_after = sum(legislator_id %in% ids_after))
cat("\nVoters with a name, per session:\n"); print(cov)

# ---- write -------------------------------------------------------------------
if (write_table) {
  if (nrow(former) == 0) {
    cat("\nNothing to add.\n")
  } else {
    ok <- dbGetQuery(con, "SELECT has_table_privilege('legislative_legislators', 'INSERT') AS ok")$ok
    if (!isTRUE(ok)) stop("Role '", u, "' cannot INSERT into legislative_legislators; ",
                          "use the table owner (see header).")
    dbWithTransaction(con, dbAppendTable(con, "legislative_legislators", as.data.frame(former)))
    n <- as.numeric(dbGetQuery(con, "SELECT count(*) AS n FROM legislative_legislators")$n)  # bigint -> printable
    cat("\nInserted", nrow(former), "former members; table now has", n, "rows.\n")
  }
} else {
  cat("\nDRY RUN -- nothing written. Re-run with --write (as the table owner) to insert.\n")
}
