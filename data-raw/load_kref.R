# Load the processed KREF campaign-finance data into the app database.
#
# Inputs (kentucky-political-data repo), produced by
#   FUNDRAISING/processing-scripts/claude_scrape/scrape_kref.R      (download)
#   FUNDRAISING/processing-scripts/claude_scrape/process_kref_scraped.R  (clean)
# are all_contributions_2022_2026.csv and all_expenditures_2022_2026.csv.
#
# Replaces the rows of `fundraising_contrib` and `fundraising_expend` (DELETE +
# INSERT inside one transaction, so the tables, their grants and the running
# app are untouched until the commit). Columns are mapped to the existing table
# schema; extra CSV columns are dropped.
#
# Usage:
#   Rscript data-raw/load_kref.R          # DRY RUN: per-election before/after comparison
#   Rscript data-raw/load_kref.R --write  # replace the data
#
# The tables are owned by `robert`, so --write needs that role's keyring entry:
#   keyring::key_set("kypolitics_db_owner", username = "robert")
# (override with KPD_DB_KEYRING). Requires the SSH tunnel on 127.0.0.1:5433.

suppressMessages({
  library(DBI); library(RPostgres); library(dplyr); library(readr); library(lubridate)
})

write_table <- "--write" %in% commandArgs(trailingOnly = TRUE)

SRC_DIR <- Sys.getenv(
  "KPD_KREF_DIR",
  "F:/robert_kahne/kentucky-political-data/FUNDRAISING/processing-scripts/claude_scrape"
)
svc <- if (write_table) Sys.getenv("KPD_DB_KEYRING", "kypolitics_db_owner") else "kypolitics_db"

u  <- keyring::key_list(svc)$username[1]
con <- dbConnect(Postgres(), dbname = "kypolitics", host = "127.0.0.1", port = 5433,
                 user = u, password = keyring::key_get(svc, username = u))
on.exit(dbDisconnect(con), add = TRUE)
source(file.path("data-raw", "_live_db.R")); assert_live_db(con)  # refuse the retired PG13 server

# Processed CSV names -> table column names
RENAME <- c(address1 = "address_1", address2 = "address_2", inkind_description = "in_kind_description")

#' Read a processed CSV and coerce it to the table's column types.
prepare <- function(file, table) {
  cols <- dbGetQuery(con, "SELECT column_name, data_type FROM information_schema.columns
                           WHERE table_name = $1 ORDER BY ordinal_position", params = list(table))
  df <- read_csv(file.path(SRC_DIR, file), col_types = cols(.default = "c"), show_col_types = FALSE)
  df <- rename(df, any_of(RENAME))
  missing <- setdiff(cols$column_name, names(df))
  if (length(missing)) stop(file, " lacks table columns: ", paste(missing, collapse = ", "))
  cast <- function(x, type) switch(type,
    "date" = as.Date(parse_date_time(x, orders = c("ymd", "mdy HMS", "mdy HM", "mdy"), quiet = TRUE)),
    "double precision" = as.numeric(x),
    "boolean" = as.logical(toupper(x)),
    x)
  out <- as_tibble(setNames(lapply(seq_len(nrow(cols)), function(i) cast(df[[cols$column_name[i]]], cols$data_type[i])),
                            cols$column_name))
  # A value that was present but failed to parse would silently become NA
  for (i in seq_len(nrow(cols))) {
    lost <- sum(!is.na(df[[cols$column_name[i]]]) & is.na(out[[cols$column_name[i]]]))
    if (lost) warning(sprintf("%s.%s: %d values failed to parse as %s", table, cols$column_name[i], lost,
                              cols$data_type[i]), call. = FALSE)
  }
  out
}

contrib <- prepare("all_contributions_2022_2026.csv", "fundraising_contrib")
expend  <- prepare("all_expenditures_2022_2026.csv", "fundraising_expend")

# ---- compare with what's loaded now --------------------------------------------
summarise_by <- function(df, amount) df %>%
  group_by(election_date, election_type) %>%
  summarize(rows = n(), amount = round(sum(.data[[amount]], na.rm = TRUE)), .groups = "drop")

cmp <- function(new, table, amount) {
  old <- dbGetQuery(con, sprintf("SELECT election_date, election_type, count(*)::int AS rows,
                                  round(sum(%s))::float8 AS amount FROM %s GROUP BY 1, 2", amount, table))
  full_join(as_tibble(old), summarise_by(new, amount), by = c("election_date", "election_type"),
            suffix = c("_now", "_new")) %>%
    arrange(election_date, election_type)
}
options(width = 200, pillar.sigfig = 10)
cat("== fundraising_contrib: now vs new\n"); print(cmp(contrib, "fundraising_contrib", "amount"), n = Inf)
cat("\n== fundraising_expend: now vs new\n"); print(cmp(expend, "fundraising_expend", "disbursement_amount"), n = Inf)
source(file.path("R", "utils_office.R"))
cls <- classify_office(sort(unique(na.omit(contrib$office_sought))))
cat("\nOffice classification for the picker:\n"); print(count(cls, office_level, office), n = Inf)
cat(sprintf("\nTotals: contributions %s rows / $%s | expenditures %s rows / $%s\n",
            format(nrow(contrib), big.mark = ","), format(round(sum(contrib$amount, na.rm = TRUE)), big.mark = ","),
            format(nrow(expend), big.mark = ","), format(round(sum(expend$disbursement_amount, na.rm = TRUE)), big.mark = ",")))

stopifnot("no contribution rows" = nrow(contrib) > 0, "no expenditure rows" = nrow(expend) > 0,
          "contributions without a date" = !anyNA(contrib$election_date))

# ---- write -------------------------------------------------------------------------
if (!write_table) {
  cat("\nDRY RUN -- nothing written. Re-run with --write (as the table owner) to load.\n")
  quit(save = "no")
}

dbWithTransaction(con, {
  dbExecute(con, "DELETE FROM fundraising_contrib")
  dbExecute(con, "DELETE FROM fundraising_expend")
  dbAppendTable(con, "fundraising_contrib", as.data.frame(contrib))
  dbAppendTable(con, "fundraising_expend", as.data.frame(expend))
})
# Office-level grouping for the web app's office picker, classified by the same
# R/utils_office.R taxonomy as race_lookup (KREF office names have no district).
source(file.path("R", "utils_office.R"))
offices <- sort(unique(na.omit(c(contrib$office_sought, expend$office_sought))))
office_lookup <- bind_cols(tibble(office_sought = offices),
                           classify_office(offices) %>% select(office_level, office))
dbWriteTable(con, "fundraising_office_lookup", as.data.frame(office_lookup), overwrite = TRUE, row.names = FALSE)
dbExecute(con, "GRANT SELECT ON fundraising_office_lookup TO shiny_app, kypolitics_dev")
cat("Wrote fundraising_office_lookup (", nrow(office_lookup), "offices )\n")

# The app filters by election + office + candidate; without these every lookup scans the table.
dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_fundraising_contrib_sel ON fundraising_contrib (election_date, office_sought, candidate)")
dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_fundraising_expend_sel ON fundraising_expend (election_date, office_sought, candidate)")
dbExecute(con, "ANALYZE fundraising_contrib")
dbExecute(con, "ANALYZE fundraising_expend")
cat("\nLoaded", nrow(contrib), "contributions and", nrow(expend), "expenditures.\n")
