# Load independent-expenditure (outside group) data into the app database.
#
# Inputs (kentucky-political-data repo, FUNDRAISING/processing-scripts/claude_scrape/):
#   ie_committees.csv, ie_committee_contributions.csv, ie_committee_expenditures.csv
#       <- scrape_kref_ie_committees.R + process_kref_ie_committees.R
#   ie_2022_2026.csv  (IE reports: which candidate a group supported / opposed)
#       <- scrape_kref_ie.R + process_kref_ie.R
#
# Replaces the rows of four tables (one transaction; grants are kept):
#   ie_committees           one row per group (committee_key, totals)
#   ie_committee_contrib    money raised by the groups
#   ie_committee_expend     money spent by the groups
#   ie_expenditures         IE reports, with committee_key added
#
# Usage:
#   Rscript data-raw/load_kref_ie.R          # DRY RUN: summary only
#   Rscript data-raw/load_kref_ie.R --write  # (re)create the tables
# Connection: kpd_connect() in data-raw/_live_db.R (desktop keyring + tunnel,
# or the server's local socket).

suppressMessages({
  library(DBI); library(RPostgres); library(dplyr); library(readr)
})

write_table <- "--write" %in% commandArgs(trailingOnly = TRUE)
SRC_DIR <- Sys.getenv(
  "KPD_KREF_DIR",
  "F:/robert_kahne/kentucky-political-data/FUNDRAISING/processing-scripts/claude_scrape"
)
src <- function(f) file.path(SRC_DIR, f)
# Normalized group key; case and punctuation variants already collapse.
# ALIASES fixes misspellings that don't ("Coaltion"). Add entries as they show up.
ALIASES <- c(COMMONWEALTHCONSERVATIVECOALTION = "COMMONWEALTHCONSERVATIVECOALITION")
committee_key <- function(x) {
  k <- gsub("[^A-Z0-9]", "", toupper(x))
  ifelse(k %in% names(ALIASES), ALIASES[k], k)
}

committees <- read_csv(src("ie_committees.csv"), show_col_types = FALSE)
contrib <- read_csv(src("ie_committee_contributions.csv"), show_col_types = FALSE,
                    col_types = cols(.default = "c", amount = "d", receipt_date = "D", contributor_is_org = "l"))
expend <- read_csv(src("ie_committee_expenditures.csv"), show_col_types = FALSE,
                   col_types = cols(.default = "c", amount = "d", disbursement_date = "D", is_independent_expenditure = "l"))
ie <- read_csv(src("ie_2022_2026.csv"), show_col_types = FALSE) %>%
  transmute(committee = from_name, committee_key = committee_key(from_name), paid_to = to_whom_made,
            candidate_name, support_oppose, office, election_date = as.Date(election_date),
            expenditure_date = as.Date(expenditure_date), amount = as.numeric(amount))

# IE filers missing from the committee list (no KREF receipts or spending reports,
# e.g. national groups) still get a row so every IE links to a group page.
missing <- ie %>% filter(!committee_key %in% committees$committee_key) %>%
  group_by(committee_key) %>% summarize(committee = first(committee), .groups = "drop") %>%
  mutate(committee_type = "Other committee", raised = 0, spent = 0, contributions = 0L, expenditures = 0L)
committees <- bind_rows(committees, missing) %>%
  left_join(ie %>% group_by(committee_key) %>%
              summarize(ie_support = sum(amount[support_oppose == "Supported"], na.rm = TRUE),
                        ie_oppose = sum(amount[support_oppose == "Opposed"], na.rm = TRUE)),
            by = "committee_key") %>%
  mutate(across(c(ie_support, ie_oppose), ~ coalesce(.x, 0)))

stopifnot(!anyDuplicated(committees$committee_key))
cat(sprintf("Groups: %d (%d added from IE reports only)\nContributions: %s rows / $%s\nExpenditures: %s rows / $%s\nIE reports: %s rows / $%s\n",
            nrow(committees), nrow(missing),
            format(nrow(contrib), big.mark = ","), format(round(sum(contrib$amount, na.rm = TRUE)), big.mark = ","),
            format(nrow(expend), big.mark = ","), format(round(sum(expend$amount, na.rm = TRUE)), big.mark = ","),
            format(nrow(ie), big.mark = ","), format(round(sum(ie$amount, na.rm = TRUE)), big.mark = ",")))
print(committees %>% arrange(desc(raised + spent)) %>% select(committee, committee_type, raised, spent, ie_support, ie_oppose) %>% head(15),
      width = 200)

if (!write_table) {
  cat("\nDRY RUN -- nothing written. Re-run with --write to load.\n")
  quit(save = "no")
}

source(file.path("data-raw", "_live_db.R"))
con <- kpd_connect(write = TRUE)  # refuses the retired PG13 server

tables <- list(ie_committees = committees, ie_committee_contrib = select(contrib, -any_of("source_file")),
               ie_committee_expend = select(expend, -any_of("source_file")), ie_expenditures = ie)
# Unattended runs: a scrape that lost files must not wipe data. Override with KPD_ALLOW_SHRINK=1.
for (t in names(tables)) {
  now_n <- if (dbExistsTable(con, t)) dbGetQuery(con, sprintf("SELECT count(*)::float8 AS n FROM %s", t))$n else 0
  if (Sys.getenv("KPD_ALLOW_SHRINK") != "1" && nrow(tables[[t]]) < 0.95 * now_n)
    stop(sprintf("%s: new data has %d rows vs %d loaded. Refusing; set KPD_ALLOW_SHRINK=1 if that's expected.",
                 t, nrow(tables[[t]]), as.integer(now_n)))
}
# DELETE + INSERT keeps each table, its owner and its grants (overwrite = TRUE
# used to drop the grants), and needs no CREATE privilege.
dbWithTransaction(con, {
  for (t in names(tables)) {
    dbExecute(con, sprintf("DELETE FROM %s", t))
    dbAppendTable(con, t, as.data.frame(tables[[t]]))
  }
})
ensure_index(con, "ie_committee_contrib_committee_key_idx", "CREATE INDEX ie_committee_contrib_committee_key_idx ON ie_committee_contrib (committee_key)")
ensure_index(con, "ie_committee_expend_committee_key_idx", "CREATE INDEX ie_committee_expend_committee_key_idx ON ie_committee_expend (committee_key)")
ensure_index(con, "ie_expenditures_committee_key_idx", "CREATE INDEX ie_expenditures_committee_key_idx ON ie_expenditures (committee_key)")
cat("\nLoaded", paste(names(tables), collapse = ", "), "\n")
