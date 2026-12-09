# Scrape fundraising and spending by independent-expenditure groups from KREF.
#
# Complements scrape_kref.R (candidate committees, by election/office) and
# scrape_kref_ie.R (IE reports: who supported/opposed which candidate).
# Outside groups are not tied to an office, so they are pulled by date range
# and by committee name instead:
#
#   1. Contributions TO every "Independent Expenditure-Only Committee"
#      (KREF OrganizationType = UnauthorizedCampaignCommittee), one CSV per month.
#   2. Contributions to the other groups that filed IE reports (state PACs,
#      issue committees, ...), by organization name.
#   3. Expenditures FROM every group in 1 and 2, by organization name.
#
# Output: RAW/iecomm_contrib_<yyyy-mm>.csv, RAW/iecomm_contrib_name_<slug>.csv,
#         RAW/iecomm_expend_<slug>.csv. Months / groups with activity in the last
#         REFRESH_WINDOW_DAYS are re-downloaded; older files are kept.
# Then run process_kref_ie_committees.R.
#
# Run from the repo root (after scrape_kref_ie.R + process_kref_ie.R, whose
# ie_2022_2026.csv supplies the IE filers for step 2):
#   Rscript FUNDRAISING/processing-scripts/claude_scrape/scrape_kref_ie_committees.R

library(httr)
library(readr)
library(dplyr)
library(glue)
library(fs)
library(lubridate)

BASE_URL <- "https://secure.kentucky.gov/kref/publicsearch"
DATE_START <- as.Date("2022-11-01")
DATE_END <- Sys.Date()
REQUEST_DELAY <- 1.5
REFRESH_WINDOW_DAYS <- 90

script_dir <- Sys.getenv("KPD_KREF_DIR", "F:/robert_kahne/kentucky-political-data/FUNDRAISING/processing-scripts/claude_scrape")
RAW_DIR <- file.path(script_dir, "RAW")
dir_create(RAW_DIR)

slug <- function(x) gsub("^_|_$", "", gsub("[^a-z0-9]+", "_", tolower(x)))

# Download a CSV export; returns the path if the file has data rows.
fetch_csv <- function(endpoint, query, dest, refresh = FALSE) {
  if (file_exists(dest) && !refresh) return(dest)
  Sys.sleep(REQUEST_DELAY)
  resp <- tryCatch(GET(glue("{BASE_URL}/{endpoint}"), query = query, timeout(300)),
                   error = function(e) { warning(conditionMessage(e)); NULL })
  if (is.null(resp) || status_code(resp) != 200) {
    warning(glue("HTTP {if (is.null(resp)) 'error' else status_code(resp)} for {path_file(dest)}"))
    return(if (file_exists(dest)) dest else NULL)
  }
  txt <- content(resp, as = "text", encoding = "UTF-8")
  n <- length(strsplit(txt, "\n")[[1]]) - 1
  if (n < 1) {
    message(glue("  no data: {path_file(dest)}"))
    return(NULL)
  }
  write_file(txt, dest)
  message(glue("  saved {path_file(dest)} ({n} rows)"))
  dest
}
recent <- function(d) as.numeric(Sys.Date() - d) <= REFRESH_WINDOW_DAYS

# ---- 1. Contributions to IE-only committees, by month ---------------------------
message("== Contributions to Independent Expenditure-Only Committees")
months <- seq(floor_date(DATE_START, "month"), floor_date(DATE_END, "month"), by = "month")
contrib_files <- c()
for (m in as.list(months)) {
  m_end <- min(ceiling_date(m, "month") - days(1), DATE_END)
  f <- fetch_csv("ExportContributors",
                 list(ContributionSearchType = "Organization",
                      OrganizationType = "UnauthorizedCampaignCommittee",
                      MinimalDate = format(m), MaximalDate = format(m_end)),
                 file.path(RAW_DIR, glue("iecomm_contrib_{format(m, '%Y-%m')}.csv")),
                 refresh = recent(m_end))
  contrib_files <- c(contrib_files, f)
}

read_names <- function(files, col) {
  unique(unlist(lapply(files, function(f) read_csv(f, col_types = cols(.default = "c"), show_col_types = FALSE)[[col]])))
}
ie_only <- sort(na.omit(read_names(contrib_files, "To Organization")))
message(glue("IE-only committees with contributions: {length(ie_only)}"))

# ---- 2. Other groups that filed IE reports -------------------------------------------
ie_file <- file.path(script_dir, "ie_2022_2026.csv")
ie_filers <- if (file_exists(ie_file)) sort(unique(read_csv(ie_file, show_col_types = FALSE)$from_name)) else character()
key <- function(x) gsub("[^A-Z0-9]", "", toupper(x))
other <- ie_filers[!key(ie_filers) %in% key(ie_only)]
message(glue("\n== Contributions to {length(other)} other IE filers (by name)"))
for (g in other) {
  fetch_csv("ExportContributors",
            list(ContributionSearchType = "Organization", OrganizationName = g,
                 MinimalDate = format(DATE_START), MaximalDate = format(DATE_END)),
            file.path(RAW_DIR, glue("iecomm_contrib_name_{slug(g)}.csv")), refresh = TRUE)
}

# ---- 3. Expenditures by every group ------------------------------------------------------
groups <- sort(unique(c(ie_only, ie_filers)))
message(glue("\n== Expenditures for {length(groups)} groups"))
for (g in groups) {
  fetch_csv("Export",
            list(FromOrganizationName = g, MinimalDate = format(DATE_START), MaximalDate = format(DATE_END)),
            file.path(RAW_DIR, glue("iecomm_expend_{slug(g)}.csv")), refresh = TRUE)
}

message("\nDone. Run process_kref_ie_committees.R next.")
