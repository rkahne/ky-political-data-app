library(httr)
library(jsonlite)
library(readr)
library(glue)
library(fs)

# ── Configuration ──────────────────────────────────────────────────────────────

BASE_URL <- "https://secure.kentucky.gov/kref/publicsearch"

DATE_START          <- as.Date("2022-11-01")
DATE_END            <- Sys.Date() + 730  # rolling: future elections already take filings
REFRESH_WINDOW_DAYS <- 90
REQUEST_DELAY       <- 1.5

# ── RAW directory (anchored to script location) ────────────────────────────────

script_dir <- Sys.getenv("KPD_KREF_DIR", "F:/robert_kahne/kentucky-political-data/FUNDRAISING/processing-scripts/claude_scrape")
RAW_DIR <- file.path(script_dir, "RAW")
dir_create(RAW_DIR)
message(glue("RAW directory: {RAW_DIR}"))

# ── Helpers ────────────────────────────────────────────────────────────────────

safe_get_json <- function(url, query = list()) {
  Sys.sleep(REQUEST_DELAY)
  resp <- GET(url, query = query)
  if (status_code(resp) != 200) {
    warning(glue("HTTP {status_code(resp)} for {url}"))
    return(NULL)
  }
  content(resp, as = "text", encoding = "UTF-8") |> fromJSON()
}

download_csv <- function(url, query, dest_file, election_date_str = NULL) {
  if (file_exists(dest_file)) {
    stale <- tryCatch({
      if (!is.null(election_date_str)) {
        election_dt <- as.Date(election_date_str, format = "%m/%d/%Y")
        if (!is.na(election_dt)) abs(as.numeric(Sys.Date() - election_dt)) <= REFRESH_WINDOW_DAYS
        else FALSE
      } else FALSE
    }, error = function(e) FALSE)
    if (!isTRUE(stale)) {
      message(glue("  Skipping (already exists): {path_file(dest_file)}"))
      return(invisible(NULL))
    }
    message(glue("  Refreshing (election within {REFRESH_WINDOW_DAYS}d window): {path_file(dest_file)}"))
  }
  Sys.sleep(REQUEST_DELAY)
  resp <- GET(url, query = query)
  if (status_code(resp) != 200) {
    warning(glue("  HTTP {status_code(resp)} for {path_file(dest_file)}"))
    return(invisible(NULL))
  }
  raw_text <- content(resp, as = "text", encoding = "UTF-8")
  lines <- strsplit(raw_text, "\n")[[1]]
  if (length(lines) <= 1) {
    message(glue("  No data: {path_file(dest_file)}"))
    return(invisible(NULL))
  }
  write_file(raw_text, dest_file)
  message(glue("  Saved: {path_file(dest_file)} ({length(lines) - 1} rows)"))
}

# ── Step 1: Get all IE election dates ──────────────────────────────────────────

message("=== KREF Independent Expenditure Scraper ===")
message(glue("Date range: {DATE_START} to {DATE_END}"))
message("")

message("Fetching IE election dates...")
all_dates <- safe_get_json(glue("{BASE_URL}/GetAllIEElectionDates"))

if (is.null(all_dates) || length(all_dates) == 0) {
  stop("Failed to retrieve IE election dates from KREF API")
}

parsed_dates <- as.Date(all_dates, format = "%m/%d/%Y")
in_range     <- parsed_dates >= DATE_START & parsed_dates <= DATE_END
target_dates <- unique(all_dates[in_range])

message(glue("Found {length(target_dates)} IE election dates in range:"))
for (d in target_dates) message(glue("  {d}"))
message("")

# ── Step 2: Download one CSV per election date ─────────────────────────────────

for (date_str in target_dates) {
  message(glue("Downloading IE data for: {date_str}"))
  date_clean <- gsub("/", "-", date_str)
  dest_file  <- file.path(RAW_DIR, glue("ie_{date_clean}.csv"))
  date_param <- paste0(date_str, " 00:00:00")

  download_csv(
    glue("{BASE_URL}/IndependentExpenditureSearch/ExportIndependentExpenditures"),
    query = list(
      ElectionDate        = date_param,
      MinimalElectionDate = "01/01/0001 00:00:00",
      MaximalElectionDate = "01/01/0001 00:00:00"
    ),
    dest_file,
    election_date_str = date_str
  )
}

# ── Summary ────────────────────────────────────────────────────────────────────

ie_files <- dir_ls(RAW_DIR, regexp = "/ie_[0-9]+-[0-9]+-[0-9]+[.]csv$")  # only IE exports, not iecomm_* files
message("")
message("=== Download Complete ===")
message(glue("IE files: {length(ie_files)}"))
message("Run process_kref_ie.R to clean and consolidate.")
