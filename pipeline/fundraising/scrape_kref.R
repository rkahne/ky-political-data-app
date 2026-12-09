library(httr)
library(jsonlite)
library(readr)
library(glue)
library(fs)
library(tibble)

# ── Configuration ──────────────────────────────────────────────────────────────

BASE_URL <- "https://secure.kentucky.gov/kref/publicsearch"

# Date range: November 2022 through two years from today
DATE_START <- as.Date("2022-11-01")
DATE_END   <- Sys.Date() + 730  # rolling: future elections already take filings

# Output directory for raw CSVs — resolved in priority order
script_dir <- Sys.getenv("KPD_KREF_DIR", "F:/robert_kahne/kentucky-political-data/FUNDRAISING/processing-scripts/claude_scrape")
RAW_DIR <- file.path(script_dir, "RAW")
dir_create(RAW_DIR)
message(glue("RAW directory: {RAW_DIR}"))

# Polite delay between requests (seconds)
REQUEST_DELAY <- 1.5

# Re-download files for elections within this many days of today (catches late filers)
REFRESH_WINDOW_DAYS <- 90

# ── Helper Functions ───────────────────────────────────────────────────────────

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
    # Re-download if the election is within the refresh window — new reports may have been filed
    stale <- if (!is.null(election_date_str)) {
      election_dt <- as.Date(election_date_str, format = "%m/%d/%Y")
      abs(as.numeric(Sys.Date() - election_dt)) <= REFRESH_WINDOW_DAYS
    } else {
      FALSE
    }
    if (!stale) {
      message(glue("  Skipping (already exists): {path_file(dest_file)}"))
      return(invisible(NULL))
    }
    message(glue("  Refreshing (election within {REFRESH_WINDOW_DAYS}d window): {path_file(dest_file)}"))
  }
  Sys.sleep(REQUEST_DELAY)
  resp <- GET(url, query = query)
  if (status_code(resp) != 200) {
    warning(glue("  HTTP {status_code(resp)} downloading {path_file(dest_file)}"))
    return(invisible(NULL))
  }
  raw_text <- content(resp, as = "text", encoding = "UTF-8")
  # Only save if there's actual data (not just headers or empty)
  lines <- strsplit(raw_text, "\n")[[1]]
  if (length(lines) <= 1) {
    message(glue("  No data for: {path_file(dest_file)}"))
    return(invisible(NULL))
  }
  write_file(raw_text, dest_file)
  message(glue("  Saved: {path_file(dest_file)} ({length(lines) - 1} rows)"))
}

# Make a safe filename from election parameters
make_filename <- function(date_str, election_type, office, suffix) {
  clean <- function(x) gsub("[^A-Za-z0-9]+", "_", x) |> tolower() |> trimws()
  date_clean <- gsub("/", "-", date_str)
  glue("{date_clean}_{clean(election_type)}_{clean(office)}_{suffix}.csv")
}

# ── Step 1: Get all election dates and filter to range ─────────────────────────

message("=== KREF Candidate Fundraising Scraper ===")
message(glue("Date range: {DATE_START} to {DATE_END}"))
message("")

message("Fetching all election dates...")
all_dates <- safe_get_json(glue("{BASE_URL}/GetAllElectionDates"))

if (is.null(all_dates) || length(all_dates) == 0) {
  stop("Failed to retrieve election dates from KREF API")
}

# Parse and filter dates
parsed_dates <- as.Date(all_dates, format = "%m/%d/%Y")
in_range <- parsed_dates >= DATE_START & parsed_dates <= DATE_END
target_dates <- all_dates[in_range]

# Remove duplicates (API sometimes returns dates twice)
target_dates <- unique(target_dates)

message(glue("Found {length(target_dates)} election dates in range:"))
for (d in target_dates) message(glue("  {d}"))
message("")

# ── Step 2: For each date, discover election types and offices ─────────────────

download_queue <- tibble(
  election_date = character(),
  election_type = character(),
  office = character()
)

for (date_str in target_dates) {
  message(glue("Processing date: {date_str}"))

  # Get election types for this date
  election_types <- safe_get_json(
    glue("{BASE_URL}/BallotSearch/GetElectionTypeByDate"),
    query = list(ElectionDate = date_str)
  )

  if (is.null(election_types) || length(election_types) == 0) {
    message(glue("  No election types found for {date_str}"))
    next
  }

  for (etype in election_types) {
    message(glue("  Election type: {etype}"))

    # Get offices for this date + type
    offices <- safe_get_json(
      glue("{BASE_URL}/GetOfficeByDate_Type"),
      query = list(ElectionDate = date_str, ElectionType = etype)
    )

    if (is.null(offices) || length(offices) == 0) {
      message(glue("    No offices found"))
      next
    }

    message(glue("    Found {length(offices)} offices"))
    for (office in offices) {
      download_queue <- rbind(download_queue, tibble(
        election_date = date_str,
        election_type = etype,
        office = office
      ))
    }
  }
}

message(glue("\nTotal download tasks: {nrow(download_queue)} (date/type/office combos)"))
message(glue("Each combo = 1 contribution CSV + 1 expenditure CSV"))
message("")

# ── Step 3: Download CSVs ─────────────────────────────────────────────────────

for (i in seq_len(nrow(download_queue))) {
  row <- download_queue[i, ]
  progress <- glue("[{i}/{nrow(download_queue)}]")

  message(glue("{progress} {row$election_date} | {row$election_type} | {row$office}"))

  # Format date for the export URL (needs URL-encoded datetime format)
  # The API expects: "MM/dd/yyyy 00:00:00" URL-encoded
  date_param <- paste0(row$election_date, " 00:00:00")

  # Download contributions
  contrib_file <- file.path(RAW_DIR, make_filename(
    row$election_date, row$election_type, row$office, "contrib"
  ))
  download_csv(
    glue("{BASE_URL}/ExportContributors"),
    query = list(
      ElectionDate = date_param,
      ElectionType = row$election_type,
      OfficeSought = row$office,
      ContributionSearchType = "All"
    ),
    contrib_file,
    election_date_str = row$election_date
  )

  # Download expenditures
  expend_file <- file.path(RAW_DIR, make_filename(
    row$election_date, row$election_type, row$office, "expend"
  ))
  download_csv(
    glue("{BASE_URL}/Export"),
    query = list(
      ElectionDate = date_param,
      ElectionType = row$election_type,
      OfficeSought = row$office
    ),
    expend_file,
    election_date_str = row$election_date
  )
}

# ── Summary ────────────────────────────────────────────────────────────────────

contrib_files <- dir_ls(RAW_DIR, glob = "*_contrib.csv")
expend_files  <- dir_ls(RAW_DIR, glob = "*_expend.csv")

message("")
message("=== Download Complete ===")
message(glue("Contribution files: {length(contrib_files)}"))
message(glue("Expenditure files:  {length(expend_files)}"))
message(glue("Raw files saved to: {RAW_DIR}"))
message("")
message("Run process_kref_scraped.R to clean and consolidate the data.")
