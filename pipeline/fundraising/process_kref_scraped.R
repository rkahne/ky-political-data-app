library(tidyverse)
library(lubridate)
library(janitor)
library(fs)

# ── Configuration ──────────────────────────────────────────────────────────────

script_dir <- Sys.getenv("KPD_KREF_DIR", "F:/robert_kahne/kentucky-political-data/FUNDRAISING/processing-scripts/claude_scrape")
RAW_DIR    <- file.path(script_dir, "RAW")
OUTPUT_DIR <- script_dir

# ── Read and combine all contribution CSVs ─────────────────────────────────────

message("=== Processing KREF Scraped Data ===")
message("")

contrib_files <- dir_ls(RAW_DIR, glob = "*_contrib.csv")
expend_files  <- dir_ls(RAW_DIR, glob = "*_expend.csv")

message(glue::glue("Found {length(contrib_files)} contribution files"))
message(glue::glue("Found {length(expend_files)} expenditure files"))
message("")

# Read contributions with consistent column types
message("Reading contribution files...")
all_contrib <- map_dfr(contrib_files, function(f) {
  tryCatch({
    df <- read_csv(f, col_types = cols(.default = "c"), show_col_types = FALSE)
    if (nrow(df) > 0) {
      message(glue::glue("  {path_file(f)}: {nrow(df)} rows"))
    }
    df
  }, error = function(e) {
    warning(glue::glue("Error reading {path_file(f)}: {e$message}"))
    tibble()
  })
})

message(glue::glue("\nTotal raw contribution rows: {nrow(all_contrib)}"))

# Read expenditures with consistent column types
message("\nReading expenditure files...")
all_expend <- map_dfr(expend_files, function(f) {
  tryCatch({
    df <- read_csv(f, col_types = cols(.default = "c"), show_col_types = FALSE)
    if (nrow(df) > 0) {
      message(glue::glue("  {path_file(f)}: {nrow(df)} rows"))
    }
    df
  }, error = function(e) {
    warning(glue::glue("Error reading {path_file(f)}: {e$message}"))
    tibble()
  })
})

message(glue::glue("\nTotal raw expenditure rows: {nrow(all_expend)}"))

# ── Clean contributions ────────────────────────────────────────────────────────
# Follows pattern from process_kref_2024.R

message("\nCleaning contributions...")

# A blanket `contribution_mode != 'TRANSFER'` filter used to live here. It threw
# away 1,747 rows / $32.6M, of which only 3 rows / $6,437 were actually money
# going OUT. Everything else was money coming IN from another committee -- a
# real, reportable receipt that appears on the recipient's filed report. (It
# cost Robert the $200 from Colleen Younger's campaign fund.) These rows come
# from KREF's *contributor* export, so they are receipts by construction; only
# the explicitly outbound ones are dropped now.
#
# Both filters are also written NA-safe. In R, `NA != 'TRANSFER'` is NA and
# filter() drops NA, so the old form silently discarded the 6,953 rows / $298K
# that have no contribution_mode at all.

is_outbound_transfer <- function(mode, other_text) {
  coalesce(mode == "TRANSFER", FALSE) &
    coalesce(str_detect(str_to_upper(other_text), "TRANSFERRED TO|\\bTO FILER\\b"), FALSE)
}

clean_contrib <- all_contrib %>%
  clean_names() %>%
  filter(!is_outbound_transfer(contribution_mode, other_text),
         !coalesce(recipient_last_name == 'test', FALSE)) |>
  mutate(
    amount = as.numeric(amount),
    election_date = mdy(election_date),
    receipt_date = as.Date(parse_date_time(receipt_date, orders = c("mdy HMS", "mdy HM", "mdy"))),
    candidate = paste(
      str_to_upper(recipient_last_name),
      str_to_upper(recipient_first_name),
      sep = "_"
    ),
    contributor = case_when(
      is.na(from_organization_name) & is.na(contributor_last_name) ~ NA_character_,
      is.na(from_organization_name) ~ paste(contributor_first_name, contributor_last_name),
      TRUE ~ from_organization_name
    )
  ) %>%
  arrange(election_date, candidate, desc(receipt_date))

# NO dedup -- see below. Just report how many identical rows exist, because the
# count is worth watching.
#
# `distinct()` used to run here and removed 62,503 rows / $2.3M (23% of all
# rows). They were not scrape artifacts. KREF gives contribution rows no unique
# id, so two genuine identical gifts -- same donor, same amount, same day -- are
# byte-identical and indistinguishable from a duplicate. Small-dollar and
# UNITEMIZED rows repeat constantly by nature.
#
# The scraper cannot produce duplicates: scrape_kref.R downloads one whole CSV
# per date/type/office and writes it in a single write_file() with no paging or
# appending, and filenames are deterministic so a re-run overwrites. Confirmed
# empirically -- of the 10,952 duplicate groups in RAW, zero span more than one
# source file. Every one is a real pair of rows inside a single KREF export.
#
# If a future scraper change ever does introduce paging, dedup at the file level
# on read, never on the combined frame.

identical_rows <- nrow(clean_contrib) - nrow(distinct(clean_contrib))
message(glue::glue("  Contributions: {nrow(clean_contrib)} rows ({identical_rows} identical-row pairs kept -- see comment)"))

# ── Clean expenditures ─────────────────────────────────────────────────────────

message("Cleaning expenditures...")

clean_expend <- all_expend %>%
  clean_names() %>%
  mutate(
    disbursement_amount = as.numeric(disbursement_amount),
    election_date = as.Date(parse_date_time(election_date, orders = c("mdy HMS", "mdy HM", "mdy"))),
    disbursement_date = as.Date(parse_date_time(disbursement_date, orders = c("mdy HMS", "mdy HM", "mdy"))),
    candidate = paste(
      str_to_upper(from_candidate_last_name),
      str_to_upper(from_candidate_first_name),
      sep = "_"
    ),
    recipient = case_when(
      is.na(organization_name) & is.na(recipient_last_name) ~ NA_character_,
      is.na(organization_name) ~ paste(recipient_first_name, recipient_last_name),
      TRUE ~ organization_name
    )
  ) %>%
  # NA-safe: `NA != 'TRANSFER'` is NA, and filter() drops NA rows.
  # Transfers out stay excluded here -- they are the mirror image of the inbound
  # transfers kept on the contribution side, so counting both would double-count.
  filter(!coalesce(disbursement_code == 'TRANSFER', FALSE)) |>
  arrange(election_date, candidate, desc(disbursement_date))

# No dedup, for the same reason as contributions: 791 rows / $1.15M were being
# removed, and none of the duplicate groups span more than one source file.
identical_rows <- nrow(clean_expend) - nrow(distinct(clean_expend))
message(glue::glue("  Expenditures: {nrow(clean_expend)} rows ({identical_rows} identical-row pairs kept)"))

# ── Candidate summary ─────────────────────────────────────────────────────────

message("\nBuilding candidate summary...")

contrib_summary <- clean_contrib %>%
  group_by(candidate, office_sought, location, election_date, election_type) %>%
  summarize(contributions = sum(amount, na.rm = TRUE), .groups = "drop")

expend_summary <- clean_expend %>%
  group_by(candidate, office_sought, election_date, election_type) %>%
  summarize(disbursements = sum(disbursement_amount, na.rm = TRUE), .groups = "drop")

candidate_summary <- contrib_summary %>%
  full_join(expend_summary,
            by = c("candidate", "office_sought", "election_date", "election_type")) %>%
  mutate(
    contributions = replace_na(contributions, 0),
    disbursements = replace_na(disbursements, 0),
    cash_on_hand = contributions - disbursements
  ) %>%
  arrange(election_date, office_sought, desc(contributions))

# ── Write output files ─────────────────────────────────────────────────────────

message("\nWriting output files...")

write_csv(clean_contrib, file.path(OUTPUT_DIR, "all_contributions_2022_2026.csv"))
message(glue::glue("  all_contributions_2022_2026.csv ({nrow(clean_contrib)} rows)"))

write_csv(clean_expend, file.path(OUTPUT_DIR, "all_expenditures_2022_2026.csv"))
message(glue::glue("  all_expenditures_2022_2026.csv ({nrow(clean_expend)} rows)"))

write_csv(candidate_summary, file.path(OUTPUT_DIR, "candidate_summary_2022_2026.csv"))
message(glue::glue("  candidate_summary_2022_2026.csv ({nrow(candidate_summary)} rows)"))

# ── Print summary stats ───────────────────────────────────────────────────────

message("\n=== Summary ===")
message(glue::glue("Election dates covered: {n_distinct(clean_contrib$election_date)} (contributions), {n_distinct(clean_expend$election_date)} (expenditures)"))
message(glue::glue("Unique candidates: {n_distinct(candidate_summary$candidate)}"))
message(glue::glue("Total contributions: ${format(sum(candidate_summary$contributions), big.mark = ',')}"))
message(glue::glue("Total disbursements: ${format(sum(candidate_summary$disbursements), big.mark = ',')}"))
message("")

message("Top 10 candidates by contributions:")
candidate_summary %>%
  slice_max(contributions, n = 10) %>%
  mutate(display = glue::glue("  {candidate} ({office_sought}, {election_date}): ${format(contributions, big.mark = ',')}")) %>%
  pull(display) %>%
  walk(message)

message("\nDone!")
