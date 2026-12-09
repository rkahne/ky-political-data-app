library(readr)
library(dplyr)
library(purrr)
library(janitor)
library(lubridate)
library(glue)
library(fs)

# ── Paths ──────────────────────────────────────────────────────────────────────

script_dir <- Sys.getenv("KPD_KREF_DIR", "F:/robert_kahne/kentucky-political-data/FUNDRAISING/processing-scripts/claude_scrape")

RAW_DIR    <- file.path(script_dir, "RAW")
OUTPUT_DIR <- script_dir

# ── Read all IE raw files ──────────────────────────────────────────────────────

ie_files <- dir_ls(RAW_DIR, regexp = "/ie_[0-9]+-[0-9]+-[0-9]+[.]csv$")  # only IE exports, not iecomm_* files
message(glue("Found {length(ie_files)} IE raw files"))

if (length(ie_files) == 0) stop("No IE files found in RAW/. Run scrape_kref_ie.R first.")

all_ie <- map_dfr(ie_files, function(f) {
  read_csv(f, col_types = cols(.default = "c"), show_col_types = FALSE) |>
    mutate(source_file = path_file(f))
})

message(glue("Raw rows read: {nrow(all_ie)}"))

# ── Clean ──────────────────────────────────────────────────────────────────────

clean_ie <- all_ie |>
  clean_names() |>
  rename(
    to_whom_made     = to_whome_made,     # fix KREF typo in original header
    from_name        = name,
    expenditure_date = date,
    support_oppose   = support_oppose,
    office           = office_ballot_measure
  ) |>
  mutate(
    amount           = parse_number(amount),
    expenditure_date = mdy(expenditure_date),
    election_date    = mdy(election_date)
  ) |>
  distinct()

# ── Write output ───────────────────────────────────────────────────────────────

out_file <- file.path(OUTPUT_DIR, "ie_2022_2026.csv")
write_csv(clean_ie, out_file)
message(glue("Wrote {nrow(clean_ie)} rows → {out_file}"))
message(glue("  Elections covered: {paste(sort(unique(clean_ie$election_date)), collapse = ', ')}"))
message(glue("  Filers: {n_distinct(clean_ie$from_name)}"))
message(glue("  Total IE amount: ${format(sum(clean_ie$amount, na.rm = TRUE), big.mark = ',')}"))
