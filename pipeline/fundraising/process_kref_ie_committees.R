# Clean the IE-group downloads from scrape_kref_ie_committees.R.
#
# Outputs (next to this script):
#   ie_committee_contributions.csv  money raised by IE groups
#   ie_committee_expenditures.csv   money spent by IE groups
#   ie_committees.csv               one row per group with totals
#
# Groups are matched across KREF's exports by `committee_key` (upper-case,
# letters and digits only), because the same group is spelled differently in
# different reports ("Better Schools Kentucky, Pac" / "Better Schools Kentucky PAC").
#
# Like process_kref_scraped.R, rows are NOT de-duplicated: KREF rows have no id,
# so identical gifts on the same day are indistinguishable from duplicates.
# Files are de-duplicated instead: a group whose contributions arrived both in a
# monthly IE-only file and a by-name file keeps only the monthly rows.

suppressMessages({
  library(tidyverse)
  library(janitor)
  library(lubridate)
  library(fs)
})

script_dir <- Sys.getenv("KPD_KREF_DIR", "F:/robert_kahne/kentucky-political-data/FUNDRAISING/processing-scripts/claude_scrape")
RAW_DIR <- file.path(script_dir, "RAW")

committee_key <- function(x) gsub("[^A-Z0-9]", "", toupper(x))
parse_dt <- function(x) as.Date(parse_date_time(x, orders = c("mdy HMS", "mdy HM", "mdy", "ymd"), quiet = TRUE))
read_all <- function(files) map_dfr(files, ~ read_csv(.x, col_types = cols(.default = "c"), show_col_types = FALSE) %>%
                                      mutate(source_file = path_file(.x)))

# ---- contributions ------------------------------------------------------------------
monthly <- read_all(dir_ls(RAW_DIR, regexp = "iecomm_contrib_\\d{4}-\\d{2}\\.csv$"))
by_name <- read_all(dir_ls(RAW_DIR, regexp = "iecomm_contrib_name_.*\\.csv$"))
monthly_keys <- unique(committee_key(monthly$`To Organization`))

contrib <- bind_rows(
  monthly %>% mutate(committee_type = "Independent Expenditure-Only Committee"),
  # by-name search is a "contains" match: keep only the group actually asked for,
  # and only groups not already covered by the monthly IE-only files
  by_name %>% filter(!committee_key(`To Organization`) %in% monthly_keys) %>% mutate(committee_type = "Other committee")
) %>%
  clean_names() %>%
  filter(!is.na(to_organization)) %>%
  transmute(
    committee = str_squish(to_organization),
    committee_key = committee_key(to_organization),
    committee_type,
    contributor = case_when(
      !is.na(from_organization_name) ~ from_organization_name,
      !is.na(contributor_last_name) ~ str_squish(paste(coalesce(contributor_first_name, ""), contributor_last_name)),
      TRUE ~ NA_character_),
    contributor_is_org = !is.na(from_organization_name),
    address1 = address_1, city, state, zip, employer, occupation,
    amount = as.numeric(amount),
    receipt_date = parse_dt(receipt_date),
    contribution_type, contribution_mode, statement_type,
    source_file
  )

# by-name files can contain near-name matches for other groups ("contains" search);
# keep rows whose group was requested -- i.e. appears among IE filers -- or IE-only
ie_file <- file.path(script_dir, "ie_2022_2026.csv")
ie_filers <- if (file_exists(ie_file)) read_csv(ie_file, show_col_types = FALSE)$from_name else character()
wanted <- unique(c(monthly_keys, committee_key(ie_filers)))
contrib <- filter(contrib, committee_key %in% wanted)

# ---- expenditures -------------------------------------------------------------------
expend <- read_all(dir_ls(RAW_DIR, regexp = "iecomm_expend_.*\\.csv$")) %>%
  clean_names() %>%
  filter(!is.na(from_organization_name)) %>%
  transmute(
    committee = str_squish(from_organization_name),
    committee_key = committee_key(from_organization_name),
    recipient = case_when(
      !is.na(organization_name) ~ str_squish(organization_name),
      !is.na(recipient_last_name) ~ str_squish(paste(coalesce(recipient_first_name, ""), recipient_last_name)),
      TRUE ~ NA_character_),
    purpose, disbursement_code,
    amount = as.numeric(disbursement_amount),
    disbursement_date = parse_dt(disbursement_date),
    is_independent_expenditure = as.logical(toupper(is_independent_expenditure)),
    statement_type, source_file
  ) %>%
  filter(committee_key %in% wanted) %>%
  # the same group can be fetched under two spellings -> identical files; keep one copy
  group_by(committee_key) %>%
  filter(source_file == first(source_file)) %>%
  ungroup() %>%
  # transfers out to other committees are not campaign spending (as in process_kref_scraped.R)
  filter(!coalesce(disbursement_code == "TRANSFER", FALSE))

# ---- one row per group --------------------------------------------------------------
names_pick <- bind_rows(select(contrib, committee_key, committee), select(expend, committee_key, committee)) %>%
  count(committee_key, committee) %>% group_by(committee_key) %>% slice_max(n, n = 1, with_ties = FALSE) %>%
  ungroup() %>%
  select(committee_key, committee)
types <- contrib %>% distinct(committee_key, committee_type)

committees <- names_pick %>%
  left_join(types, by = "committee_key") %>%
  left_join(contrib %>% group_by(committee_key) %>%
              summarize(raised = sum(amount, na.rm = TRUE), contributions = n(),
                        first_receipt = min(receipt_date, na.rm = TRUE), last_receipt = max(receipt_date, na.rm = TRUE)),
            by = "committee_key") %>%
  left_join(expend %>% group_by(committee_key) %>%
              summarize(spent = sum(amount, na.rm = TRUE), expenditures = n(),
                        last_spent = max(disbursement_date, na.rm = TRUE)),
            by = "committee_key") %>%
  mutate(committee_type = coalesce(committee_type, "Other committee"),
         across(c(raised, spent), ~ replace_na(.x, 0)),
         across(c(contributions, expenditures), ~ replace_na(.x, 0L))) %>%
  arrange(desc(raised + spent))

write_csv(contrib %>% select(-source_file), file.path(script_dir, "ie_committee_contributions.csv"))
write_csv(expend %>% select(-source_file), file.path(script_dir, "ie_committee_expenditures.csv"))
write_csv(committees, file.path(script_dir, "ie_committees.csv"))

message(sprintf("Groups: %d | contributions: %s rows / $%s | expenditures: %s rows / $%s",
                nrow(committees),
                format(nrow(contrib), big.mark = ","), format(round(sum(contrib$amount, na.rm = TRUE)), big.mark = ","),
                format(nrow(expend), big.mark = ","), format(round(sum(expend$amount, na.rm = TRUE)), big.mark = ",")))
print(head(committees %>% select(committee, committee_type, raised, spent), 15), width = 200)
