# Load the 2026 GENERAL election results into `election_data`.
#
# Source: ELECTION-RESULTS/PROCESSED/election-2026/general/2026-general-consolidated.csv
# in the kentucky-political-data repo (scraped from SOS ENR on election night,
# 2026-11-04 -- unofficial counts).
#
# Transform matches the existing election_data schema / conventions:
#   county   "Allen County" -> "allen"
#   Precinct first 4 chars of the precinct label ("A101 - ONE" -> "A101")
#   party    ENR partyid -> the codes already used by earlier general years
#            (see party_code(); checked against 2024 general on load)
#
# Idempotent: with --write, existing year=2026/general rows are deleted and
# re-inserted inside one transaction (a re-load needs a role with DELETE;
# "kypolitics" only has SELECT/INSERT, which suffices for the first load).
#
# Usage:
#   Rscript data-raw/load_2026_general.R          # DRY RUN: validate, print summary
#   Rscript data-raw/load_2026_general.R --write  # replace 2026 general rows in the DB
#
# --write needs a write-capable role in keyring service "kypolitics_db_write":
#   keyring::key_set("kypolitics_db_write", username = "kypolitics")
#
# Afterwards re-run build_race_lookup.R --write so new race strings are classified.
# Requires the dev SSH tunnel to be open (Postgres on 127.0.0.1:5433).

suppressMessages({
  library(DBI); library(RPostgres); library(dplyr); library(stringr); library(readr)
})

write_table <- "--write" %in% commandArgs(trailingOnly = TRUE)

SRC <- Sys.getenv(
  "KY_GENERAL_2026_CSV",
  "F:/robert_kahne/kentucky-political-data/ELECTION-RESULTS/PROCESSED/election-2026/general/2026-general-consolidated.csv"
)

# ENR partyid -> election_data party code, following the 2024 general convention:
#   1 -> DEM, 2 -> REP, any other partyid k -> "IND<k>" (2024: RFK Jr. = IND6,
#   Oliver = IND7, Stein = IND10). Blank partyid (nonpartisan races) -> "IND<n>",
#   n = candidate's order of first appearance within the CONTEST. Many local
#   contests share a race name across counties (e.g. "MEMBER BOARD of EDUCATION
#   2nd Educational District" is 61 separate races), so a contest = the counties
#   of a race that share candidates (city races like Corbin span two counties).
#   The app's palette colors IND1-IND4.

# Contest id per row: within each race, counties are merged into one contest
# when their candidate sets overlap (union-find over counties). Generic choices
# that appear on every ballot never link counties.
GENERIC_CHOICES <- c("Write-In", "Yes", "No")
contest_id <- function(race, county, candidate) {
  key <- paste(race, county, sep = "\r")
  out <- character(length(race))
  for (r in unique(race)) {
    idx  <- which(race == r)
    cands <- split(candidate[idx], county[idx])
    parent <- setNames(names(cands), names(cands))
    find <- function(x) { while (parent[[x]] != x) x <- parent[[x]]; x }
    owner <- list()  # candidate -> first county seen
    for (cty in names(cands)) for (cd in setdiff(unique(cands[[cty]]), GENERIC_CHOICES)) {
      if (is.null(owner[[cd]])) owner[[cd]] <- cty
      else { a <- find(owner[[cd]]); b <- find(cty); if (a != b) parent[[b]] <- a }
    }
    out[idx] <- paste(r, vapply(county[idx], find, ""), sep = "\r")
  }
  out
}

party_code <- function(partyid, race, county, candidate) {
  contest <- contest_id(race, county, candidate)
  ballot_order <- ave(seq_along(candidate), contest,
                      FUN = function(i) match(candidate[i], unique(candidate[i])))
  dplyr::case_when(
    partyid == "1" ~ "DEM",
    partyid == "2" ~ "REP",
    !is.na(partyid) & partyid != "" ~ paste0("IND", partyid),
    TRUE ~ paste0("IND", ballot_order)
  )
}

# ---- connect -----------------------------------------------------------------
# The app's read-only role can't modify election_data; --write uses the
# write-capable role stored under keyring service "kypolitics_db_write".
# A RE-load deletes the old rows, which "kypolitics" can't do: run it with
#   KPD_DB_KEYRING=kypolitics_db_owner Rscript data-raw/load_2026_general.R --write
svc <- if (write_table) Sys.getenv("KPD_DB_KEYRING", "kypolitics_db_write") else "kypolitics_db"
u  <- keyring::key_list(svc)$username[1]
pw <- keyring::key_get(svc, username = u)
con <- dbConnect(Postgres(), dbname = "kypolitics",
                 host = "127.0.0.1", port = 5433, user = u, password = pw)
on.exit(dbDisconnect(con), add = TRUE)
source(file.path("data-raw", "_live_db.R")); assert_live_db(con)  # refuse the retired PG13 server

# ---- existing conventions ----------------------------------------------------
cat("Party codes used by 2024 general (for reference):\n")
print(dbGetQuery(con, "SELECT party, count(*) AS n FROM election_data
                       WHERE year = 2024 AND election = 'general'
                       GROUP BY party ORDER BY n DESC"))

# ---- read + transform --------------------------------------------------------
raw <- read_csv(SRC, col_types = cols(.default = col_character(), vote = col_double()))
cat("\nSource rows:", nrow(raw), "\n")

g26 <- raw |>
  transmute(
    Precinct  = str_sub(precinct, 1, 4),
    county    = str_remove(county, "\\s+County$") |> str_to_lower(),
    race,
    candidate,
    votes     = vote,
    year      = 2026,
    election  = "general",
    party     = party_code(party, race, county, candidate)
  )

# ---- validate ----------------------------------------------------------------
db_counties <- dbGetQuery(con, "SELECT DISTINCT county FROM election_data")$county
bad_counties <- setdiff(unique(g26$county), db_counties)
if (length(bad_counties)) stop("Counties not in election_data: ", paste(bad_counties, collapse = ", "))
if (anyNA(g26$votes)) stop(sum(is.na(g26$votes)), " rows have NA votes")

cat("\nParty mapping:\n"); print(count(raw, party, sort = TRUE))
print(count(g26, party, sort = TRUE))
cat("\nCounties:", n_distinct(g26$county), " Races:", n_distinct(g26$race),
    " Total votes:", format(sum(g26$votes), big.mark = ","), "\n")
inconsistent <- g26 |> filter(!candidate %in% GENERIC_CHOICES) |>
  distinct(race, candidate, party) |> count(race, candidate) |> filter(n > 1)
cat("\nCandidates with >1 party code within a race (multi-county ballot-order drift):",
    nrow(inconsistent), "\n")
print(head(inconsistent, 10))
cat("\nTop-of-ticket check (US Senate):\n")
print(g26 |> filter(race == "UNITED STATES SENATOR") |>
        group_by(candidate, party) |> summarize(votes = sum(votes), .groups = "drop") |>
        arrange(desc(votes)))

# ---- write -------------------------------------------------------------------
if (write_table) {
  dbWithTransaction(con, {
    # The write role can INSERT but not DELETE, so only delete when there is
    # something to replace (a re-load); that path needs a role with DELETE.
    n_old <- dbGetQuery(con, "SELECT count(*) AS n FROM election_data
                              WHERE year = 2026 AND election = 'general'")$n
    n_del <- if (n_old > 0) {
      dbExecute(con, "DELETE FROM election_data WHERE year = 2026 AND election = 'general'")
    } else 0
    max_row <- dbGetQuery(con, "SELECT COALESCE(MAX(rowname), 0) AS m FROM election_data")$m
    g26 <- g26 |> mutate(rowname = seq(max_row + 1, length.out = n()))
    dbWriteTable(con, "election_data", as.data.frame(g26), append = TRUE, row.names = FALSE)
    cat("\nDeleted", n_del, "old rows; inserted", nrow(g26), "rows.\n")
  })
  print(dbGetQuery(con, "SELECT year, election, count(*) AS n FROM election_data
                         WHERE year >= 2024 GROUP BY 1, 2 ORDER BY 1, 2"))
} else {
  cat("\nDRY RUN -- nothing written. Re-run with --write to load.\n")
}
