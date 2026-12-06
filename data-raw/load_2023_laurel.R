# Fill in LAUREL COUNTY for the 2023 GENERAL election (it was missing from the
# original 2023 load: every other county is present).
#
# Source: official precinct results from the State Board of Elections
#   https://elect.ky.gov/results/2020-2029/Pages/2023.aspx  -> Laurel_2023g_summary.csv
# kept in kentucky-political-data/ELECTION-RESULTS/RAW/election-2023/general/.
#
# Conventions matched to the existing 2023 general rows:
#   race       contest name without " (Vote for 1)"
#   candidate  as published (same spelling as the other 119 counties)
#   party      REP / DEM; Fishback ticket ("NP") = IND1 as elsewhere in 2023;
#              nonpartisan local races = IND<ballot order>
#   Precinct   4-character code; the absentee pseudo-precinct "ABSE" becomes
#              "county" (the existing convention for county-wide rows: counted in
#              county totals, not drawn on the precinct map)
#   votes      "Total Votes"
#
# The file's quoting is broken (names like "Robby" contain unescaped quotes),
# so lines are split on the "," separator instead of a CSV parser.
#
# Usage:
#   Rscript data-raw/load_2023_laurel.R          # DRY RUN
#   Rscript data-raw/load_2023_laurel.R --write  # insert (role kypolitics_db_write)
# Then: Rscript data-raw/build_race_lookup.R --write

suppressMessages({ library(DBI); library(RPostgres); library(dplyr); library(stringr) })

write_table <- "--write" %in% commandArgs(trailingOnly = TRUE)
SRC <- Sys.getenv("KY_LAUREL_2023_CSV",
  "F:/robert_kahne/kentucky-political-data/ELECTION-RESULTS/RAW/election-2023/general/Laurel_2023g_summary.csv")

# ---- read ------------------------------------------------------------------------
lines <- readLines(SRC, warn = FALSE, encoding = "UTF-8")[-1]
lines <- lines[nzchar(lines)]
parts <- strsplit(sub('"$', "", sub('^"', "", lines)), '","', fixed = TRUE)
stopifnot(all(lengths(parts) == 10))
raw <- as_tibble(do.call(rbind, parts), .name_repair = "minimal")
names(raw) <- c("line", "county", "precinct", "registered", "ballots", "contest", "choice", "party", "total", "eday")

l23 <- raw |>
  transmute(
    Precinct  = if_else(precinct == "ABSE", "county", str_sub(precinct, 1, 4)),
    county    = str_to_lower(county),
    race      = str_remove(contest, "\\s*\\(Vote for \\d+\\)$"),
    candidate = choice,
    src_party = party,
    votes     = as.numeric(total),
    year      = 2023,
    election  = "general"
  ) |>
  group_by(race) |>
  mutate(order = match(candidate, unique(candidate))) |>
  ungroup() |>
  mutate(party = case_when(
    src_party %in% c("REP", "DEM") ~ src_party,
    str_detect(race, "^GOVERNOR") ~ "IND1",   # Fishback ticket, as in the other counties
    TRUE ~ paste0("IND", order)               # nonpartisan local race: ballot order
  )) |>
  select(Precinct, county, race, candidate, votes, year, election, party)

# ---- connect + validate ----------------------------------------------------------
svc <- if (write_table) Sys.getenv("KPD_DB_KEYRING", "kypolitics_db_write") else "kypolitics_db"
u <- keyring::key_list(svc)$username[1]
con <- dbConnect(Postgres(), dbname = "kypolitics", host = "127.0.0.1", port = 5433,
                 user = u, password = keyring::key_get(svc, username = u))
on.exit(dbDisconnect(con), add = TRUE)
source(file.path("data-raw", "_live_db.R")); assert_live_db(con)

stopifnot(!anyNA(l23$votes), all(l23$county == "laurel"))
n_existing <- dbGetQuery(con, "SELECT count(*) AS n FROM election_data
                               WHERE year = 2023 AND election = 'general' AND county = 'laurel'")$n
if (n_existing > 0) stop("Laurel 2023 general already has ", n_existing, " rows; refusing to add duplicates.")

# Same race / candidate / party strings as the rest of the state?
known <- dbGetQuery(con, "SELECT DISTINCT race, candidate, party FROM election_data
                          WHERE year = 2023 AND election = 'general'")
statewide <- l23 |> filter(!str_detect(race, "BOARD of EDUCATION")) |> distinct(race, candidate, party)
mismatch <- anti_join(statewide, known, by = c("race", "candidate", "party"))
if (nrow(mismatch)) { print(mismatch); stop("Statewide race/candidate/party strings don't match the other counties") }

# Precinct codes vs the 2023 precinct map (precincts_24)
# (the insert-only write role can't read precincts_24; the dry run covers it)
shapes <- tryCatch(dbGetQuery(con, "SELECT \"PRECINCT\" AS p FROM precincts_24 WHERE \"COUNTYFP\" = '125'")$p,
                   error = function(e) NULL)
codes <- setdiff(unique(l23$Precinct), "county")
if (is.null(shapes)) {
  cat("Precincts:", length(codes), " (map check skipped: this role can't read precincts_24)\n")
} else {
  cat("Precincts:", length(codes), " matched to map shapes:", sum(codes %in% shapes),
      if (any(!codes %in% shapes)) paste0(" (no shape: ", paste(setdiff(codes, shapes), collapse = ", "), ")") else "", "\n")
}

cat("\nRows:", nrow(l23), "\n")
print(l23 |> group_by(race, candidate, party) |> summarize(votes = sum(votes), .groups = "drop") |>
        arrange(race, desc(votes)), n = 40, width = 200)

# ---- write -----------------------------------------------------------------------
if (write_table) {
  dbWithTransaction(con, {
    max_row <- dbGetQuery(con, "SELECT COALESCE(MAX(rowname), 0) AS m FROM election_data")$m
    l23 <- l23 |> mutate(rowname = seq(max_row + 1, length.out = n()))
    dbAppendTable(con, "election_data", as.data.frame(l23))
  })
  print(dbGetQuery(con, "SELECT count(DISTINCT county) AS counties, count(*) AS n FROM election_data
                         WHERE year = 2023 AND election = 'general'"))
} else {
  cat("\nDRY RUN -- nothing written. Re-run with --write to load.\n")
}
