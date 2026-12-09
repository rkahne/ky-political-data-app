# Index election_data for the web app's per-election queries.
#
# election_data (~1.6M rows, 235 MB) had only an index leading with county, so
# every query filtered by year + election read the whole table: the race
# picker (0.4-0.7 s), one race's results (0.5 s), the years list (1.1 s).
# (year, election, race, county, candidate) lets those jump to one election,
# and answer the race-list and years queries from the index alone.
#
# Built CONCURRENTLY, so the site keeps reading and writing meanwhile. Loaders
# append/delete rows in place, so the index survives future loads.
#
# Usage:
#   Rscript data-raw/add_election_indexes.R          # DRY RUN: current plans + timings
#   Rscript data-raw/add_election_indexes.R --write  # create the index (owner role)

suppressMessages(library(DBI))
source(file.path("data-raw", "_live_db.R"))
write <- "--write" %in% commandArgs(trailingOnly = TRUE)
con <- kpd_connect(write = write)

INDEX <- "idx_election_data_year_race"
QUERIES <- c(
  results = "SELECT lower(county) AS county, \"Precinct\", candidate, party, COALESCE(votes,0)::bigint AS votes
             FROM election_data WHERE year = 2024 AND election = 'general'
             AND race = 'PRESIDENT and VICE PRESIDENT of the UNITED STATES'",
  races = "SELECT DISTINCT race FROM election_data WHERE year = 2024 AND election = 'general'",
  contests = "SELECT DISTINCT race, lower(county) AS county, candidate FROM election_data
              WHERE year = 2024 AND election = 'general'",
  years = "WITH RECURSIVE y AS (
             (SELECT year, election FROM election_data ORDER BY year, election LIMIT 1)
             UNION ALL
             SELECT n.year, n.election FROM y, LATERAL (
               SELECT year, election FROM election_data e WHERE (e.year, e.election) > (y.year, y.election)
               ORDER BY year, election LIMIT 1) n)
           SELECT * FROM y"
)
timings <- function(label) {
  cat("\n==", label, "\n")
  for (nm in names(QUERIES)) {
    p <- dbGetQuery(con, paste("EXPLAIN (ANALYZE)", QUERIES[[nm]]))[[1]]
    scan <- if (any(grepl("Seq Scan on election_data", p))) "full table scan" else "index"
    cat(sprintf("  %-9s %-16s %s\n", nm, scan, sub("^Execution Time: ", "", tail(p, 1))))
  }
}

have <- nrow(dbGetQuery(con, "SELECT 1 FROM pg_indexes WHERE indexname = $1", params = list(INDEX))) > 0
timings(if (have) paste(INDEX, "exists") else "now (no index)")
if (have || !write) {
  if (!have) cat("\nDRY RUN -- re-run with --write to create", INDEX, "\n")
  quit(save = "no")
}

t0 <- Sys.time()
dbExecute(con, sprintf("CREATE INDEX CONCURRENTLY %s ON election_data (year, election, race, county, candidate)", INDEX))
dbExecute(con, "ANALYZE election_data")
cat(sprintf("\nBuilt %s in %.0fs (%s).\n", INDEX, as.numeric(difftime(Sys.time(), t0, units = "secs")),
            dbGetQuery(con, sprintf("SELECT pg_size_pretty(pg_relation_size('%s'))", INDEX))[[1]]))
timings("with the index")
