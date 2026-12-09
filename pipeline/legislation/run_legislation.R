# Scrape the current regular session from LRC and load it into the app's
# legislative_* tables. Replaces the desktop scraper.R -> leg_app_data.R ->
# RStudio Server DB step.
#
# Usage (from the repo root):
#   Rscript pipeline/legislation/run_legislation.R [--session 2027] [--dry-run]
#     --session   default: the current calendar year
#     --dry-run   scrape + check, write nothing to the DB
#
# Exit codes: 0 = loaded (or nothing to do: session not posted yet)
#             1 = error
#             3 = new names the name maps don't know: edit name_maps.R
#                 (and/or run make_new_legislators.R), then re-run
#
# DB connection: see kpd_connect() in data-raw/_live_db.R.
# Work files go to KPD_WORK_DIR (default: a temp dir).

suppressMessages({ library(DBI); library(tidyverse) })
here <- function(...) file.path("pipeline", "legislation", ...)
source(file.path("data-raw", "_live_db.R"))
source(here("name_maps.R")); source(here("scrape_lrc.R")); source(here("transform_lrc.R"))

args <- commandArgs(trailingOnly = TRUE)
arg_value <- function(flag) { i <- match(flag, args); if (is.na(i) || i == length(args)) NA else args[i + 1] }
year <- as.integer(coalesce(arg_value("--session"), format(Sys.Date(), "%Y")))
dry_run <- "--dry-run" %in% args
si <- session_info(year)
work_dir <- Sys.getenv("KPD_WORK_DIR", file.path(tempdir(), "lrc"))
t0 <- Sys.time()

if (!session_open(si)) {
  message(si$name, ": LRC hasn't posted ", si$stub, "/house_bills.html yet. Nothing to do.")
  quit(status = 0)
}

message("== Scraping ", si$name, " into ", work_dir)
paths <- scrape_session(si, work_dir)

con <- kpd_connect(write = !dry_run)
roster <- dbGetQuery(con, "SELECT * FROM legislative_legislators")
out <- transform_session(paths, roster, si)

message(sprintf("== %s: %d bills, %d actions, %d sponsorships, %d votes",
                si$name, nrow(out$metadata), nrow(out$actions), nrow(out$sponsors), nrow(out$votes)))

# ---- checks --------------------------------------------------------------
um <- out$unmatched
if (nrow(filter(um, kind == "sponsor"))) {
  message("WARNING: sponsors not in the roster (their sponsorships load without a legislator):")
  print(as.data.frame(filter(um, kind == "sponsor")))
}
if (nrow(filter(um, kind == "vote"))) {
  message("STOP: roll-call names that don't match any ", si$ga_col, " legislator:")
  print(as.data.frame(filter(um, kind == "vote")))
  message("Fix: add them to pipeline/legislation/name_maps.R (or run make_new_legislators.R --session ",
          year, " --write --write-db if they're new members), then re-run. Nothing was loaded.")
  quit(status = 3)
}
chk <- check_votes(out$votes, roster, si)
for (nm in names(chk$warn)) if (nrow(chk$warn[[nm]])) {
  message("WARNING: roll calls with ", nm, ":"); print(as.data.frame(chk$warn[[nm]]))
}
bad <- Filter(nrow, chk$stop)
if (length(bad)) {
  for (nm in names(bad)) { message("STOP: votes ", nm, ":"); print(as.data.frame(bad[[nm]])) }
  message("Fix the mapping in pipeline/legislation/name_maps.R (vote_id_overrides / *_name_map), then re-run. Nothing was loaded.")
  quit(status = 3)
}
prev <- dbGetQuery(con, "SELECT count(*) AS n FROM legislative_metadata WHERE session = $1", params = list(si$name))$n
if (prev > 0 && nrow(out$metadata) < 0.9 * prev) {
  stop(sprintf("Scrape found %d bills but the DB already has %d for %s. Refusing to shrink the session; check the scrape.",
               nrow(out$metadata), prev, si$name))
}

if (dry_run) { message("Dry run: nothing written."); quit(status = 0) }

dbWithTransaction(con, load_session(con, out, si))
message(sprintf("== Loaded %s in %.1f min.", si$name, as.numeric(difftime(Sys.time(), t0, units = "mins"))))
