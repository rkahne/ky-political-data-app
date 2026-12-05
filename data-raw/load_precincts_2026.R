# Load 2026 precinct boundaries into PostGIS as `precincts_general_26`.
#
# Source: shapefiles/ky_precincts_2026_results (kentucky-political-data repo),
# 3,186 precincts on 2026 lines. That file is a wide RESULTS table; the app only
# needs the boundaries (results come from election_data), so it is reshaped to
# match `precincts_general_24`:
#   COUNTYFP  3-digit county FIPS ("21097" -> "097")
#   PRECINCT  SBE precinct code -- joins election_data."Precinct". Use PRECINCT,
#             not PREC_KEY: Covington (Kenton) codes shifted by one in 2026.
#   NAME      precinct name
# plus HD / SD / CD / REG, which the 2024 table lacks but are handy downstream.
# Geometry is made valid and transformed to EPSG:4269 like the 2024 layer.
#
# Usage:
#   Rscript data-raw/load_precincts_2026.R          # DRY RUN: validate join, print summary
#   Rscript data-raw/load_precincts_2026.R --write  # (re)create precincts_general_26
#
# Requires the dev SSH tunnel to be open (Postgres on 127.0.0.1:5433).

suppressMessages({
  library(DBI); library(RPostgres); library(dplyr); library(sf)
})

write_table <- "--write" %in% commandArgs(trailingOnly = TRUE)

SRC <- Sys.getenv(
  "KY_PRECINCTS_2026_SHP",
  "F:/robert_kahne/kentucky-political-data/shapefiles/ky_precincts_2026_results/ky_precincts_2026_results.shp"
)

# ---- connect -----------------------------------------------------------------
# Creating a new table needs the owner role on PostgreSQL 15+ (KPD_DB_KEYRING,
# default "kypolitics_db_owner"); the dry run only reads.
svc <- if (write_table) Sys.getenv("KPD_DB_KEYRING", "kypolitics_db_owner") else "kypolitics_db"
u  <- keyring::key_list(svc)$username[1]
pw <- keyring::key_get(svc, username = u)
con <- dbConnect(Postgres(), dbname = "kypolitics",
                 host = "127.0.0.1", port = 5433, user = u, password = pw)
on.exit(dbDisconnect(con), add = TRUE)
source(file.path("data-raw", "_live_db.R")); assert_live_db(con)  # refuse the retired PG13 server

# ---- read + reshape ----------------------------------------------------------
raw <- st_read(SRC, quiet = TRUE)
cat("Source precincts:", nrow(raw), " invalid geometries:", sum(!st_is_valid(raw)), "\n")

p26 <- raw |>
  transmute(
    COUNTYFP = substr(CNTY_FIPS, 3, 5),
    PRECINCT,
    NAME     = PREC_NAME,
    HD, SD, CD,
    REG      = as.integer(REG)
  ) |>
  st_make_valid() |>
  st_cast("MULTIPOLYGON") |>
  st_transform(4269)

stopifnot(all(st_is_valid(p26)), !anyDuplicated(paste(p26$COUNTYFP, p26$PRECINCT)))

# ---- validate join against election_data -------------------------------------
fips <- dbGetQuery(con, "SELECT * FROM fips")
ed <- dbGetQuery(con, 'SELECT DISTINCT county, "Precinct" FROM election_data
                       WHERE year = 2026 AND election = \'general\'') |>
  left_join(fips, by = "county") |>
  mutate(COUNTYFP = substr(as.character(fips), 3, 5))

keys <- st_drop_geometry(p26) |> select(COUNTYFP, PRECINCT)
unmatched_results <- anti_join(ed, keys, by = c("COUNTYFP", "Precinct" = "PRECINCT"))
unmatched_shapes  <- anti_join(keys, ed, by = c("COUNTYFP", "PRECINCT" = "Precinct"))
cat("2026 result precincts:", nrow(ed), " with a shape:", nrow(ed) - nrow(unmatched_results), "\n")
cat("Results without a shape (expect McCracken A125/A126, Fayette A202):\n")
print(unmatched_results |> select(county, Precinct))
cat("Shapes without results:", nrow(unmatched_shapes), "\n")

# ---- write -------------------------------------------------------------------
if (write_table) {
  st_write(p26, con, "precincts_general_26", delete_layer = TRUE, quiet = TRUE)
  dbExecute(con, 'CREATE INDEX IF NOT EXISTS idx_precincts_general_26_geom
                  ON precincts_general_26 USING GIST (geometry)')
  # The production app connects as shiny_app and reads this layer at startup.
  dbExecute(con, "GRANT SELECT ON precincts_general_26 TO shiny_app, kypolitics_dev")
  cat("\nWROTE precincts_general_26 (", nrow(p26), "rows ) to the database.\n")
} else {
  cat("\nDRY RUN -- nothing written. Re-run with --write to load.\n")
}
