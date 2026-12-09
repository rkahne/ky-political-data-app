# Turn the scraper's CSVs into the four app tables.
# Ported from kentucky-political-data LEGISLATION/analysis/leg_app_data.R; the
# logic is unchanged except that rows which can't be matched to a legislator
# are returned in $unmatched instead of being dropped silently.
#
#   transform_session(paths, roster, si) -> list(votes, sponsors, actions,
#                                                metadata, unmatched)
#   roster: legislative_legislators rows (legislator_id, name, ga_YY ...)

suppressMessages({ library(tidyverse); library(janitor); library(lubridate) })

transform_session <- function(paths, roster, si) {
  rd <- function(p) read_csv(p, show_col_types = FALSE, col_types = cols(.default = col_character()))
  legislation <- rd(paths[["metadata"]]) %>% clean_names()
  actions <- rd(paths[["actions"]]) %>% clean_names()
  house_votes <- rd(paths[["house"]])
  senate_votes <- rd(paths[["senate"]])
  legislators <- roster %>% filter(coalesce(as.logical(.data[[si$ga_col]]), FALSE))
  if (!nrow(legislators)) stop("No legislators flagged ", si$ga_col, " in legislative_legislators. ",
                               "Run make_new_legislators.R --session ", si$year, " --write --write-db first.")

  # ---- sponsors ----
  sponsors <- legislation %>%
    select(bill_num, sponsors) %>%
    filter(!is.na(sponsors)) %>%
    mutate(sponsors = str_split(sponsors, "\\r\\n\\s")) %>%
    unnest(cols = c(sponsors)) %>%
    mutate(sponsors = str_trim(sponsors) %>% str_remove_all(",")) %>%
    mutate(sponsors = coalesce(unname(sponsor_fixes[sponsors]), sponsors) %>% str_trim()) %>%
    filter(sponsors != "") %>%
    left_join(legislators %>% select(legislator_id, sponsors = name), by = "sponsors")
  chief <- sponsors %>% group_by(bill_num) %>% slice(1) %>% ungroup()
  sponsor_table <- sponsors %>%
    transmute(bill_num, legislator_id, session = si$name) %>%
    left_join(chief %>% transmute(bill_num, legislator_id, chief_sponsor = TRUE), by = c("bill_num", "legislator_id")) %>%
    replace_na(list(chief_sponsor = FALSE))
  # Committees ("Licensing, Occupations, and ...") and bills by request also
  # land here; only person-shaped names ("X. Surname") count as unmatched.
  unmatched_sponsors <- sponsors %>%
    filter(is.na(legislator_id), str_detect(sponsors, "^[A-Z][A-Za-z]{0,2}\\. ")) %>%
    count(who = sponsors, sort = TRUE) %>% mutate(kind = "sponsor")

  # ---- votes ----
  recode <- function(x, map) coalesce(unname(map[x]), x)
  votes_raw <- bind_rows(
    house_votes %>% mutate(chamber = "house", legislator = recode(legislator, vote_house_surname)),
    senate_votes %>% mutate(chamber = "senate", legislator = recode(legislator, vote_senate_surname))
  ) %>%
    filter(!is.na(legislator)) %>%
    mutate(legislator = recode(legislator, vote_name_fixes)) %>%
    left_join(legislators %>% transmute(legislator_id, legislator = str_trim(str_sub(name, 3))) %>%
                distinct(legislator, .keep_all = TRUE), by = "legislator") %>%
    mutate(legislator_id = coalesce(unname(vote_id_overrides[legislator]), legislator_id))
  unmatched_votes <- votes_raw %>% filter(is.na(legislator_id)) %>%
    count(who = legislator, sort = TRUE) %>% mutate(kind = "vote")
  votes_table <- votes_raw %>%
    filter(!is.na(legislator_id)) %>%
    transmute(bill_num, legislator, vote, chamber, legislator_id, session = si$name)

  # ---- actions ----
  actions_table <- actions %>% transmute(bill_num, date = mdy(date), action, session = si$name)

  # ---- metadata ----
  pass_flag <- function(ch, min_yea) {
    votes_table %>% filter(chamber == ch) %>% count(bill_num, vote) %>%
      pivot_wider(names_from = vote, values_from = n, values_fill = 0) %>%
      mutate(YEA = if ("YEA" %in% names(.)) YEA else 0, NAY = if ("NAY" %in% names(.)) NAY else 0,
             flag = YEA / (YEA + NAY) > 0.5 & YEA > min_yea) %>%
      select(bill_num, flag)
  }
  passed <- actions_table %>%
    mutate(p = str_detect(action, "signed by Governor|delivered to Governor|became law|delivered to Secretary of State|filed without Govenor's signature with the Secretary of State|vetoed|line items veteoed|enrolled|Vetoed")) %>%
    group_by(bill_num) %>% summarize(passed = any(p))
  col_or_na <- function(df, col) if (col %in% names(df)) df[[col]] else NA_character_
  metadata_table <- legislation %>%
    transmute(bill_num, last_action, title,
              bill_summary = col_or_na(legislation, "summary_of_original_version"),
              index_headings = col_or_na(legislation, "index_headings_of_original_version"),
              veto = 0) %>%
    mutate(across(where(is.character), str_trim)) %>%
    left_join(pass_flag("house", 40) %>% rename(passed_house = flag), by = "bill_num") %>%
    left_join(pass_flag("senate", 16) %>% rename(passed_senate = flag), by = "bill_num") %>%
    left_join(passed, by = "bill_num") %>%
    replace_na(list(passed_house = FALSE, passed_senate = FALSE)) %>%
    filter(!is.na(title)) %>%
    mutate(session = si$name)

  list(votes = votes_table, sponsors = sponsor_table, actions = actions_table, metadata = metadata_table,
       unmatched = bind_rows(unmatched_votes, unmatched_sponsors))
}

# Replace one session's rows in the four tables and stamp legislative_update_day.
# Call inside a transaction: dbWithTransaction(con, load_session(con, out, si)).
load_session <- function(con, out, si) {
  num01 <- function(x) as.numeric(as.logical(x))
  chr01 <- function(x) as.character(as.integer(as.logical(x)))
  tables <- list(
    legislative_metadata = out$metadata %>%
      mutate(veto = as.numeric(veto), passed_house = chr01(passed_house), passed_senate = chr01(passed_senate),
             passed = chr01(passed)),
    legislative_actions  = out$actions,
    legislative_sponsors = out$sponsors %>% mutate(legislator_id = as.numeric(legislator_id), chief_sponsor = num01(chief_sponsor)),
    legislative_votes    = out$votes %>% mutate(legislator_id = as.numeric(legislator_id))
  )
  for (tb in names(tables)) {
    old <- DBI::dbExecute(con, sprintf("DELETE FROM %s WHERE session = $1", tb), params = list(si$name))
    DBI::dbAppendTable(con, tb, as.data.frame(tables[[tb]]))
    message(sprintf("  %-22s %6d -> %6d rows", tb, old, nrow(tables[[tb]])))
  }
  DBI::dbExecute(con, "DELETE FROM legislative_update_day")
  DBI::dbExecute(con, "INSERT INTO legislative_update_day VALUES ($1)", params = list(Sys.Date()))
  invisible(TRUE)
}

# Sanity checks on the matched votes. Absent members are listed as NOT VOTING,
# so a full roll call names every seat (2026: always exactly 100 / 38).
# Returns a named list of problem tables; `stop` ones block the load, `warn`
# ones are only reported (a short roll call can be a vacant seat).
SEATS <- c(house = 100, senate = 38)
check_votes <- function(votes, roster, si) {
  cur <- roster %>% filter(coalesce(as.logical(.data[[si$ga_col]]), FALSE)) %>%
    transmute(legislator_id, roster_name = name, roster_chamber = tolower(chamber))
  v <- votes %>% left_join(cur, by = "legislator_id")
  sizes <- votes %>% count(chamber, bill_num, name = "names") %>% mutate(seats = SEATS[chamber])
  list(
    stop = list(
      `credited to someone not serving this session` =
        v %>% filter(is.na(roster_chamber)) %>% count(chamber, printed = legislator, legislator_id, name = "votes"),
      `credited to a member of the other chamber` =
        v %>% filter(!is.na(roster_chamber), roster_chamber != chamber) %>%
          count(chamber, printed = legislator, legislator_id, roster_name, name = "votes"),
      `same legislator twice in one roll call` =
        v %>% count(chamber, bill_num, legislator_id, roster_name) %>% filter(n > 1) %>%
          group_by(chamber, legislator_id, roster_name) %>%
          summarize(roll_calls = n(), example_bill = first(bill_num), .groups = "drop"),
      `more names than seats` = sizes %>% filter(names > seats)
    ),
    warn = list(
      `fewer names than seats (vacancy, or a dropped name)` =
        sizes %>% filter(names < seats) %>% count(chamber, names, seats, name = "roll_calls")
    )
  )
}
