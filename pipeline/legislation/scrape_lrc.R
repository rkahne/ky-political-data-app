# Scrape one regular session from the LRC record site into four CSVs.
# Ported from kentucky-political-data LEGISLATION/scraping-scripts/scraper.R:
# the parsing is unchanged; the session, paths and globals became arguments.
#
#   scrape_session(si, work_dir)  -> writes work_dir/PROCESSED/legislation-
#     {metadata,actions,house-votes,senate-votes}.csv and returns their paths.
#   session_open(si)              -> FALSE until LRC posts the session's bill list.
#
# Needs: tidyverse, rvest, curl, furrr, tabulapdf (Java).

suppressMessages({
  library(tidyverse); library(rvest); library(tabulapdf); library(curl); library(furrr)
})

session_info <- function(year) {
  yy <- sprintf("%02d", year %% 100)
  list(year = year, code = paste0(yy, "rs"), kyga = paste0("KYGA", yy), ga_col = paste0("ga_", yy),
       name = paste(year, "General Assembly"),
       stub = paste0("https://apps.legislature.ky.gov/record/", yy, "rs"))
}

session_open <- function(si) {
  h <- curl_fetch_memory(paste0(si$stub, "/house_bills.html"))
  h$status_code == 200
}

# ---- bill pages -------------------------------------------------------------

get_bill_list <- function(html) {
  html %>% html_nodes("p") %>% html_nodes("a") %>% html_text()
}

# LRC drops the odd connection; retry with backoff before giving up.
read_html_retry <- function(url, tries = 4) {
  for (i in seq_len(tries)) {
    res <- tryCatch(read_html(url), error = function(e) e)
    if (!inherits(res, "error")) return(res)
    if (i < tries) Sys.sleep(2^i)
  }
  stop("Failed after ", tries, " tries: ", url, " (", conditionMessage(res), ")")
}

get_bill_data <- function(num, stub) {
  html <- tryCatch(read_html_retry(str_glue("{stub}/{num}.html")), error = function(e) {
    warning(conditionMessage(e)); NULL
  })
  if (is.null(html)) return(NULL)  # skipped; the loader's shrink guard catches mass failures
  tables <- html %>% html_nodes("table") %>% html_table()

  ret_table <- tables[[1]] %>%
    rownames_to_column() %>%
    pivot_longer(cols = -rowname, names_to = "var", values_to = "val") %>%
    pivot_wider(names_from = rowname, values_from = val)
  names(ret_table) <- ret_table[1, ]
  ret_table <- ret_table[2, ] %>% select(-X1)
  if ("Sponsor" %in% names(ret_table)) ret_table <- rename(ret_table, Sponsors = Sponsor)

  if (length(tables) > 1) {
    actions <- tables[[2]] %>%
      rename(date = X1, action = X2) %>%
      mutate(action = map(action, function(a) {
        tibble(action = a %>% str_split("\\r\\n") %>% unlist() %>% str_trim())
      })) %>%
      unnest(action)
    ret_table %>% mutate(actions = map(`Last Action`, function(df) actions))
  } else {
    ret_table
  }
}

get_resolution_list <- function(stub, chamber = c("house", "senate")) {
  chamber <- match.arg(chamber)
  prefix_map <- if (chamber == "house") {
    c("House Resolution" = "hr", "House Joint Resolution" = "hjr", "House Concurrent Resolution" = "hcr")
  } else {
    c("Senate Resolution" = "sr", "Senate Joint Resolution" = "sjr", "Senate Concurrent Resolution" = "scr")
  }
  tibble(data = read_html_retry(str_glue("{stub}/{chamber}_resolutions.html")) %>%
           html_nodes("p") %>% html_text() %>% str_split("\r\n") %>% map(str_trim)) %>%
    mutate(res = map_lgl(data, ~ any(str_detect(., "Resolution")))) %>%
    filter(res == TRUE) %>%
    select(data) %>%
    mutate(partial = map(data, function(x) {
      x <- subset(x, x != "") %>% str_remove_all(",")
      prefix <- NA_character_
      for (pattern in names(prefix_map)) {
        if (str_detect(x[1], pattern)) { prefix <- prefix_map[[pattern]]; break }
      }
      x[1] <- as.character(parse_number(x[1]))
      paste0(prefix, x)
    })) %>%
    select(partial) %>% unnest(partial) %>% pull(partial)
}

# ---- roll-call PDFs ---------------------------------------------------------

get_vote <- function(txt, chamber = c("senate", "house"), pdf_dir) {
  chamber <- match.arg(chamber)
  bill_location <- file.path(pdf_dir, paste0(txt, ".pdf"))
  search_txt <- txt
  if (chamber == "house" && str_detect(txt, "HCR")) search_txt <- str_replace_all(txt, "HCR", "HC")

  n_pages <- tryCatch(get_n_pages(bill_location), error = function(e) NULL)
  if (is.null(n_pages)) return("No Vote")

  detect_fn <- if (chamber == "senate") {
    function(t) str_detect(t, "COMMONWEALTH OF KENTUCKY SENATE") &
      str_detect(str_replace_all(t, "\\s", ""), paste0("(PASS|ADOPT|FINALPASSAGE(OF)?)", str_to_upper(search_txt)))
  } else {
    function(t) str_detect(t, "Commonwealth of Kentucky\r\nHouse of Representatives") &
      str_detect(str_to_upper(str_replace_all(t, "\\s", "")),
                 regex("(PASS|ADOPT|FINALPASS|FORCONSENT|VETOOVERRIDE)", ignore_case = TRUE))
  }

  bill_txt <- tibble(p_num = 1:n_pages) %>%
    mutate(raw = map_chr(p_num, ~ extract_text(bill_location, pages = .))) %>%
    mutate(is_vote = map_lgl(raw, detect_fn)) %>%
    filter(is_vote == TRUE) %>% tail(1) %>% select(raw) %>% unlist()
  if (is.null(bill_txt) | is_empty(bill_txt)) return("No Vote")

  name_map   <- if (chamber == "senate") senate_name_map else house_name_map
  pass_label <- if (chamber == "senate") "PASSES" else "ABSTAINED"

  bill <- str_sub(bill_txt, str_locate(bill_txt, "YEAS :")[2], str_length(bill_txt)) %>%
    str_replace_all(name_map) %>%
    str_replace_all(": ([0-9]|[0-9][0-9])\r\n", "") %>%
    str_replace_all("\r\n", " ") %>%
    str_replace_all("NAYS", "\r\nNay") %>%
    str_replace_all(pass_label, "\r\nPass") %>%
    str_replace_all("NOT VOTING", "\r\nNv") %>%
    str_replace_all("YEA", "Yea") %>%
    str_replace_all("([A-Z])", "|\\1")

  bill_list <- bill %>% tokenize(tokenizer = tokenizer_line()) %>%
    str_replace_all("\\s+", " ") %>% str_trim(side = "both") %>% str_split("\\|") %>%
    map(function(l) subset(l, !str_trim(l) %in% c("Yea", "Nay", "Pass", "Nv", "")))
  names(bill_list) <- c("YEA", "NAY", "PASS", "NV")

  tibble(legislator = str_trim(unlist(bill_list)),
         vote = str_replace(names(unlist(bill_list)), "\\d+", ""),
         bill = txt)
}

# ---- vote modifications -----------------------------------------------------

vote_mods <- function(loc, cham) {
  mod <- extract_text(loc)
  if (str_detect(mod, "No vote modifications for this date.") |
      str_detect(mod, "No vote modifications have been recorded at this time.")) return(NA)
  mod <- str_split(mod, "\n")[[1]]
  mod <- mod[8:(length(mod)) - 2]
  if (any(str_detect(mod, "Page \\d"))) {
    page_num <- tibble(pg = which(str_detect(mod, "Page \\d")), end = map_dbl(pg, ~ . + 5)) %>%
      mutate(vals = map2(pg, end, ~ seq(.x, .y))) %>% pull(vals) %>% unlist()
    mod <- mod[-page_num]
  }
  mod_tibble <- tibble(raw = mod) %>%
    tibble::rowid_to_column() %>%
    mutate(rowid = if_else(str_detect(raw, "^Pass") | str_detect(raw, "^HB") | str_detect(raw, "^SB") |
                             str_detect(raw, "^Suspend") | str_detect(raw, "^\\d"), lag(rowid), rowid)) %>%
    nest(data = raw) %>%
    mutate(data = map(data, ~ paste(.$raw, collapse = ""))) %>%
    unnest(cols = data) %>%
    mutate(data = str_remove_all(data, "\r")) %>%
    select(raw = data) %>%
    mutate(legislator = str_extract(raw, "^(.+?),"), alterations = str_extract(raw, ",[\\s\\S]*$")) %>%
    select(legislator, alterations) %>%
    mutate(legislator = str_remove_all(legislator, ","), alterations = str_remove_all(alterations, "^,")) %>%
    mutate(across(everything(), str_trim)) %>%
    mutate(alterations = map(alterations, ~ tibble(alteration = str_trim(unlist(str_split(., ";")))))) %>%
    unnest(cols = alterations) %>%
    mutate(change = str_extract(alteration, "\\s\\S*\\s(.*)") %>% str_remove_all("\\d") %>% str_trim(),
           bill = str_extract(alteration, "^\\S*\\s\\d*")) %>%
    select(legislator, bill, change) %>%
    separate(change, c("motion", "to"), ",", fill = "right", extra = "merge") %>%
    mutate(across(everything(), str_trim)) %>%
    mutate(to = if_else(str_detect(to, "to"), str_extract(to, "to[\\s\\S]*$") %>% str_remove("to") %>% str_trim(), to)) %>%
    filter(motion %in% c("Pass", "", "Adopt")) %>%
    select(legislator, bill_num = bill, to) %>%
    mutate(bill_num = str_remove_all(bill_num, "\\s") %>% str_to_lower(), to = str_to_upper(to))
  strip <- if (cham == "S") "Senator " else "Representative "
  mod_tibble %>% mutate(legislator = str_replace_all(legislator, alter_name_map) %>% str_remove_all(strip))
}

process_vote_mods <- function(pdf_path, chamber_code) {
  if (!file.exists(pdf_path)) return(tibble(legislator = character(), bill_num = character(), to = character()))
  m <- vote_mods(pdf_path, chamber_code)
  if (!is_tibble(m)) return(tibble(legislator = character(), bill_num = character(), to = character()))
  m %>% filter(to %in% c("YEA", "NAY"))
}

# ---- one chamber's final votes (roll calls + modifications) ----------------

unnest_votes <- function(df, id_col, vote_col) {
  df %>% select(all_of(c(id_col, vote_col))) %>%
    filter(map_lgl(.data[[vote_col]], ~ "tbl" %in% class(.))) %>%
    unnest(all_of(vote_col))
}

latest_mods <- function(votes, mods, id_col) {
  votes %>%
    inner_join(mods, by = setNames(c("bill_num", "legislator"), c(id_col, "legislator"))) %>%
    select(all_of(id_col), legislator, vote = to) %>% distinct() %>%
    group_by(across(all_of(c(id_col, "legislator")))) %>% summarize(vote = last(vote), .groups = "drop")
}

# ---- the whole session ------------------------------------------------------

scrape_session <- function(si, work_dir, workers = 2) {
  pdf_dir <- file.path(work_dir, si$kyga, "RAW-PDFS")
  mod_dir <- file.path(work_dir, si$kyga, "VOTE-MOD")
  out_dir <- file.path(work_dir, si$kyga, "PROCESSED")
  walk(c(pdf_dir, mod_dir, out_dir), dir.create, recursive = TRUE, showWarnings = FALSE)
  stub <- si$stub

  plan(multisession, workers = workers)
  on.exit(plan(sequential), add = TRUE)
  opts <- furrr_options(packages = c("tidyverse", "rvest"), globals = c("get_bill_data", "read_html_retry"))
  bill_nums <- c(read_html_retry(str_glue("{stub}/house_bills.html")) %>% get_bill_list() %>%
                   subset(., . != "@LRCTweetBot") %>% map_chr(~ str_glue("hb{.}")),
                 read_html_retry(str_glue("{stub}/senate_bills.html")) %>% get_bill_list() %>%
                   subset(., . != "@LRCTweetBot") %>% map_chr(~ str_glue("sb{.}")))
  message(length(bill_nums), " bills")
  legislation <- tibble(bill_num = bill_nums) %>%
    mutate(bill_data = future_map(bill_num, get_bill_data, stub = stub, .options = opts)) %>%
    unnest(cols = c(bill_data))
  res_nums <- c(get_resolution_list(stub, "house"), get_resolution_list(stub, "senate"))
  message(length(res_nums), " resolutions")
  resolutions <- tibble(res_num = res_nums) %>%
    mutate(bill_data = future_map(res_num, get_bill_data, stub = stub, .options = opts)) %>%
    unnest(bill_data)
  plan(sequential)

  has_votes <- function(df) if ("Votes" %in% names(df)) !is.na(df$Votes) else rep(FALSE, nrow(df))
  votes <- legislation %>% filter(has_votes(legislation)) %>% select(bill_num)
  res_votes <- resolutions %>% filter(has_votes(resolutions)) %>% select(res_num)

  downloads <- tibble(id = c(votes$bill_num, res_votes$res_num)) %>%
    mutate(url = str_glue("{stub}/{id}/vote_history.pdf"), destfile = file.path(pdf_dir, paste0(id, ".pdf")))
  message(nrow(downloads), " roll-call PDFs")
  if (nrow(downloads)) {
    dl <- multi_download(downloads$url, downloads$destfile, progress = FALSE)
    bad <- dl %>% filter(!success | status_code != 200)
    if (nrow(bad)) warning(nrow(bad), " vote PDFs failed to download: ", paste(head(basename(bad$destfile), 10), collapse = ", "))
  }

  votes <- votes %>% mutate(senate_vote = map(bill_num, ~ get_vote(., "senate", pdf_dir)),
                            house_vote = map(bill_num, ~ get_vote(., "house", pdf_dir)))
  res_votes <- res_votes %>% mutate(senate_vote = map(res_num, ~ get_vote(., "senate", pdf_dir)),
                                    house_vote = map(res_num, ~ get_vote(., "house", pdf_dir)))

  for (ch in c("senate", "house")) {
    curl_download(str_glue("{stub}/{ch}_votes/leg_vote_mod.pdf"), file.path(mod_dir, paste0(ch, "-vote-mods.pdf")))
  }
  mods_s <- process_vote_mods(file.path(mod_dir, "senate-vote-mods.pdf"), "S")
  mods_h <- process_vote_mods(file.path(mod_dir, "house-vote-mods.pdf"), "H")

  empty_votes <- tibble(bill_num = character(), legislator = character(), vote = character(), bill = character())
  sv <- if (nrow(votes)) unnest_votes(votes, "bill_num", "senate_vote") else empty_votes
  hv <- if (nrow(votes)) unnest_votes(votes, "bill_num", "house_vote") else empty_votes
  srv <- if (nrow(res_votes)) unnest_votes(res_votes, "res_num", "senate_vote") %>% select(-bill) else tibble()
  hrv <- if (nrow(res_votes)) unnest_votes(res_votes, "res_num", "house_vote") %>% select(-bill) else tibble()

  senate_final <- sv %>%
    anti_join(mods_s, by = c("bill_num", "legislator")) %>%
    bind_rows(latest_mods(sv, mods_s, "bill_num")) %>%
    select(-any_of("bill")) %>%
    bind_rows(if (nrow(srv)) srv %>% anti_join(mods_s, by = c(res_num = "bill_num", "legislator")) %>%
                bind_rows(latest_mods(srv, mods_s, "res_num")) %>% rename(bill_num = res_num))
  house_final <- hv %>%
    anti_join(mods_h, by = c("bill_num", "legislator")) %>%
    bind_rows(latest_mods(hv, mods_h, "bill_num") %>% inner_join(hv %>% select(bill_num), by = "bill_num") %>% distinct()) %>%
    filter(legislator != ": 100") %>%
    select(-any_of("bill")) %>%
    bind_rows(if (nrow(hrv)) hrv %>% anti_join(mods_h, by = c(res_num = "bill_num", "legislator")) %>%
                bind_rows(latest_mods(hrv, mods_h, "res_num") %>% inner_join(hrv %>% select(res_num), by = "res_num") %>% distinct()) %>%
                rename(bill_num = res_num))

  paths <- c(metadata = "legislation-metadata.csv", actions = "legislation-actions.csv",
             house = "legislation-house-votes.csv", senate = "legislation-senate-votes.csv")
  paths <- setNames(file.path(out_dir, paths), names(paths))
  write_csv(senate_final, paths[["senate"]])
  write_csv(house_final, paths[["house"]])
  write_csv(legislation %>% select(-any_of("actions")), paths[["metadata"]])
  acts <- if ("actions" %in% names(legislation)) {
    legislation %>% select(bill_num, actions) %>% filter(!map_lgl(actions, is.null)) %>% unnest("actions")
  } else tibble(bill_num = character(), date = character(), action = character())
  write_csv(acts, paths[["actions"]])
  paths
}
