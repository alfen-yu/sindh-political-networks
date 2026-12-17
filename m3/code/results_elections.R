# scrape the results of every sindh assembly election (1988 - 2018) from electionpakistani.com (raw)
# every candidate of every seat: name, party and votes, nothing is cleaned or dropped
# set the working directory to the phase_1 folder first (session > set working directory > to source file location)
# takes about 12 minutes, the website is asked slowly on purpose

library(rvest)
library(tidyverse)

dir.create("data", showWarnings = FALSE)

base = "https://www.electionpakistani.com"
years = c(1988, 1990, 1993, 1997, 2002, 2008, 2013, 2018)

# download a page (tries 3 times)
get_raw = function(url) {
  for (i in 1:3) {
    h = curl::new_handle(useragent = "Mozilla/5.0 (course project)")
    res = tryCatch(curl::curl_fetch_memory(url, handle = h), error = function(e) NULL)
    if (!is.null(res) && res$status_code == 200) return(res$content)
    Sys.sleep(3)
  }
  NULL
}

# one seat of one election: all candidates with party and votes
get_seat = function(year, file) {
  Sys.sleep(0.7)   # be gentle with the website
  raw = get_raw(paste0(base, "/ge", year, "/ps/", file))
  if (is.null(raw)) return(NULL)
  p = read_html(iconv(rawToChar(raw), from = "UTF-8", to = "UTF-8", sub = ""))   # a few pages have broken characters

  title = str_squish(html_text(html_element(p, "title")))
  seat = str_extract(title, "^PS[ -]?[0-9]+") %>% str_replace("^PS[ -]?", "PS-")
  district = str_squish(str_match(title, "^PS[ -]?[0-9]+\\s+(.*?)\\s+Election")[, 2])

  # the table with the candidates (header: Candidate Name, Party Name, Votes)
  tabs = html_table(html_elements(p, "table"), fill = TRUE)
  tab = keep(tabs, function(t) any(str_detect(names(t), "(?i)votes")) || any(str_detect(unlist(t[1, ]), "(?i)votes")))
  if (length(tab) == 0) return(NULL)
  tab = tab[[length(tab)]]
  if (!any(str_detect(names(tab), "(?i)votes"))) {   # header is in the first row
    names(tab) = unlist(tab[1, ]); tab = tab[-1, ]
  }
  names(tab)[1:3] = c("candidate", "party", "votes")

  tab %>% select(candidate, party, votes) %>%
    mutate(candidate = str_squish(candidate), party = as.character(party), votes = as.character(votes),
           year = year, seat = seat, district = district, .before = 1)
}

# the seats of one election that are not in the file yet: the index page lists them (from 2002 all 130 seats are tried, the index of 2013 is empty)
get_year = function(year, have) {
  if (year >= 2002) {
    files = paste0("PS-", 1:130, ".htm")
  } else {
    idx = read_html(get_raw(paste0(base, "/ge", year, "/ps/index.html")), encoding = "UTF-8")
    files = html_attr(html_elements(idx, "a"), "href")
    files = unique(files[str_detect(files, "^PS-[0-9]+\\.htm$")])
  }
  files = files[!str_remove(files, "\\.htm$") %in% have]
  print(c(year, length(files)))
  map_dfr(files, function(f) tryCatch(get_seat(year, f), error = function(e) { message("failed: ", year, " ", f); NULL }))
}


# ---------- run ----------
# the file is written after every election, so nothing is lost if it stops (the seats that are in it are not scraped again)
results = if (file.exists("data/results_raw_elections.csv")) read.csv("data/results_raw_elections.csv", colClasses = "character") %>% mutate(year = as.numeric(year)) else tibble()
for (y in years) {
  have = results$seat[results$year == y]
  results = bind_rows(results, get_year(y, have))
  write.csv(results, "data/results_raw_elections.csv", row.names = FALSE, fileEncoding = "UTF-8")
}

# quick checks
nrow(results)
results %>% group_by(year) %>% summarise(seats = n_distinct(seat), candidates = n())

write.csv(results, "data/results_raw_elections.csv", row.names = FALSE, fileEncoding = "UTF-8")
