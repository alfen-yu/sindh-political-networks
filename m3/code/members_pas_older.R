# scrape the members of the older sindh assemblies from the assembly website (raw): same as members_pas.R, for 2018, 2013, 2008 and 2002
# set the working directory to the phase_1 folder first (session > set working directory > to source file location)
# takes about 15 minutes, the website is asked slowly on purpose

library(rvest)
library(tidyverse)

dir.create("data", showWarnings = FALSE)

base = "https://www.pas.gov.pk"

# download a page (tries 3 times, the website sometimes drops the connection)
get_raw = function(url) {
  for (i in 1:3) {
    h = curl::new_handle(useragent = "Mozilla/5.0 (course project)")
    res = tryCatch(curl::curl_fetch_memory(url, handle = h), error = function(e) NULL)
    if (!is.null(res) && res$status_code == 200) return(res$content)
    Sys.sleep(3)
  }
  NULL
}

# "Father / Husband  Name:" becomes "father_husband_name"
tidy = function(x) {
  x %>% str_remove_all("\\(s\\)") %>% str_to_lower() %>%
    str_replace_all("[^a-z]+", "_") %>% str_remove_all("^_|_$")
}

# the "view detail" popup of one member
get_popup = function(aid, id) {
  Sys.sleep(1)   # be gentle with the website
  raw = get_raw(paste0(base, "/profile/details/", aid, "/", id))
  if (is.null(raw)) return(NULL)

  txt = rawToChar(raw)
  Encoding(txt) = "UTF-8"
  p = read_html(raw, encoding = "UTF-8")

  out = list(
    id = id,
    tenure = str_squish(str_match(txt, "Assembly Tenure\\s*:\\s*([^<\n]+)")[, 2]),
    photo = html_attr(html_element(p, "img.profile-img"), "src"))

  boxes = html_elements(p, "div.profile-card")
  for (b in boxes) {
    title = tidy(html_text2(html_element(b, "h5")))
    if (str_detect(title, "relatives")) next
    lines = str_squish(str_split(html_text2(b), "\n")[[1]])
    lines = lines[lines != ""][-1]

    if (title == "personal_information") {
      parts = str_split_fixed(lines, ":", 2)
      for (k in seq_along(lines)) out[[tidy(parts[k, 1])]] = str_squish(parts[k, 2])
    } else {
      out[[title]] = paste(lines, collapse = " | ")
    }
  }

  # a member can have several relatives, so they go into one cell: "Father: Name (assembly, period) | Uncle: ..."
  # the table under this title (the older pages have other tables too: seminars, conferences)
  tb = html_element(p, xpath = "//h5[contains(., 'Relatives in present')]/following::table[1]")
  if (!inherits(tb, "xml_missing")) {
    rel = html_table(tb) %>% mutate(across(everything(), ~ replace_na(as.character(.x), "")))
    period = if (ncol(rel) >= 4) rel[[4]] else ""   # the older tables have no period column
    out$relatives = paste0(rel[[1]], ": ", rel[[2]], " (", rel[[3]], ", ", period, ")", collapse = " | ")
  }

  as_tibble(out)
}

# one assembly: the list page and the popup of every member
get_assembly = function(aid) {
  page = read_html(get_raw(paste0(base, "/assembly-members-directory/", aid)))
  btn = html_elements(page, "a.view-detail")
  ids = html_attr(btn, "data-id")
  cards = html_element(btn, xpath = "ancestor::div[contains(@class, 'col-md-8')][1]")
  print(c(aid, length(ids)))

  pas_list = map_dfr(seq_along(ids), function(i) {
    ps = html_elements(cards[[i]], "p")
    tibble(id = ids[i],
           name = html_text2(html_element(cards[[i]], "h5")),
           label = str_extract(html_text(ps), "^[^:]+"),
           value = html_text2(html_element(ps, "strong")))
  }) %>%
    mutate(label = tidy(label)) %>%
    pivot_wider(names_from = label, values_from = value) %>%
    rename_with(~ paste0("list_", .x), -id) %>%
    mutate(assembly = aid, .before = 1)

  popup = map_dfr(ids, function(i) get_popup(aid, i))
  left_join(pas_list, popup, by = "id")
}


# ---------- run ----------
# 32 = 2018 - 2023, 31 = 2013 - 2018, 19 = 2008 - 2013, 9 = 2002 - 2007
older = map_dfr(c(32, 31, 19, 9), function(a) tryCatch(get_assembly(a), error = function(e) { print(e); NULL }))

# quick checks
nrow(older)
table(older$assembly)
sum(!is.na(older$relatives))   # members with relatives

write.csv(older, "data/members_raw_pas_older.csv", row.names = FALSE, fileEncoding = "UTF-8")
