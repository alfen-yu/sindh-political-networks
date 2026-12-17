# read the wikipedia page of every member of the 16th provincial assembly of sindh (raw)
# gets the infobox (relatives, offices), the categories and the text of the article, nothing is cleaned or dropped
# set the working directory to the phase_1 folder first (session > set working directory > to source file location)
# takes about 6 minutes, wikipedia is asked slowly on purpose

library(rvest)
library(tidyverse)

dir.create("data", showWarnings = FALSE)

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

# one member: the infobox, the links of the relatives, the categories and the article text
get_wiki = function(member, link) {
  Sys.sleep(1.5)   # be gentle with wikipedia
  raw = get_raw(link)
  if (is.null(raw)) return(tibble(member = member, link = link))
  p = read_html(raw, encoding = "UTF-8")
  xml2::xml_remove(html_elements(p, "style"))   # css code inside the page, not content

  # infobox: every row as "label: value"
  rows = html_elements(p, "table.infobox tr")
  label = html_text2(html_element(rows, "th"))
  cell = html_element(rows, "td")
  value = str_replace_all(html_text2(cell), "\n", "; ")
  has = !is.na(label) & !is.na(value)
  infobox = paste0(label[has], ": ", value[has], collapse = " | ")

  # the rows about family, with the wikipedia links of the relatives
  is_kin = has & str_detect(label, "(?i)\\b(relatives?|relations?|spouse|parents?|father|mother|children|child|siblings?|brother|sister|son|daughter)\\b")
  a = html_elements(cell[is_kin], "a")
  a_text = html_text(a)
  a_href = html_attr(a, "href")
  ok = !str_detect(a_text, "^\\[") & !str_detect(a_href, "^#")
  relative_links = if (sum(ok) == 0) "" else paste0(a_text[ok], " (", a_href[ok], ")", collapse = " | ")

  # categories at the bottom of the page, like "Sindh MPAs 2008-2013"
  categories = paste(html_text(html_elements(p, "#mw-normal-catlinks ul li a")), collapse = " | ")

  # the text of the article, one paragraph after the other
  paras = html_text2(html_elements(p, xpath = "//div[contains(@class, 'mw-parser-output')]//p[not(ancestor::table)]"))
  article = paste(paras[paras != ""], collapse = " || ")

  tibble(member = member, link = link, infobox = infobox, relative_links = relative_links,
         categories = categories, article = article)
}


# ---------- run ----------
members = read.csv("data/members_raw_wikipedia.csv") %>% filter(!is.na(link))
nrow(members)   # 161

families_raw = map2_dfr(members$member, members$link, get_wiki)

# quick checks
nrow(families_raw)                          # 161
sum(families_raw$infobox != "", na.rm = TRUE)         # members with an infobox
sum(families_raw$relative_links != "", na.rm = TRUE)  # members with relatives in the infobox

write.csv(families_raw, "data/families_raw_wikipedia.csv", row.names = FALSE, fileEncoding = "UTF-8")
