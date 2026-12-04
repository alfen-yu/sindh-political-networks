# get the relatives that wikipedia already lists for each member
# set the working directory to this folder first (session > set working directory > to source file location)
# takes about 8 minutes, wikipedia is asked slowly on purpose

library(rvest)
library(tidyverse)

dir.create("../data", showWarnings = FALSE)

members = read.csv("../data/wiki_members.csv")

# wikipedia link of every member (members without a page are skipped)
url = "https://en.wikipedia.org/wiki/List_of_members_of_the_16th_Provincial_Assembly_of_Sindh"
page = read_html(url)
links = html_elements(page, "table.wikitable td a")
link_tab = tibble(member = html_text(links),
                  href = str_remove(html_attr(links, "href"), "^https://en.wikipedia.org")) %>%
  filter(str_detect(href, "^/wiki/"), !str_detect(href, ":")) %>%
  distinct(member, .keep_all = TRUE)

people = members %>% inner_join(link_tab, by = "member")
nrow(people)   # members that have a wikipedia page (161)

# read the family rows of one infobox
get_kin = function(member, href) {
  Sys.sleep(1.5)   # be gentle with wikipedia
  p = tryCatch(read_html(paste0("https://en.wikipedia.org", href)), error = function(e) NULL)
  if (is.null(p)) return(NULL)
  rows = html_elements(p, "table.infobox tr")
  out = list()
  for (r in rows) {
    label = html_text2(html_element(r, "th"))
    if (is.na(label) || !str_detect(label, "(?i)relati|spouse|parent|father|mother|children|sibling")) next
    cell = html_element(r, "td")
    names_linked = html_text(html_elements(cell, "a"))
    names_linked = names_linked[!str_detect(names_linked, "^\\[")]   # drop [1] style notes
    out[[length(out) + 1]] = tibble(
      member = member,
      label = label,
      text = html_text2(cell),
      linked_names = paste(names_linked, collapse = "; "))
  }
  bind_rows(out)
}

kin = map2_dfr(people$member, people$href, get_kin)
kin$text = str_remove_all(kin$text, "\\[[0-9a-z ]+\\]")

nrow(kin)
n_distinct(kin$member)   # members with at least one family row

write.csv(kin, "../data/wiki_families.csv", row.names = FALSE)
