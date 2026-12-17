# scrape the members of the 16th provincial assembly of sindh from wikipedia (raw, nothing dropped)

library(rvest)
library(tidyverse)

dir.create("./data", showWarnings = FALSE)

url = "https://en.wikipedia.org/wiki/List_of_members_of_the_16th_Provincial_Assembly_of_Sindh"
page = read_html(url)

# the members are in the only wikitable on the page
wt = html_element(page, "table.wikitable")
tab = html_table(wt, fill = TRUE)
names(tab) = c("district", "constituency", "colour", "party", "member", "ref")

# link to the Wikipedia page of each member, read row by row so it stays with its own row
rows = html_elements(wt, "tr")[-1]   # skip the header row

get_link = function(row, name) {
  a = html_elements(row, "td a")
  a = a[html_text(a) == name]
  if (length(a) == 0) return(NA)
  html_attr(a[1], "href")
}

tab$link = map2_chr(rows, tab$member, get_link)

# quick checks
nrow(tab)               # 167
sum(!is.na(tab$link))   # 161

write.csv(tab, "./data/members_raw_wikipedia.csv", row.names = FALSE)

