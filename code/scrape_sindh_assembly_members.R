# scrape the members List of the 16th Provincial Assembly of Sindh

library(rvest)
library(tidyverse)

url = "https://en.wikipedia.org/wiki/List_of_members_of_the_16th_Provincial_Assembly_of_Sindh"
page = read_html(url)

# the members are in the only wikitable on the page
tab = html_table(html_element(page, "table.wikitable"), fill = TRUE)
names(tab) = c("district", "constituency", "colour", "party", "member", "ref")

members = tab %>%
  filter(party != "") %>%   # drops the "seat suspended" rows
  mutate(
    seat_type = case_when(
      district != "Reserved Seats" ~ "general",
      constituency == "Women" ~ "reserved women",
      TRUE ~ "reserved minorities"),
    # karachi is one district on the page, so take the area from the constituency name
    area = ifelse(seat_type == "general",
                  str_remove(str_remove(constituency, "^PS-[0-9]+ "), "-[IVX]+$"),
                  NA)
  ) %>%
  select(member, party, seat_type, constituency, district, area)

# quick checks
nrow(members)
table(members$seat_type)
table(members$party)

write.csv(members, "members.csv", row.names = FALSE)
