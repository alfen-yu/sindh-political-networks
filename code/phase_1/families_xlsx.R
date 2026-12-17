# put the families in one excel file that can be read: families.xlsx
# needs the package writexl: install.packages("writexl")
# set the working directory to the phase_1 folder first (session > set working directory > to source file location)

library(tidyverse)
library(writexl)

families = read.csv("data/families.csv")
members = read.csv("data/members_dynasty.csv")
rel = read.csv("data/relations.csv")
off = read.csv("data/offices.csv")
if (file.exists("data/terms.csv")) off = bind_rows(off, read.csv("data/terms.csv"))
people = read.csv("data/people_family.csv")

# one row for every family, the longest chains first
sheet_families = families %>%
  transmute(family, people, current_members = members, generations, first_year, last_year, years_in_office,
            parties, areas, chain, everybody = who)

# one row for every person of a family with the seats held
seats = off %>% filter(!is.na(start)) %>% arrange(start) %>% group_by(person_id) %>%
  summarise(seats = paste0(chamber, " ", start, "-", end, collapse = "; "), .groups = "drop")
sheet_people = people %>% filter(family %in% families$family) %>%
  left_join(seats, by = c("id" = "person_id")) %>%
  arrange(family, desc(gen)) %>%
  transmute(family, name, generation = gen, current_member = is_member, first_year, last_year, seats)

sheet_members = members %>%
  transmute(member, party, seat_type, constituency, area, family, dynastic_strict = strict, dynastic_broad = broad, dynastic_with_inferred_ties = strict_plus, first_year, terms)

sheet_ties = rel %>% transmute(person = a_name, relation, relative = b_name, type, confidence, source)

write_xlsx(list(families = sheet_families, people = sheet_people, members = sheet_members, ties = sheet_ties),
           "families.xlsx")
