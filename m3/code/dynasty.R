# are dynastic members more entrenched? compares the members with and without a relative who held office before them
# reads members_dynasty.csv and terms.csv / contests.csv, writes dynasty_summary.csv
# set the working directory to the phase_1 folder first (session > set working directory > to source file location)

library(tidyverse)
source("names.R")

members = read.csv("data/members_dynasty.csv")
people = read.csv("data/people_family.csv")
terms = read.csv("data/terms.csv")
contests = read.csv("data/contests.csv")

# the members with a seat in a constituency (the reserved seats have no election to compare)
m = members %>% filter(seat_type == "general") %>%
  mutate(id = people$id[match(member, people$name)],
         region = region(area),
         dynastic = ifelse(strict_plus, "dynastic", "not dynastic"))

# wins before 2024 and the result of the last election (2018)
m$prior_wins = map_int(m$id, ~ sum(terms$person_id == .x & terms$start < 2024))
m$contested = map_int(m$id, ~ n_distinct(contests$year[contests$person_id == .x & contests$year < 2024]))
last = contests %>% filter(year == 2018, place == "same region") %>% group_by(person_id) %>% slice_max(share, n = 1, with_ties = FALSE) %>% ungroup()
m$share_2018 = last$share[match(m$id, last$person_id)]
m$margin_2018 = last$margin[match(m$id, last$person_id)]

# ---------- how many are dynastic, and where ----------
table(members$strict, members$broad)
cat("strict:", sum(members$strict), " broad:", sum(members$broad), " strict + inferred:", sum(members$strict_plus), " of", nrow(members), "\n")
by_party = members %>% group_by(party) %>% summarise(members = n(), strict = sum(strict), dynastic = sum(strict_plus), share = round(mean(strict_plus), 3)) %>% arrange(desc(members))
by_party
by_seat = members %>% group_by(seat_type) %>% summarise(members = n(), dynastic = sum(strict_plus), share = round(mean(strict_plus), 3))
by_seat
by_region = m %>% group_by(region) %>% summarise(members = n(), dynastic = sum(strict_plus), share = round(mean(strict_plus), 3)) %>% arrange(desc(share))
by_region

# ---------- entrenchment: dynastic against not dynastic (general seats) ----------
summary_tab = m %>% group_by(dynastic) %>%
  summarise(members = n(), mean_prior_wins = round(mean(prior_wins), 2), share_with_prior_win = round(mean(prior_wins > 0), 3),
            share_3_or_more = round(mean(prior_wins >= 3), 3), median_share_2018 = round(median(share_2018, na.rm = TRUE), 3),
            median_margin_2018 = median(margin_2018, na.rm = TRUE), with_2018_result = sum(!is.na(share_2018)))
summary_tab

# a test, and a check that is not only about age: first year of any office
wilcox.test(prior_wins ~ dynastic, data = m, exact = FALSE)
fisher.test(table(m$dynastic, m$prior_wins > 0))
m %>% group_by(dynastic) %>% summarise(first_year_median = median(first_year, na.rm = TRUE))

# a first-time winner in 2024 with a relative in office: how many general seat members are in their first term at all
m %>% group_by(dynastic) %>% summarise(first_term_in_2024 = sum(prior_wins == 0), members = n())

write.csv(summary_tab, "data/dynasty_summary.csv", row.names = FALSE)
write.csv(m %>% select(member, party, constituency, region, dynastic, strict, broad, prior_wins, contested, share_2018, margin_2018), "data/members_entrenchment.csv", row.names = FALSE)
