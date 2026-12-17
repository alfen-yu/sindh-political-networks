# find the seats held by the people of the families in the election results (1988 - 2018)
# reads people.csv and results_raw_elections.csv, writes terms.csv (seats won) and contests.csv (every time a person stood)
# set the working directory to the phase_1 folder first (session > set working directory > to source file location)

library(tidyverse)
library(igraph)
source("names.R")

people = read.csv("data/people.csv")
members = read.csv("data/members.csv")
rel = read.csv("data/relations.csv")

# ---------- the results: winner, margin and vote share of every seat ----------
res = read.csv("data/results_raw_elections.csv") %>%
  mutate(votes = as.numeric(str_remove_all(votes, "[^0-9]"))) %>% filter(!is.na(votes)) %>%
  group_by(year, seat) %>% arrange(desc(votes), .by_group = TRUE) %>%
  mutate(rank = row_number(), won = rank == 1, margin = votes[1] - ifelse(n() > 1, votes[2], 0), share = round(votes / sum(votes), 3)) %>%
  ungroup() %>%
  mutate(key = map_chr(candidate, key), region = region(district), last = word(key, -1))

# ---------- where does a family sit? the regions of its current members ----------
g = graph_from_data_frame(rel %>% select(a, b), directed = FALSE, vertices = data.frame(id = people$id))
people$family = components(g)$membership
family_regions = members %>% mutate(family = people$family[row_number()], r = region(area)) %>%
  filter(!is.na(r)) %>% group_by(family) %>% summarise(regions = list(unique(r)))

people$key = map_chr(people$name, key)
people$last = word(people$key, -1)

# ---------- every candidate with the name of somebody from the families ----------
contests = map_dfr(seq_len(nrow(people)), function(i) {
  h = res %>% filter(last == people$last[i]) %>% filter(map_lgl(key, ~ same_name(.x, people$key[i])))
  if (nrow(h) == 0) return(NULL)
  h %>% mutate(person_id = people$id[i], name = people$name[i], family = people$family[i])
}) %>%
  left_join(family_regions, by = "family") %>%
  mutate(place = case_when(map2_lgl(region, regions, ~ .x %in% .y) ~ "same region",
                           map_lgl(regions, is.null) ~ "unknown", TRUE ~ "other region")) %>%
  select(person_id, name, year, seat, district, candidate, party, votes, rank, won, margin, share, place)

# the people who stood in the same region as their family are the same person, the others are not trusted
period = tibble(year = c(1988, 1990, 1993, 1997, 2002, 2008, 2013, 2018), end = c(1990, 1993, 1996, 1999, 2007, 2013, 2018, 2023))
terms = contests %>% filter(won, place == "same region") %>% left_join(period, by = "year") %>%
  transmute(person_id, name, chamber = "Sindh Assembly", start = year, end, period_raw = paste("won", seat, district, year), source = "election results",
            seat, district, party, votes, margin, share)

# ---------- checks ----------
nrow(contests); nrow(terms)
table(contests$place)
# names that matched in another region: look at them by hand
contests %>% filter(place != "same region", won) %>% select(name, year, seat, district, candidate, party) %>% print(n = 60)

write.csv(contests, "data/contests.csv", row.names = FALSE, fileEncoding = "UTF-8")
write.csv(terms, "data/terms.csv", row.names = FALSE, fileEncoding = "UTF-8")
