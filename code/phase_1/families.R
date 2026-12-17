# group the people into families (connected by a documented tie) and measure the dynasties
# reads the files of relations.R (and terms.csv when it exists), writes families.csv and members_dynasty.csv
# set the working directory to the phase_1 folder first (session > set working directory > to source file location)

library(tidyverse)
library(igraph)

members = read.csv("data/members.csv")
people = read.csv("data/people.csv")
rel = read.csv("data/relations.csv")
off = read.csv("data/offices.csv")
if (file.exists("data/terms.csv")) off = bind_rows(off, read.csv("data/terms.csv") %>% mutate(source = "election results"))
off$end = pmin(off$end, 2026)   # terms that are still running count until now

# how many generations the relative is above (+) or below (-) the member: "b is the <relation> of a"
offset = function(r) case_when(
  str_detect(r, "(grand)?(son|daughter)s?.?in.law|child.?in.law") ~ -1,
  str_detect(r, "(father|mother|parent).?in.law") ~ 1,
  str_detect(r, "in.law") ~ 0,
  str_detect(r, "great.?grand") ~ 3,
  str_detect(r, "grand(son|daughter|child)") ~ -2,
  str_detect(r, "grand") ~ 2,
  str_detect(r, "(mother|father)s? .*(brother|sister)|uncle|aunt|father|mother|parent") ~ 1,
  str_detect(r, "nephew|niece|son|daughter|child") ~ -1,
  str_detect(r, "brother|sister|sibling|cousin|spouse|wife|husband") ~ 0,
  TRUE ~ NA_real_)
rel$offset = offset(rel$relation)

# ---------- 1. families = connected parts ----------
g = graph_from_data_frame(rel %>% select(a, b), directed = FALSE, vertices = data.frame(id = people$id))
people$family = components(g)$membership
sizes = table(people$family)
people$family_size = as.integer(sizes[as.character(people$family)])

# generation of everybody, walking along the ties from one person of the family (the first member)
people$gen = NA_real_
for (f in unique(people$family[people$family_size > 1])) {
  ids = people$id[people$family == f]
  start = ids[which(people$is_member[match(ids, people$id)])[1]]
  if (is.na(start)) start = ids[1]
  people$gen[people$id == start] = 0
  repeat {
    changed = FALSE
    for (k in seq_len(nrow(rel))) {
      if (is.na(rel$offset[k]) || !(rel$a[k] %in% ids)) next
      ga = people$gen[people$id == rel$a[k]]; gb = people$gen[people$id == rel$b[k]]
      if (!is.na(ga) && is.na(gb)) { people$gen[people$id == rel$b[k]] = ga + rel$offset[k]; changed = TRUE }
      if (is.na(ga) && !is.na(gb)) { people$gen[people$id == rel$a[k]] = gb - rel$offset[k]; changed = TRUE }
    }
    if (!changed) break
  }
}


# ---------- 2. seats held: first and last year of everybody ----------
span = off %>% filter(!is.na(start)) %>% group_by(person_id) %>%
  summarise(first_year = min(start), last_year = max(end), terms = n(), .groups = "drop")
people = people %>% left_join(span, by = c("id" = "person_id"))
# a current member is in office in 2024
people$first_year = ifelse(people$is_member & (is.na(people$first_year) | people$first_year > 2024), 2024, people$first_year)
people$last_year = ifelse(people$is_member, pmax(people$last_year, 2024, na.rm = TRUE), people$last_year)
people$held_office = people$is_member | !is.na(people$first_year)


# ---------- 3. is a member dynastic? ----------
# strict: a close blood relative held elected office before them or at the same time
# broad: the same, and relatives by marriage count too
close = "father|mother|parent|son|daughter|child|brother|sister|sibling|grand|uncle|aunt|cousin|nephew|niece"
rel_long = bind_rows(rel %>% transmute(person = a, other = b, relation, type, confidence),
                     rel %>% transmute(person = b, other = a, relation, type, confidence))

# strict and broad use the documented ties only, the "plus" columns also use ties inferred from the father's name
flag = rel_long %>%
  left_join(people %>% select(id, o_first = first_year, o_held = held_office), by = c("other" = "id")) %>%
  left_join(people %>% select(id, p_first = first_year), by = c("person" = "id")) %>%
  filter(o_held, is.na(p_first) | is.na(o_first) | o_first <= p_first) %>%
  group_by(person) %>%
  summarise(strict = any(type == "blood" & str_detect(relation, close) & confidence == "documented"),
            broad = any(type %in% c("blood", "marriage") & confidence == "documented"),
            strict_plus = any(type == "blood" & str_detect(relation, close)), .groups = "drop")

# ---------- 4. one row for every family ----------
chain = function(ids) {
  p = people %>% filter(id %in% ids) %>% arrange(desc(gen), first_year)
  paste0(p$name, ifelse(is.na(p$first_year), "", paste0(" (", p$first_year, "-", p$last_year, ")")), collapse = " > ")
}

years_covered = function(ids) {
  o = off %>% filter(person_id %in% ids, !is.na(start))
  if (nrow(o) == 0) return(NA)
  length(unique(unlist(map2(o$start, o$end, seq))))
}

families = people %>% filter(family_size > 1) %>% group_by(family) %>%
  summarise(people = n(), members = sum(is_member), with_office = sum(held_office),
            generations = ifelse(all(is.na(gen)), NA, max(gen, na.rm = TRUE) - min(gen, na.rm = TRUE) + 1),
            first_year = suppressWarnings(min(first_year, na.rm = TRUE)), last_year = suppressWarnings(max(last_year, na.rm = TRUE)),
            terms = sum(terms, na.rm = TRUE),
            who = paste(name, collapse = ", "), ids = list(id), .groups = "drop") %>%
  mutate(first_year = ifelse(is.infinite(first_year), NA, first_year), last_year = ifelse(is.infinite(last_year), NA, last_year),
         years_in_office = map_dbl(ids, years_covered), chain = map_chr(ids, chain)) %>%
  left_join(members %>% mutate(fam = people$family[match(member, people$name)]) %>% group_by(fam) %>%
              summarise(parties = paste(unique(na.omit(party)), collapse = "/"), areas = paste(unique(na.omit(area)), collapse = "/")),
            by = c("family" = "fam")) %>%
  arrange(desc(with_office), desc(people)) %>%
  select(-ids)

members_dynasty = members %>%
  mutate(id = match(member, people$name), family = people$family[id], family_size = people$family_size[id],
         first_year = people$first_year[id], terms = people$terms[id]) %>%
  left_join(flag, by = c("id" = "person")) %>%
  mutate(strict = replace_na(strict, FALSE), broad = replace_na(broad, FALSE) | strict,
         strict_plus = replace_na(strict_plus, FALSE) | strict,
         family = ifelse(family_size > 1, family, NA)) %>%
  select(-id)


# ---------- quick checks ----------
nrow(families)
sum(members_dynasty$strict)    # dynastic members, strict
sum(members_dynasty$broad)     # dynastic members, broad
head(families %>% select(family, people, members, generations, first_year, last_year, years_in_office), 10)

write.csv(people %>% select(-family_size), "data/people_family.csv", row.names = FALSE, fileEncoding = "UTF-8")
write.csv(families, "data/families.csv", row.names = FALSE, fileEncoding = "UTF-8")
write.csv(members_dynasty, "data/members_dynasty.csv", row.names = FALSE, fileEncoding = "UTF-8")
