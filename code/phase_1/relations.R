# build the family ties of the members of the 16th assembly from the two raw files (assembly website + wikipedia)
# writes members.csv (the 168 members), people.csv (everybody), relations.csv (who is related to whom) and offices.csv (seats held, with years)
# set the working directory to the phase_1 folder first (session > set working directory > to source file location)

library(tidyverse)
library(igraph)

wiki = read.csv("data/members_raw_wikipedia.csv") %>% filter(party != "")
fam = read.csv("data/families_raw_wikipedia.csv")
pas = read.csv("data/members_raw_pas.csv")


source("names.R")   # key(), same_name(), loose_name()


# ---------- 1. one list of the members: wikipedia first, then the ones that only the assembly website has ----------
seat_no = function(x) as.numeric(str_extract(x, "(?<=PS[- ])[0-9]+"))
wiki$seat_no = seat_no(wiki$constituency)
pas$seat_no = seat_no(pas$constituency)
pas$pas_name = str_squish(str_remove(pas$name, "^(Mr|Mrs|Ms|Miss|Dr)\\.?\\s+"))
pas$party_short = recode(pas$party_affiliation, "Pakistan Peoples Party Parliamentarians" = "PPP", "Muttahida Qomi Movement Pakistan" = "MQM-P")
wiki$key = map_chr(wiki$member, key)
pas$key = map_chr(pas$name, key)

wiki$pas_row = NA_integer_
# first round: the general seats by seat number (the name decides when the website gives the same number twice), the reserved ones by name
for (i in seq_len(nrow(wiki))) {
  if (!is.na(wiki$seat_no[i])) {
    j = which(pas$seat_no == wiki$seat_no[i])
    if (length(j) > 1) j = j[map_lgl(pas$key[j], ~ same_name(.x, wiki$key[i]) || loose_name(.x, wiki$key[i]))]
  } else {
    j = which(is.na(pas$seat_no) & map_lgl(pas$key, ~ same_name(.x, wiki$key[i]) || subset_name(.x, wiki$key[i])))
  }
  if (length(j) == 1 && !j %in% wiki$pas_row) wiki$pas_row[i] = j
}
# second round: what is left, by loose name and party
for (i in which(is.na(wiki$pas_row))) {
  free = setdiff(seq_len(nrow(pas)), wiki$pas_row)
  j = free[map_lgl(pas$key[free], ~ loose_name(.x, wiki$key[i])) & is.na(pas$seat_no[free]) == is.na(wiki$seat_no[i]) & pas$party_short[free] == wiki$party[i]]
  if (length(j) == 1) { wiki$pas_row[i] = j; cat("loose match:", wiki$member[i], "=", pas$name[j], "\n") }
}

area_of = function(constituency) str_remove(str_remove(constituency, "^PS[- ][0-9]+ "), "-[IVX]+$")

members_wiki = wiki %>%
  mutate(pas_name = pas$pas_name[pas_row], father_husband = pas$father_husband_name[pas_row],
         seat_type = case_when(!is.na(seat_no) ~ "general", constituency == "Women" ~ "reserved women", TRUE ~ "reserved minorities"),
         area = ifelse(seat_type == "general", area_of(constituency), NA),
         source = ifelse(is.na(pas_row), "wikipedia", "both")) %>%
  select(member, key, pas_name, party, seat_type, constituency, district, area, father_husband, link, pas_row, source)

pas_only = pas %>% mutate(row = row_number()) %>% filter(!row %in% wiki$pas_row) %>%
  transmute(member = pas_name, key, pas_name, party = party_short,
            seat_type = case_when(!is.na(seat_no) ~ "general", str_detect(constituency, "^RSW") ~ "reserved women", TRUE ~ "reserved minorities"),
            constituency, district = NA_character_, area = ifelse(!is.na(seat_no), area_of(constituency), NA),
            father_husband = father_husband_name, link = NA_character_, pas_row = row, source = "assembly website")

members = bind_rows(members_wiki, pas_only)
cat("members:", nrow(members), "\n"); print(table(members$seat_type)); print(table(members$source))


# ---------- 2. people: the members first, relatives are added when they show up ----------
key_pas = map_chr(ifelse(is.na(members$pas_name), "", members$pas_name), key)
people = tibble(id = seq_len(nrow(members)), name = members$member, key = members$key, key2 = key_pas, is_member = TRUE)

# the id of a person we already have (NA if not)
find_id = function(name) {
  k = key(name)
  if (k == "") return(NA_integer_)
  hit = which(map_lgl(people$key, ~ same_name(.x, k)) | map_lgl(people$key2, ~ same_name(.x, k)))
  if (length(hit) >= 1) people$id[hit[1]] else NA_integer_
}

# the id of a person, a new person is added when we do not have them yet
get_id = function(name) {
  found = find_id(name)
  if (!is.na(found)) return(found)
  k = key(name)
  if (k == "") return(NA_integer_)
  id = nrow(people) + 1
  people <<- bind_rows(people, tibble(id = id, name = str_squish(str_remove_all(name, "\\[.*?\\]|\\(.*?\\)")), key = k, key2 = "", is_member = FALSE))
  id
}


# ---------- 3. ties from the assembly website: "Father: Name (Chamber, years) | Uncle: ..." ----------
chamber = function(x) case_when(
  str_detect(x, "(?i)national|majlis") ~ "National Assembly",
  str_detect(x, "(?i)senate") ~ "Senate",
  str_detect(x, "(?i)legislative") ~ "Sindh Legislative Assembly (before 1955)",
  str_detect(x, "(?i)provincial") ~ "Sindh Assembly",
  TRUE ~ x)

# "1997-99, 2002-07 & 2013-2014" -> one row for every term
terms = function(p) {
  m = str_match_all(p, "([0-9]{4})(?:\\s*-\\s*([0-9]{2,4}))?")[[1]]
  if (nrow(m) == 0) return(tibble(start = NA_real_, end = NA_real_))
  start = as.numeric(m[, 2])
  e = as.numeric(m[, 3])
  end = ifelse(is.na(e), start, ifelse(e < 100, floor(start / 100) * 100 + e + ifelse(e < start %% 100, 100, 0), e))
  tibble(start = start, end = end)
}

kin_words = "father|mother|brother|sister|son|daughter|uncle|aunt|cousin|nephew|niece|grand|husband|wife|spouse|in.?law|parent|child"
parse_pas = function(d) d %>% filter(!is.na(relatives)) %>% select(name, relatives) %>%
  mutate(entry = str_split(relatives, " \\| ")) %>% unnest(entry) %>%
  mutate(m = str_match(entry, "^(.*?): (.*) \\((.*?)\\)$"),
         relation = str_to_lower(m[, 2]), relative = str_squish(m[, 3]), place = m[, 4]) %>%
  filter(str_detect(relation, kin_words)) %>%   # not the seminars and conferences of the older pages
  mutate(chamber = chamber(str_extract(place, "^[^,]+")), period = str_squish(str_remove(place, "^[^,]+,?")))

pas_ties = parse_pas(pas)
pas_ties$member_id = match(str_squish(str_remove(pas_ties$name, "^(Mr|Mrs|Ms|Miss|Dr)\\.?\\s+")), members$pas_name)
pas_ties$relative_id = map_int(pas_ties$relative, get_id)

offices_pas = pas_ties %>% rowwise() %>%
  mutate(t = list(terms(period))) %>% unnest(t) %>% ungroup() %>%
  transmute(person_id = relative_id, chamber, start, end, period_raw = period, source = "assembly website")


# ---------- 4. ties from the wikipedia infobox: "Spouse: Name | Children: A; B | Relations: C (brother)" ----------
kin_label = "(?i)^(relatives?|relations?|spouse|parents?|father|mother|children|child|siblings?|brother|sister|son|daughter)$"

wiki_ties = fam %>% filter(infobox != "") %>% select(member, infobox) %>%
  mutate(row = str_split(infobox, " \\| ")) %>% unnest(row) %>%
  mutate(label = str_squish(str_extract(row, "^[^:]+")), value = str_trim(str_remove(row, "^[^:]+:"))) %>%
  filter(str_detect(label, kin_label)) %>%
  mutate(entry = str_split(value, ";")) %>% unnest(entry) %>%
  mutate(entry = str_squish(str_remove_all(entry, "\\[[^\\]]*\\]")),
         relative = str_squish(str_remove(entry, "\\s*\\([^)]*\\)$")),
         relation = str_to_lower(str_match(entry, "\\(([^)]*)\\)$")[, 2]),
         relation = ifelse(is.na(relation), str_to_lower(str_remove(label, "\\(s\\)")), relation)) %>%
  filter(relative != "", !str_detect(relative, "(?i)^see |family$"))

wiki_ties$member_id = match(wiki_ties$member, members$member)
wiki_ties$relative_id = map_int(wiki_ties$relative, get_id)


# ---------- 4b. the older assemblies: only people who are connected to the families we already have ----------
old_ties = tibble(); offices_old = tibble()
if (file.exists("data/members_raw_pas_older.csv")) {
  old = read.csv("data/members_raw_pas_older.csv") %>%
    mutate(name = str_squish(str_remove(name, "^(Mr|Mrs|Ms|Miss|Dr)\\.?\\s+")))
  old_ties = parse_pas(old %>% mutate(row = row_number())) %>% mutate(member_id = NA_integer_, relative_id = NA_integer_)

  # a tie is added when one of its two people is already known, this goes on until nothing new connects
  keep = rep(FALSE, nrow(old_ties))
  repeat {
    hit = map_lgl(seq_len(nrow(old_ties)), function(i) !is.na(find_id(old_ties$name[i])) || !is.na(find_id(old_ties$relative[i])))
    new = hit & !keep
    if (!any(new)) break
    for (i in which(new)) { old_ties$member_id[i] = get_id(old_ties$name[i]); old_ties$relative_id[i] = get_id(old_ties$relative[i]) }
    keep = keep | new
  }
  old_ties = old_ties[keep, ]

  # the seats of the relatives in those tables, and the seat of the older member himself (the whole assembly)
  offices_old = old_ties %>% rowwise() %>% mutate(t = list(terms(period))) %>% unnest(t) %>% ungroup() %>%
    transmute(person_id = relative_id, chamber, start, end, period_raw = period, source = "assembly website (older)")

  own = old %>% mutate(person_id = map_int(name, find_id)) %>% filter(!is.na(person_id)) %>%
    rowwise() %>% mutate(t = list(terms(tenure))) %>% unnest(t) %>% ungroup() %>%
    transmute(person_id, chamber = "Sindh Assembly", start, end, period_raw = paste("member", tenure, constituency), source = "assembly website (older)")
  offices_old = bind_rows(offices_old, own)
  cat("ties added from the older assemblies:", nrow(old_ties), "\n")
}


# ---------- 4c. the father (husband) named on the assembly website who won an election in the same region ----------
# only names of 3 or more words and only seats in the same region, the rest is left for a manual check
father_ties = tibble()
if (file.exists("data/results_raw_elections.csv")) {
  res = read.csv("data/results_raw_elections.csv") %>%
    mutate(votes = as.numeric(str_remove_all(votes, "[^0-9]"))) %>% filter(!is.na(votes)) %>%
    group_by(year, seat) %>% slice_max(votes, n = 1, with_ties = FALSE) %>% ungroup()   # the winners
  res$key = map_chr(res$candidate, key)
  res$region = region(res$district)

  father_ties = members %>% mutate(a = row_number()) %>%
    filter(seat_type == "general", !is.na(father_husband), father_husband != "") %>%
    mutate(fkey = map_chr(father_husband, ~ key(.x)), mregion = region(area)) %>%
    filter(str_count(fkey, " ") >= 2) %>% rowwise() %>%
    mutate(hit = list(res %>% filter(region == mregion, map_lgl(key, ~ same_name(.x, fkey))))) %>% ungroup() %>%
    filter(map_int(hit, nrow) > 0) %>%
    mutate(b = map_int(hit, ~ get_id(.x$candidate[1])), years = map_chr(hit, ~ paste(sort(unique(.x$year)), collapse = ", ")),
           relation = "father", source = "father name is an election winner")
  father_ties %>% select(member, father_husband, years) %>% print(n = 50)
}


# ---------- 5. all ties in one table, a tie that is in both sources counts once ----------
kind = function(r) case_when(
  str_detect(r, "in.law|spouse|wife|husband") ~ "marriage",
  str_detect(r, "^(relatives?|relations?)$|^$") ~ "unknown",
  TRUE ~ "blood")

ties_all = bind_rows(
  pas_ties %>% transmute(a = member_id, b = relative_id, relation = str_replace(relation, "grand ?father", "grandfather") %>% str_replace("grand ?mother", "grandmother"), source = "assembly website"),
  wiki_ties %>% transmute(a = member_id, b = relative_id, relation = relation, source = "wikipedia"),
  old_ties %>% transmute(a = member_id, b = relative_id, relation = str_replace(relation, "grand ?father", "grandfather") %>% str_replace("grand ?mother", "grandmother"), source = "assembly website (older)"),
  father_ties %>% transmute(a, b, relation, source)) %>%
  filter(!is.na(a), !is.na(b), a != b)

# the same person under two spellings ("Manzoor Wassan", "Manzoor Hussain Wassan") is merged, but only inside a family
# (people connected by ties): all words of the shorter name are in the longer one, 2 words at least, never two current members
words_in = function(ka, kb) {
  a = str_split(ka, " ")[[1]]; b = str_split(kb, " ")[[1]]
  s = if (length(a) <= length(b)) a else b
  length(s) >= 2 && all(s %in% (if (length(a) <= length(b)) b else a))
}
id_map = people$id
repeat {
  g = graph_from_data_frame(tibble(a = id_map[ties_all$a], b = id_map[ties_all$b]), directed = FALSE, vertices = data.frame(id = unique(id_map)))
  comp = components(g)$membership
  merged = FALSE
  for (f in unique(comp[duplicated(comp)])) {
    ids = as.integer(names(comp)[comp == f])
    for (i in seq_along(ids)) for (j in seq_along(ids)) {
      if (j <= i || merged) next
      if (people$is_member[ids[i]] && people$is_member[ids[j]]) next
      if (words_in(people$key[ids[i]], people$key[ids[j]])) { id_map[id_map == ids[j]] = ids[i]; merged = TRUE }
    }
    if (merged) break
  }
  if (!merged) break
}
ties_all$a = id_map[ties_all$a]; ties_all$b = id_map[ties_all$b]
ties_all = ties_all %>% filter(a != b)
cat("people merged as the same person:", sum(id_map != people$id), "\n")

# a merged person keeps the longest spelling of the name (a member keeps the member name)
for (i in unique(id_map[id_map != people$id])) {
  grp = which(id_map == i)
  if (!people$is_member[i]) people$name[i] = people$name[grp][which.max(nchar(people$name[grp]))]
}
people = people[id_map[people$id] == people$id, ]

relations = ties_all %>%
  mutate(pair = paste(pmin(a, b), pmax(a, b)), type = kind(relation),
         specific = !str_detect(relation, "^(relatives?|relations?|parents?|children|child)$")) %>%
  group_by(pair) %>%
  summarise(a = a[order(!specific)][1], b = b[order(!specific)][1], relation = relation[order(!specific)][1],
            type = type[order(!specific)][1], source = paste(sort(unique(source)), collapse = " + "), .groups = "drop") %>%
  mutate(a_name = people$name[match(a, people$id)], b_name = people$name[match(b, people$id)],
         confidence = ifelse(source == "father name is an election winner", "inferred", "documented")) %>%
  select(a, a_name, b, b_name, relation, type, confidence, source)


# ---------- 6. seats held: the relatives from the assembly website, the members from wikipedia categories ----------
cat_terms = fam %>% select(member, categories) %>%
  mutate(cat = str_split(categories, " \\| ")) %>% unnest(cat) %>%
  mutate(m = str_match(cat, "^(Sindh MPAs|Pakistani senators|Pakistani MNAs) ([0-9]{4})[–-]([0-9]{4})"),
         chamber = recode(m[, 2], "Sindh MPAs" = "Sindh Assembly", "Pakistani senators" = "Senate", "Pakistani MNAs" = "National Assembly")) %>%
  filter(!is.na(chamber))
cat_terms$person_id = match(cat_terms$member, members$member)
offices_wiki = cat_terms %>% transmute(person_id, chamber, start = as.numeric(m[, 3]), end = as.numeric(m[, 4]),
                                       period_raw = cat, source = "wikipedia category")

offices = bind_rows(offices_pas, offices_wiki, offices_old) %>%
  filter(!is.na(person_id)) %>%
  mutate(person_id = id_map[person_id], name = people$name[match(person_id, people$id)]) %>%
  distinct(person_id, chamber, start, end, .keep_all = TRUE) %>%
  select(person_id, name, chamber, start, end, period_raw, source) %>%
  arrange(person_id, start)


# ---------- quick checks ----------
nrow(people); sum(people$is_member)
nrow(relations)
table(relations$type)
table(relations$source)
nrow(offices)

write.csv(members %>% select(-key, -pas_row), "data/members.csv", row.names = FALSE, fileEncoding = "UTF-8")
write.csv(people %>% select(-key, -key2), "data/people.csv", row.names = FALSE, fileEncoding = "UTF-8")
write.csv(relations, "data/relations.csv", row.names = FALSE, fileEncoding = "UTF-8")
write.csv(offices, "data/offices.csv", row.names = FALSE, fileEncoding = "UTF-8")
