# networks: clean the data, build the kinship network and the party - area network, analyse, plot
# set the working directory to this folder first (session > set working directory > to source file location)

library(igraph)
library(tidyverse)

for (d in c("../data", "../results", "../figures", "../networks")) dir.create(d, showWarnings = FALSE)

# ---------- 1. load the data ----------
members = read.csv("../data/wiki_members.csv")
families = read.csv("../data/wiki_families.csv")
pas_members = read.csv("../data/pas_members.csv")
pas_families = read.csv("../data/pas_families.csv")

# ---------- 2. clean the members ----------
members = members %>%
  mutate(member = str_squish(member), party = str_squish(party)) %>%
  distinct(member, .keep_all = TRUE)

pas_members = pas_members %>%
  mutate(name = str_squish(name), father_husband = str_squish(father_husband))
pas_families = pas_families %>%
  mutate(member = str_squish(member), relative = str_squish(relative))

nrow(members)
sum(is.na(members$member))                 # missing names
table(members$party)
table(pas_members$assembly)
sum(pas_members$father_husband == "")      # missing father / husband names

# words that are not part of a name, like "Late" for a person who died
clean_name = function(x) {
  x %>% str_remove_all("(?i)\\(late\\)|\\blate\\b") %>% str_remove_all("[,.]+$") %>% str_squish()
}

# a name in lower case, without symbols and titles, to compare names written in different ways
titles = "^(dr|mr|mrs|ms|syed|sardar|nawab|mir|makhdoom|jam|arbab|haji|engr|malik|rana|pir|raja|chaudhry)\\s+"
key = function(x) {
  k = clean_name(x) %>% str_to_lower() %>% str_remove_all("[^a-z ]") %>% str_squish()
  str_remove(str_remove(k, titles), titles)
}

# the constituency number is the same on wikipedia and on the assembly website
ps_no = function(x) str_extract(x, "(?i)PS[- ]?[0-9]+") %>% str_remove_all("[^0-9]")

# one name for every person: the wikipedia name for the members of 2024
wiki_general = members %>%
  filter(seat_type == "general") %>%
  transmute(no = ps_no(constituency), wiki_name = member)

now = pas_members %>%
  filter(assembly == 2024) %>%
  mutate(no = ps_no(constituency)) %>%
  left_join(wiki_general, by = "no") %>%
  mutate(canon = coalesce(wiki_name, members$member[match(key(name), key(members$member))], name)) %>%
  select(pas_name = name, canon)

old = pas_members %>%
  filter(assembly == 2018) %>%
  mutate(canon = coalesce(now$canon[match(key(name), key(now$pas_name))],
                          members$member[match(key(name), key(members$member))], name)) %>%
  select(pas_name = name, canon)

lookup = bind_rows(tibble(name = members$member, canon = members$member),
                   transmute(now, name = pas_name, canon),
                   transmute(old, name = pas_name, canon)) %>%
  distinct(name, .keep_all = TRUE) %>%
  mutate(k = key(name))

# the same person written in a different way (checked by hand; matching by similar spelling
# merged different people, for example Sayeeda and Sajeela)
alias = tibble(name = c("Muhammad Shahryar Khan Mahar", "Asad Sikandar", "Makhdoom Jameeluz Zaman",
                        "Rana Chandar Singh", "Rana Chander Singh"),
               same_as = c("Muhammad Shaharyar Khan Mahar", "Malik Asad Sikander", "Makhdoom Jameel uz Zaman",
                           "Rana Chandra Singh", "Rana Chandra Singh"))
alias$canon = coalesce(lookup$canon[match(key(alias$same_as), lookup$k)], alias$same_as)
lookup = bind_rows(lookup, transmute(alias, name, canon, k = key(name)))

# find the one name of a person
canon_of = function(x) {
  out = lookup$canon[match(key(x), lookup$k)]
  ifelse(is.na(out), clean_name(x), out)
}

# ---------- 3. clean the family ties ----------
# wikipedia: the scraped text is messy, cut it in pieces and remove the css junk and [1] notes
clean_text = function(x) {
  x = str_remove_all(x, "\\.mw-parser-output[^{]*\\{[^}]*\\}")
  pieces = unlist(str_split(x, "\n|;"))
  pieces = str_remove_all(pieces, "\\[[0-9a-z ]+\\]")
  str_squish(pieces[str_squish(pieces) != ""])
}

# one infobox row becomes edges: name (relation) or just a name
parse_row = function(member, label, text) {
  out = list()
  for (p in clean_text(text)) {
    if (str_detect(p, "(?i)family|^see ")) next   # not a person
    m = str_match_all(p, "([^()]+?)\\s*\\(([^()]+)\\)")[[1]]
    if (nrow(m) > 0) {
      out[[length(out) + 1]] = tibble(from = member, to = str_squish(m[, 2]),
                                      relation = str_to_lower(str_squish(m[, 3])))
    } else {
      out[[length(out) + 1]] = tibble(from = member, to = str_squish(p),
                                      relation = str_to_lower(label))
    }
  }
  bind_rows(out)
}

wiki_edges = pmap_dfr(list(families$member, families$label, families$text), parse_row) %>%
  mutate(source = "wikipedia", office = "")

# assembly website: the table of relatives
pas_edges = pas_families %>%
  transmute(from = member, to = relative, relation = str_to_lower(relationship),
            source = "assembly", office = parliament)

nrow(wiki_edges) + nrow(pas_edges)         # ties before the cleaning

# both sources together, one name per person
edges = bind_rows(pas_edges, wiki_edges) %>%
  mutate(from = canon_of(from), to = canon_of(to),
         relation = str_remove_all(relation, "\\(s\\)"))

# group the relations
edges = edges %>%
  mutate(type = case_when(
    str_detect(relation, "grand|uncle|aunt|nephew|niece|cousin|law") ~ "extended",
    str_detect(relation, "father|mother|parent|son|daughter|child") ~ "parent-child",
    str_detect(relation, "brother|sister|sibling") ~ "sibling",
    str_detect(relation, "wife|husband|spouse") ~ "spouse",
    TRUE ~ "other"))

# remove empty names, self ties and duplicates (a-b is the same tie as b-a)
edges = edges %>%
  filter(to != "", to != from) %>%
  mutate(a = pmin(from, to), b = pmax(from, to)) %>%
  group_by(a, b) %>%
  summarise(from = first(from), to = first(to), relation = first(relation), type = first(type),
            source = paste(sort(unique(source)), collapse = " + "),
            office = paste(unique(office[office != ""]), collapse = "; "),
            .groups = "drop") %>%
  select(from, to, relation, type, source, office)

nrow(edges)
table(edges$type)
table(edges$source)

# ---------- 4. the people ----------
holders = edges$to[edges$office != ""]          # relatives who held an office (assembly website)
former = unique(old$canon)

nodes = tibble(name = unique(c(edges$from, edges$to))) %>%
  left_join(select(members, name = member, party, seat_type, district, area), by = "name") %>%
  mutate(role = case_when(
    !is.na(party) ~ "current member",
    name %in% former ~ "former member",
    name %in% holders ~ "relative with office",
    TRUE ~ "relative"))

table(nodes$role)

write.csv(edges, "../data/edges.csv", row.names = FALSE)
write.csv(nodes, "../data/nodes.csv", row.names = FALSE)

# father / husband names that match another member: possible ties, to check by hand (not in the network)
fh = pas_members %>%
  filter(assembly == 2024) %>%
  transmute(member = canon_of(name), father_husband, f = key(father_husband), constituency)
same = fh %>%
  group_by(f) %>% filter(n() > 1, f != "") %>% ungroup() %>%
  transmute(check = "same father or husband name", member, father_husband, other = "", constituency)
hit = match(fh$f, lookup$k)
isin = fh %>%
  mutate(other = lookup$canon[hit]) %>%
  filter(!is.na(other), other != member) %>%
  transmute(check = "father or husband is a member", member, father_husband, other, constituency)
write.csv(bind_rows(same, isin), "../results/matches.csv", row.names = FALSE)

# ---------- 5. network 1: the kinship network ----------
gk = graph_from_data_frame(edges, directed = FALSE, vertices = nodes)

vcount(gk)
ecount(gk)
components(gk)$no                                 # family clusters
sort(components(gk)$csize, decreasing = TRUE)     # size of the clusters
edge_density(gk)
transitivity(gk)
mean(degree(gk))

# communities
set.seed(1)
cl = cluster_louvain(gk)
length(cl)
modularity(cl)

# who is central (eigenvector is skipped: it only works on the biggest piece of a split graph)
comp = components(gk)
people = tibble(name = V(gk)$name,
                role = V(gk)$role,
                party = V(gk)$party,
                degree = degree(gk),
                betweenness = betweenness(gk),
                family = comp$membership,
                family_size = comp$csize[comp$membership],
                community = as.numeric(membership(cl))) %>%
  arrange(desc(degree), desc(betweenness))
head(people, 10)
write.csv(people, "../results/people.csv", row.names = FALSE)

# the biggest families: who is in them
families_top = people %>%
  group_by(family) %>%
  summarise(centre = first(name), people = n(), members = sum(role == "current member"),
            parties = paste(sort(unique(na.omit(party))), collapse = ", "),
            names = paste(head(name, 6), collapse = ", ")) %>%
  arrange(desc(people), centre)
head(families_top, 8)
write.csv(families_top, "../results/families.csv", row.names = FALSE)

# do the ties between members cross party lines?
pairs = igraph::as_data_frame(gk, what = "edges") %>%
  left_join(select(nodes, from = name, party_from = party), by = "from") %>%
  left_join(select(nodes, to = name, party_to = party), by = "to") %>%
  filter(!is.na(party_from), !is.na(party_to))
pairs
nrow(pairs)                                   # ties between two current members
sum(pairs$party_from != pairs$party_to)       # of those, ties across parties

# members with a documented relative (a lower bound: only documented families)
members = members %>% mutate(kin = member %in% nodes$name)
members %>% count(party, kin)
by_area = members %>%
  filter(seat_type == "general") %>%
  group_by(area) %>%
  summarise(seats = n(), kin = sum(kin), share = round(kin / seats, 2)) %>%
  arrange(desc(share), desc(seats))
by_area
write.csv(by_area, "../results/areas_kin.csv", row.names = FALSE)

write_graph(gk, "../networks/kinship.graphml", format = "graphml")

# ---------- 6. network 2: parties and areas (seats won) ----------
seats = members %>%
  filter(seat_type == "general") %>%
  count(party, area, name = "seats")

gb = graph_from_data_frame(seats, directed = FALSE)
V(gb)$type = V(gb)$name %in% seats$area     # areas = TRUE, parties = FALSE
is_bipartite(gb)
vcount(gb)
ecount(gb)

# parties: how many areas they win in and how many seats in total
parties = tibble(party = V(gb)$name[!V(gb)$type],
                 areas = degree(gb)[!V(gb)$type],
                 seats = strength(gb, weights = E(gb)$seats)[!V(gb)$type]) %>%
  arrange(desc(seats))
parties
write.csv(parties, "../results/parties.csv", row.names = FALSE)

# areas are linked if their parties split the seats in a similar way (cosine similarity)
wide = seats %>% pivot_wider(names_from = party, values_from = seats, values_fill = 0)
m = as.matrix(wide[, -1])
rownames(m) = wide$area
unit = m / sqrt(rowSums(m^2))
sim = unit %*% t(unit)
sim[sim < 0.7] = 0
diag(sim) = 0
ga = graph_from_adjacency_matrix(sim, mode = "undirected", weighted = TRUE)
vcount(ga)
ecount(ga)
edge_density(ga)

set.seed(1)
cl2 = cluster_louvain(ga, weights = E(ga)$weight)
modularity(cl2)
sizes(cl2)
areas = tibble(area = V(ga)$name,
               degree = degree(ga),
               strength = strength(ga),
               betweenness = betweenness(ga),
               community = as.numeric(membership(cl2))) %>%
  arrange(desc(strength))
areas %>% group_by(community) %>% summarise(areas = n(), names = paste(area, collapse = ", "))
write.csv(areas, "../results/areas.csv", row.names = FALSE)
write_graph(ga, "../networks/areas.graphml", format = "graphml")

# the main numbers in one table
numbers = tibble(
  measure = c("people", "ties", "families", "biggest family", "density", "mean degree", "transitivity",
              "communities", "modularity", "ties between two members", "of those across parties",
              "members", "members with a documented relative", "areas", "area links",
              "area density", "area communities", "area modularity"),
  value = c(vcount(gk), ecount(gk), comp$no, max(comp$csize), round(edge_density(gk), 4),
            round(mean(degree(gk)), 2), round(transitivity(gk), 4), length(cl), round(modularity(cl), 3),
            nrow(pairs), sum(pairs$party_from != pairs$party_to),
            nrow(members), sum(members$kin), vcount(ga), ecount(ga),
            round(edge_density(ga), 3), length(cl2), round(modularity(cl2), 3)))
numbers
write.csv(numbers, "../results/numbers.csv", row.names = FALSE)

# ---------- 7. figures ----------
party_cols = c(PPP = "#E4572E", "MQM-P" = "#17BEBB", SIC = "#FFC914", GDA = "#76B041", JIP = "#8E5BA8")
role_cols = c("former member" = "#6C8EBF", "relative with office" = "#D4A373", "relative" = "#CFCFCF")
type_cols = c("parent-child" = "#3D405B", sibling = "#2E86AB", spouse = "#C8553D",
              extended = "#81B29A", other = "#B8B8B8")

# colour = party, square = not a current member, long names on two lines
is_now = V(gk)$role == "current member"
V(gk)$color = ifelse(is_now, party_cols[V(gk)$party], role_cols[V(gk)$role])
V(gk)$shape = ifelse(is_now, "circle", "square")
V(gk)$size = ifelse(is_now, pmin(6 + 1.3 * degree(gk), 13), pmin(5 + 0.8 * degree(gk), 9))
V(gk)$label.cex = ifelse(is_now, 0.56, 0.5)
V(gk)$label = map2_chr(V(gk)$name, ifelse(is_now, 13, 16), str_wrap)
E(gk)$color = type_cols[E(gk)$type]
E(gk)$width = 2.2

# every family gets its own box, the biggest family first
big = order(comp$csize, decreasing = TRUE)
parts = lapply(big, function(k) {
  v = which(comp$membership == k)
  s = induced_subgraph(gk, v)
  n = length(v)
  if (n == 2) {
    l = cbind(c(0, 0), c(1, -1))               # a pair: one above the other
    w = 4.6; h = 4.6
  } else {
    l = norm_coords(layout_with_kk(s), -1, 1, -1, 1)
    w = 5.2 + 1.5 * sqrt(n); h = 4.6 + 1.3 * sqrt(n)
  }
  list(v = v, l = l, w = w, h = h)
})
size_part = sapply(parts, function(p) length(p$v))

# in a pair the label of the person above is written above, the other one below
label_side = rep(pi / 2, vcount(gk))
label_side[sapply(parts[size_part == 2], function(p) p$v[1])] = -pi / 2

# put the boxes of the chosen families in rows
pack = function(sel, width) {
  lay = matrix(0, vcount(gk), 2)
  x = 0; y = 0; rowh = 0
  for (p in parts[sel]) {
    if (x + p$w > width) { x = 0; y = y - rowh; rowh = 0 }
    lay[p$v, ] = cbind(x + p$w / 2 + p$l[, 1] * (p$w / 2 - 1),
                       y - p$h / 2 + p$l[, 2] * (p$h / 2 - 0.95))
    x = x + p$w
    rowh = max(rowh, p$h)
  }
  lay
}

# draw the chosen families, the rows are as wide as needed to give the picture the shape of the page
draw = function(sel, file, title, wpx, hpx) {
  keep = sort(unlist(lapply(parts[sel], function(p) p$v)))
  best = 20; gap = Inf
  for (w in seq(8, 90, by = 1)) {
    l = pack(sel, w)[keep, , drop = FALSE]
    a = diff(range(l[, 1])) / diff(range(l[, 2]))
    if (abs(a - wpx / hpx) < gap) { gap = abs(a - wpx / hpx); best = w }
  }
  lay = pack(sel, best)[keep, ]
  g = delete_vertices(gk, setdiff(seq_len(vcount(gk)), keep))
  png(file, width = wpx, height = hpx, res = 200)
  par(mar = c(5, 1, 3, 1))
  plot(g, layout = lay, vertex.label.color = "#222222", vertex.label.family = "sans",
       vertex.label.dist = 0.9, vertex.label.degree = label_side[keep], vertex.frame.color = "white", main = title)
  legend("bottomleft", legend = c(names(party_cols), names(role_cols)), ncol = 4,
         pch = c(rep(21, 5), 22, 22, 22), pt.bg = c(party_cols, role_cols), col = "white",
         pt.cex = 1.6, bty = "n", cex = 0.8, inset = c(0, -0.1), xpd = TRUE)
  legend("bottomright", legend = names(type_cols), col = type_cols, lwd = 3, ncol = 5,
         bty = "n", cex = 0.8, inset = c(0, -0.1), xpd = TRUE)
  dev.off()
}

draw(which(size_part >= 3), "../figures/kinship.png",
     "Kinship network of Sindh legislators: families of three or more people", 3000, 2000)
draw(which(size_part == 2), "../figures/pairs.png",
     "Kinship network of Sindh legislators: families of two people", 2600, 1500)

# the biggest families, one by one
top = head(families_top$family, 6)
png("../figures/families.png", width = 2600, height = 1700, res = 200)
par(mfrow = c(2, 3), mar = c(0.5, 0.5, 2.5, 0.5))
for (f in seq_along(top)) {
  s = induced_subgraph(gk, which(comp$membership == top[f]))
  set.seed(f)
  plot(s, layout = layout_with_kk(s), vertex.label = str_wrap(V(s)$name, 20),
       vertex.label.cex = 0.8, vertex.label.color = "#222222",
       vertex.label.family = "sans", vertex.label.dist = 1.1, vertex.label.degree = pi / 2,
       vertex.frame.color = "white", vertex.size = pmin(10 + 2 * degree(s), 22),
       main = paste0(families_top$centre[families_top$family == top[f]], " (", vcount(s), " people)"))
}
dev.off()

# seats of every party in every area
order_area = seats %>% group_by(area) %>% summarise(total = sum(seats)) %>% arrange(total) %>% pull(area)
p1 = ggplot(seats, aes(x = factor(area, levels = order_area), y = seats, fill = party)) +
  geom_col(width = 0.75) +
  coord_flip() +
  scale_fill_manual(values = party_cols) +
  scale_y_continuous(breaks = seq(0, 10, 2)) +
  labs(title = "Seats won in every area", subtitle = "general seats of the Sindh Assembly, 2024",
       x = NULL, y = "seats", fill = "party") +
  theme_minimal(base_size = 11) +
  theme(panel.grid.major.y = element_blank(), plot.title = element_text(face = "bold"))
ggsave("../figures/parties.png", plot = p1, width = 8, height = 7, dpi = 200, bg = "white")

# parties in the middle, areas around them, edge width = seats, area colour = community
comm = setNames(as.numeric(membership(cl2)), V(ga)$name)
total = tapply(seats$seats, seats$area, sum)
ring = names(total)[order(comm[names(total)], -total)]
theta = seq(0, 2 * pi, length.out = length(ring) + 1)[-(length(ring) + 1)]
pn = V(gb)$name[!V(gb)$type]
pa = seq(0, 2 * pi, length.out = length(pn) + 1)[-(length(pn) + 1)]
lay2 = matrix(0, vcount(gb), 2)
lay2[match(ring, V(gb)$name), ] = cbind(cos(theta), sin(theta))
lay2[match(pn, V(gb)$name), ] = 0.3 * cbind(cos(pa), sin(pa))

comm_cols = c("#3D405B", "#F2CC8F")
V(gb)$color = ifelse(V(gb)$type, comm_cols[comm[V(gb)$name]], party_cols[V(gb)$name])
V(gb)$size = ifelse(V(gb)$type, 5 + 1.3 * total[V(gb)$name], 24)
V(gb)$label.degree = 0
V(gb)$label.degree[match(ring, V(gb)$name)] = -theta
# the labels of the areas next to each other are placed at two different distances
V(gb)$label.dist = 0
V(gb)$label.dist[match(ring, V(gb)$name)] = rep(c(1.2, 2.1), length.out = length(ring))
E(gb)$color = adjustcolor(party_cols[seats$party], alpha.f = 0.75)
E(gb)$width = 1 + 1.3 * E(gb)$seats

png("../figures/areas.png", width = 2400, height = 2000, res = 200)
par(mar = c(1, 1, 3, 1))
plot(gb, layout = lay2, vertex.label.color = "#222222", vertex.label.family = "sans",
     vertex.label.cex = 0.7, vertex.label.dist = V(gb)$label.dist, vertex.label.degree = V(gb)$label.degree,
     vertex.frame.color = "white", xlim = c(-1.4, 1.4), ylim = c(-1.3, 1.3),
     main = "Parties and the areas where they win seats")
legend("bottomleft", title = "party (colour of the ties)", legend = names(party_cols),
       fill = party_cols, border = NA, bty = "n", cex = 0.8)
legend("bottomright", title = "area (community)", legend = c("community 1", "community 2"),
       pch = 21, pt.bg = comm_cols, col = "white", pt.cex = 1.6, bty = "n", cex = 0.8)
dev.off()

# share of members with a documented family tie, by area
p2 = ggplot(filter(by_area, seats >= 3), aes(x = reorder(area, share), y = share)) +
  geom_col(fill = "#3D405B", width = 0.75) +
  coord_flip() +
  scale_y_continuous(labels = scales::percent) +
  labs(title = "Members with a documented relative",
       subtitle = "documented ties only, so the real share is higher",
       x = NULL, y = "share of the seats of the area") +
  theme_minimal(base_size = 11) +
  theme(panel.grid.major.y = element_blank(), plot.title = element_text(face = "bold"))
ggsave("../figures/areas_kin.png", plot = p2, width = 8, height = 6, dpi = 200, bg = "white")
