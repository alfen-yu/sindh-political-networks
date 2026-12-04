# milestone 1: analysis
library(igraph)
library(tidyverse)

dir.create("m1_output", showWarnings = FALSE)

# load the raw data
members = read.csv("members.csv")
kin_raw = read.csv("kin_seed.csv")

# clean the members
members = members %>%
  mutate(member = str_squish(member), party = str_squish(party)) %>%
  distinct(member, .keep_all = TRUE)

nrow(members)
sum(is.na(members$member))
table(members$party)
nrow(kin_raw)
# 


# clean the kinship rows (the scraped text is messy)
# cut the text into pieces and remove the css junk and [1] style notes
clean_text = function(x) {
  x = str_remove_all(x, "\\.mw-parser-output[^{]*\\{[^}]*\\}")   # css junk from the page
  pieces = unlist(str_split(x, "\n|;"))
  pieces = str_remove_all(pieces, "\\[[0-9a-z ]+\\]")
  str_squish(pieces[str_squish(pieces) != ""])
}

# turn one infobox row into edges: name (relation) or just a name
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

kin_edges = pmap_dfr(list(kin_raw$member, kin_raw$label, kin_raw$text), parse_row)

# same relation written in different ways
kin_edges = kin_edges %>%
  mutate(relation = case_when(
    str_detect(relation, "parent") ~ "parent",
    str_detect(relation, "child") ~ "child",
    str_detect(relation, "relation|relative") ~ "relative",
    TRUE ~ relation))

# remove empty names, self ties and duplicates (a-b is the same tie as b-a)
kin_edges = kin_edges %>%
  filter(to != "", to != from) %>%
  mutate(a = pmin(from, to), b = pmax(from, to)) %>%
  distinct(a, b, .keep_all = TRUE) %>%
  select(from, to, relation)

nrow(kin_edges)
head(kin_edges, 10)







# nodes: members have party / district, relatives who are not members do not
kin_nodes = tibble(name = unique(c(kin_edges$from, kin_edges$to))) %>%
  left_join(members, by = c("name" = "member")) %>%
  mutate(is_member = !is.na(party))

# save the cleaned data
write.csv(kin_edges, "m1_output/kin_edges_clean.csv", row.names = FALSE)
write.csv(kin_nodes, "m1_output/kin_nodes_clean.csv", row.names = FALSE)

# build the kinship network
gk = graph_from_data_frame(kin_edges, directed = FALSE, vertices = kin_nodes)

vcount(gk)                                       # people
ecount(gk)                                       # ties
components(gk)$no                                # family clusters
sort(components(gk)$csize, decreasing = TRUE)    # size of each cluster
edge_density(gk)
transitivity(gk)











# communities (groups of closely linked people)
set.seed(1)
cl = cluster_louvain(gk)
modularity(cl)

# who is central (eigenvector is skipped: it only works on the biggest piece of a split-up graph)
comp = components(gk)
cen = tibble(name = V(gk)$name,
             party = V(gk)$party,
             degree = degree(gk),
             betweenness = betweenness(gk),
             family_size = comp$csize[comp$membership],   # size of the family cluster
             community = as.numeric(membership(cl))) %>%
  arrange(desc(degree))
head(cen, 10)
write.csv(cen, "m1_output/kin_centrality.csv", row.names = FALSE)

# do kinship ties cross party lines? (only ties where both people are members)
ties = kin_edges %>%
  left_join(select(members, member, party), by = c("from" = "member")) %>% rename(party_from = party) %>%
  left_join(select(members, member, party), by = c("to" = "member")) %>% rename(party_to = party)
both = ties %>% filter(!is.na(party_from), !is.na(party_to))
nrow(both)                              # ties between two members
sum(both$party_from != both$party_to)   # of those, ties across parties

# which members have documented family ties (this is a lower bound)
members = members %>% mutate(has_kin = member %in% kin_nodes$name)
members %>% count(party, has_kin)









# plot: colour = party, size = degree, grey = relative who is not a member
party_cols = c(PPP = "tomato", "MQM-P" = "skyblue", SIC = "gold", GDA = "palegreen", JIP = "orchid")
V(gk)$color = ifelse(is.na(V(gk)$party), "grey80", party_cols[V(gk)$party])
V(gk)$size = 4 + 2 * degree(gk)

png("m1_output/kinship_network.png", width = 1800, height = 1300, res = 150)
set.seed(2)
plot(gk, layout = layout_with_fr, vertex.label.cex = 0.55, vertex.label.color = "black",
     vertex.label.dist = 0.5, edge.color = "grey50",
     main = "Kinship network of Sindh legislators (documented ties)")
legend("bottomleft", legend = c(names(party_cols), "not a member"),
       fill = c(party_cols, "grey80"), bty = "n", cex = 0.8)
dev.off()






# network 2: party - area (seats won)
seats = members %>%
  filter(seat_type == "general") %>%
  count(party, area, name = "seats")

gb = graph_from_data_frame(seats, directed = FALSE)
V(gb)$type = V(gb)$name %in% seats$area     # areas = TRUE, parties = FALSE
is_bipartite(gb)
vcount(gb)
ecount(gb)

# parties: how many areas they win in and how many seats in total
party_tab = tibble(party = V(gb)$name[!V(gb)$type],
                   areas = degree(gb)[!V(gb)$type],
                   seats = strength(gb, weights = E(gb)$seats)[!V(gb)$type]) %>%
  arrange(desc(seats))
party_tab
write.csv(party_tab, "m1_output/party_summary.csv", row.names = FALSE)







# areas: two areas are linked if their parties split the seats in a similar way
# (cosine similarity of the seats per party)
wide = seats %>% pivot_wider(names_from = party, values_from = seats, values_fill = 0)
m = as.matrix(wide[, -1])
rownames(m) = wide$area
unit = m / sqrt(rowSums(m^2))
sim = unit %*% t(unit)
sim[sim < 0.7] = 0     # keep only similar areas (try 0.5 or 0.9 to see the change)
diag(sim) = 0
ga = graph_from_adjacency_matrix(sim, mode = "undirected", weighted = TRUE)
vcount(ga)
ecount(ga)
edge_density(ga)

# communities and who is central
set.seed(1)
cl2 = cluster_louvain(ga, weights = E(ga)$weight)
modularity(cl2)
sizes(cl2)
area_tab = tibble(area = V(ga)$name,
                  degree = degree(ga),
                  strength = strength(ga),
                  betweenness = betweenness(ga),
                  community = as.numeric(membership(cl2))) %>%
  arrange(desc(strength))
area_tab %>% group_by(community) %>% summarise(areas = n(), names = paste(area, collapse = ", "))
write.csv(area_tab, "m1_output/area_centrality.csv", row.names = FALSE)








# plot: parties on one side, areas on the other, edge width = seats
V(gb)$color = ifelse(V(gb)$type, "lightblue", "tomato")
V(gb)$size = ifelse(V(gb)$type, 5, 14)
png("m1_output/party_area_network.png", width = 1800, height = 1300, res = 150)
plot(gb, layout = layout_as_bipartite(gb), edge.width = E(gb)$seats / 2,
     vertex.label.cex = 0.6, vertex.label.color = "black", edge.color = "grey60",
     main = "Parties and the areas where they win seats (width = seats)")
dev.off()

# plot: areas coloured by community
png("m1_output/area_communities.png", width = 1800, height = 1300, res = 150)
set.seed(3)
plot(cl2, ga, vertex.size = 6 + strength(ga) / max(strength(ga)) * 8,
     vertex.label.cex = 0.6, edge.color = "grey80",
     main = "Areas with a similar party split, coloured by community")
dev.off()

