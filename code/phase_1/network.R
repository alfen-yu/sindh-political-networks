# the network analysis of the families: structure, centrality, communities and homophily
# reads the files of families.R and terms.R, writes network_metrics.csv, centrality.csv, components.csv, communities.csv and network.rds
# set the working directory to the phase_1 folder first (session > set working directory > to source file location)

library(tidyverse)
library(igraph)
source("names.R")

people = read.csv("data/people_family.csv")
rel = read.csv("data/relations.csv") %>% filter(confidence == "documented")   # only ties that a source documents
terms = read.csv("data/terms.csv")
members = read.csv("data/members_dynasty.csv")

# ---------- the party and the region of everybody ----------
party_of = function(p) case_when(str_detect(p, "^PPP") ~ "PPP", str_detect(p, "^MQM") ~ "MQM", str_detect(p, "^PML-N|^PMLN") ~ "PML-N",
                                 str_detect(p, "^PML") ~ "other PML", str_detect(p, "^PTI|^SIC") ~ "PTI/SIC", str_detect(p, "(?i)independent") ~ "independent",
                                 is.na(p) ~ NA_character_, TRUE ~ "other")
# a member has the party of the 16th assembly, a relative the party he won with most often
rel_party = terms %>% mutate(p = party_of(party)) %>% filter(!is.na(p)) %>% count(person_id, p) %>% group_by(person_id) %>% slice_max(n, n = 1, with_ties = FALSE) %>% ungroup()
people$party = ifelse(people$is_member, party_of(members$party[match(people$name, members$member)]), rel_party$p[match(people$id, rel_party$person_id)])
rel_region = terms %>% mutate(r = region(district)) %>% filter(!is.na(r)) %>% count(person_id, r) %>% group_by(person_id) %>% slice_max(n, n = 1, with_ties = FALSE) %>% ungroup()
people$region = ifelse(people$is_member, region(members$area[match(people$name, members$member)]), rel_region$r[match(people$id, rel_region$person_id)])
people$role = case_when(people$is_member ~ "current member", people$held_office ~ "relative who held office", TRUE ~ "relative")

# ---------- 1. the network: people with at least one documented tie ----------
g = graph_from_data_frame(rel %>% transmute(from = a, to = b, relation, type), directed = FALSE,
                          vertices = people %>% filter(id %in% c(rel$a, rel$b)) %>% select(id, label = name, role, party, region, family, gen, first_year, last_year, terms))
g = simplify(g, remove.multiple = TRUE, edge.attr.comb = "first")

comp = components(g)
n = vcount(g); m = ecount(g)
big = induced_subgraph(g, which(comp$membership == which.max(comp$csize)))
tree = map_lgl(seq_len(comp$no), function(k) { s = induced_subgraph(g, which(comp$membership == k)); ecount(s) == vcount(s) - 1 })

metrics = tibble(
  measure = c("people in the network", "ties", "density", "components (families)", "largest component (people)", "largest component (share of people)",
              "components that are pairs", "components that are trees (no cycle)", "mean degree", "maximum degree", "transitivity (global)",
              "mean distance, largest component", "diameter, largest component", "members without any documented relative"),
  value = c(n, m, round(edge_density(g), 4), comp$no, max(comp$csize), round(max(comp$csize) / n, 3),
            sum(comp$csize == 2), sum(tree), round(mean(degree(g)), 2), max(degree(g)), round(transitivity(g, type = "global"), 3),
            round(mean_distance(big), 2), diameter(big), sum(!members$member %in% V(g)$label)))
metrics

# ---------- 2. centrality, and the check betweenness = degree x (degree - 1) / 2 ----------
cent = tibble(name = V(g)$label, role = V(g)$role, party = V(g)$party, family = V(g)$family, degree = degree(g), betweenness = betweenness(g, normalized = FALSE),
              closeness = round(closeness(g, normalized = TRUE), 3)) %>%
  mutate(star_value = degree * (degree - 1) / 2, same_as_star = abs(betweenness - star_value) < 1e-9, component_size = comp$csize[comp$membership])
cent = cent %>% arrange(desc(degree), desc(betweenness))
head(cent, 15)
# how often is betweenness exactly the star value, and where is it not
table(cent$same_as_star)
cent %>% filter(!same_as_star, degree > 1) %>% head(10)

# ---------- 3. components: size and what is in them ----------
components_tab = tibble(family = V(g)$family, name = V(g)$label, role = V(g)$role, party = V(g)$party, gen = V(g)$gen) %>%
  group_by(family) %>% summarise(people = n(), members = sum(role == "current member"), generations = ifelse(all(is.na(gen)), NA, max(gen, na.rm = TRUE) - min(gen, na.rm = TRUE) + 1),
                                  parties = paste(sort(unique(na.omit(party))), collapse = "/")) %>% arrange(desc(people))
table(components_tab$people)

# ---------- 4. homophily: do family ties stay inside a party or a region? ----------
assort = function(attr) {
  k = which(!is.na(vertex_attr(g, attr)))
  s = induced_subgraph(g, k)
  e = ecount(s)
  if (e == 0) return(tibble(attribute = attr, people = length(k), ties = 0, assortativity = NA, share_same = NA))
  v = vertex_attr(s, attr)
  idx = ends(s, E(s), names = FALSE)
  tibble(attribute = attr, people = length(k), ties = e, assortativity = round(assortativity_nominal(s, as.integer(factor(v)), directed = FALSE), 3),
         share_same = round(mean(v[idx[, 1]] == v[idx[, 2]]), 3))
}
homophily = bind_rows(assort("party"), assort("region"))
homophily

# the ties between two different parties: who are they
cross = igraph::as_data_frame(g, "edges") %>% mutate(pa = V(g)$party[match(from, V(g)$name)], pb = V(g)$party[match(to, V(g)$name)]) %>%
  filter(!is.na(pa), !is.na(pb), pa != pb) %>%
  transmute(a = V(g)$label[match(from, V(g)$name)], b = V(g)$label[match(to, V(g)$name)], pa, pb, relation)
nrow(cross)

# ---------- 5. communities: families linked through the regions where they held seats (two-mode network) ----------
seat_regions = bind_rows(
  terms %>% transmute(person_id, r = region(district)),
  people %>% filter(is_member, !is.na(region)) %>% transmute(person_id = id, r = region)) %>%
  filter(!is.na(r)) %>% left_join(people %>% select(id, family), by = c("person_id" = "id")) %>%
  filter(family %in% V(g)$family) %>% distinct(family, r) %>% mutate(family = paste0("family ", family))
bip = graph_from_data_frame(seat_regions, directed = FALSE)
V(bip)$type = V(bip)$name %in% seat_regions$family
proj = bipartite_projection(bip, which = "true")
lou = cluster_louvain(proj)
communities = tibble(family = V(proj)$name, community = membership(lou)) %>%
  left_join(seat_regions %>% group_by(family) %>% summarise(regions = paste(r, collapse = "/")), by = "family")
cat("two-mode projection: families", vcount(proj), " links", ecount(proj), " communities", length(lou), " modularity", round(modularity(lou), 3), "\n")
communities %>% arrange(community) %>% print(n = 60)

write.csv(metrics, "data/network_metrics.csv", row.names = FALSE)
write.csv(cent, "data/centrality.csv", row.names = FALSE)
write.csv(components_tab, "data/components.csv", row.names = FALSE)
write.csv(communities, "data/communities.csv", row.names = FALSE)
saveRDS(g, "data/network.rds")
saveRDS(list(proj = proj, lou = lou), "data/projection.rds")
