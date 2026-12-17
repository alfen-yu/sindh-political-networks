# the figures of the poster, written to figures/poster_*.png at 300 dpi, each at the size it has on the poster (inches)
# needs network.R, dynasty.R and families.R to be run first
# set the working directory to the phase_1 folder first (session > set working directory > to source file location)

library(tidyverse)
library(igraph)
library(ggrepel)

dir.create("figures", showWarnings = FALSE)
g = readRDS("data/network.rds")
cent = read.csv("data/centrality.csv")
ent = read.csv("data/members_entrenchment.csv")
offices = read.csv("data/offices.csv")
terms = read.csv("data/terms.csv")
people = read.csv("data/people_family.csv")
comm = read.csv("data/communities.csv")

purple = "#4b1d6b"; gold = "#c9a96a"; grey = "#6b6b6b"
party_cols = c("PPP" = "#2f9e57", "MQM" = "#e0a800", "PTI/SIC" = "#c0392b", "other PML" = "#8e6bbf", "PML-N" = "#3a7ca5", "independent" = "#8c8c8c", "not known" = "#d9d9d9")
base = theme_minimal(base_size = 20, base_family = "sans") +
  theme(panel.grid.minor = element_blank(), panel.grid.major.y = element_blank(), axis.title = element_text(colour = grey, size = 18),
        axis.text = element_text(colour = "#222222", size = 19), plot.margin = margin(4, 10, 4, 4))

# ---------- 1. the network: every family of 3 or more people, in a grid, the biggest first ----------
short = function(x) {
  x = str_remove(x, "(?i) alias .*$")
  w = str_split(x, "\\s+")[[1]]
  w0 = w[w != "Late"]
  w = w[!w %in% c("Late", "Syed", "Sardar", "Nawab", "Nawabzada", "Mir", "Makhdoom", "Pir", "Mian", "Dr.", "Dr", "Mr.", "Miss", "Mrs.", "Rana", "Kanwar", "Begum", "Jam", "Haji", "K.B", "Arbab")]
  if (length(w) == 1 && length(w0) > 1) w = tail(w0, 2)
  if (length(w) > 2) w = c(w[1], w[length(w)])
  paste(w, collapse = " ")
}
comp = components(g)
keep = which(comp$csize >= 3)
ord = keep[order(-comp$csize[keep], keep)]
# the big families get small ones as neighbours, so that the names do not run into each other
pattern = c(8, 3, 3, 7, 3, 4, 5, 4, 5, 4, 5, 4, 5, 4, 4, 4, 3, 3, 3, 3, 3, 3)
sz = comp$csize[ord]
ord = map_int(seq_along(pattern), function(i) { k = which(sz == pattern[i])[1]; r = ord[k]; sz[k] <<- 0; r })
cols = 6
cells = tibble(k = seq_along(ord), cx = (seq_along(ord) - 1) %% cols, cy = -((seq_along(ord) - 1) %/% cols))
rows = max(-cells$cy) + 1
nodes = tibble(); edges = tibble()
for (k in seq_along(ord)) {
  v = which(comp$membership == ord[k]); s = induced_subgraph(g, v)
  l = layout_with_kk(s); l = scale(l, center = TRUE, scale = FALSE)
  r = ifelse(length(v) >= 7, 0.2 + 0.03 * length(v), 0.13 + 0.022 * length(v))
  l = l / max(abs(l), 1e-9) * r * c(1.25, 1)
  nodes = bind_rows(nodes, tibble(id = V(s)$name, label = map_chr(V(s)$label, short), role = V(s)$role, party = V(s)$party, degree = degree(s), x = l[, 1] + cells$cx[k], y = l[, 2] + cells$cy[k]))
  e = as_edgelist(s, names = TRUE)
  edges = bind_rows(edges, tibble(a = e[, 1], b = e[, 2], type = E(s)$type))
}
edges = edges %>% left_join(nodes %>% select(id, x, y), by = c("a" = "id")) %>% left_join(nodes %>% select(id, xend = x, yend = y), by = c("b" = "id"))
nodes = nodes %>% mutate(party = replace_na(party, "not known"), party = ifelse(party == "other", "independent", party),
                         member = ifelse(role == "current member", "member of the 16th Assembly", "relative"))
tiles = cells %>% transmute(xmin = cx - 0.5, xmax = cx + 0.5, ymin = cy - 0.5, ymax = cy + 0.5)

ggplot() +
  geom_rect(data = tiles, aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax), fill = "#f5f1f8", colour = NA) +
  geom_segment(data = edges, aes(x = x, y = y, xend = xend, yend = yend, colour = type), linewidth = 1.3) +
  geom_point(data = nodes, aes(x, y, fill = party, shape = member, size = degree), colour = "#222222", stroke = 1) +
  geom_text_repel(data = nodes, aes(x, y, label = label, fontface = ifelse(role == "current member", "bold", "plain")), size = 5.6, family = "sans",
                  bg.color = "white", bg.r = 0.18, box.padding = 0.6, point.padding = 0.9, force = 3, max.time = 4, max.iter = 100000, min.segment.length = Inf, max.overlaps = Inf, seed = 4) +
  scale_colour_manual(name = "Tie", values = c(blood = "#555555", marriage = "#d62728"), labels = c(blood = "blood relative", marriage = "marriage")) +
  scale_fill_manual(name = "Party", values = party_cols, breaks = names(party_cols)) +
  scale_shape_manual(name = "Person", values = c("member of the 16th Assembly" = 22, "relative" = 21), labels = c("member of the 16th Assembly" = "member", "relative" = "relative")) +
  scale_size_continuous(name = "Relatives\n(degree)", range = c(4, 13), breaks = c(1, 3, 5, 7)) +
  guides(fill = guide_legend(override.aes = list(shape = 21, size = 7), order = 1, nrow = 2, byrow = TRUE), shape = guide_legend(override.aes = list(size = 7), order = 2),
         colour = guide_legend(override.aes = list(linewidth = 2.5), order = 3), size = guide_legend(order = 4)) +
  coord_cartesian(xlim = c(-0.5, cols - 0.5), ylim = c(-rows + 0.5, 0.5), expand = FALSE, clip = "on") +
  theme_void(base_size = 20) + theme(legend.position = "none", legend.box = "horizontal", legend.direction = "horizontal", legend.margin = margin(10, 0, 0, 0), legend.title = element_text(face = "bold", size = 19), legend.text = element_text(size = 18),
                                     legend.key.size = unit(0.3, "in"), legend.spacing.x = unit(0.25, "in"), legend.box.just = "top")
ggsave("figures/poster_network.png", width = 15, height = 10.2, dpi = 300, bg = "white")

# ---------- 2. dynastic share of the members by region ----------
by_region = ent %>% group_by(region) %>% summarise(members = n(), dynastic = sum(dynastic == "dynastic")) %>% mutate(share = dynastic / members,
  region = str_to_title(region))
ggplot(by_region, aes(reorder(region, share), share)) + geom_col(fill = purple, width = 0.72) +
  geom_text(aes(label = paste0(dynastic, " of ", members)), hjust = -0.12, size = 6.3, colour = "#222222") +
  coord_flip(ylim = c(0, 0.85)) + scale_y_continuous(labels = scales::percent, breaks = c(0, 0.25, 0.5, 0.75)) +
  labs(x = NULL, y = "members with a relative who held office before") + base
ggsave("figures/poster_regions.png", width = 10.6, height = 4.8, dpi = 300, bg = "white")

# ---------- 3. betweenness against degree ----------
star = tibble(degree = seq(1, 7.3, 0.1)) %>% mutate(betweenness = degree * (degree - 1) / 2)
lab = cent %>% filter(name %in% c("Nisar Khuhro", "Makhdoom Mehboob Zaman", "Makhdoom Rafiq Zaman")) %>% mutate(name = c("Nisar Khuhro" = "Nisar Khuhro", "Makhdoom Mehboob Zaman" = "Mehboob Zaman", "Makhdoom Rafiq Zaman" = "Rafiq Zaman")[name])
ggplot(cent, aes(degree, betweenness)) + geom_line(data = star, colour = gold, linewidth = 1.6) +
  geom_jitter(aes(colour = same_as_star), width = 0.1, height = 0.25, size = 3.6, alpha = 0.8) +
  geom_text_repel(data = lab, aes(label = name), size = 6.3, nudge_x = -0.15, nudge_y = 1.2, min.segment.length = 0, box.padding = 0.4, seed = 2) +
  scale_colour_manual(values = c("TRUE" = purple, "FALSE" = "#d1495b"), guide = "none") +
  scale_x_continuous(breaks = 1:7) +
  annotate("text", x = 1.8, y = 17, label = "gold line: d(d - 1) / 2, the value in a star\nred: below the line (relatives tied to each other)", hjust = 0, size = 6.2, colour = "#8a6d2f", lineheight = 0.95) +
  labs(x = "degree (number of relatives)", y = "betweenness") + base + theme(panel.grid.major.y = element_line(colour = "grey90"))
ggsave("figures/poster_betweenness.png", width = 10.6, height = 3.0, dpi = 300, bg = "white")

# ---------- 4. regional blocs of families (Louvain on the families linked by seats in the same region) ----------
blocs = comm %>% group_by(community) %>% summarise(families = n(), regions = paste(sort(unique(unlist(str_split(regions, "/")))), collapse = ", ")) %>%
  mutate(regions = str_to_title(regions), regions = str_replace_all(regions, ", ", " + "), label = paste0(regions)) %>% arrange(families)
ggplot(blocs, aes(factor(label, levels = label), families)) + geom_col(fill = gold, width = 0.72) +
  geom_text(aes(label = families), hjust = -0.3, size = 6.3) +
  coord_flip(ylim = c(0, max(blocs$families) + 1)) + scale_y_continuous(breaks = c(0, 2, 4, 6)) +
  labs(x = NULL, y = "families in the bloc") + base
ggsave("figures/poster_blocs.png", width = 10.6, height = 3.3, dpi = 300, bg = "white")

# ---------- 5. the families with the most years in office ----------
fam = read.csv("data/families.csv") %>% arrange(desc(years_in_office)) %>% head(10)
tl = bind_rows(offices %>% select(person_id, chamber, start, end), terms %>% select(person_id, chamber, start, end)) %>% distinct() %>%
  mutate(family = people$family[match(person_id, people$id)]) %>%
  filter(family %in% fam$family, chamber == "Sindh Assembly", !is.na(start), start >= 1985) %>%
  mutate(end = pmin(end, 2026))
pdata = people
fam_lab = fam %>% rowwise() %>% mutate(m = pdata$name[which(pdata$family == family & pdata$is_member)[1]],
  lab = paste0(str_extract(coalesce(m, str_squish(str_extract(chain, "^[^>(]+"))), "[^ ]+$"), " (", str_extract(areas, "^[^/,]+"), ")")) %>% ungroup()
fam_lab$lab = recode(fam_lab$lab, "Khan (Kashmore)" = "Sundrani (Kashmore)", "Singh (NA)" = "Rana (Umerkot)")
tl$lab = factor(fam_lab$lab[match(tl$family, fam_lab$family)], levels = rev(fam_lab$lab))
ggplot(tl, aes(y = lab)) +
  geom_vline(xintercept = c(1988, 1990, 1993, 1997, 2002, 2008, 2013, 2018, 2024), colour = "grey88", linewidth = 0.4) +
  geom_segment(aes(x = start, xend = end, yend = lab), linewidth = 7, colour = purple, alpha = 0.32) +
  scale_x_continuous(breaks = c(1990, 2000, 2010, 2020)) + labs(x = NULL, y = NULL) + base
ggsave("figures/poster_timeline.png", width = 15, height = 4.6, dpi = 300, bg = "white")
