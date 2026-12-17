# the figures of the paper and the poster, written to the figures folder
# needs network.R (network.rds, centrality.csv) and dynasty.R (members_entrenchment.csv) to be run first
# set the working directory to the phase_1 folder first (session > set working directory > to source file location)

library(tidyverse)
library(igraph)
library(ggrepel)

dir.create("figures", showWarnings = FALSE)
g = readRDS("data/network.rds")
cent = read.csv("data/centrality.csv")
ent = read.csv("data/members_entrenchment.csv")
offices = read.csv("data/offices.csv")
people = read.csv("data/people_family.csv")

party_cols = c("PPP" = "#2a9d4b", "MQM" = "#e0a800", "PTI/SIC" = "#c0392b", "other PML" = "#8e6bbf", "PML-N" = "#3a7ca5", "independent" = "#888888", "other" = "#888888")

# ---------- 1. the kinship network ----------
# colour: party (grey = party not known), size: number of relatives, border: current member (thick) or relative (thin),
# edge colour: blood tie (dark) or marriage (red)
set.seed(7)
V(g)$col = ifelse(is.na(V(g)$party), "#d9d9d9", party_cols[V(g)$party])
V(g)$size = 5 + 2 * degree(g)
V(g)$border = ifelse(V(g)$role == "current member", 3, 0.5)
E(g)$col = ifelse(E(g)$type == "marriage", "#d62728", "#444444")
# the label is the shortest name of the person, only for the members of the larger families
comp = components(g)
V(g)$lab = ifelse(comp$csize[comp$membership] >= 4 & V(g)$role == "current member", str_replace(V(g)$label, "^(Syed|Sardar|Mir|Makhdoom|Pir|Mian|Dr\\.?|Mr\\.?|Miss|Mrs\\.?)\\s+", ""), NA)

# every family is laid out on its own and the families are put in a grid, the biggest first
cols = 10
lay = matrix(0, vcount(g), 2)
ord = order(-comp$csize, seq_len(comp$no))
for (k in seq_along(ord)) {
  v = which(comp$membership == ord[k])
  s = induced_subgraph(g, v)
  l = if (length(v) == 2) matrix(c(-1, 1, 0, 0), 2) else layout_with_kk(s)
  l = scale(l, center = TRUE, scale = FALSE); l = l / max(abs(l), 1e-9) * 0.32
  lay[v, ] = cbind(l[, 1] + (k - 1) %% cols, -(l[, 2] + (k - 1) %/% cols))
}

png("figures/network.png", width = 2400, height = 1200, res = 200)
par(mar = c(0, 0, 0, 0))
plot(g, layout = lay, rescale = FALSE, xlim = c(-0.6, cols - 0.4), ylim = c(-ceiling(comp$no / cols) + 0.4, 0.6), asp = 0,
     vertex.color = V(g)$col, vertex.size = V(g)$size, vertex.shape = ifelse(V(g)$role == "current member", "square", "circle"), vertex.frame.color = "#222222",
     vertex.label = V(g)$lab, vertex.label.cex = 0.6, vertex.label.color = "black", vertex.label.dist = 1.3, vertex.label.degree = -pi / 2,
     edge.color = E(g)$col, edge.width = 2)
legend("bottomleft", title = "node colour = party", legend = c(names(party_cols)[1:5], "not known"), pch = 21, pt.bg = c(party_cols[1:5], "#d9d9d9"), pt.cex = 2, bty = "n", cex = 0.85, ncol = 2)
legend("bottom", title = "edge colour = tie", legend = c("blood relative", "marriage"), lwd = 3, col = c("#444444", "#d62728"), bty = "n", cex = 0.85)
legend("bottomright", title = "node size = number of relatives\nsquare = member of the 16th assembly, circle = relative", legend = c("1", "3", "7"), pch = 21, pt.cex = (5 + 2 * c(1, 3, 7)) / 4, pt.bg = "white", bty = "n", cex = 0.85, ncol = 3)
dev.off()

# ---------- 2. degree distribution ----------
deg = tibble(degree = degree(g))
ggplot(deg, aes(degree)) + geom_bar(fill = "#3a7ca5") + scale_x_continuous(breaks = 1:8) +
  labs(x = "number of relatives (degree)", y = "people") + theme_minimal(base_size = 13)
ggsave("figures/degree.png", width = 6, height = 4, dpi = 200)

# ---------- 3. betweenness against degree: the star value degree x (degree - 1) / 2 ----------
star = tibble(degree = 1:8, betweenness = (1:8) * (0:7) / 2)
ggplot(cent, aes(degree, betweenness)) + geom_line(data = star, colour = "grey60", linetype = "dashed") +
  geom_jitter(width = 0.08, height = 0.08, colour = "#3a7ca5", size = 2, alpha = 0.8) +
  geom_text_repel(data = cent %>% filter(degree >= 4 | (!same_as_star & degree >= 3)), aes(label = str_trunc(name, 22)), size = 3, max.overlaps = 20) +
  labs(x = "degree", y = "betweenness", caption = "dashed line: degree x (degree - 1) / 2, the value in a star") + theme_minimal(base_size = 13)
ggsave("figures/betweenness.png", width = 6.5, height = 4.5, dpi = 200)

# ---------- 4. the largest families over time ----------
# every term of a person, coloured by the family; the first 14 families by years in office
fam = read.csv("data/families.csv") %>% arrange(desc(years_in_office)) %>% head(14)
terms = read.csv("data/terms.csv")
tl = bind_rows(offices %>% select(person_id, chamber, start, end), terms %>% select(person_id, chamber, start, end)) %>% distinct() %>% mutate(family = people$family[match(person_id, people$id)]) %>%
  filter(family %in% fam$family, chamber == "Sindh Assembly", !is.na(start), start >= 1985) %>%
  mutate(end = pmin(end, 2026), lab = factor(family, levels = rev(fam$family), labels = rev(str_trunc(str_extract(fam$chain, "^[^>(]+"), 28))))
ggplot(tl, aes(y = lab)) + geom_segment(aes(x = start, xend = end, yend = lab), linewidth = 3.2, colour = "#3a7ca5", alpha = 0.35) +
  geom_vline(xintercept = c(1988, 1990, 1993, 1997, 2002, 2008, 2013, 2018, 2024), colour = "grey85", linewidth = 0.3) +
  labs(x = NULL, y = NULL, caption = "bars: terms of any member of the family in the Sindh Assembly (named after its first listed person)") + theme_minimal(base_size = 12)
ggsave("figures/timeline.png", width = 8, height = 4.6, dpi = 200)

# ---------- 5. dynastic share of the members by region ----------
by_region = ent %>% group_by(region) %>% summarise(members = n(), dynastic = sum(dynastic == "dynastic")) %>% mutate(share = dynastic / members)
ggplot(by_region, aes(reorder(region, share), share)) + geom_col(fill = "#3a7ca5") + geom_text(aes(label = paste0(dynastic, "/", members)), hjust = -0.15, size = 3.2) +
  coord_flip(ylim = c(0, 0.8)) + scale_y_continuous(labels = scales::percent) +
  labs(x = NULL, y = "members with a relative who held office before (general seats)") + theme_minimal(base_size = 12)
ggsave("figures/regions.png", width = 6.5, height = 4.5, dpi = 200)

# ---------- 6. the families linked through regions, coloured by Louvain community ----------
pj = readRDS("data/projection.rds")
fam_lab = read.csv("data/families.csv")
pcol = c("#2a9d4b", "#e0a800", "#c0392b", "#8e6bbf", "#3a7ca5", "#e07b39", "#17becf", "#7f7f7f", "#bcbd22", "#d62728", "#8c564b")
set.seed(3)
png("figures/communities.png", width = 2000, height = 1500, res = 200)
par(mar = c(0, 0, 0, 0))
plot(pj$proj, layout = layout_with_fr(pj$proj, niter = 1000), vertex.color = pcol[membership(pj$lou)], vertex.size = 7, vertex.label = NA,
     edge.color = "grey70", edge.width = 1.2, vertex.frame.color = "white")
legend("bottomleft", title = "colour = Louvain community\n(families that held seats in the same region)", legend = paste("community", 1:11), pch = 21, pt.bg = pcol, pt.cex = 1.6, bty = "n", cex = 0.8, ncol = 2)
dev.off()
