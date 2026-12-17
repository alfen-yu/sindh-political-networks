# scrape the members of the 16th provincial assembly of sindh from the assembly website
# scrapes their basic info and the details in the view details popup

library(rvest)
library(tidyverse)

dir.create("./data", showWarnings = FALSE)

aid = 33   # 33 = 2024 - till date (16th assembly)
base = "https://www.pas.gov.pk"

# download a page (tries 3 times, the website sometimes drops the connection)
get_raw = function(url) {
  for (i in 1:3) {
    h = curl::new_handle(useragent = "Mozilla/5.0 (course project)")
    res = tryCatch(curl::curl_fetch_memory(url, handle = h), error = function(e) NULL)
    if (!is.null(res) && res$status_code == 200) return(res$content)
    Sys.sleep(3)
  }
  NULL
}

# "Father / Husband  Name:" becomes "father_husband_name"
tidy = function(x) {
  x %>% str_remove_all("\\(s\\)") %>% str_to_lower() %>%
    str_replace_all("[^a-z]+", "_") %>% str_remove_all("^_|_$")
}


# ---------- 1. the list page ----------
page = read_html(get_raw(paste0(base, "/assembly-members-directory/", aid)))
btn = html_elements(page, "a.view-detail")
ids = html_attr(btn, "data-id")
cards = html_element(btn, xpath = "ancestor::div[contains(@class, 'col-md-8')][1]")
length(ids)   # 164

pas_list = map_dfr(seq_along(ids), function(i) {
  ps = html_elements(cards[[i]], "p")
  tibble(id = ids[i],
         name = html_text2(html_element(cards[[i]], "h5")),
         label = str_extract(html_text(ps), "^[^:]+"),
         value = html_text2(html_element(ps, "strong")))
}) %>%
  mutate(label = tidy(label)) %>%
  pivot_wider(names_from = label, values_from = value) %>%
  mutate(assembly = aid, .before = 1)

head(pas_list)


# ---------- 2. the "view detail" popup of every member ----------
get_popup = function(id) {
  Sys.sleep(1)   # be gentle with the website, its a mess
  raw = get_raw(paste0(base, "/profile/details/", aid, "/", id))
  if (is.null(raw)) return(NULL)
  
  txt = rawToChar(raw)
  Encoding(txt) = "UTF-8"
  p = read_html(raw, encoding = "UTF-8")
  
  out = list(
    id = id,
    tenure = str_squish(str_match(txt, "Assembly Tenure\\s*:\\s*([^<\n]+)")[, 2]),
    photo = html_attr(html_element(p, "img.profile-img"), "src"))
  
  # every box of the popup has a title (h5) and some text
  boxes = html_elements(p, "div.profile-card")
  for (b in boxes) {
    title = tidy(html_text2(html_element(b, "h5")))
    if (str_detect(title, "relatives")) next   # this one is a table, read below
    lines = str_squish(str_split(html_text2(b), "\n")[[1]])
    lines = lines[lines != ""][-1]             # drop the title line
    
    if (title == "personal_information") {
      # lines look like "Religion: Islam", one column for each
      parts = str_split_fixed(lines, ":", 2)
      for (k in seq_along(lines)) out[[tidy(parts[k, 1])]] = str_squish(parts[k, 2])
    } else {
      out[[title]] = paste(lines, collapse = " | ")
    }
  }
  
  # the table "relatives in present or past assemblies" (not every member has one)
  # a member can have several relatives, so they go into one cell: "Father: Name (assembly, period) | Uncle: ..."
  tb = html_element(p, "table")
  if (!inherits(tb, "xml_missing")) {
    rel = html_table(tb) %>% mutate(across(everything(), ~ replace_na(as.character(.x), "")))
    out$relatives = paste0(rel[[1]], ": ", rel[[2]], " (", rel[[3]], ", ", rel[[4]], ")", collapse = " | ")
  }
  
  as_tibble(out)
}

popup = map_dfr(ids, get_popup)


# ---------- 3. everything in one table, one row per member ----------
# the columns of the list page start with list_
pas_raw = pas_list %>%
  rename_with(~ paste0("list_", .x), -c(assembly, id)) %>%
  left_join(popup, by = "id")

# quick checks
nrow(pas_raw)                    # 164
ncol(pas_raw)
names(pas_raw)
sum(!is.na(pas_raw$relatives))   # 22 members with relatives

write.csv(pas_raw, "./data/members_raw_pas.csv", row.names = FALSE, fileEncoding = "UTF-8")