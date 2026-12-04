# scrape every member of a sindh assembly from the assembly website:
# father / husband name, address, and the "relatives in present or past assemblies" table
library(rvest)
library(tidyverse)

base = "https://www.pas.gov.pk"
aid = 33   # 33 = current assembly (2024 - till date), 32 = 2018-2023, 31 = 2013-2018, 19 = 2008-2013

# download a page (tries 3 times, the website sometimes drops the connection)
get_page = function(url) {
  for (i in 1:3) {
    h = curl::new_handle(useragent = "Mozilla/5.0 (course project)")
    res = tryCatch(curl::curl_fetch_memory(url, handle = h), error = function(e) NULL)
    if (!is.null(res) && res$status_code == 200) return(read_html(res$content))
    Sys.sleep(3)
  }
  NULL
}

# 1. the list page: the "view detail" button of every member holds the member id
list_url = if (aid == 33) paste0(base, "/assembly-members-directory") else paste0(base, "/assembly-members-directory/", aid)
page = get_page(list_url)
ids = html_attr(html_elements(page, "a.view-detail"), "data-id")
length(ids)   # 164 for the current assembly

# 2. read the detail popup of one member
get_member = function(id) {
  Sys.sleep(1)   # be gentle with the website
  p = get_page(paste0(base, "/profile/details/", aid, "/", id))
  if (is.null(p)) return(NULL)
  
  # personal details: <p><strong>label:</strong> value</p>
  rows = map(html_elements(p, "p"), function(it) {
    lab = html_text(html_element(it, "strong"))
    if (is.na(lab)) return(NULL)
    tibble(label = str_squish(str_remove(lab, ":")),
           value = str_squish(str_remove(html_text(it), fixed(lab))))
  }) %>% bind_rows()
  details = rows %>%
    filter(label %in% c("Name", "Father / Husband Name", "Marital Status",
                        "Place of Birth", "Constituency", "Permanent Contact")) %>%
    pivot_wider(names_from = label, values_from = value, values_fn = first) %>%
    mutate(id = id)
  
  # the table "relatives in present or past assemblies" (not every member has one)
  rel_rows = html_elements(p, xpath = "//h5[contains(., 'Relatives in present')]/following::table[1]//tbody/tr")
  rel = map_dfr(rel_rows, function(r) {
    cells = html_text(html_elements(r, "td"))
    if (length(cells) < 4) return(NULL)
    tibble(relationship = str_squish(cells[1]), relative = str_squish(cells[2]),
           parliament = str_squish(cells[3]), period = str_squish(cells[4]))
  })
  if (nrow(rel) > 0) rel$id = id
  
  list(details = details, relatives = rel)
}

res = map(ids, get_member)

pas = map_dfr(res, "details") %>%
  rename(any_of(c(name = "Name", father_husband = "Father / Husband Name",
                  marital = "Marital Status", birth_place = "Place of Birth",
                  constituency = "Constituency", address = "Permanent Contact"))) %>%
  mutate(name = str_squish(str_remove(name, "^(Mr|Mrs|Ms|Miss)\\.?\\s+")))

rels = map_dfr(res, "relatives") %>%
  left_join(select(pas, id, member = name), by = "id") %>%
  select(member, relationship, relative, parliament, period)

nrow(pas)                                                   # one row per member
sum(is.na(pas$father_husband) | pas$father_husband == "")   # members with no father / husband name
nrow(rels)                                                  # relative rows
n_distinct(rels$member)                                     # members with at least one relative listed
head(rels, 10)

write.csv(pas, paste0("pas_details_", aid, ".csv"), row.names = FALSE)
write.csv(rels, paste0("pas_relatives_", aid, ".csv"), row.names = FALSE)