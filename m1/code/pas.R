# scrape the members of the sindh assembly website: current (2024) and previous (2018) assembly
# gets the father / husband name, the address and the table "relatives in present or past assemblies"
# set the working directory to this folder first (session > set working directory > to source file location)

library(rvest)
library(tidyverse)

dir.create("../data", showWarnings = FALSE)

base = "https://www.pas.gov.pk"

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

# read the detail popup of one member
get_member = function(aid, id) {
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
    filter(label %in% c("Name", "Father / Husband Name", "Constituency")) %>%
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

# scrape one assembly: 33 = 2024 - till date, 32 = 2018 - 2023
get_assembly = function(aid, year) {
  list_url = if (aid == 33) paste0(base, "/assembly-members-directory") else paste0(base, "/assembly-members-directory/", aid)
  page = get_page(list_url)
  ids = html_attr(html_elements(page, "a.view-detail"), "data-id")
  print(length(ids))

  res = map(ids, function(id) get_member(aid, id))

  members = map_dfr(res, "details") %>%
    rename(any_of(c(name = "Name", father_husband = "Father / Husband Name",
                    constituency = "Constituency"))) %>%
    mutate(name = str_squish(str_remove(name, "^(Mr|Mrs|Ms|Miss)\\.?\\s+")),
           assembly = year)

  families = map_dfr(res, "relatives") %>%
    left_join(select(members, id, member = name), by = "id") %>%
    mutate(assembly = year) %>%
    select(assembly, member, relationship, relative, parliament, period)

  list(members = select(members, -id), families = families)
}

now = get_assembly(33, 2024)
old = get_assembly(32, 2018)

pas_members = bind_rows(now$members, old$members)
pas_families = bind_rows(now$families, old$families)

nrow(pas_members)
nrow(pas_families)
table(pas_members$assembly)
head(pas_families, 10)

write.csv(pas_members, "../data/pas_members.csv", row.names = FALSE)
write.csv(pas_families, "../data/pas_families.csv", row.names = FALSE)
