# the rules to decide if two names are the same person, used by relations.R and terms.R
# honorifics are dropped to compare names; the same_name rule is strict on purpose
# (all words of the shorter name must be in the longer one, same last word, at least 2 words)

library(tidyverse)

honor = c("mr", "mrs", "ms", "miss", "dr", "late", "sardar", "nawab", "nawabzada", "mir", "makhdoom", "syed", "jam", "rana", "pir", "malik", "haji")

# spellings that are known to be the same person (checked by hand)
alias = c("mahtab" = "mehtab", "jameeluz" = "jameel uz", "shaharyar" = "shahryar", "sikandar" = "sikander", "chandar" = "chandra",
          "unnar" = "unar", "khuro" = "khuhro", "jamil" = "jameel", "qurat ul ain" = "qurratulain", "razak" = "razaq",
          "mehmood" = "mahmood", "laghari" = "leghari", "roma" = "rooma", "nuhzat" = "nuzhat",
          "dahr" = "dahar", "daher" = "dahar", "hussein" = "hussain", "husain" = "hussain", "muhammed" = "muhammad", "mohammad" = "muhammad",
          "fahim" = "faheem", "amin" = "ameen", "rafik" = "rafiq", "mehar" = "mahar", "chander" = "chandra", "mkhdoom" = "makhdoom",
          "yusif" = "yousuf", "zaffar" = "zafar", "khurshed" = "khurshid", "a k" = "ahmed khan", "burhan khan" = "burhan chandio")

key = function(x) {
  x = x %>% str_to_lower() %>% str_remove_all("\\(.*?\\)|\\[.*?\\]") %>% str_replace_all("[^a-z ]", " ") %>% str_squish()
  for (a in names(alias)) x = str_replace_all(x, paste0("\\b", a, "\\b"), alias[[a]])
  words = str_split(x, " ")[[1]]
  paste(words[!words %in% honor], collapse = " ")
}

same_name = function(ka, kb) {
  if (is.na(ka) || is.na(kb)) return(FALSE)
  a = str_split(ka, " ")[[1]]; b = str_split(kb, " ")[[1]]
  s = if (length(a) <= length(b)) a else b
  l = if (length(a) <= length(b)) b else a
  if (tail(a, 1) != tail(b, 1) || length(s) < 2) return(FALSE)
  # a name of 2 words ("Ali Shah") has to be the same 2 words, a name of 3 or more may be shorter than the other
  if (length(s) == 2) setequal(a, b) else all(s %in% l)
}

# districts that were split or renamed over the years count as one region (Ghotki was part of Sukkur, Kashmore of Jacobabad, ...)
region = function(x) {
  x = str_to_lower(x)
  case_when(
    str_detect(x, "khairpur") ~ "khairpur",   # the election site writes "Khairpur Sukkur"
    str_detect(x, "badin") ~ "badin",         # and "Badin Tando Muhammad Khan"
    str_detect(x, "ghotki|sukkur") ~ "sukkur",
    str_detect(x, "jacobabad|kashmore|kashomore|kandhkot") ~ "jacobabad",
    str_detect(x, "larkana|qambar|kamber|shahdadkot") ~ "larkana",
    str_detect(x, "thatta|sujawal") ~ "thatta",
    str_detect(x, "hyderabad|matiari|tando|hala") ~ "hyderabad",
    str_detect(x, "nawabshah|benazirabad|feroze") ~ "nawabshah",
    str_detect(x, "tharparkar|umerkot|umarkot") ~ "tharparkar",
    str_detect(x, "dadu|jamshoro") ~ "dadu",
    str_detect(x, "mirpur") ~ "mirpurkhas",
    str_detect(x, "karachi|malir|keamari|korangi") ~ "karachi",
    TRUE ~ str_extract(x, "^[a-z]+"))
}

# the old, looser rule: only for the reserved seats, where the assembly website leaves out the middle names
subset_name = function(ka, kb) {
  a = str_split(ka, " ")[[1]]; b = str_split(kb, " ")[[1]]
  s = if (length(a) <= length(b)) a else b
  tail(a, 1) == tail(b, 1) && length(s) >= 2 && all(s %in% (if (length(a) <= length(b)) b else a))
}

# the assembly website often leaves out the surname of the women on reserved seats: first words alike
loose_name = function(ka, kb) {
  a = str_split(ka, " ")[[1]]; b = str_split(kb, " ")[[1]]
  adist(a[1], b[1])[1, 1] <= 1 && (length(a) == 1 || length(b) == 1 || adist(a[2], b[2])[1, 1] <= 1)
}
