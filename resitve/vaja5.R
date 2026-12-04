# Vaja 5 – branje podatkov: CSV, Excel in splet
# teme: csv-excel, pivot, rvest, regex, stevila
# Podatki: podatki/imena-moski.csv, podatki/imena-zenske.csv (spletna učilnica),
#          podatki/05I2004S_20221025-231704.xlsx
#          (https://kt.ijs.si/~ljupco/lectures/appr/05I2004S_20221025-231704.xlsx)
# Navodila nalog so tu le na kratko povzeta; izvirnik je na spletni učilnici.

library(tidyverse)
library(readxl)
library(rvest)

# Pomožna funkcija: <br> v celicah zamenja s presledkom, sicer html_table()
# zlepi besede ("Murder and<br>Nonnegligent" -> "Murder andNonnegligent").
preberi_stran <- function(vir) {
  stran <- read_html(vir)
  xml2::xml_add_sibling(html_elements(stran, "br"), "span", " ")
  xml2::xml_remove(html_elements(stran, "br"))
  stran
}

# ------------------------------------------------------------------
# 1. Imena: ime, leto, spol (faktor), stevilo
preberi_imena <- function(datoteka, spol) {
  read_csv(datoteka, na = "-", locale = locale(encoding = "Windows-1250"),
           show_col_types = FALSE) %>%
    rename(ime = 1) %>%
    pivot_longer(-ime, names_to = "leto", values_to = "stevilo", values_drop_na = TRUE) %>%
    mutate(leto = parse_number(leto), spol = spol)
}

imena <- map2(c("podatki/imena-moski.csv", "podatki/imena-zenske.csv"),
              c("moški", "ženske"),
              preberi_imena) %>%
  list_rbind() %>%
  mutate(spol = factor(spol, levels = c("moški", "ženske"))) %>%
  select(ime, leto, spol, stevilo)

# ------------------------------------------------------------------
# 2. Selitve: regija, leto, kazalnik, vrednost
#    Vrstica 3 vsebuje leta (le nad prvim kazalnikom leta), vrstica 4 kazalnike,
#    podatki so v vrsticah 5–17 (Slovenija in 12 regij).
selitve_dat <- "podatki/05I2004S_20221025-231704.xlsx"
surovo <- read_excel(selitve_dat, col_names = FALSE, .name_repair = ~ paste0("s", seq_along(.x)))

glava <- tibble(leto = unlist(surovo[3, -1]), kazalnik = unlist(surovo[4, -1])) %>%
  fill(leto) %>%
  mutate(ime = paste(leto, str_remove(kazalnik, " - Skupaj$"), sep = "|"))

selitve <- surovo %>%
  slice(5:17) %>%
  set_names(c("regija", glava$ime)) %>%
  pivot_longer(-regija, names_to = c("leto", "kazalnik"), names_sep = "\\|",
               values_to = "vrednost") %>%
  mutate(leto = as.integer(leto), vrednost = as.numeric(vrednost))

# ------------------------------------------------------------------
# 3. Kriminal v ameriških mestih: tabeli populacija in kriminal
#    Glava ima tri vrstice: 1) naslov, 2) vrsta (Violent crime, ...), 3) podvrsta.
vir_kriminal <- Sys.getenv("KRIMINAL_VIR",
                           "https://en.wikipedia.org/wiki/List_of_United_States_cities_by_crime_rate")

kriminal_surovo <- preberi_stran(vir_kriminal) %>%
  html_element("table.wikitable") %>%
  html_table(header = FALSE)

imena_stolpcev <- paste(unlist(kriminal_surovo[2, ]), unlist(kriminal_surovo[3, ]), sep = "_")
imena_stolpcev[1:3] <- c("drzava", "mesto", "populacija")

# Sklici "[1]" in številke opomb ("Arson1", "Chicago3") odstranimo
odstrani_opombe <- \(x) x %>% str_remove_all("\\[[^\\]]*\\]|[0-9,]") %>% str_squish()

kriminal_vse <- kriminal_surovo %>%
  slice(-(1:3)) %>%
  set_names(imena_stolpcev) %>%
  select(!ends_with("_Total")) %>%                 # skupne vsote izpustimo
  mutate(across(c(drzava, mesto), odstrani_opombe))

populacija <- kriminal_vse %>%
  transmute(mesto, drzava, populacija = parse_number(populacija))

kriminal <- kriminal_vse %>%
  select(-drzava, -populacija) %>%
  pivot_longer(-mesto, names_to = c("vrsta", "podvrsta"), names_sep = "_",
               values_to = "stopnja_kriminala") %>%
  mutate(across(c(vrsta, podvrsta), odstrani_opombe),
         stopnja_kriminala = parse_number(stopnja_kriminala))
# Pri Arson sta vrsta in podvrsta obe "Arson".
