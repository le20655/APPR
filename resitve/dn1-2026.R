# DN1 2026/27: glasbeni festivali (oddana rešitev)
# teme: rvest, regex, pivot, separate, datumi

library(tidyverse)
library(rvest)

preberi <- function(url) {
  stran <- read_html(url)
  xml2::xml_add_sibling(html_elements(stran, "br"), "span", " ")
  xml2::xml_remove(html_elements(stran, "br"))
  stran
}

pocisti <- function(x) x %>% str_remove_all("\\[[^\\]]*\\]") %>% str_squish()


# 1. MELODIJE MORJA IN SONCA --------------------------------------------------

mms_siroka <- preberi("https://sl.wikipedia.org/wiki/Melodije_morja_in_sonca") %>%
  html_element("table.wikitable") %>%
  html_table() %>%
  set_names("izdaja", "leto", "skladba", "izvajalec",
            "glasba", "besedilo", "aranzma", "prizorisce")

mms <- mms_siroka %>%
  filter(!is.na(izdaja)) %>%
  mutate(
    skladba = str_remove_all(skladba, "[»«]"),
    prizorisce = str_remove(prizorisce, ",.*")
  ) %>%
  pivot_longer(c(aranzma, besedilo, glasba, izvajalec),
               names_to = "vloga", values_to = "ime") %>%
  separate_longer_delim(ime, delim = regex(",|&|\\s+in\\s+")) %>%
  mutate(ime = str_trim(ime)) %>%
  filter(ime != "") %>%
  complete(leto = min(leto):max(leto)) %>%
  arrange(leto, vloga, ime) %>%
  select(leto, izdaja, prizorisce, skladba, vloga, ime)


# 2. SLOVENSKA POPEVKA --------------------------------------------------------

popevka_osnovna <- preberi("https://sl.wikipedia.org/wiki/Slovenska_popevka") %>%
  html_element("table") %>%
  html_table() %>%
  set_names("leto", "izdaja", "skladba", "izvajalec", "vrsta_nagrade", "prizorisce")

popevka <- popevka_osnovna %>%
  filter(str_detect(leto, "^\\d{4}$")) %>%
  mutate(
    leto = as.integer(leto),
    izdaja = as.integer(as.roman(str_remove(izdaja, "\\."))),
    prizorisce = if_else(str_detect(prizorisce, "Studio"), "Studio 1 TV Slovenija", prizorisce),
    vrsta_nagrade = pocisti(vrsta_nagrade),
    vrsta_nagrade = if_else(vrsta_nagrade == "", "občinstva", vrsta_nagrade),
    vrsta_nagrade = str_replace(vrsta_nagrade, "med\\.", "mednarodne"),
    oblika_izvedbe = case_when(
      leto <= 1964 ~ "alternacija",
      str_detect(izvajalec, "&") ~ "skupaj",
      .default = "samostojno"
    )
  ) %>%
  separate_longer_delim(vrsta_nagrade, "&") %>%
  mutate(vrsta_nagrade = paste("nagrada", str_trim(vrsta_nagrade))) %>%
  arrange(leto, vrsta_nagrade, skladba) %>%
  mutate(id_nagrade = consecutive_id(leto, vrsta_nagrade, skladba)) %>%
  separate_longer_delim(izvajalec, "&") %>%
  mutate(izvajalec = str_trim(str_remove(izvajalec, "\\(.*\\)"))) %>%
  complete(leto = min(leto):max(leto)) %>%
  arrange(leto, id_nagrade, izvajalec) %>%
  select(leto, izdaja, prizorisce, id_nagrade, vrsta_nagrade,
         skladba, oblika_izvedbe, izvajalec)


# 3. EMA ----------------------------------------------------------------------

ema_tabele <- preberi("https://sl.wikipedia.org/wiki/EMA") %>%
  html_elements("table.wikitable") %>%
  html_table()

ema_osnovna <- bind_rows(ema_tabele[2:8]) %>%
  rename(podatek = Leto) %>%
  pivot_longer(-podatek, names_to = "leto", values_to = "vrednost",
               values_drop_na = TRUE) %>%
  mutate(leto = as.integer(leto), vrednost = pocisti(vrednost)) %>%
  distinct() %>%
  arrange(leto)

# skladbe

anglesko <- ema_tabele[[1]] %>%
  transmute(
    leto = as.integer(str_extract(Leto, "\\d{4}")),
    uvrstitev = 1L,
    skladba_anglesko = str_match(Pesem, "\\(»(.*)«\\)")[, 2]
  )

ema_skladbe <- ema_osnovna %>%
  filter(podatek %in% c("Zmagovalna pesem", "Drugouvrščeni", "Tretjeuvrščeni")) %>%
  mutate(uvrstitev = case_match(podatek,
                                "Zmagovalna pesem" ~ 1L,
                                "Drugouvrščeni" ~ 2L,
                                "Tretjeuvrščeni" ~ 3L)) %>%
  separate_wider_delim(vrednost, delim = "»", names = c("izvajalec", "skladba")) %>%
  mutate(skladba = str_trim(str_remove(skladba, "«")),
         izvajalec = str_trim(izvajalec)) %>%
  left_join(anglesko, by = c("leto", "uvrstitev")) %>%
  arrange(leto, uvrstitev) %>%
  select(leto, uvrstitev, skladba, skladba_anglesko, izvajalec)

# voditelji

datumi <- ema_osnovna %>%
  filter(podatek == "Datum") %>%
  mutate(datum = str_remove(vrednost, "\\d{4}")) %>%
  separate_longer_delim(datum, regex(",|\\s+in\\s+|\\s+ter\\s+")) %>%
  mutate(
    dan = as.integer(str_match(datum, "(\\d+)\\.")[, 2]),
    mesec = as.integer(str_match(datum, "\\d+\\.\\s*(\\d+)")[, 2])
  ) %>%
  group_by(leto) %>%
  fill(mesec, .direction = "up") %>%
  mutate(
    datum = make_date(leto, mesec, dan),
    zaporedje_vecera = row_number(),
    faza = if_else(zaporedje_vecera == n(), "finale", "predizbor")
  ) %>%
  ungroup() %>%
  select(leto, datum, zaporedje_vecera, faza)

voditelji <- ema_osnovna %>%
  filter(str_detect(podatek, "Voditelj")) %>%
  mutate(vrednost = str_replace(vrednost, "\\(\\+\\s*(.+?)\\s*–.*\\)", " in \\1 (finalni izbor)")) %>%
  separate_longer_delim(vrednost, regex("(?<=\\))\\s*(?=\\p{Lu})")) %>%
  mutate(
    besedilo = paste(podatek, vrednost),
    velja_za = case_when(
      str_detect(vrednost, "\\(\\d\\.\\)") ~ str_extract(vrednost, "\\d"),
      str_detect(besedilo, "predizbori in finalni") ~ "vsi",
      str_detect(besedilo, "finalni") ~ "finale",
      str_detect(besedilo, "predizbor") ~ "predizbor",
      .default = "vsi"
    )
  ) %>%
  select(leto, vrednost, velja_za)

ema_voditelji <- ema_osnovna %>%
  filter(podatek %in% c("Prizorišče", "Št. pesmi", "Št. vseh pesmi")) %>%
  mutate(podatek = if_else(podatek == "Prizorišče", "prizorisce", "skupno_stevilo_pesmi")) %>%
  pivot_wider(names_from = podatek, values_from = vrednost) %>%
  mutate(
    skupno_stevilo_pesmi = as.integer(str_extract(skupno_stevilo_pesmi, "^\\d+")),
    prizorisce = if_else(str_detect(prizorisce, "[Ss]tudio"), "Studio 1 TV Slovenija", prizorisce)
  ) %>%
  left_join(datumi, by = "leto") %>%
  inner_join(voditelji, by = "leto", relationship = "many-to-many") %>%
  filter(velja_za == "vsi" | velja_za == faza | velja_za == zaporedje_vecera) %>%
  mutate(voditelj = str_remove_all(vrednost, "\\(.*?\\)")) %>%
  separate_longer_delim(voditelj, regex(",|\\s+in\\s+|\\s+in(?=\\p{Lu})")) %>%
  mutate(voditelj = str_trim(voditelj)) %>%
  filter(voditelj != "") %>%
  distinct() %>%
  arrange(leto, zaporedje_vecera, voditelj) %>%
  select(leto, skupno_stevilo_pesmi, prizorisce, datum, faza, zaporedje_vecera, voditelj)


# 4. SLOVENSKA POLKA IN VALČEK ------------------------------------------------

pv <- preberi("https://sl.wikipedia.org/wiki/Slovenska_polka_in_val%C4%8Dek") %>%
  html_element("table.wikitable") %>%
  html_table(header = FALSE) %>%
  slice(-1) %>%
  set_names("izdaja", "leto", "polka_izvajalec", "polka_skladba",
            "valcek_izvajalec", "valcek_skladba") %>%
  mutate(
    izdaja = as.integer(str_remove(izdaja, "\\.")),
    leto = as.integer(str_extract(leto, "\\d{4}$"))
  )

polke <- pv %>%
  select(leto, izdaja, skladba = polka_skladba, izvajalec = polka_izvajalec) %>%
  mutate(zvrst = "polka")

valcki <- pv %>%
  select(leto, izdaja, skladba = valcek_skladba, izvajalec = valcek_izvajalec) %>%
  mutate(zvrst = "valcek")

polka_valcek <- bind_rows(polke, valcki) %>%
  mutate(skladba = str_remove_all(skladba, "[»«]")) %>%
  arrange(leto, zvrst) %>%
  select(leto, izdaja, zvrst, skladba, izvajalec)
