# Vaja 9 – analiza urejenih podatkov z dplyr
# teme: dplyr, joins, funkcije, regex
# Podatki: podatki/tabele_vaje9.RData (s spletne učilnice) – tabele imena, tabela, pokrajine, odcepitve

library(tidyverse)
load("podatki/tabele_vaje9.RData")

# 1. Ženska imena, ki so se leta 2013 pojavila največ 7-krat
naloga1 <- imena %>%
  filter(leto == 2013, spol == "ženske", stevilo <= 7) %>%
  select(ime, stevilo)

# 2. Povprečna pojavnost imen skozi leta, ločeno po spolu
povprecje <- function(vektor_imen) {
  imena %>%
    filter(ime %in% vektor_imen) %>%
    group_by(ime, spol) %>%
    summarise(povprecje = mean(stevilo), .groups = "drop")
}
povprecje(c("Maja", "Miha", "Janez", "Bojan"))

# 3. Skupno "prebivalstvo" (vsota vseh pojavitev imen) po letih
prebivalstvo <- function(leta = unique(imena$leto)) {
  imena %>%
    filter(leto %in% leta) %>%
    group_by(leto) %>%
    summarise(prebivalstvo = sum(stevilo))
}
prebivalstvo()
prebivalstvo(2015:2017)

# 4. Imena, ki se pojavijo pri obeh spolih
MZ <- imena %>%
  group_by(ime) %>%
  summarise(st_spolov = n_distinct(spol)) %>%
  filter(st_spolov == 2) %>%
  select(IME = ime)

# 5. Število prebivalcev na Notranjskem
naloga5 <- pokrajine %>%
  filter(pokrajina == "Notranjska") %>%
  inner_join(tabela, by = "obcina") %>%
  summarise(prebivalci = sum(prebivalci)) %>%
  pull(prebivalci)

# 6. Občine v več kot eni pokrajini
naloga6 <- pokrajine %>%
  count(obcina) %>%
  filter(n > 1)

# 7. Povprečna gostota za občine na J in za vse začetnice
naloga7a <- tabela %>%
  filter(str_starts(obcina, "J")) %>%
  summarise(povp_gostota = mean(gostota))

naloga7b <- tabela %>%
  mutate(zacetnica = str_sub(obcina, 1, 1)) %>%
  group_by(zacetnica) %>%
  summarise(povp_gostota = mean(gostota), st_obcin = n()) %>%
  arrange(zacetnica)

# Tabela odcepitve vsebuje tudi vrstice obcina == odcepitev (občina brez
# prave odcepitve, kjer je bila letnica dopolnjena z letom ustanovitve).
# Te pri štetju odcepitev izločimo.
prave_odcepitve <- odcepitve %>% filter(obcina != odcepitev)

# 8. Odcepitve od Radovljice in občina z največ odcepljenimi
naloga8a <- prave_odcepitve %>%
  filter(odcepitev == "Radovljica") %>%
  pull(obcina)

naloga8b <- prave_odcepitve %>%
  count(odcepitev, sort = TRUE) %>%
  slice_max(n, n = 1)

# 9. Občine, ki so se odcepile dvakrat in ležijo na Štajerskem
naloga9 <- prave_odcepitve %>%
  count(obcina) %>%
  filter(n == 2) %>%
  semi_join(pokrajine %>% filter(pokrajina == "Štajerska"), by = "obcina") %>%
  pull(obcina)

# 10. Skupno število naselij v občinah, odcepljenih od natanko ene občine,
#     s površino pod 100 km2
naloga10 <- prave_odcepitve %>%
  count(obcina) %>%
  filter(n == 1) %>%
  inner_join(tabela, by = "obcina") %>%
  filter(povrsina < 100) %>%
  summarise(naselja = sum(naselja)) %>%
  pull(naselja)
