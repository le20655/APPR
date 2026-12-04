# KVIZ-VAJA 4: Komu je Slovenija dala 12 točk
# teme: rvest, pivot, regex, separate
#
# NAVODILO
# Tabela "12 točk" ima stolpce Leto, Finale, Polfinale. Celica je oblike
#   "Måneskin – »Zitti e buoni« (žirija)"
# pri čemer je pomišljaj lahko "–" (en dash) ali "−" (znak minus), oznaka
# glasovanja v oklepaju pa je lahko tudi izpuščena.
#
# a) Sestavi tabelo dvanajst_tock s stolpci leto, faza, glasovanje,
#    izvajalec, skladba. glasovanje je "žirija", "telefonsko glasovanje"
#    ali "skupno" (če oznake ni). Prazne celice izpusti.
# b) Analiza:
#    b1) Izvajalci, ki so od Slovenije dobili 12 točk v vsaj dveh različnih letih.
#        Skupne nastope ("A & B", "A ft. B") razbij na posamezne izvajalce.
#    b2) Koliko krat sta žirija in telefonsko glasovanje v istem letu in fazi
#        izbrala isto skladbo?
#
# Kontrola (stanje strani 4. 12. 2026):
#   nrow(dvanajst_tock) == 66; b1 = Albina, Željko Joksimović (2); b2 = 1

source("kviz/_skupno.R")

# REŠITEV ---------------------------------------------------------------

vzorec <- "^(.+?)\\s*[–−-]\\s*»(.+)«\\s*(?:\\((.+)\\))?$"

dvanajst_tock <- najdi_tabelo(tabele, glava = "Leto Finale Polfinale") %>%
  html_table() %>%
  set_names("leto", "finale", "polfinale") %>%
  pivot_longer(c(finale, polfinale), names_to = "faza", values_to = "zapis") %>%
  mutate(zapis = pocisti(zapis)) %>%
  filter(zapis != "") %>%
  mutate(
    izvajalec = str_match(zapis, vzorec)[, 2],
    skladba = str_match(zapis, vzorec)[, 3],
    glasovanje = replace_na(str_match(zapis, vzorec)[, 4], "skupno")
  ) %>%
  select(leto, faza, glasovanje, izvajalec, skladba) %>%
  distinct()

stopifnot(!anyNA(dvanajst_tock$izvajalec))

# b1
b1 <- dvanajst_tock %>%
  separate_longer_delim(izvajalec, delim = regex("\\s+(&|ft\\.)\\s+")) %>%
  distinct(izvajalec, leto) %>%
  count(izvajalec) %>%
  filter(n >= 2) %>%
  arrange(desc(n))

# b2
b2 <- dvanajst_tock %>%
  filter(glasovanje != "skupno") %>%
  group_by(leto, faza) %>%
  summarise(ista = n_distinct(skladba) == 1, .groups = "drop") %>%
  summarise(st = sum(ista)) %>%
  pull(st)
