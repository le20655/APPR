# KVIZ-VAJA 2: Avtorske ekipe
# teme: rvest, separate, regex, dplyr
#
# NAVODILO
# Tabela avtorskih ekip ima stolpce Leto, Pesem in "Avtorji glasbe, besedila
# in aranžmaja", npr. "Primož Peterca (gb), Sašo Fajon (g), Jože Privšek (a)".
# Črke v oklepaju pomenijo: g = glasba, b = besedilo, a = aranžma.
#
# a) Sestavi tabelo avtorji s stolpci leto, skladba, vloga, ime
#    (enaka oblika kot tabela mms iz DN1): ena vrstica za vsako osebo in
#    vsako njeno vlogo. Iz skladbe odstrani »«, iz imen sklice [1].
# b) Analiza:
#    b1) Oseba, ki je sodelovala pri največ različnih skladbah, in število skladb.
#    b2) Skladbe, pri katerih je ena oseba sama napisala glasbo, besedilo in aranžma.
#    b3) Za vsako vlogo povprečno število oseb na skladbo (2 decimalki).
#
# Kontrola (stanje strani 4. 12. 2026):
#   nrow(avtorji) == 130; b1 = Urša Vlašič, 5; b2 = 2015, 2018, 2019;
#   b3 = aranzma 1.07, besedilo 1.5, glasba 1.77

source("kviz/_skupno.R")

# REŠITEV ---------------------------------------------------------------

ekipe <- najdi_tabelo(tabele, "Avtorji glasbe") %>%
  html_table() %>%
  set_names("leto", "skladba", "avtorji") %>%
  mutate(skladba = str_remove_all(skladba, "[»«]"))

avtorji <- ekipe %>%
  mutate(avtorji = pocisti(avtorji)) %>%
  # "Ime Priimek (gb), Ime2 (a)" -> ena vrstica na osebo
  separate_longer_delim(avtorji, delim = ", ") %>%
  # Zajamemo ime (vse pred oklepajem) in kode vlog (črke v oklepaju)
  mutate(
    ime = str_match(avtorji, "^(.*?)\\s*\\(([gba]+)\\)$")[, 2],
    kode = str_match(avtorji, "^(.*?)\\s*\\(([gba]+)\\)$")[, 3]
  ) %>%
  # "gb" -> c("g", "b") -> dve vrstici
  mutate(koda = str_split(kode, "")) %>%
  unnest(koda) %>%
  mutate(vloga = case_match(koda,
                            "g" ~ "glasba",
                            "b" ~ "besedilo",
                            "a" ~ "aranzma")) %>%
  select(leto, skladba, vloga, ime) %>%
  arrange(leto, vloga, ime)

# Kontrola: vsak zapis mora imeti ime in vlogo
stopifnot(!anyNA(avtorji$ime), !anyNA(avtorji$vloga))

# b1
b1 <- avtorji %>%
  distinct(ime, leto) %>%
  count(ime, sort = TRUE) %>%
  slice_max(n, n = 1)

# b2
b2 <- avtorji %>%
  group_by(leto, skladba, ime) %>%
  summarise(st_vlog = n_distinct(vloga), .groups = "drop") %>%
  filter(st_vlog == 3) %>%
  distinct(leto, skladba)

# b3
b3 <- avtorji %>%
  count(leto, vloga) %>%
  # Skladbe brez aranžerja morajo šteti kot 0, ne manjkati
  complete(leto, vloga, fill = list(n = 0)) %>%
  group_by(vloga) %>%
  summarise(povp_oseb = round(mean(n), 2))
