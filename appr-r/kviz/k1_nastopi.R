# KVIZ-VAJA 1: Nastopi Slovenije
# teme: rvest, pivot, separate, regex, stevila
#
# NAVODILO
# Iz tabele slovenskih udeležencev (stolpci Leto, Izvajalec, Skladba, Jezik,
# Finale, Točke, Polfinale, Točke) sestavi dve urejeni tabeli:
#
# a) nastopi: leto, izvajalec, skladba, faza ("finale"/"polfinale"),
#    uvrstitev (celo število), tocke (celo število).
#    - ena vrstica = en dejanski nastop v eni fazi,
#    - izpusti leta brez nastopa in faze, v katerih Slovenija ni nastopila
#      ("Ni bilo polfinalov", "Brez finala", "Festival odpovedan", ...),
#    - iz imena skladbe odstrani narekovaje »«.
# b) jeziki: leto, jezik – ena vrstica za vsak jezik skladbe.
#
# c) Analiza:
#    c1) Najboljša uvrstitev v finalu in leto(a).
#    c2) Povprečno število točk v polfinalih (zaokroži na 1 decimalko).
#    c3) Delež let z nastopom, v katerih je bila skladba (vsaj delno) v angleščini.
#
# Kontrola (stanje strani 4. 12. 2026):
#   nrow(nastopi) == 40, c1 = 7. mesto (1995, 2001), c2 = 57.7, c3 = 0.452

source("kviz/_skupno.R")

# REŠITEV ---------------------------------------------------------------

udelezenci <- najdi_tabelo(tabele, "Izvajalec", "Polfinale") %>%
  html_table() %>%
  # Dva stolpca se imenujeta "Točke", zato vsa imena nastavimo sami.
  # Ime "faza_kolicina" omogoči pivot_longer z names_sep in ".value".
  set_names("leto", "slika", "izvajalec", "skladba", "jezik",
            "finale_uvrstitev", "finale_tocke",
            "polfinale_uvrstitev", "polfinale_tocke") %>%
  select(-slika) %>%
  filter(izvajalec != "Brez nastopa") %>%
  mutate(
    across(everything(), as.character),
    across(c(izvajalec, skladba, jezik), pocisti),
    skladba = str_remove_all(skladba, "[»«]"),
    leto = as.integer(leto)
  )

nastopi <- udelezenci %>%
  select(-jezik) %>%
  pivot_longer(
    cols = -c(leto, izvajalec, skladba),
    names_to = c("faza", ".value"),
    names_sep = "_"
  ) %>%
  # Uvrstitev je zapisana kot "7." – vse ostalo je opis, da nastopa ni bilo.
  filter(str_detect(uvrstitev, "^\\d+\\.$")) %>%
  mutate(
    uvrstitev = as.integer(parse_number(uvrstitev)),
    tocke = as.integer(tocke)
  ) %>%
  arrange(leto, desc(faza))

jeziki <- udelezenci %>%
  select(leto, jezik) %>%
  separate_longer_delim(jezik, delim = ", ")

# c1
c1 <- nastopi %>%
  filter(faza == "finale") %>%
  slice_min(uvrstitev) %>%
  select(leto, izvajalec, uvrstitev)

# c2
c2 <- nastopi %>%
  filter(faza == "polfinale") %>%
  summarise(povp = round(mean(tocke), 1)) %>%
  pull(povp)

# c3
c3 <- jeziki %>%
  group_by(leto) %>%
  summarise(anglesko = any(jezik == "angleščina")) %>%
  summarise(delez = mean(anglesko)) %>%
  pull(delez)
