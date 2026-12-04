# KVIZ-VAJA 3: Kdo je bil na odru
# teme: rvest, separate, regex
#
# NAVODILO
# Tabela "Na odru" ima stolpce Leto, Izvajalci, Ostali, Št. ljudi na odru, Vir.
# Primer celice Ostali:
#   "Hanna Toša Slak (čelo), Mateja Starič (kitara, backvokali), Rok Ferengja,
#    Blaž Črnivec, Irena Vrčkovnik (backvokali)"
# Vloga v oklepaju velja za VSE osebe od prejšnjega oklepaja naprej
# (Rok Ferengja, Blaž Črnivec in Irena Vrčkovnik so vsi backvokali).
#
# a) Sestavi tabelo oder s stolpci leto, oseba, vloga:
#    - osebe iz stolpca Izvajalci dobijo vlogo "izvajalec"
#      (vsebino oklepajev, npr. pravo ime ali ime skupine, izpusti),
#    - osebe iz stolpca Ostali dobijo vlogo iz oklepaja (ali NA, če je ni),
#    - imena so ločena z ", " ali " in ",
#    - neimenovane osebe ("2 kitarista", "backvokalistka") izpusti:
#      ime se mora začeti z veliko črko.
# b) Analiza:
#    b1) Osebe, ki so bile na odru v največ različnih letih, in število let.
#    b2) Leta, v katerih je bilo na odru več ljudi, kot je v tabeli imenovanih.
#    b3) Vse vloge plesalcev ("plesalci", "plesalka", "plesalci iz Maestra" ...)
#        poenoti v "ples" in preštej osebe po vlogah.
#
# Kontrola (stanje strani 4. 12. 2026):
#   nrow(oder) == 133; b1 = Karin Zemljič, Martina Majerle, Sandra Feketija (4);
#   b2 = 1996, 1998, 2001, 2003; b3: ples = 19

source("kviz/_skupno.R")

# REŠITEV ---------------------------------------------------------------

na_odru <- najdi_tabelo(tabele, "Izvajalci", "Ostali") %>%
  html_table() %>%
  set_names("leto", "izvajalci", "ostali", "st_ljudi", "vir") %>%
  select(-vir) %>%
  mutate(ostali = na_if(ostali, "—"))

locilo_imen <- ",\\s*|\\s+in\\s+"

izvajalci <- na_odru %>%
  transmute(leto,
            oseba = str_remove_all(izvajalci, "\\s*\\([^)]*\\)"),
            vloga = "izvajalec") %>%
  separate_longer_delim(oseba, delim = regex(locilo_imen))

ostali <- na_odru %>%
  filter(!is.na(ostali)) %>%
  # Skupina = imena brez oklepajev + (neobvezen) oklepaj z vlogo.
  # Vejice znotraj oklepaja ("kitara, backvokali") tako ne razbijejo skupine.
  mutate(skupina = str_extract_all(ostali, "[^()]+(\\([^)]*\\))?")) %>%
  unnest(skupina) %>%
  mutate(
    vloga = str_match(skupina, "\\(([^)]*)\\)")[, 2],
    oseba = skupina %>%
      str_remove("\\s*\\(.*\\)$") %>%
      str_remove("^\\s*(,|in)\\s+") %>%
      str_squish()
  ) %>%
  select(leto, oseba, vloga) %>%
  separate_longer_delim(oseba, delim = regex(locilo_imen))

oder <- bind_rows(izvajalci, ostali) %>%
  mutate(oseba = str_squish(oseba)) %>%
  filter(str_detect(oseba, "^[[:upper:]]")) %>%
  arrange(leto, vloga != "izvajalec", oseba)

# b1
b1 <- oder %>%
  distinct(oseba, leto) %>%
  count(oseba) %>%
  slice_max(n, n = 1)

# b2
b2 <- oder %>%
  count(leto, name = "imenovanih") %>%
  inner_join(select(na_odru, leto, st_ljudi), by = "leto") %>%
  filter(st_ljudi > imenovanih)

# b3
b3 <- oder %>%
  mutate(vloga = if_else(str_detect(vloga, "^plesal"), "ples", vloga)) %>%
  count(vloga, sort = TRUE)
