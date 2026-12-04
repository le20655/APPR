# KVIZ-VAJA 6: Gledanost prenosov
# teme: rvest, pivot, stevila, dplyr
#
# NAVODILO
# Dve tabeli (2004–2007 in 2008–) imata DVOVRSTIČNO glavo:
#   1. vrstica: oddaja ("Polfinale", "1. polfinale", "Finale",
#               "Med slovenskim nastopom v finalu (...)")
#   2. vrstica: kazalnik ("Št. gledalcev", "Gledanost", "Delež")
# Števila so v slovenskem zapisu: "377.900" (pika = tisočice), "20,8 %".
#
# a) Sestavi eno tabelo gledanost s stolpci leto, oddaja, kazalnik, vrednost:
#    - oddaja: "polfinale", "1. polfinale", "2. polfinale", "finale", "nastop"
#    - kazalnik: "st_gledalcev", "gledanost", "delez"
#    - vrednost je število; odstotke zapiši kot delež (20,8 % -> 0.208),
#    - prazne celice izpusti, stolpec Vir zavrzi.
# b) Analiza:
#    b1) Leto z največ gledalci finala.
#    b2) Povprečni delež gledalcev med slovenskim nastopom (3 decimalke).
#    b3) V katerih letih je imel 2. polfinale več gledalcev kot 1. polfinale?
#
# Kontrola (stanje strani 4. 12. 2026):
#   nrow(gledanost) == 179; b1 = 2011 (452000); b2 = 0.614;
#   b3 = 2012, 2014, 2015, 2016, 2018

source("kviz/_skupno.R")

# REŠITEV ---------------------------------------------------------------

# Obe tabeli imata v glavi "Št. gledalcev" – vzamemo vse take tabele.
tabele_gledanost <- keep(tabele, \(t) str_detect(html_text2(t), "Št. gledalcev"))

uredi_gledanost <- function(tabela) {
  surovo <- html_table(tabela, header = FALSE)
  # Imena stolpcev sestavimo iz prvih dveh vrstic: "oddaja|kazalnik"
  imena <- paste(pocisti(unlist(surovo[1, ])), pocisti(unlist(surovo[2, ])), sep = "|")
  imena[1] <- "leto"
  surovo %>%
    slice(-(1:2)) %>%
    set_names(imena) %>%
    select(-starts_with("Vir")) %>%
    pivot_longer(-leto, names_to = c("oddaja", "kazalnik"), names_sep = "\\|",
                 values_to = "vrednost") %>%
    mutate(vrednost = pocisti(vrednost)) %>%
    filter(vrednost != "")
}

gledanost <- map(tabele_gledanost, uredi_gledanost) %>%
  list_rbind() %>%
  mutate(
    leto = as.integer(leto),
    oddaja = oddaja %>%
      str_to_lower() %>%
      str_replace("^med slovenskim nastopom.*", "nastop"),
    kazalnik = case_match(kazalnik,
                          "Št. gledalcev" ~ "st_gledalcev",
                          "Gledanost" ~ "gledanost",
                          "Delež" ~ "delez"),
    odstotek = str_detect(vrednost, "%"),
    vrednost = parse_number(vrednost,
                            locale = locale(decimal_mark = ",", grouping_mark = ".")),
    vrednost = if_else(odstotek, vrednost / 100, vrednost)
  ) %>%
  select(-odstotek)

stopifnot(!anyNA(gledanost$kazalnik), !anyNA(gledanost$vrednost))

# b1
b1 <- gledanost %>%
  filter(oddaja == "finale", kazalnik == "st_gledalcev") %>%
  slice_max(vrednost, n = 1)

# b2
b2 <- gledanost %>%
  filter(oddaja == "nastop", kazalnik == "delez") %>%
  summarise(povp = round(mean(vrednost), 3)) %>%
  pull(povp)

# b3
b3 <- gledanost %>%
  filter(kazalnik == "st_gledalcev", oddaja %in% c("1. polfinale", "2. polfinale")) %>%
  pivot_wider(names_from = oddaja, values_from = vrednost) %>%
  filter(`2. polfinale` > `1. polfinale`) %>%
  pull(leto)
