# KVIZ-VAJA 5: Komentatorji, podeljevalci točk in vodje delegacije
# teme: rvest, separate, funkcije, intervali
#
# NAVODILO
# Tri tabele imajo stolpca Leto in Komentatorji / Podeljevalci / Vodja.
# Leto je zapisano kot "1988", "1961–1984" (interval) ali "1993, 1995" (naštevanje),
# oseb je lahko več ("Andrej Hofer, Lea Sirk (slednja le v finalu)").
#
# a) Napiši funkcijo razsiri_leta(niz), ki zapis let pretvori v celoštevilski
#    vektor vseh let, npr. "1993, 1996–1998" -> c(1993, 1996, 1997, 1998).
# b) Sestavi tabelo tv_osebe s stolpci leto, oseba, vloga
#    ("komentator", "podeljevalec", "vodja delegacije") – ena vrstica na osebo,
#    leto in vlogo. Opombe v oklepajih izpusti.
# c) Analiza:
#    c1) Kdo je bil komentator največ let in koliko?
#    c2) Osebe, ki so imele vsaj dve različni vlogi.
#
# Kontrola (stanje strani 4. 12. 2026):
#   razsiri_leta("1993, 1996–1998") == c(1993, 1996, 1997, 1998);
#   nrow(tv_osebe) == 110; c1 = Tomaž Terček (24);
#   c2 = Andrea F, Lea Sirk, Miša Molk, Mojca Mavec

source("kviz/_skupno.R")

# REŠITEV ---------------------------------------------------------------

razsiri_leta <- function(niz) {
  deli <- str_split_1(niz, ",\\s*")
  meje <- str_split(deli, "\\s*[–-]\\s*")
  map(meje, \(m) seq(as.integer(m[1]), as.integer(m[length(m)]))) %>%
    unlist() %>%
    as.integer()
}

preberi_osebe <- function(stolpec, vloga) {
  najdi_tabelo(tabele, glava = paste("Leto", stolpec)) %>%
    html_table() %>%
    set_names("leto_zapis", "oseba") %>%
    mutate(
      leto_zapis = pocisti(leto_zapis),
      leto = map(leto_zapis, razsiri_leta),
      oseba = oseba %>% pocisti() %>% str_remove_all("\\s*\\([^)]*\\)"),
      vloga = vloga
    ) %>%
    unnest(leto) %>%
    separate_longer_delim(oseba, delim = regex(",\\s*|\\s+in\\s+")) %>%
    select(leto, oseba, vloga)
}

tv_osebe <- bind_rows(
  preberi_osebe("Komentatorji", "komentator"),
  preberi_osebe("Podeljevalci", "podeljevalec"),
  preberi_osebe("Vodja", "vodja delegacije")
) %>%
  arrange(leto, vloga)

# c1
c1 <- tv_osebe %>%
  filter(vloga == "komentator") %>%
  count(oseba, sort = TRUE) %>%
  slice_max(n, n = 1)

# c2
c2 <- tv_osebe %>%
  group_by(oseba) %>%
  summarise(vloge = n_distinct(vloga)) %>%
  filter(vloge >= 2)
