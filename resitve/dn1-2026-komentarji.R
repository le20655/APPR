# DN1 2026/27: glasbeni festivali (s komentarji in alternativami)
# teme: rvest, regex, pivot, separate, datumi

# =============================================================================
# DN1: podatkovne tabele o slovenskih glasbenih festivalih
# Različica s komentarji in alternativnimi potmi.
# Aktivna koda je enaka kot v lenart_erznoznik.R. Alternative so
# zakomentirane (# ALT:) in jih lahko preizkusiš tako, da jih odkomentiraš
# namesto ustreznega dela aktivne kode.
#
# Splošni potek za vsako tabelo:
#   1. preberi stran in vzemi pravo tabelo,
#   2. html_table() -> tibble,
#   3. preimenuj stolpce, počisti besedilo,
#   4. preoblikuj (pivot_longer / separate_longer_delim ...),
#   5. pretvori tipe, uredi vrstice, izberi stolpce.
# =============================================================================

library(tidyverse)   # dplyr, tidyr, stringr, purrr, lubridate
library(rvest)       # read_html, html_element(s), html_table

# Prebere stran in vsak <br> zamenja s presledkom. Brez tega html_table()
# zlepi besedilo: "Saša Einsiedler in<br>Saša Gerdej" -> "...inSaša Gerdej".
preberi <- function(url) {
  stran <- read_html(url)
  xml2::xml_add_sibling(html_elements(stran, "br"), "span", " ")
  xml2::xml_remove(html_elements(stran, "br"))
  stran
}
# ALT: <br> ne obdelaš in "inSaša" ujameš pri deljenju imen z regexom
#      "\\s+in(?=\\p{Lu})". Deluje, dokler <br> ne
#      zlepi česa drugega.
# ALT: zamenjava v surovem HTML-ju (prva različica):
#      html <- gsub("<br\\s*/?>", " ", as.character(read_html(url)))
#      stran <- read_html(html)

# Odstrani sklice "[1]", "[a]" in odvečne presledke.
pocisti <- function(x) x %>% str_remove_all("\\[[^\\]]*\\]") %>% str_squish()
# ALT: sklice odstraniš že v HTML-ju, preden pokličeš html_table():
#      xml2::xml_remove(html_elements(stran, "sup"))


# 1. MELODIJE MORJA IN SONCA --------------------------------------------------
# Cilj: leto, izdaja, prizorisce, skladba, vloga, ime
# Ena vrstica = ena oseba v eni vlogi.

mms_siroka <- preberi("https://sl.wikipedia.org/wiki/Melodije_morja_in_sonca") %>%
  # Prva tabela z razredom wikitable. Zunanja tabela, v katero je zavita,
  # tega razreda nima, zato dobimo pravo.
  html_element("table.wikitable") %>%
  # html_table sam zapolni rowspan ("Avditorij" čez več let) in pretvori
  # številske stolpce: leto in izdaja sta že <int>, prazna izdaja je NA.
  html_table() %>%
  set_names("izdaja", "leto", "skladba", "izvajalec",
            "glasba", "besedilo", "aranzma", "prizorisce")
# ALT: janitor::clean_names() namesto set_names:
#      iz "Prizorišče" naredi prizorisce, iz "Aranžma" aranzma.
#      Potrebuješ paket janitor.
# ALT: tabelo izbereš po vsebini glave (robustno, če se vrstni red tabel spremeni):
#      tabele <- html_elements(stran, "table") %>%
#        keep(~ length(html_elements(.x, "table")) == 0)   # brez zunanjih tabel
#      glave <- map_chr(tabele, ~ html_text2(html_element(.x, "tr")))
#      tabele[[which(str_detect(glave, "Aranžma"))[1]]]

mms <- mms_siroka %>%
  # Leta brez festivala imajo prazno izdajo (NA). Odstranimo jih in jih na
  # koncu dodamo nazaj s complete().
  filter(!is.na(izdaja)) %>%
  # ALT: filter(!str_detect(skladba, "festival"))
  mutate(
    skladba = str_remove_all(skladba, "[»«]"),
    prizorisce = str_remove(prizorisce, ",.*")      # "Titov trg, Koper" -> "Titov trg"
  ) %>%
  # Široko -> dolgo: štirje stolpci postanejo vloga + ime.
  pivot_longer(c(aranzma, besedilo, glasba, izvajalec),
               names_to = "vloga", values_to = "ime") %>%
  # "A, B", "A & B", "A in B" -> vsako ime v svojo vrstico.
  separate_longer_delim(ime, delim = regex(",|&|\\s+in\\s+")) %>%
  # ALT (starejši tidyr): separate_rows(ime, sep = ",|&|\\s+in\\s+")
  mutate(ime = str_trim(ime)) %>%
  # Prazne celice (2024, 2025 brez aranžmaja) so "", ne NA.
  filter(ime != "") %>%
  # Doda leta brez festivala (2008, 2010, 2011, 2020) z NA v ostalih stolpcih.
  complete(leto = min(leto):max(leto)) %>%
  # ALT: bind_rows(mms_siroka %>% filter(is.na(izdaja)) %>% select(leto))
  #      doda točno tista leta, ki so v tabeli označena, da festivala ni bilo.
  # Ciljna tabela je urejena po letu, vlogi, nato abecedno po imenu
  # (privzeti "C" vrstni red, ne .locale = "sl").
  arrange(leto, vloga, ime) %>%
  select(leto, izdaja, prizorisce, skladba, vloga, ime)


# 2. SLOVENSKA POPEVKA --------------------------------------------------------
# Cilj: leto, izdaja, prizorisce, id_nagrade, vrsta_nagrade, skladba,
#       oblika_izvedbe, izvajalec

popevka_osnovna <- preberi("https://sl.wikipedia.org/wiki/Slovenska_popevka") %>%
  # Tabela nima razreda wikitable, je pa prva tabela na strani.
  html_element("table") %>%
  html_table() %>%
  set_names("leto", "izdaja", "skladba", "izvajalec", "vrsta_nagrade", "prizorisce")
# ALT: izbira po glavi, kot zgoraj, z vzorcem "Nagrada".

popevka <- popevka_osnovna %>%
  # Samo vrstice s pravo letnico: odpadejo vmesni naslovi in "1984-1997".
  filter(str_detect(leto, "^\\d{4}$")) %>%
  mutate(
    leto = as.integer(leto),
    # Rimske številke: "XII." -> 12
    izdaja = as.integer(as.roman(str_remove(izdaja, "\\."))),
    # "Studio 1 RTVSLO" ... -> ime iz ciljne tabele
    prizorisce = if_else(str_detect(prizorisce, "Studio"), "Studio 1 TV Slovenija", prizorisce),
    # Od 2016 je v stolpcu Nagrada samo sklic [1]/[2]; po pocisti() ostane "".
    # Sklic pove, da zmagovalca izbere občinstvo.
    vrsta_nagrade = pocisti(vrsta_nagrade),
    vrsta_nagrade = if_else(vrsta_nagrade == "", "občinstva", vrsta_nagrade),
    # ALT: str_replace(vrsta_nagrade, "^\\[\\d+\\]$", "občinstva")
    vrsta_nagrade = str_replace(vrsta_nagrade, "med\\.", "mednarodne"),
    # Prva tri leta (do 1964) sta pesem izvajala dva izvajalca izmenično.
    # To je predpostavka, ki se ujema s ciljno tabelo; Wikipedija tega ne pove.
    oblika_izvedbe = case_when(
      leto <= 1964 ~ "alternacija",
      str_detect(izvajalec, "&") ~ "skupaj",
      .default = "samostojno"          # isto kot TRUE ~ "samostojno"
    )
  ) %>%
  # "žirije & občinstva" -> dve vrstici
  separate_longer_delim(vrsta_nagrade, "&") %>%
  # POZOR: str_trim mora biti PRED arrange, sicer " občinstva" (presledek
  # spredaj) pride pred "mednarodne žirije" in id_nagrade sta zamenjana.
  mutate(vrsta_nagrade = paste("nagrada", str_trim(vrsta_nagrade))) %>%
  arrange(leto, vrsta_nagrade, skladba) %>%
  # Nova številka vsakič, ko se spremeni (leto, vrsta_nagrade, skladba).
  mutate(id_nagrade = consecutive_id(leto, vrsta_nagrade, skladba)) %>%
  # ALT: id_nagrade = match(paste(leto, vrsta_nagrade, skladba),
  #                         unique(paste(leto, vrsta_nagrade, skladba)))
  # Izvajalce razdelimo šele po id_nagrade, da ima vsaka nagrada en id.
  separate_longer_delim(izvajalec, "&") %>%
  # "Beti Jurkovič (1. verzija)" -> "Beti Jurkovič"
  mutate(izvajalec = str_trim(str_remove(izvajalec, "\\(.*\\)"))) %>%
  # Leta brez festivala (1984–1997, 2015, 2020) kot vrstice z NA.
  complete(leto = min(leto):max(leto)) %>%
  arrange(leto, id_nagrade, izvajalec) %>%
  select(leto, izdaja, prizorisce, id_nagrade, vrsta_nagrade,
         skladba, oblika_izvedbe, izvajalec)


# 3. EMA ----------------------------------------------------------------------
# Tabele po obdobjih so "obrnjene": v vrsticah lastnosti (Datum, Voditelj ...),
# v stolpcih leta.

ema_tabele <- preberi("https://sl.wikipedia.org/wiki/EMA") %>%
  html_elements("table.wikitable") %>%
  html_table()

ema_osnovna <- bind_rows(ema_tabele[2:8]) %>%
  # bind_rows zlepi tabele z različnimi stolpci (leti); manjkajoče je NA.
  rename(podatek = Leto) %>%
  # Leta iz imen stolpcev -> stolpec leto. values_drop_na vrže NA,
  # ki jih je dodal bind_rows.
  pivot_longer(-podatek, names_to = "leto", values_to = "vrednost",
               values_drop_na = TRUE) %>%
  mutate(leto = as.integer(leto), vrednost = pocisti(vrednost)) %>%
  # Rowspan podvoji celice (npr. 1998 dvakrat "Regina »Glas gora«").
  distinct() %>%
  # arrange je stabilen: znotraj leta ostane vrstni red iz tabele
  # (pomembno pri dveh tretjeuvrščenih 2001 in 2009).
  arrange(leto)
# ALT: tabele izbereš po tem, ali so imena stolpcev letnice, namesto [2:8]:
#      ema_tabele %>%
#        keep(~ all(str_detect(names(.x)[-1], "^\\d{4}$"))) %>%
#        map(~ .x %>% rename(podatek = 1) %>%
#              pivot_longer(-podatek, names_to = "leto", values_to = "vrednost")) %>%
#        list_rbind()
# ALT: za vsako tabelo pivot_longer in nato pivot_wider(names_from = podatek)
#      -> ena vrstica na leto, lastnosti kot stolpci (clean_names za imena).

# skladbe ---------------------------------------------------------------------
# Cilj: leto, uvrstitev, skladba, skladba_anglesko, izvajalec

# Angleški naslov je samo v prvi tabeli: »Še tisoč let« (»For a Thousand Years«)
anglesko <- ema_tabele[[1]] %>%
  transmute(
    leto = as.integer(str_extract(Leto, "\\d{4}")),      # "VI. 1999" -> 1999
    uvrstitev = 1L,
    # [, 2] = prva zajeta skupina; brez angleškega naslova je NA
    skladba_anglesko = str_match(Pesem, "\\(»(.*)«\\)")[, 2]
  )
# ALT: str_extract(Pesem, "\\(»(.*)«\\)", group = 1)   (stringr >= 1.5)

ema_skladbe <- ema_osnovna %>%
  filter(podatek %in% c("Zmagovalna pesem", "Drugouvrščeni", "Tretjeuvrščeni")) %>%
  mutate(uvrstitev = case_match(podatek,
                                "Zmagovalna pesem" ~ 1L,
                                "Drugouvrščeni" ~ 2L,
                                "Tretjeuvrščeni" ~ 3L)) %>%
  # ALT: case_when(podatek == "Zmagovalna pesem" ~ 1L, ...)
  # "Izvajalec »Skladba«" -> razdeli pri »
  separate_wider_delim(vrednost, delim = "»", names = c("izvajalec", "skladba")) %>%
  # ALT (regex): izvajalec = str_extract(vrednost, "^[^»]+"),
  #              skladba   = str_match(vrednost, "»([^«]+)")[, 2]
  # 1996 manjka zaključni «, zato samo str_remove, ne iskanje med » in «.
  mutate(skladba = str_trim(str_remove(skladba, "«")),
         izvajalec = str_trim(izvajalec)) %>%
  left_join(anglesko, by = c("leto", "uvrstitev")) %>%
  arrange(leto, uvrstitev) %>%
  select(leto, uvrstitev, skladba, skladba_anglesko, izvajalec)

# voditelji -------------------------------------------------------------------
# Cilj: leto, skupno_stevilo_pesmi, prizorisce, datum, faza, zaporedje_vecera,
#       voditelj. Ena vrstica = en voditelj na enem večeru.

# Večeri iz besedila datuma, npr. "11., 18. in 25. 1. ter 1. in 15. 2. 2004"
datumi <- ema_osnovna %>%
  filter(podatek == "Datum") %>%
  mutate(datum = str_remove(vrednost, "\\d{4}")) %>%      # letnico že imamo
  # -> "11.", "18.", "25. 1.", "1.", "15. 2."
  separate_longer_delim(datum, regex(",|\\s+in\\s+|\\s+ter\\s+")) %>%
  mutate(
    dan = as.integer(str_match(datum, "(\\d+)\\.")[, 2]),            # prvo število
    mesec = as.integer(str_match(datum, "\\d+\\.\\s*(\\d+)")[, 2])   # drugo ali NA
  ) %>%
  group_by(leto) %>%
  # Dan brez meseca dobi mesec od naslednjega dneva ("11." <- "25. 1.").
  fill(mesec, .direction = "up") %>%
  mutate(
    datum = make_date(leto, mesec, dan),
    # ALT: dmy(paste(dan, mesec, leto))
    zaporedje_vecera = row_number(),
    faza = if_else(zaporedje_vecera == n(), "finale", "predizbor")   # zadnji = finale
  ) %>%
  ungroup() %>%
  select(leto, datum, zaporedje_vecera, faza)

# Kosi voditeljev: imena + za katere večere veljajo.
voditelji <- ema_osnovna %>%
  # "Voditelj", "Voditelji", "Voditelji (predizbor)", "Voditelji (finalni izbor)"
  filter(str_detect(podatek, "Voditelj")) %>%
  # 2001: "... (+ Mojca Mavec – telefonsko glasovanje)" je dodatno ime v finalu
  #   -> " in Mojca Mavec (finalni izbor)"
  mutate(vrednost = str_replace(vrednost, "\\(\\+\\s*(.+?)\\s*–.*\\)", " in \\1 (finalni izbor)")) %>%
  # Razreži za zaklepajem, ki mu sledi velika črka (2004):
  # "A in B (predizbori in finalni izbor) C (finalni izbor)" -> 2 kosa
  separate_longer_delim(vrednost, regex("(?<=\\))\\s*(?=\\p{Lu})")) %>%
  # ALT: kos = str_extract_all(vrednost, "[^()]+(\\([^)]*\\))?") in unnest(kos)
  mutate(
    # Oznaka vrstice + vrednost: tako "(predizbor)" iz oznake velja tudi,
    # kadar v vrednosti ni oklepaja (2009, 2010).
    besedilo = paste(podatek, vrednost),
    # Vrstni red pogojev je pomemben: case_when vzame prvega, ki drži.
    velja_za = case_when(
      str_detect(vrednost, "\\(\\d\\.\\)") ~ str_extract(vrednost, "\\d"),  # "(1.)" -> "1"
      str_detect(besedilo, "predizbori in finalni") ~ "vsi",
      str_detect(besedilo, "finalni") ~ "finale",
      str_detect(besedilo, "predizbor") ~ "predizbor",
      .default = "vsi"                                       # brez oznake
    )
  ) %>%
  select(leto, vrednost, velja_za)
# ALT (prva različica): kos brez oznake ne dobi "vsi", ampak večere, ki jih
#      noben drug kos ne pokrije. Takrat posebna zamenjava za 2001 ni potrebna:
#      group_by(leto, zaporedje_vecera) %>%
#        mutate(velja = coalesce(velja, !any(velja, na.rm = TRUE)))

ema_voditelji <- ema_osnovna %>%
  # Podatki, ki so za leto le enkrat -> ena vrstica na leto.
  filter(podatek %in% c("Prizorišče", "Št. pesmi", "Št. vseh pesmi")) %>%
  mutate(podatek = if_else(podatek == "Prizorišče", "prizorisce", "skupno_stevilo_pesmi")) %>%
  pivot_wider(names_from = podatek, values_from = vrednost) %>%
  mutate(
    skupno_stevilo_pesmi = as.integer(str_extract(skupno_stevilo_pesmi, "^\\d+")),
    prizorisce = if_else(str_detect(prizorisce, "[Ss]tudio"), "Studio 1 TV Slovenija", prizorisce)
  ) %>%
  left_join(datumi, by = "leto") %>%
  # Vsak kos z vsakim večerom istega leta, nato obdržimo veljavne pare.
  inner_join(voditelji, by = "leto", relationship = "many-to-many") %>%
  filter(velja_za == "vsi" | velja_za == faza | velja_za == zaporedje_vecera) %>%
  mutate(voditelj = str_remove_all(vrednost, "\\(.*?\\)")) %>%       # brez oklepajev
  # Zadnji del regexa ujame "inSaša", če <br> ne bi bil zamenjan.
  separate_longer_delim(voditelj, regex(",|\\s+in\\s+|\\s+in(?=\\p{Lu})")) %>%
  mutate(voditelj = str_trim(voditelj)) %>%
  filter(voditelj != "") %>%
  distinct() %>%
  arrange(leto, zaporedje_vecera, voditelj) %>%
  select(leto, skupno_stevilo_pesmi, prizorisce, datum, faza, zaporedje_vecera, voditelj)


# 4. SLOVENSKA POLKA IN VALČEK ------------------------------------------------
# Cilj: leto, izdaja, zvrst, skladba, izvajalec

pv <- preberi("https://sl.wikipedia.org/wiki/Slovenska_polka_in_val%C4%8Dek") %>%
  html_element("table.wikitable") %>%
  # Glava ima colspan ("Zmagovalna polka" čez 2 stolpca), zato brez glave,
  # prvo vrstico odstranimo in imena damo sami.
  html_table(header = FALSE) %>%
  slice(-1) %>%
  set_names("izdaja", "leto", "polka_izvajalec", "polka_skladba",
            "valcek_izvajalec", "valcek_skladba") %>%
  # ALT: html_table() %>% janitor::clean_names() da imena
  #      zmagovalna_polka, zmagovalna_polka_2, zmagovalni_valcek, ...
  mutate(
    izdaja = as.integer(str_remove(izdaja, "\\.")),     # "18." -> 18
    leto = as.integer(str_extract(leto, "\\d{4}$"))     # "2013/2014" -> 2014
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
# ALT: brez polke/valcki, z enim pivot_longer (imena "zvrst_kaj"):
#      pv %>% pivot_longer(-c(izdaja, leto),
#                          names_to = c("zvrst", ".value"), names_sep = "_")
