# Vaja 6 – čiščenje podatkov in regularni izrazi
# teme: regex, rvest, stevila, separate, datumi
# Podatki: https://sl.wikipedia.org/wiki/Seznam_ob%C4%8Din_v_Sloveniji
# Navodila nalog so tu le na kratko povzeta; izvirnik je na spletni učilnici.

library(tidyverse)
library(rvest)

# ------------------------------------------------------------------
# 1. Datoteke s končnico .csv v delovnem imeniku
datoteke <- dir()
str_subset(datoteke, "\\.csv$")
list.files(pattern = "\\.csv$")              # isto, brez stringr

# ------------------------------------------------------------------
# 2. Oznake (#hashtag) v besedilu
besedilo <- "Danes je super dan za programiranje v #R! #tidyverse je zakon."
oznake <- str_extract_all(besedilo, "#[[:alnum:]]+")[[1]]   # a) "#R" "#tidyverse"
str_remove(oznake, "^#")                                    # b) "R" "tidyverse"
str_extract_all(besedilo, "(?<=#)[[:alnum:]]+")[[1]]        # c) pogled nazaj
str_match_all(besedilo, "#([[:alnum:]]+)")[[1]][, 2]        # c) zajemna skupina

# ------------------------------------------------------------------
# 3. najdi.datume(x): datumi dd.mm.llll, mm/dd/llll ali llll-mm-dd
#    -> vse v obliki dd.mm.llll; dvomestna leta razumemo kot 20xx
najdi.datume <- function(x) {
  d_m_l <- "(\\d{1,2})\\.(\\d{1,2})\\.(\\d{2,4})"
  m_d_l <- "(\\d{1,2})/(\\d{1,2})/(\\d{2,4})"
  l_m_d <- "(\\d{2,4})-(\\d{1,2})-(\\d{1,2})"
  vsi <- str_extract_all(x, paste(d_m_l, m_d_l, l_m_d, sep = "|")) %>% unlist()
  vsi %>%
    str_replace(paste0("^", m_d_l, "$"), "\\2.\\1.\\3") %>%
    str_replace(paste0("^", l_m_d, "$"), "\\3.\\2.\\1") %>%
    str_replace("\\.(\\d{2})$", ".20\\1")
}

x <- c("Danes je 3.11.2025, včeraj je bil 11/2/25, jutri bo 2025-11-4",
       "v petek bo 2025-11-7")
najdi.datume(x)                         # "3.11.2025" "2.11.2025" "4.11.2025" "7.11.2025"
as.Date(najdi.datume(x), format = "%d.%m.%Y")

# ------------------------------------------------------------------
# Občine z Wikipedije
vir_obcine <- Sys.getenv("OBCINE_VIR", "https://sl.wikipedia.org/wiki/Seznam_ob%C4%8Din_v_Sloveniji")
stran <- read_html(vir_obcine)
# <br> nadomestimo s "; ", da se več vrednosti v celici ne zlepi
# ("Primorska<br>Notranjska" bi sicer postalo "PrimorskaNotranjska").
xml2::xml_add_sibling(html_elements(stran, "br"), "span", "; ")
xml2::xml_remove(html_elements(stran, "br"))

obcine <- stran %>%
  html_element("table.wikitable") %>%
  html_table() %>%
  set_names("obcina", "povrsina", "prebivalci", "gostota", "naselja",
            "ustanovitev", "pokrajina", "regija", "odcepitev")

# 4. Števila: pika = tisočice, vejica = decimalke, "—" ali "/" = NA;
#    pri več letnicah vzamemo zadnjo
slo <- locale(decimal_mark = ",", grouping_mark = ".")
obcine <- obcine %>%
  mutate(
    across(c(povrsina, prebivalci, gostota, naselja),
           \(x) parse_number(as.character(x), locale = slo, na = c("—", "/", ""))),
    ustanovitev = as.integer(str_extract(as.character(ustanovitev), "\\d{4}(?=\\D*$)"))
  )

# 5. Tabela pokrajine: ena vrstica za vsako (občina, pokrajina)
vzorec_pokrajin <- "Primorska|Notranjska|Gorenjska|Dolenjska|Štajerska|Koroška|Prekmurje"
pokrajine <- obcine %>%
  transmute(obcina, pokrajina = str_extract_all(pokrajina, vzorec_pokrajin)) %>%
  unnest(pokrajina) %>%
  distinct()
obcine <- select(obcine, -pokrajina)

# 6. Tabela odcepitve: obcina, odcepitev, leto (ena vrstica na odcepitev)
#    Zapisi so zlepljeni, npr. "Ljutomer (1994)LJ Center"; pred "LJ" in za ")"
#    vstavimo ločilo, razbijemo in iz vsakega dela vzamemo letnico.
odcepitve <- obcine %>%
  select(obcina, ustanovitev, odcepitev) %>%
  mutate(odcepitev = na_if(na_if(str_squish(odcepitev), "—"), "/")) %>%
  filter(!is.na(odcepitev)) %>%
  mutate(odcepitev = odcepitev %>%
           str_replace_all("LJ", ";Ljubljana") %>%
           str_replace_all("\\)", ");")) %>%
  separate_longer_delim(odcepitev, delim = ";") %>%
  mutate(
    leto = as.integer(str_extract(odcepitev, "\\d+")),
    leto = if_else(leto < 100, leto + 1900L, leto),
    leto = coalesce(leto, ustanovitev),
    odcepitev = str_squish(str_remove_all(odcepitev, "\\([^)]*\\)"))
  ) %>%
  filter(odcepitev != "") %>%
  select(obcina, odcepitev, leto)
