# Skupna koda za vaje za kviz (stran "Slovenija na Pesmi Evrovizije")
# teme: rvest, funkcije

library(tidyverse)
library(rvest)

# Ob kvizu bereš neposredno s spleta. Za delo brez povezave nastavi
# VIR na lokalno shranjeno stran (Ctrl+S v brskalniku).
VIR <- Sys.getenv("EVROVIZIJA_VIR",
                  "https://sl.wikipedia.org/wiki/Slovenija_na_Pesmi_Evrovizije")

stran <- read_html(VIR)

# html_table() zlepi besedilo pred in za <br> brez presledka
# ("Quartissimo in<br>Martina Majerle" -> "Quartissimo inMartina Majerle").
# Pred branjem tabel vsak <br> zamenjamo s presledkom. Če <br> loči
# elemente seznama, namesto " " raje vstavi ločilo, npr. "; ".
xml2::xml_add_sibling(html_elements(stran, "br"), "span", " ")
xml2::xml_remove(html_elements(stran, "br"))

tabele <- html_elements(stran, "table.wikitable")

# Tabelo izberemo po vsebini glave, ne po zaporedni številki:
# zaporedje tabel na Wikipediji se lahko spremeni.
# najdi_tabelo(tabele, "Izvajalec", "Polfinale")  – glava vsebuje oba niza
# najdi_tabelo(tabele, glava = "Leto Finale Polfinale") – glava je natanko to
najdi_tabelo <- function(tabele, ..., glava = NULL) {
  vzorci <- c(...)
  glave <- map_chr(tabele, ~ str_squish(html_text2(html_element(.x, "tr"))))
  ok <- if (is.null(glava)) {
    map_lgl(glave, \(g) all(str_detect(g, fixed(vzorci))))
  } else {
    glave == glava
  }
  stopifnot("Tabela ni enolično določena" = sum(ok) == 1)
  tabele[[which(ok)]]
}

# Odstrani sklice na vire, npr. "[12]", "[a]", in odvečne presledke.
pocisti <- function(x) x %>% str_remove_all("\\[[^\\]]*\\]") %>% str_squish()
