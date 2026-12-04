# Zapiski za kviz: spletni podatki → urejene tabele

teme: rvest, regex, pivot, separate, datumi, stevila, csv-excel, primerjava

Kviz: ena naloga, 60 minut, podobna DN1 (iz strani na Wikipediji sestavi tabele,
poimenovane in oblikovane kot v podani `.RData`). Ti zapiski so povzetek vzorcev,
ki se v takih nalogah ponavljajo. Vsak vzorec je preizkušen v `kviz/k1`–`k6`.

## 1. Potek v 60 minutah

1. **(5 min) Poglej ciljne tabele.** `load("tabele.RData")`, nato za vsako `glimpse()`.
   Zapiši si: imena stolpcev, **tipe** (`int` ali `dbl`, `Date`, `chr`), vrstni red stolpcev, ali so `NA`.
2. **(5 min) Poglej stran.** Kateri del tabele je „širok“ (več stolpcev iste vrste → `pivot_longer`)?
   Kje je več vrednosti v eni celici (→ `separate_longer_delim`)? Kje so `rowspan`/`colspan`?
3. **(35 min) Koda tabela po tabela**, vsaka v svoji verigi `%>%`. Po vsakem koraku `print()`.
4. **(10 min) Primerjaj s ciljno tabelo** (razdelek 8) in popravi razlike.
5. **(5 min)** Zaženi celotno datoteko od začetka v **novi seji** (Ctrl+Shift+F10) in oddaj.

Če se zatakneš pri eni podrobnosti (npr. eno čudno ime), jo popravi ročno z
`case_match()`/`if_else()` in pojdi naprej. Delujoča tabela z eno ročno izjemo je
vredna več kot elegantna koda, ki ne steče.

## 2. Branje strani

```r
library(tidyverse)
library(rvest)

stran  <- read_html("https://sl.wikipedia.org/wiki/...")
tabele <- html_elements(stran, "table.wikitable")   # vse tabele z razredom wikitable
t      <- html_table(tabele[[1]])                    # ena tabela → tibble
```

| Težava | Rešitev |
|---|---|
| Ne veš, katera tabela je prava | izberi po glavi: `keep(tabele, \(t) str_detect(html_text2(t), "Izvajalec"))` |
| Dva stolpca z istim imenom (`Točke`, `Točke`) | takoj `set_names("leto", ..., "finale_tocke", "polfinale_tocke")` |
| Dvovrstična glava | `html_table(header = FALSE)`, imena sestavi iz vrstic 1 in 2 s `paste(..., sep = "|")`, nato `slice(-(1:2))` |
| `<br>` v celici zlepi besedilo (`"Ana<br>Bor"` → `"AnaBor"`) | pred `html_table()`: `xml2::xml_add_sibling(html_elements(stran, "br"), "span", "; ")` in `xml2::xml_remove(html_elements(stran, "br"))` |
| `rowspan`: celica se podvoji v več vrstic | po `pivot_longer` dodaj `distinct()` |
| Podatki niso v tabeli, ampak v seznamu | `html_elements(stran, "div.mw-parser-output > ul li") %>% html_text2()` |
| Potrebuješ povezavo (href) | `html_elements(t, "a") %>% html_attr("href")` |
| Decimalna vejica | `html_table(dec = ",")` ali kasneje `parse_number(..., locale = locale(decimal_mark = ",", grouping_mark = "."))` |

Element v CSS: `tag.razred`, `tag#id`, `starš otrok` (potomec), `starš > otrok` (neposredni otrok).
Brskalnik: desni klik → *Inspect* pokaže, v katerem elementu so podatki.

## 3. Čiščenje nizov (stringr)

```r
pocisti <- function(x) x %>% str_remove_all("\\[[^\\]]*\\]") %>% str_squish()  # [12], [a]
str_remove_all(skladba, "[»«\"„“]")              # narekovaji
str_replace_all(x, "\\s*[–−-]\\s*", " - ")      # trije različni pomišljaji!
na_if(x, "—")                                   # "—" → NA
parse_number("440.500[d]", locale = locale(grouping_mark = "."))  # 440500
as.integer(str_extract(x, "\\d{4}"))            # prva letnica v nizu
str_to_title("JANEZ NOVAK")                     # "Janez Novak"
```

- `str_detect` (TRUE/FALSE) · `str_subset` (nizi z ujemanjem) · `str_count`
- `str_extract` (prvo ujemanje) · `str_extract_all` (seznam vseh)
- `str_match(x, vzorec)[, 2]` → **zajeta skupina** (1. stolpec je celo ujemanje)
- `str_replace_all(x, "(\\w+) (\\w+)", "\\2 \\1")` → zamenjava s skupinami
- `str_split_1(niz, ", ")` (en niz → vektor) · `str_split(vektor, ", ")` (seznam)

## 4. Preoblikovanje (tidyr)

**Široko → dolgo** (stolpci Izvajalec/Glasba/Besedilo → `vloga`, `ime`):

```r
pivot_longer(t, cols = c(izvajalec, glasba, besedilo, aranzma),
             names_to = "vloga", values_to = "ime", values_drop_na = TRUE)
```

**Več vrednosti v imenu stolpca** (`finale_uvrstitev`, `finale_tocke`, ...):

```r
pivot_longer(t, -leto, names_to = c("faza", ".value"), names_sep = "_")
# rezultat: leto, faza, uvrstitev, tocke
```

**Več vrednosti v celici** (`"Ana, Bor in Cene"` → 3 vrstice):

```r
separate_longer_delim(t, ime, delim = regex(",\\s*|\\s+in\\s+"))
```

**Kode vlog** (`"Ana (gb)"` → vrstica za glasbo in vrstica za besedilo):

```r
mutate(ime = str_match(x, "^(.*?) \\(([gba]+)\\)$")[, 2],
       koda = str_split(str_match(x, "^(.*?) \\(([gba]+)\\)$")[, 3], "")) %>%
  unnest(koda) %>%
  mutate(vloga = case_match(koda, "g" ~ "glasba", "b" ~ "besedilo", "a" ~ "aranzma"))
```

**Intervali let** (`"1996–1998"` → 1996, 1997, 1998):

```r
mutate(leta = map(zapis, \(z) { m <- as.integer(str_split_1(z, "[–-]")); seq(m[1], m[length(m)]) })) %>%
  unnest(leta)
```

Drugo: `fill(stolpec)` (dopolni prazne navzdol, npr. letnica samo v prvi vrstici) ·
`complete(leto, vloga, fill = list(n = 0))` · `separate_wider_delim(x, " - ", names = c("a", "b"))` ·
`bind_rows()` / `map(...) %>% list_rbind()` (zlepi seznam tabel) · `distinct()` · `arrange()` · `relocate()`.

## 5. Regularni izrazi – kar se v R-ju najpogosteje zalomi

- V nizu R je `\` treba podvojiti: regex `\d+` napišeš kot `"\\d+"`, piko kot `"\\."`, oklepaj kot `"\\("`.
- `.*` je požrešen, `.*?` je len: `"^(.+?) - »(.+)«"` vzame **najkrajše** ime pred pomišljajem.
- `[^)]*` = „vse do zaklepaja“ – boljše od `.*` znotraj oklepajev.
- Razdeli po vejicah, ki **niso** v oklepaju: `str_split(x, ",\\s*(?![^()]*\\))")`.
- Skupina, ki vzame celo „vlogo za več oseb“: `str_extract_all(x, "[^()]+(\\([^)]*\\))?")`.
- Šumniki: `[A-Ža-ž]` **ne** zajame vseh črk. Uporabi `[[:alpha:]]`, `\\p{L}` ali `[[:upper:]]`.
- `regex("vzorec", ignore_case = TRUE)` · `fixed("a.b")` (brez posebnih znakov).
- Preverjaj sproti s `str_view(x, vzorec)` ali z regex kalkulatorjem na tej strani.

## 6. Števila, datumi, tipi

```r
as.integer(leto)                                    # ciljne tabele imajo pogosto <int>!
parse_date("8. februar 1993", "%d. %B %Y", locale = locale("sl"))   # slovenski meseci
lubridate::dmy("8. 2. 1993")                        # številčni zapis
as.Date(8458)                                       # število dni od 1970-01-01 → "1993-02-27"
factor(spol, levels = c("moški", "ženske"))
```

## 7. CSV in Excel

```r
read_csv("x.csv", na = "-", locale = locale(encoding = "Windows-1250"))
read_csv2("x.csv")                        # ločilo ; in decimalna vejica
readxl::read_xlsx("x.xlsx", skip = 4, n_max = 13, col_names = FALSE)
readxl::read_xlsx("x.xlsx", range = "B3:H20")
```

## 8. Primerjava s ciljno tabelo (podano `tabele.RData`)

```r
cilj <- new.env(); load("tabele.RData", envir = cilj)   # ne povozi svojih spremenljivk!

primerjaj <- function(moja, ciljna) {
  cat("Stolpci:", identical(names(moja), names(ciljna)), "\n")
  cat("Tipi:   ", identical(map_chr(moja, class), map_chr(ciljna, class)), "\n")
  cat("Vrstice:", nrow(moja), "vs", nrow(ciljna), "\n")
  list(manjka = anti_join(ciljna, moja, by = names(ciljna)),
       odvec  = anti_join(moja, ciljna, by = names(ciljna)))
}
primerjaj(mms, cilj$mms)
```

`anti_join` pokaže točno tiste vrstice, ki se razlikujejo: pogosto gre za presledek,
drugačen pomišljaj ali opombo `[1]`. Pozor: pri DN1 tabel iz `tabele.RData` ne smeš
uporabiti za sestavljanje, samo za preverjanje.

## 9. Pogoste napake

- `leto` je `dbl`, cilj pa `int` → `as.integer()`.
- Ostanejo narekovaji `»«` ali sklic `[1]` v imenu.
- `filter(x != "")` ne odstrani `NA` (ker je `NA != ""` enako `NA`); za oboje: `filter(!is.na(x), x != "")`.
- `rowspan` podvoji vrstice → `distinct()`.
- `html_table()` brez `header = FALSE` pri dvovrstični glavi izgubi drugo vrstico glave.
- Predolga veriga brez vmesnega izpisa: razbij jo in preveri vsak korak.
