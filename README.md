# APPR – rešitve, vaje za kviz in zapiski

Lastne rešitve in zapiski pri predmetu *Analiza podatkov s programom R* (FMF, 2026/27)
ter statična stran z iskanjem po funkcijah R in regex kalkulatorjem.

Repozitorij **ne** vsebuje gradiv profesorjev (prosojnic, zvezkov, navodil izpitov)
niti podatkov s spletne učilnice. Te najdeš na
[spletni učilnici](https://ucilnica.fmf.uni-lj.si/course/view.php?id=52).

## Vsebina

| Mapa | Kaj |
|---|---|
| `zapiski/` | Zapiski za kviz: od strani na Wikipediji do urejenih tabel |
| `kviz/` | 6 vaj v slogu DN1 (stran *Slovenija na Pesmi Evrovizije*) z navodili, rešitvami in kontrolnimi rezultati |
| `resitve/` | Rešitve vaj 0–6, 9, 10, izpitov 2024–2025 (3 roki) in DN2 2024/25 |
| `tools/` | Generator strani (`build_site.py`) in predloga (`predloga.html`) |
| `podatki/` | Lokalni podatki (ni v gitu, glej spodaj) |

## Zagon rešitev

Vse skripte zaganjaj iz korena repozitorija (RStudio: *Session → Set Working Directory → To Project*).

```r
install.packages(c("tidyverse", "rvest", "nlme"))
source("kviz/k1_nastopi.R")   # bere neposredno z Wikipedije
```

- Podatke s spletne učilnice shrani v mapo `podatki/`:
  `tabele_vaje9.RData` (vaja 9), `tabele_predsedniki.RData` (`tabele.RData` za izpite in DN2),
  `imena-moski.csv`, `imena-zenske.csv`, `izidi.xlsx`, `05I2004S_20221025-231704.xlsx`.
- Vaje za kviz za delo brez povezave: shrani stran (Ctrl+S) in nastavi
  `Sys.setenv(EVROVIZIJA_VIR = "pot/do/strani.html")`.
- Kontrolni rezultati veljajo za stanje strani 4. 12. 2026. Če se Wikipedija spremeni,
  se lahko števila malo razlikujejo.

## Stran

Stran zgradi GitHub Actions ob vsakem pushu na `main` (`.github/workflows/pages.yml`).
Enkrat nastavi: *Settings → Pages → Build and deployment → Source: GitHub Actions*.

Lokalno:

```bash
pip install markdown
python tools/build_site.py      # ustvari site/index.html
```

### Iskanje
- **Po funkcijah R:** vpiši npr. `pivot_longer` in dobiš vse vrstice, kjer je uporabljena, z okolico.
  Klik na funkcijo v kodi naredi isto. Kazalo vseh funkcij je levo spodaj.
- **Po temah:** vsaka datoteka ima v 2. vrstici `# teme: rvest, regex, ...`; teme so filtri.
- **Besedilo:** išče po navodilih in kodi, šumniki niso obvezni.
- Pri vajah za kviz je rešitev skrita, dokler je ne odpreš.
- Bližnjici: `/` skoči v iskalnik, `Esc` ga počisti. Gumb Nazaj v brskalniku deluje.
- Svetla/temna tema (gumb desno zgoraj); privzeto sledi nastavitvi sistema.

### Regex kalkulator
Teče samo v brskalniku (JavaScript), brez AI in brez pošiljanja podatkov.
Vzorec vpišeš kot v R-ju (`"\\d+"`), podpira `[:alpha:]` ... in zamenjave `\\1`
ter prikaže rezultat za `str_detect`, `str_extract(_all)`, `str_match`,
`str_replace_all`, `str_split` ... skupaj s kodo R za kopiranje.

### Dodajanje nove rešitve
1. Dodaj `.R` datoteko v `resitve/` ali `kviz/`. 1. vrstica je naslov (`# Vaja 11 – ...`),
   2. vrstica teme (`# teme: dplyr, ggplot2`).
2. Pri nalogah z navodilom loči navodilo in rešitev z vrstico `# REŠITEV ----`.
3. Commit in push: stran se posodobi sama.
