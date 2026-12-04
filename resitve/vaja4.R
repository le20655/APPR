# Vaja 4 – razpredelnice, faktorji, urejeni podatki
# teme: osnove, faktorji, dplyr, pivot, csv-excel
# Podatki: podatki/izidi.xlsx (https://kt.ijs.si/~ljupco/lectures/appr/izidi.xlsx)
# Navodila nalog so tu le na kratko povzeta; izvirnik je na spletni učilnici.

library(tidyverse)
library(readxl)

# 1. Površine otokov v km² (vgrajeni vektor islands je v kvadratnih miljah)
otoki <- 1.609344^2 * islands

# 2. Razpredelnica Otoki z urejenostno spremenljivko kategorija
Otoki <- tibble(
  ime_otoka = names(islands),
  kvadratni_kilometri = round(as.numeric(otoki)),
  kvadratne_milje = as.numeric(islands)
) %>%
  mutate(kategorija = cut(kvadratni_kilometri,
                          breaks = c(-Inf, 100, 5000, Inf),
                          labels = c("majhen otok", "velik otok", "celina"),
                          ordered_result = TRUE))
# cut() z ordered_result = TRUE vrne urejeni faktor: majhen otok < velik otok < celina.
# Opomba: po ?islands so površine v TISOČIH kvadratnih milj, zato so "km²" tu
# v resnici tisoči km². Po navodilu jih vseeno primerjamo s 100 in 5000:
# 23 majhnih otokov, 18 velikih in 7 celin.

# 3. Urejeno naraščajoče po kategoriji
Otoki[order(Otoki$kategorija), ]
arrange(Otoki, kategorija)                     # isto z dplyr

# 4. Urejeno padajoče po km²
arrange(Otoki, desc(kvadratni_kilometri))

# 5. Otoki z manj kot 100 kvadratnimi miljami (samo dva stolpca)
Otoki %>%
  filter(kvadratne_milje < 100) %>%
  select(ime_otoka, kvadratne_milje)

# 6. Največja, najmanjša in povprečna površina v km²
summarise(Otoki,
          najvecja = max(kvadratni_kilometri),
          najmanjsa = min(kvadratni_kilometri),
          povprecje = mean(kvadratni_kilometri))

# 7. Delež površine posameznega otoka glede na vse otoke
Otoki <- mutate(Otoki, delez = kvadratni_kilometri / sum(kvadratni_kilometri))

# 8. izidi.xlsx: pacient × terapija -> izid
#    Dimenzijski spremenljivki: pacient, terapija. Merjena: izid.
#    Prazne celice (neznan izid) izpustimo.
izidi <- read_excel("podatki/izidi.xlsx") %>%
  set_names("ime_priimek", "A", "B") %>%
  pivot_longer(c(A, B), names_to = "terapija", values_to = "izid",
               values_drop_na = TRUE)
izidi
# 5 vrstic: Franc Horvat nima izida za terapijo A

# 9. Bistro Mafija: število skodelic po vrsti napitka in letu
kava <- tibble("vrsta_kavnega_napitka" = c("Črna kava", "Kava z mlekom", "Kava s smetano"),
               "leto2018" = c(23100, 18300, 11500),
               "leto2019" = c(3500, 2800, 1600),
               "leto2020" = c(6200, 4900, 3400),
               "leto2021" = c(18700, 14000, 7600),
               "leto2022" = c(21400, 18000, 11100))

# Urejena oblika: ena vrstica = ena meritev (vrsta, leto) -> število skodelic.
# Leto je vrednost, ne ime stolpca, zato ga premaknemo v vrstice.
kava_urejena <- kava %>%
  pivot_longer(-vrsta_kavnega_napitka, names_to = "leto", values_to = "skodelice",
               names_prefix = "leto", names_transform = as.integer)
kava_urejena
