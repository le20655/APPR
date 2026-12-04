# DN2 2024/25: Analiza in vizualizacija podatkov – lastne rešitve
# teme: dplyr, joins, datumi, regex, ggplot2, zemljevidi
# Podatki: podatki/tabele_predsedniki.RData (enaka tabela kot za izpite)
# Navodila nalog so tu le na kratko povzeta; izvirnik je na spletni učilnici.
# Navodila ne podajajo pravilnih rezultatov; vrednosti v komentarjih so izračunane
# s to kodo in ročno preverjene na podatkih.

library(tidyverse)
library(maps)
load("podatki/tabele_predsedniki.RData")

popravi_ime <- function(x) {
  case_match(x,
             "John Q. Adams" ~ "John Quincy Adams",
             "William H. Harrison" ~ "William Henry Harrison",
             "William H. Taft" ~ "William Howard Taft",
             .default = x)
}

# Ena vrstica na osebo
osebe <- predsedniki %>%
  group_by(predsednik) %>%
  summarise(
    zap = min(zap_stevilka),
    rojstvo = first(datum_rojstva),
    smrt = first(datum_smrti),
    kraj_rojstva = first(kraj_rojstva),
    drzava_rojstva = first(zvezna_drzava_rojstva),
    drzava_smrti = first(zvezna_drzava_smrti),
    konci = list(unique(konec_mandata)),
    st_mandatov = n_distinct(leto_volitev)
  ) %>%
  arrange(zap)

# Pari predsednik–podpredsednik (brez praznih obdobij)
pari <- podpredsedniki %>%
  filter(!is.na(podpredsednik)) %>%
  mutate(predsednik = popravi_ime(predsednik)) %>%
  distinct(predsednik, podpredsednik)

# ------------------------------------------------------------------
# 1a) Število predsednikov, ki so umrli med predsedovanjem (8)
odgovor1a <- osebe %>%
  filter(map2_lgl(smrt, konci, \(s, k) !is.na(s) && s %in% k)) %>%
  nrow()

# 1b) Predsedniki z natanko dvema različnima podpredsednikoma
odgovor1b <- pari %>% count(predsednik) %>% filter(n == 2) %>% nrow()

# 1c) Predsedniki, ki nikoli niso imeli podpredsednika
odgovor1c <- osebe %>% anti_join(pari, by = "predsednik") %>% nrow()

# 1d) Podpredsedniki več različnih predsednikov
odgovor1d <- pari %>% count(podpredsednik) %>% filter(n > 1) %>% nrow()

# 1e) Predsedniki, ki so umrli na isti dan istega leta
odgovor1e <- osebe %>%
  filter(!is.na(smrt)) %>%
  group_by(smrt) %>%
  filter(n() > 1) %>%
  pull(predsednik)

# 1f) Predsednik, ki je preživel največ svojih naslednikov, in koliko
#     Naslednik = predsednik z večjo zaporedno številko. Živ predsednik
#     (smrt = NA) je preživel vse naslednike, ki so že umrli.
odgovor1f <- osebe %>%
  mutate(prezivel = map2_int(zap, smrt, \(z, s) {
    nasl <- osebe$smrt[osebe$zap > z]
    sum(!is.na(nasl) & (is.na(s) | nasl < s))
  })) %>%
  slice_max(prezivel, n = 1) %>%
  select(predsednik, prezivel)

# 1g) Mesec, v katerem se je rodilo največ predsednikov
odgovor1g <- osebe %>%
  count(mesec = month(rojstvo, label = TRUE, abbr = FALSE, locale = "C")) %>%
  slice_max(n, n = 1)

# 1h) Delež (umrlih) predsednikov, ki so umrli med 10. in 20. dnem v mesecu
odgovor1h <- osebe %>%
  filter(!is.na(smrt)) %>%
  summarise(delez = mean(between(day(smrt), 10, 20))) %>%
  pull(delez)

# 1i) Predsedniki, katerih ime in priimek (brez srednjih imen) se začneta
#     z isto črko: prva in zadnja beseda imata isto začetnico
odgovor1i <- osebe %>%
  filter(str_detect(predsednik, "^(\\w)\\S* (?:.* )?\\1\\S*$")) %>%
  pull(predsednik)

# ------------------------------------------------------------------
# 2a) Predsedniki, rojeni v državi z več prebivalci (2010) kot država smrti
pop2010 <- drzave_populacija %>%
  filter(leto == 2010) %>%
  mutate(drzava = if_else(drzava == "District of Columbia", "D.C.", drzava)) %>%
  select(drzava, populacija)

odgovor2a <- osebe %>%
  filter(!is.na(drzava_smrti)) %>%
  inner_join(pop2010, by = c("drzava_rojstva" = "drzava")) %>%
  inner_join(pop2010, by = c("drzava_smrti" = "drzava"), suffix = c("_rojstvo", "_smrt")) %>%
  filter(populacija_rojstvo > populacija_smrt) %>%
  pull(predsednik)

# 2b) Države z enakim številom črk kot njihovo glavno mesto (presledki ne štejejo)
odgovor2b <- glavna_mesta %>%
  distinct(drzava, glavno_mesto) %>%
  filter(str_count(drzava, "[[:alpha:]]") == str_count(glavno_mesto, "[[:alpha:]]")) %>%
  pull(drzava)

# 2c) Predsedniki, rojeni v glavnem mestu zvezne države; kateri od njih je
#     iz države z največjo povprečno populacijo 2010–2023?
v_glavnem_mestu <- osebe %>%
  semi_join(distinct(glavna_mesta, drzava, glavno_mesto),
            by = c("kraj_rojstva" = "glavno_mesto", "drzava_rojstva" = "drzava"))

odgovor2c_1 <- nrow(v_glavnem_mestu)
odgovor2c_2 <- v_glavnem_mestu %>%
  inner_join(drzave_populacija %>%
               filter(between(leto, 2010, 2023)) %>%
               group_by(drzava) %>%
               summarise(povp = mean(populacija)),
             by = c("drzava_rojstva" = "drzava")) %>%
  slice_max(povp, n = 1) %>%
  pull(predsednik)

# ------------------------------------------------------------------
# Graf 1: Število predsednikov po državi rojstva, obarvano po številu mandatov
rojeni <- osebe %>%
  mutate(st_mandatov = factor(st_mandatov, levels = c(1, 2, 4)))
vrstni_red <- count(rojeni, drzava_rojstva) %>% arrange(n, drzava_rojstva)
rojeni <- mutate(rojeni, drzava_rojstva = factor(drzava_rojstva, levels = vrstni_red$drzava_rojstva))

barva_osi <- "#8B3A62"
graf1 <- ggplot(rojeni, aes(y = drzava_rojstva, fill = st_mandatov)) +
  geom_bar() +
  scale_fill_manual(values = c("1" = "lavender", "2" = "hotpink", "4" = "hotpink4")) +
  labs(title = "Število predsednikov, rojenih v posamezni državi",
       x = "Število predsednikov", y = "Zvezna država", fill = "Število\nmandatov") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        axis.title = element_text(colour = barva_osi, face = "bold"),
        axis.text.x = element_text(colour = barva_osi, face = "bold"),
        legend.title = element_text(face = "bold"))

# ------------------------------------------------------------------
# Graf 2: Povprečna starost na začetku in koncu mandata po obdobjih
#         (po letu začetka mandata; vsak mandat = ena zaporedna številka)
#         Na sliki v navodilih je Millard Fillmore (nastop 1850) štet v obdobje
#         1800-1849 (11 namesto 10), verjetno zaradi cut(..., right = TRUE).
#         Tu leto 1850 pripada obdobju 1850-1899, kot pove oznaka.
obdobje <- function(leto) {
  z <- 1750 + 50 * ((leto - 1750) %/% 50)
  if_else(z == 2000, "2000-2021", paste0(z, "-", z + 49))
}

starosti <- predsedniki %>%
  distinct(zap_stevilka, datum_rojstva, zacetek_mandata, konec_mandata) %>%
  mutate(
    obdobje = obdobje(year(zacetek_mandata)),
    `Začetek mandata` = as.numeric(zacetek_mandata - datum_rojstva) / 365.25,
    `Konec mandata` = as.numeric(konec_mandata - datum_rojstva) / 365.25
  )

povp_starost <- starosti %>%
  pivot_longer(c(`Začetek mandata`, `Konec mandata`), names_to = "kdaj", values_to = "starost") %>%
  group_by(obdobje, kdaj) %>%
  summarise(starost = mean(starost, na.rm = TRUE), .groups = "drop") %>%
  mutate(kdaj = factor(kdaj, levels = c("Začetek mandata", "Konec mandata")))

stevila <- povp_starost %>%
  group_by(obdobje) %>%
  summarise(y = mean(starost)) %>%
  inner_join(count(starosti, obdobje), by = "obdobje")

modra <- "dodgerblue4"
graf2 <- ggplot(povp_starost, aes(x = obdobje, y = starost, colour = kdaj, group = kdaj)) +
  geom_line() +
  geom_point(size = 1) +
  geom_label(data = stevila, aes(x = obdobje, y = y, label = n), inherit.aes = FALSE,
             colour = "purple", size = 2.5, label.size = 0.3) +
  scale_colour_manual(values = c("Začetek mandata" = "deepskyblue", "Konec mandata" = modra)) +
  scale_y_continuous(limits = c(50, 70)) +
  labs(title = "Povprečna starost predsednikov na začetku in koncu mandata",
       subtitle = "V kvadratih je število predsednikov v obdobju",
       x = "Obdobje", y = "Povprečna starost v letih", colour = "Povprečna starost") +
  theme_classic() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5),
        axis.title = element_text(colour = modra, face = "italic"))

# ------------------------------------------------------------------
# Graf 3: Zemljevid držav po številu rojenih in umrlih predsednikov
#         (paket maps: 48 celinskih držav in D.C.)
stevilo <- osebe %>%
  select(predsednik, `Zvezne države rojstva` = drzava_rojstva,
         `Zvezne države smrti` = drzava_smrti) %>%
  pivot_longer(-predsednik, names_to = "vrsta", values_to = "drzava") %>%
  filter(!is.na(drzava)) %>%
  mutate(region = str_to_lower(if_else(drzava == "D.C.", "District of Columbia", drzava))) %>%
  count(vrsta, region)

zemljevid <- map_data("state") %>%
  as_tibble() %>%
  cross_join(tibble(vrsta = c("Zvezne države rojstva", "Zvezne države smrti"))) %>%
  left_join(stevilo, by = c("region", "vrsta")) %>%
  mutate(n = factor(replace_na(n, 0)))

barve_n <- colorRampPalette(c("white", "#C9B8E6", "#7B52AE", "#2D004B"))(nlevels(zemljevid$n))

graf3 <- ggplot(zemljevid, aes(long, lat, group = group, fill = n)) +
  geom_polygon(colour = "grey40", linewidth = 0.15) +
  coord_map("albers", lat0 = 29.5, lat1 = 45.5) +
  facet_wrap(~ vrsta) +
  scale_fill_manual(values = barve_n) +
  labs(title = "Zvezne države ZDA po številu predsednikov", fill = "Število Predsednikov",
       caption = "Vir: Wikipedia") +
  theme_void() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        strip.background = element_rect(fill = "lavenderblush", colour = "grey40"),
        strip.text = element_text(face = "bold", margin = margin(4, 0, 4, 0)),
        legend.position = "bottom",
        legend.title = element_text(face = "bold"),
        plot.caption = element_text(hjust = 0.5)) +
  guides(fill = guide_legend(nrow = 2, title.position = "top"))
