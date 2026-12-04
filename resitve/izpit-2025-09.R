# Izpit, 3. rok (5. 9. 2025) – lastne rešitve
# teme: regex, dplyr, zaporedja-rle, clustering, ggplot2
# Podatki: podatki/tabele_predsedniki.RData (spletna učilnica: tabele.RData za izpite)
# Navodila nalog so tu le na kratko povzeta; izvirnik je na spletni učilnici.

library(tidyverse)
load("podatki/tabele_predsedniki.RData")

# Število mandatov = število različnih volitev; nasledstvo (NA) šteje kot 1 mandat
mandati <- predsedniki %>%
  group_by(predsednik) %>%
  summarise(st_mandatov = n_distinct(leto_volitev))

# Mandati kot obdobja na funkciji (ena vrstica na zaporedno številko)
funkcija <- predsedniki %>%
  distinct(zap_stevilka, predsednik, zacetek_mandata, konec_mandata,
           datum_rojstva, datum_smrti)

# ------------------------------------------------------------------
# 1a) Države, ki se začnejo in končajo z istim samoglasnikom
#     (Alabama, Alaska, Arizona, Ohio)
odgovor1a <- drzave_populacija %>%
  distinct(drzava) %>%
  filter(str_detect(drzava, regex("^([aeiou]).*\\1$", ignore_case = TRUE))) %>%
  pull(drzava)

# 1b) Predsedniki, rojeni v teh državah (7, med njimi Grant in Harding)
odgovor1b <- predsedniki %>%
  filter(zvezna_drzava_rojstva %in% odgovor1a) %>%
  distinct(predsednik) %>%
  pull(predsednik)

# 1c) Delež teh predsednikov z enim mandatom (5/7 ≈ 0.714)
odgovor1c <- mandati %>%
  filter(predsednik %in% odgovor1b) %>%
  summarise(delez = mean(st_mandatov == 1)) %>%
  pull(delez)

# 1d) Pari (predsednik, podpredsednik), kjer obe imeni vsebujeta palindrom
#     dolžine 4 ali 5 (brez presledkov, pik, velikosti črk)
#     (William McKinley + Theodore Roosevelt: "illi", "oreRo")
palindrom <- function(ime) {
  x <- str_remove_all(ime, "[ .]")
  str_extract(x, regex("(.)(.).?\\2\\1", ignore_case = TRUE))
}
odgovor1d <- podpredsedniki %>%
  filter(!is.na(podpredsednik)) %>%
  distinct(predsednik, podpredsednik) %>%
  mutate(pal_predsednik = palindrom(predsednik),
         pal_podpredsednik = palindrom(podpredsednik)) %>%
  filter(!is.na(pal_predsednik), !is.na(pal_podpredsednik))

# ------------------------------------------------------------------
# 2a) Najdlje na funkciji, vsota vseh mandatov (Franklin D. Roosevelt)
#     Biden je v podatkih še na funkciji (konec_mandata = NA) in ga izpustimo.
dni <- funkcija %>%
  filter(!is.na(konec_mandata)) %>%
  group_by(predsednik) %>%
  summarise(dni = sum(as.numeric(konec_mandata - zacetek_mandata)))

odgovor2a <- dni %>% slice_max(dni, n = 1) %>% pull(predsednik)

# 2b) Število predsednikov s točno 2922 dnevi (12)
odgovor2b <- sum(dni$dni == 2922)

# 2c) Desetletje z največ različnimi predsedniki, ki so začeli prvi mandat
#     (1840-1849 in 1880-1889, po 4)
odgovor2c <- funkcija %>%
  group_by(predsednik) %>%
  summarise(prvi = min(zacetek_mandata)) %>%
  mutate(desetletje = 10 * (year(prvi) %/% 10),
         desetletje = paste0(desetletje, "-", desetletje + 9)) %>%
  count(desetletje) %>%
  filter(n == max(n))

# 2d) Edini predsednik z dvema nezaporednima mandatoma (Grover Cleveland)
odgovor2d <- funkcija %>%
  group_by(predsednik) %>%
  filter(n_distinct(zap_stevilka) > 1) %>%
  distinct(predsednik) %>%
  pull(predsednik)

# 2e) Najdaljše zaporedje predsednikov z enim samim mandatom (8)
po_vrsti <- funkcija %>%
  distinct(zap_stevilka, predsednik) %>%
  arrange(zap_stevilka) %>%
  left_join(mandati, by = "predsednik")
niz <- rle(po_vrsti$st_mandatov == 1)
odgovor2e <- max(niz$lengths[niz$values])

# ------------------------------------------------------------------
# 3) Tabela za razvrščanje predsednikov v skupine
st_podpredsednikov <- podpredsedniki %>%
  filter(!is.na(podpredsednik)) %>%
  mutate(predsednik = case_match(predsednik,
                                 "John Q. Adams" ~ "John Quincy Adams",
                                 "William H. Harrison" ~ "William Henry Harrison",
                                 "William H. Taft" ~ "William Howard Taft",
                                 .default = predsednik)) %>%
  group_by(predsednik) %>%
  summarise(st_podpredsednikov = n_distinct(podpredsednik))

pop_rojstva <- drzave_populacija %>%
  group_by(drzava) %>%
  summarise(pop_drzave_rojstva = mean(populacija))

odgovor3 <- funkcija %>%
  group_by(predsednik) %>%
  summarise(
    rojstvo = first(datum_rojstva),
    smrt = first(datum_smrti),
    zacetek = min(zacetek_mandata),
    konec = max(konec_mandata),
    dni_na_funkciji = sum(as.numeric(konec_mandata - zacetek_mandata))
  ) %>%
  left_join(mandati, by = "predsednik") %>%
  left_join(st_podpredsednikov, by = "predsednik") %>%
  left_join(distinct(predsedniki, predsednik, zvezna_drzava_rojstva), by = "predsednik") %>%
  left_join(pop_rojstva, by = c("zvezna_drzava_rojstva" = "drzava")) %>%
  mutate(
    starost_ob_nastopu = as.numeric(zacetek - rojstvo) / 365.25,
    starost_ob_koncu = as.numeric(konec - rojstvo) / 365.25,
    leta_na_funkciji = dni_na_funkciji / 365.25,
    umrl_na_funkciji = as.integer(!is.na(smrt) & smrt == konec),
    leto_nastopa = year(zacetek),
    st_podpredsednikov = replace_na(st_podpredsednikov, 0)
  ) %>%
  select(predsednik, starost_ob_nastopu, starost_ob_koncu, leta_na_funkciji,
         st_mandatov, umrl_na_funkciji, st_podpredsednikov, leto_nastopa,
         pop_drzave_rojstva)
# Utemeljitev:
# - starost ob nastopu in ob koncu, leta na funkciji in število mandatov
#   opisujejo "kariero" predsednika;
# - umrl_na_funkciji in st_podpredsednikov opisujeta, kako se je mandat
#   odvijal (smrt, menjave podpredsednikov);
# - leto_nastopa postavi predsednika v zgodovinsko obdobje;
# - pop_drzave_rojstva (današnja velikost države) je groba mera izvora;
#   za države brez podatka (npr. D.C.) ostane NA.
# Vse stolpce pred razvrščanjem standardiziramo (scale), NA nadomestimo s
# povprečjem ali izpustimo.
# Dodatno bi lahko: stranko (kot slamnate spremenljivke 0/1), starost ob smrti,
# leta po koncu mandata, ali je bil prej podpredsednik, število podpredsednikov,
# ki so kasneje postali predsedniki.
# Ne sodi v tabelo: ime predsednika in zaporedna številka (identifikatorja),
# datumi sami po sebi (iz njih izpeljemo starosti), kraj rojstva/smrti kot
# besedilo (preveč različnih vrednosti, brez pomena za podobnost).

# ------------------------------------------------------------------
# 4) Starost ob nastopu prvega mandata za demokrate in republikance
starost <- predsedniki %>%
  filter(stranka %in% c("Democratic", "Republican")) %>%
  group_by(predsednik, stranka) %>%
  summarise(starost = as.numeric(min(zacetek_mandata) - first(datum_rojstva)) / 365.25,
            .groups = "drop") %>%
  mutate(stranka = factor(stranka, levels = c("Democratic", "Republican"),
                          labels = c("Demokratska", "Republikanska")))

povzetek4 <- starost %>%
  group_by(stranka) %>%
  summarise(povp = mean(starost), med = median(starost)) %>%
  mutate(oznaka = sprintf("Povprečje: %.1f\nMediana: %.1f", povp, med))

skrajni <- bind_rows(
  starost %>% slice_min(starost, n = 1) %>% mutate(vrsta = "Najmlajši"),
  starost %>% slice_max(starost, n = 1) %>% mutate(vrsta = "Najstarejši")
) %>%
  mutate(legenda = sprintf("%s: %s: (%.1f let)", vrsta, predsednik, starost))

odgovor4 <- ggplot(starost, aes(x = stranka, y = starost)) +
  geom_boxplot(aes(fill = stranka), width = 0.5, alpha = 0.8, outlier.shape = 4,
               show.legend = FALSE) +
  geom_text(data = povzetek4, aes(y = med, label = oznaka),
            nudge_x = -0.38, size = 2.6, fontface = "bold", lineheight = 0.9) +
  geom_point(data = skrajni, aes(shape = legenda), fill = "gold", size = 3) +
  geom_text(data = skrajni, aes(label = predsednik), vjust = -1, size = 2.6) +
  scale_fill_manual(values = c(Demokratska = "dodgerblue", Republikanska = "indianred3")) +
  scale_shape_manual(values = c(22, 23)) +
  labs(title = "Porazdelitev starosti predsednikov ob nastopu prvega mandata",
       subtitle = "Prikazano za Republikansko in Demokratsko stranko",
       x = "Stranka", y = "Starost ob nastopu mandata", shape = "Posebnosti") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5, colour = "grey40"),
        legend.position = "bottom")

# ------------------------------------------------------------------
# 5) Časovnica mandatov 1870–1970 z geom_segment
casovnica <- predsedniki %>%
  distinct(zap_stevilka, predsednik, stranka, zacetek_mandata, konec_mandata,
           datum_rojstva, datum_smrti) %>%
  filter(year(zacetek_mandata) >= 1869, year(zacetek_mandata) <= 1970,
         stranka %in% c("Democratic", "Republican")) %>%
  mutate(
    starost = floor(as.numeric(zacetek_mandata - datum_rojstva) / 365.25),
    smrt_na_funkciji = !is.na(datum_smrti) & datum_smrti == konec_mandata,
    sredina = zacetek_mandata + (konec_mandata - zacetek_mandata) / 2,
    stranka = factor(stranka, labels = c("Demokratska", "Republikanska")),
    predsednik = fct_reorder(predsednik, zacetek_mandata, .fun = min)
  )

barve5 <- c(Demokratska = "steelblue", Republikanska = "red2")
barve_imen <- casovnica %>% distinct(predsednik, stranka) %>% arrange(predsednik)

odgovor5 <- ggplot(casovnica, aes(y = predsednik, colour = stranka)) +
  geom_segment(aes(x = zacetek_mandata, xend = konec_mandata, yend = predsednik),
               linewidth = 3.5) +
  geom_text(aes(x = sredina, label = starost), colour = "white", size = 2,
            fontface = "bold") +
  geom_point(data = filter(casovnica, smrt_na_funkciji),
             aes(x = konec_mandata), shape = 4, size = 3, stroke = 1.5,
             colour = "black") +
  scale_colour_manual(values = barve5) +
  labs(title = "Časovnica predsedniških mandatov (1870-1970)",
       subtitle = paste("Številke v segmentih predstavljajo starost predsednika na začetku mandata.",
                        "S križcem so označeni mandati, ki so se končali s smrtjo predsednika.",
                        sep = "\n"),
       x = "Leto", y = "Predsednik", colour = "Stranka") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        plot.subtitle = element_text(hjust = 0.5, size = 8, colour = "grey30"),
        axis.text.y = element_text(colour = barve5[barve_imen$stranka],
                                   face = "italic", size = 7),
        axis.text.x = element_text(angle = 45, hjust = 1),
        panel.grid.major.y = element_line(linetype = "dashed"),
        legend.position = "bottom")
