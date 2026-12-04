# Izpit, 2. rok (1. 7. 2025) – lastne rešitve
# teme: dplyr, joins, regex, zaporedja-rle, clustering, ggplot2
# Podatki: podatki/tabele_predsedniki.RData (spletna učilnica: tabele.RData za izpite)
# Navodila nalog so tu le na kratko povzeta; izvirnik je na spletni učilnici.

library(tidyverse)
load("podatki/tabele_predsedniki.RData")

# Ena vrstica na predsednika (Cleveland ima dve zaporedni številki, a je ena oseba)
osebe <- predsedniki %>%
  group_by(predsednik) %>%
  summarise(
    rojstvo = first(datum_rojstva),
    smrt = first(datum_smrti),
    konec = max(konec_mandata),
    drzava_rojstva = first(zvezna_drzava_rojstva),
    drzava_smrti = first(zvezna_drzava_smrti)
  )

# ------------------------------------------------------------------
# 1a) Kdo je po koncu mandata živel najdlje? (Jimmy Carter)
#     V podatkih je Carter še živ (datum_smrti = NA). Za žive štejemo čas do
#     dneva izpita; če bi žive izpustili, bi dobili Herberta Hooverja.
dan_izpita <- as.Date("2025-07-01")
prezivetje <- osebe %>%
  filter(!is.na(konec)) %>%
  mutate(leta_po = as.numeric(coalesce(smrt, dan_izpita) - konec) / 365.25)

odgovor1a <- prezivetje %>% slice_max(leta_po, n = 1) %>% pull(predsednik)

# 1b) Kdo je najbližje povprečnemu preživetju? (Rutherford B. Hayes)
odgovor1b <- prezivetje %>%
  slice_min(abs(leta_po - mean(leta_po)), n = 1) %>%
  pull(predsednik)

# ------------------------------------------------------------------
# 2) Tabela predsednik, država rojstva, glavno mesto, povprečna populacija
#    države in glavnega mesta (vsa leta, ki so na voljo)
povp_drzava <- drzave_populacija %>%
  group_by(drzava) %>%
  summarise(povp_populacija_drzave = mean(populacija))

povp_mesto <- glavna_mesta %>%
  group_by(drzava, glavno_mesto) %>%
  summarise(povp_populacija_glavnega_mesta = mean(populacija), .groups = "drop")

odgovor2 <- osebe %>%
  select(predsednik, zvezna_drzava_rojstva = drzava_rojstva) %>%
  inner_join(povp_mesto, by = c("zvezna_drzava_rojstva" = "drzava")) %>%
  inner_join(povp_drzava, by = c("zvezna_drzava_rojstva" = "drzava")) %>%
  select(predsednik, zvezna_drzava_rojstva, glavno_mesto,
         povp_populacija_drzave, povp_populacija_glavnega_mesta)

# Kontrola: John F. Kennedy | Massachusetts | Boston | 6825851 | 651583
odgovor2 %>% filter(predsednik %in% c("John F. Kennedy", "Ronald Reagan"))

# Predsednik, katerega ime vsebuje dve črki, ki se takoj ponovita ("anan"),
# njegovo glavno mesto in ali je to mesto nad povprečjem glavnih mest
# zveznih držav rojstva predsednikov. (James Buchanan, Harrisburg, ne)
podvojeni <- odgovor2 %>%
  filter(str_detect(predsednik, regex("([[:alpha:]]{2})\\1", ignore_case = TRUE)))

povprecje_mest <- odgovor2 %>%
  distinct(glavno_mesto, povp_populacija_glavnega_mesta) %>%
  summarise(m = mean(povp_populacija_glavnega_mesta)) %>%
  pull(m)

odgovor2b <- list(
  predsednik = podvojeni$predsednik,
  glavno_mesto = podvojeni$glavno_mesto,
  nad_povprecjem = if_else(podvojeni$povp_populacija_glavnega_mesta > povprecje_mest, "da", "ne")
)

# ------------------------------------------------------------------
# 3) Volitve: ena vrstica na (leto volitev, stranka zmagovalca)
volitve <- predsedniki %>%
  filter(!is.na(leto_volitev)) %>%
  distinct(leto_volitev, stranka, predsednik) %>%
  arrange(leto_volitev)

# 3a) Stranka z največ zmagami (Republican, 24)
odgovor3a <- volitve %>%
  distinct(leto_volitev, stranka) %>%
  count(stranka, name = "zmage") %>%
  slice_max(zmage, n = 1)

# 3b) Države, kjer je umrlo več republikanskih kot demokratskih predsednikov
#     (California, D.C., Indiana, Massachusetts, New York, Ohio)
odgovor3b <- predsedniki %>%
  filter(stranka %in% c("Republican", "Democratic"), !is.na(zvezna_drzava_smrti)) %>%
  distinct(predsednik, stranka, zvezna_drzava_smrti) %>%
  count(zvezna_drzava_smrti, stranka) %>%
  pivot_wider(names_from = stranka, values_from = n, values_fill = 0) %>%
  filter(Republican > Democratic) %>%
  pull(zvezna_drzava_smrti)

# 3c) Delež držav, kjer sta umrla vsaj dva predsednika (0.1568627 = 8/51)
odgovor3c <- osebe %>%
  filter(!is.na(drzava_smrti)) %>%
  count(drzava_smrti) %>%
  summarise(delez = sum(n >= 2) / n_distinct(drzave_populacija$drzava)) %>%
  pull(delez)

# 3d) Stranka z največ zaporednimi zmagami (Democratic-Republican, 7)
#     Za vsako stranko vektor TRUE/FALSE po vseh volitvah, nato rle().
zmage_po_volitvah <- volitve %>%
  distinct(leto_volitev, stranka) %>%
  mutate(zmaga = TRUE) %>%
  complete(leto_volitev, stranka, fill = list(zmaga = FALSE)) %>%
  arrange(stranka, leto_volitev)

nizi <- zmage_po_volitvah %>%
  group_by(stranka) %>%
  reframe(
    dolzina = rle(zmaga)$lengths,
    vrednost = rle(zmaga)$values,
    konec = cumsum(rle(zmaga)$lengths)
  ) %>%
  filter(vrednost)

odgovor3d <- nizi %>% slice_max(dolzina, n = 1) %>% select(stranka, dolzina)

# 3e) Edini niz natanko treh zaporednih zmag demokratov (1828, 1832, 1836)
leta_volitev <- sort(unique(volitve$leto_volitev))
niz_3 <- nizi %>% filter(stranka == "Democratic", dolzina == 3)
odgovor3e <- leta_volitev[(niz_3$konec - 2):niz_3$konec]

# 3f) Stranke z največ različnimi zaporednimi predsedniki in njihova imena.
#     Zaporedje predsednikov po zap_stevilka; predsednik "pripada" stranki,
#     če je v tabeli vsaj ena vrstica s to stranko.
po_vrsti <- predsedniki %>%
  distinct(zap_stevilka, predsednik, stranka) %>%
  mutate(clan = TRUE) %>%
  complete(nesting(zap_stevilka, predsednik), stranka, fill = list(clan = FALSE)) %>%
  arrange(stranka, zap_stevilka) %>%
  group_by(stranka) %>%
  mutate(niz = consecutive_id(clan)) %>%
  filter(clan) %>%
  group_by(stranka, niz) %>%
  summarise(predsedniki = list(sort(unique(predsednik))),
            st = n_distinct(predsednik), .groups = "drop")

najdaljsi <- po_vrsti %>% filter(st == max(st)) %>% arrange(stranka)
odgovor3f <- set_names(najdaljsi$predsedniki, najdaljsi$stranka)

# ------------------------------------------------------------------
# 4) Tabela za razvrščanje držav v skupine
pop <- drzave_populacija %>%
  group_by(drzava) %>%
  arrange(leto, .by_group = TRUE) %>%
  summarise(
    populacija = mean(populacija),
    rast = (last(populacija) / first(populacija))^(1 / (n() - 1)) - 1,  # letna rast
    nihanje = sd(populacija / lag(populacija) - 1, na.rm = TRUE)          # stabilnost rasti
  )

mesto <- glavna_mesta %>%
  group_by(drzava) %>%
  summarise(
    pop_mesta = mean(populacija),
    povrsina_mesta = first(povrsina_km2),
    gostota_mesta = pop_mesta / povrsina_mesta,
    rang_mesta = first(rang_v_drzavi)
  )

predsedniki_drzave <- osebe %>%
  pivot_longer(c(drzava_rojstva, drzava_smrti), names_to = "kaj", values_to = "drzava") %>%
  filter(!is.na(drzava)) %>%
  count(drzava, kaj) %>%
  pivot_wider(names_from = kaj, values_from = n, values_fill = 0, names_prefix = "st_")

odgovor4 <- pop %>%
  inner_join(mesto, by = "drzava") %>%
  left_join(predsedniki_drzave, by = "drzava") %>%
  mutate(
    delez_v_glavnem_mestu = pop_mesta / populacija,
    across(starts_with("st_"), \(x) replace_na(x, 0))
  )
# Utemeljitev:
# - populacija (velikost), rast in nihanje rasti opisujejo demografijo države;
# - pop_mesta, povrsina_mesta, gostota_mesta, rang_mesta in delez_v_glavnem_mestu
#   opisujejo, kako pomembno je glavno mesto v državi;
# - st_drzava_rojstva in st_drzava_smrti opisujeta "politično zgodovino".
# Pred razvrščanjem vse številske stolpce standardiziramo (scale), ker imajo
# zelo različne enote. D.C. izpade, ker ni v tabeli glavna_mesta.
# Česar nisem vključil, a bi lahko: rast glavnega mesta, razlika med rastjo
# mesta in države, populacija po posameznih letih, stranke predsednikov.
# Ne sodi v tabelo: ime države in glavnega mesta (identifikatorja, ne lastnosti),
# leto (dimenzija, ne lastnost), leto_razglasitve glavnega mesta (zgodovinski
# podatek brez vpliva na današnjo podobnost), imena predsednikov.

# ------------------------------------------------------------------
# 5) Število predsednikov po strankah, razdeljeno po številu mandatov
mandati <- predsedniki %>%
  group_by(predsednik) %>%
  mutate(mandati = n_distinct(leto_volitev)) %>%
  ungroup() %>%
  distinct(predsednik, stranka, mandati) %>%
  mutate(mandati = factor(mandati, levels = c(1, 2, 4)))

# Vrstni red strank od spodaj navzgor: po številu, pri enakem številu po abecedi
skupaj5 <- count(mandati, stranka) %>% arrange(n, stranka)
mandati <- mutate(mandati, stranka = factor(stranka, levels = skupaj5$stranka))

odgovor5 <- ggplot(mandati, aes(y = stranka, fill = mandati)) +
  geom_bar() +
  geom_text(aes(label = after_stat(count)), stat = "count",
            position = position_stack(vjust = 0.5), colour = "white", size = 2.5) +
  geom_text(data = skupaj5, aes(x = n, y = stranka, label = n), inherit.aes = FALSE,
            hjust = -0.4, fontface = "bold", size = 3) +
  scale_fill_manual(values = c("1" = "#A6CEE3", "2" = "#1F78B4", "4" = "#B2DF8A")) +
  labs(title = "Število predsednikov iz posamezne stranke",
       x = "Število predsednikov", y = "Stranka", fill = "Število\nmandatov") +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        axis.title = element_text(face = "bold"),
        axis.text.y = element_text(face = "bold"),
        legend.position = "bottom",
        legend.title = element_text(face = "bold"))

# ------------------------------------------------------------------
# 6) Deleži predsednikov po strankah v 50-letnih obdobjih (po letu začetka
#    mandata); predsedniki z več strankami niso vključeni
ena_stranka <- predsedniki %>%
  group_by(predsednik) %>%
  filter(n_distinct(stranka) == 1) %>%
  ungroup()

obdobja <- ena_stranka %>%
  distinct(predsednik, stranka, zacetek_mandata) %>%
  mutate(
    leto = year(zacetek_mandata),
    zacetek_obdobja = 1750 + 50 * ((leto - 1750) %/% 50),
    obdobje = if_else(zacetek_obdobja == 2000, "2000-2021",
                      paste0(zacetek_obdobja, "-", zacetek_obdobja + 49))
  ) %>%
  distinct(obdobje, predsednik, stranka) %>%
  count(obdobje, stranka) %>%
  group_by(obdobje) %>%
  mutate(delez = n / sum(n), skupaj = sum(n)) %>%
  ungroup()

barve_strank <- c(Democratic = "dodgerblue", `Democratic-Republican` = "forestgreen",
                  Federalist = "slategray", Republican = "firebrick3",
                  Unaffiliated = "darkmagenta", Whig = "goldenrod")

odgovor6 <- ggplot(obdobja, aes(x = obdobje, y = delez, fill = stranka)) +
  geom_col(colour = "white") +
  geom_text(aes(label = scales::percent(delez, accuracy = 1)),
            position = position_stack(vjust = 0.5), colour = "white",
            size = 2.5, fontface = "bold") +
  geom_text(data = distinct(obdobja, obdobje, skupaj),
            aes(x = obdobje, y = 1.04, label = skupaj), inherit.aes = FALSE,
            fontface = "bold", size = 3) +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_manual(values = barve_strank) +
  labs(title = "Deleži predsednikov po strankah v posameznih obdobjih",
       x = "Obdobje", y = "Delež predsednikov", fill = "Stranka",
       caption = paste("Obdobja se nanašajo na leto začetka mandata.",
                       "Predsedniki s pripadnostjo več strankam niso vključeni.",
                       "Nad grafom je označeno število različnih predsednikov v določenem obdobju.",
                       sep = "\n")) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        axis.title = element_text(face = "bold"),
        axis.text.x = element_text(face = "bold"),
        plot.caption = element_text(hjust = 0, face = "italic"))
