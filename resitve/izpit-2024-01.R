# Izpit, 1. rok (24. 1. 2024) – lastne rešitve
# teme: regex, funkcije, dplyr, joins, clustering, ggplot2
# Podatki: podatki/tabele_predsedniki.RData (spletna učilnica: tabele.RData za izpite)
# Navodila nalog so tu le na kratko povzeta; izvirnik je na spletni učilnici.

library(tidyverse)
load("podatki/tabele_predsedniki.RData")

# Tabela podpredsedniki ima tri predsednike zapisane drugače kot predsedniki.
popravi_ime <- function(x) {
  case_match(x,
             "John Q. Adams" ~ "John Quincy Adams",
             "William H. Harrison" ~ "William Henry Harrison",
             "William H. Taft" ~ "William Howard Taft",
             .default = x)
}

# Pari (predsednik, podpredsednik) z datumi obeh
pari <- podpredsedniki %>%
  filter(!is.na(podpredsednik)) %>%
  mutate(predsednik = popravi_ime(predsednik)) %>%
  distinct(zap_stevilka, predsednik, podpredsednik,
           vp_rojstvo = datum_rojstva, vp_smrt = datum_smrti) %>%
  inner_join(distinct(predsedniki, predsednik, p_rojstvo = datum_rojstva,
                      p_smrt = datum_smrti),
             by = "predsednik")

# ------------------------------------------------------------------
# 1a) ujemanje_n(niz1, niz2, n = 3): ali imata niza skupen podniz dolžine n?
#     Nize združimo z "\n"; ker "." ne ujame "\n", mora biti skupina (.{n})
#     v prvem nizu, \\1 pa v drugem.
ujemanje_n <- function(niz1, niz2, n = 3) {
  str_detect(paste(niz1, niz2, sep = "\n"), paste0("(.{", n, "}).*\n.*\\1"))
}
odgovor1a <- c(ujemanje_n("Ljubljana", "Ljubljanica"), ujemanje_n("abc", "xyz"))   # TRUE FALSE

# 1b) Pari predsednik–podpredsednik s skupnim nizom treh znakov
#     Pravilno: (John Quincy Adams, John C. Calhoun), (James A. Garfield,
#     Chester A. Arthur), (Grover Cleveland, Adlai Stevenson I),
#     (John F. Kennedy, Lyndon B. Johnson), (Jimmy Carter, Walter Mondale)
odgovor1b <- pari %>%
  distinct(zap_stevilka, predsednik, podpredsednik) %>%
  arrange(zap_stevilka) %>%
  filter(ujemanje_n(predsednik, podpredsednik)) %>%
  distinct(predsednik, podpredsednik) %>%
  pmap(\(predsednik, podpredsednik) c(predsednik, podpredsednik))

# ------------------------------------------------------------------
# 2a) Podpredsedniki, ki so bili tudi predsedniki (dolžina 15)
odgovor2a <- intersect(unique(pari$podpredsednik), predsedniki$predsednik)

# 2b) Predsedniki, mlajši od vsaj enega svojega podpredsednika (22)
odgovor2b <- pari %>%
  filter(p_rojstvo > vp_rojstvo) %>%
  summarise(n = n_distinct(predsednik)) %>%
  pull(n)

# 2c) Predsedniki, ki so umrli pred vsemi svojimi podpredsedniki (20)
# 2d) ... pred vsaj enim svojim podpredsednikom (23)
#     Živ podpredsednik (NA) šteje kot "umrl kasneje".
umrl_prej <- pari %>%
  filter(!is.na(p_smrt)) %>%
  mutate(prej = is.na(vp_smrt) | p_smrt < vp_smrt) %>%
  group_by(predsednik) %>%
  summarise(pred_vsemi = all(prej), pred_enim = any(prej))
odgovor2c <- sum(umrl_prej$pred_vsemi)
odgovor2d <- sum(umrl_prej$pred_enim)

# 2e) Podpredsednik, starejši od največ svojih predhodnikov (Nelson Rockefeller, 5)
vp <- podpredsedniki %>%
  filter(!is.na(podpredsednik)) %>%
  distinct(zap_stevilka, podpredsednik, datum_rojstva) %>%
  arrange(zap_stevilka)
odgovor2e <- vp %>%
  mutate(st_mlajsih_predhodnikov = map_int(
    seq_len(n()), \(i) sum(vp$datum_rojstva[seq_len(i - 1)] > datum_rojstva[i])
  )) %>%
  slice_max(st_mlajsih_predhodnikov, n = 1) %>%
  select(podpredsednik, st_mlajsih_predhodnikov)

# ------------------------------------------------------------------
# 3a) Države, kjer prvi dve in zadnji dve števki populacije tvorita palindrom
#     (npr. 1234521 -> "12" ... "21"). Arkansas, Illinois, Kentucky,
#     South Carolina, Washington, West Virginia.
odgovor3a <- drzave_populacija %>%
  filter(str_detect(as.character(populacija), "^(\\d)(\\d)\\d*\\2\\1$")) %>%
  distinct(drzava) %>%
  pull(drzava)

# 3b) Predsedniki, rojeni v teh državah (Clinton, Reagan, Lincoln, Jackson)
odgovor3b <- predsedniki %>%
  filter(zvezna_drzava_rojstva %in% odgovor3a) %>%
  distinct(predsednik) %>%
  pull(predsednik)

# 3c) Kateri od njih je umrl v glavnem mestu zvezne države? (Andrew Jackson)
odgovor3c <- predsedniki %>%
  filter(predsednik %in% odgovor3b) %>%
  distinct(predsednik, kraj_smrti, zvezna_drzava_smrti) %>%
  semi_join(glavna_mesta, by = c("kraj_smrti" = "glavno_mesto",
                                 "zvezna_drzava_smrti" = "drzava")) %>%
  pull(predsednik)

# ------------------------------------------------------------------
# 4a) Tabela za razvrščanje: vrstica = država, stolpci = populacija po letih
#     2012–2022. Populacijo standardiziramo po letih, sicer bi razdalje
#     določale skoraj samo največje države (Kalifornija, Teksas).
odgovor4a <- drzave_populacija %>%
  filter(between(leto, 2012, 2022)) %>%
  pivot_wider(names_from = leto, values_from = populacija, names_prefix = "pop_") %>%
  mutate(across(starts_with("pop_"), \(x) as.numeric(scale(x))))

# 4b) HAC, evklidska razdalja, Wardova metoda; 3 ali 4 skupine?
matrika <- odgovor4a %>% column_to_rownames("drzava") %>% as.matrix()
drevo <- hclust(dist(matrika, method = "euclidean"), method = "ward.D2")
plot(drevo, cex = 0.6, main = "Razvrščanje držav (Ward)")

silhueta <- map_dbl(c(3, 4), \(k) {
  s <- cluster::silhouette(cutree(drevo, k), dist(matrika))
  mean(s[, "sil_width"])
})
names(silhueta) <- c("k3", "k4")
odgovor4b <- silhueta
# Utemeljitev: povprečna silhueta je za 4 skupine (0.589) malo višja kot za
# 3 (0.583), zato so 4 skupine nekoliko bolj kompaktne in bolje ločene.
# Razlika je majhna: populacije so skozi leta skoraj sorazmerne, zato so
# podatki praktično enorazsežni in skupine sledijo velikosti države.
# Dodatno pomaga pogled na dendrogram: velik skok višine pri združevanju
# pomeni, da združujemo različne skupine.

# ------------------------------------------------------------------
# 5) Starost ob začetku prvega mandata v 5-letnih razredih,
#    stolpci obarvani po številu mandatov (1, 2, 4)
#    Ciljni graf šteje 46 predsednikov: Grover Cleveland (22. in 24.) je
#    štet dvakrat, zato združujemo po zap_stevilka, mandate pa štejemo po imenu.
starost <- predsedniki %>%
  group_by(predsednik) %>%
  mutate(mandati = n_distinct(leto_volitev)) %>%   # NA (nasledil funkcijo) šteje kot 1
  group_by(zap_stevilka) %>%
  summarise(
    zacetek = min(zacetek_mandata),
    rojstvo = first(datum_rojstva),
    mandati = first(mandati)
  ) %>%
  mutate(
    starost = as.numeric(zacetek - rojstvo) / 365.25,
    razred = cut(starost, breaks = seq(40, 80, 5), right = FALSE,
                 labels = paste0(seq(40, 75, 5), "-", seq(44, 79, 5))),
    mandati = factor(mandati)
  )

barva_osi <- "#8B3A62"
odgovor5 <- ggplot(starost, aes(x = razred, fill = mandati)) +
  geom_bar() +
  geom_text(aes(label = after_stat(count)), stat = "count",
            position = position_stack(vjust = 0.5), size = 3) +
  scale_fill_manual(values = c("1" = "lavender", "2" = "hotpink", "4" = "hotpink4"),
                    breaks = c("1", "2", "4")) +
  scale_x_discrete(drop = FALSE) +
  labs(title = "Starost predsednikov na začetku (prvega) mandata",
       x = "Starost", y = "Število predsednikov", fill = "Število\nmandatov") +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        axis.title = element_text(colour = barva_osi, face = "bold"),
        axis.text.x = element_text(colour = barva_osi, face = "bold"),
        legend.title = element_text(face = "bold"))

# ------------------------------------------------------------------
# 6) Populacija glavnega mesta (leva os) in delež prebivalstva države,
#    ki živi v glavnem mestu (desna os), za Boston in Denver
mesta <- glavna_mesta %>%
  filter(drzava %in% c("Massachusetts", "Colorado")) %>%
  select(glavno_mesto, drzava, leto, populacija) %>%
  inner_join(drzave_populacija, by = c("drzava", "leto"), suffix = c("", "_drzave")) %>%
  mutate(delez = populacija / populacija_drzave,
         mesto = paste0(glavno_mesto, ", ", drzava))

# Desna os: delež linearno preslikamo na razpon populacije (in nazaj).
a <- diff(range(mesta$populacija)) / diff(range(mesta$delez))
b <- min(mesta$populacija) - a * min(mesta$delez)

modra <- "dodgerblue"; temno_modra <- "darkblue"
odgovor6 <- ggplot(mesta, aes(x = leto)) +
  geom_line(aes(y = populacija, colour = "Populacija")) +
  geom_line(aes(y = a * delez + b, colour = "Delež")) +
  facet_wrap(~ mesto) +
  scale_y_continuous(
    name = "Število prebivalcev glavnega mesta",
    sec.axis = sec_axis(\(y) (y - b) / a, name = "Delež prebivalstva v glavnem mestu")
  ) +
  scale_x_continuous(breaks = seq(2010, 2022, 2)) +
  scale_colour_manual(values = c("Populacija" = modra, "Delež" = temno_modra)) +
  labs(title = "Populacija glavnih mest ameriških zveznih\ndržav Massachusetts in Colorado",
       x = "Leto", colour = NULL) +
  theme_bw() +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"),
        legend.position = "bottom",
        strip.text = element_text(face = "bold"),
        axis.title.y.left = element_text(colour = modra, face = "bold"),
        axis.text.y.left = element_text(colour = modra),
        axis.title.y.right = element_text(colour = temno_modra, face = "bold"),
        axis.text.y.right = element_text(colour = temno_modra))
