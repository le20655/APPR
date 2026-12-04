# Vaja 10 – risanje z ggplot2 (podatki MathAchieve iz paketa nlme)
# teme: ggplot2

library(tidyverse)
library(nlme)

barvi_manjsina <- c(No = "deepskyblue", Yes = "plum2")
barvi_spol <- c(Male = "steelblue", Female = "coral")
oznake_spol <- c(Male = "Moški", Female = "Ženske")

# 1. Stolpični diagram: spol × manjšina za šoli 1224 in 1461
data <- MathAchieve %>%
  filter(School %in% c(1224, 1461))

g1 <- ggplot(data, aes(x = Sex, fill = Minority)) +
  geom_bar() +
  geom_text(aes(label = after_stat(count)), stat = "count",
            position = position_stack(vjust = 0.5), colour = "white", size = 3) +
  scale_fill_manual(values = barvi_manjsina, labels = c("Ne", "Da")) +
  scale_x_discrete(labels = oznake_spol) +
  labs(x = "Spol", y = "Število", fill = "Pripadnost\nmanjšini",
       title = "Število posameznikov glede na spol ter pripadnost manjšini",
       subtitle = "Podatki za šoli z oznakama 1224 in 1461")

# 2. Isto, a stolpca drug ob drugem, zasukano, legenda zgoraj
g2 <- ggplot(data, aes(x = Sex, fill = Minority)) +
  geom_bar(position = "dodge") +
  geom_text(aes(label = after_stat(count)), stat = "count",
            position = position_dodge(width = 0.9), hjust = -0.3, size = 3) +
  scale_fill_manual(values = barvi_manjsina, labels = c("Ne", "Da")) +
  coord_flip() +
  labs(x = "Spol", y = "Število", fill = "Pripadnost\nmanjšini",
       title = "Število posameznikov glede na spol ter pripadnost manjšini",
       subtitle = "Podatki za šoli z oznakama 1224 in 1461") +
  theme(legend.position = "top",
        axis.text.y = element_text(angle = 45),
        plot.title = element_text(hjust = 0.5),
        plot.subtitle = element_text(hjust = 0.5))

# 3. Točkovni graf za zgornjih 5 % dosežkov
data <- MathAchieve %>%
  filter(MathAch > quantile(MathAch, 0.95, na.rm = TRUE))

g3 <- ggplot(data, aes(x = SES, y = MEANSES, colour = Sex,
                       shape = Minority, size = MathAch)) +
  geom_point() +
  scale_colour_manual(values = c(Male = "#2F5F8A", Female = "coral"),
                      labels = oznake_spol) +
  scale_shape_discrete(labels = c("Ne", "Da")) +
  scale_size(range = c(1, 3)) +
  labs(x = "Socialno-ekonomski status učenca (SES)",
       y = "Povprečni SES na šoli (MEANSES)",
       colour = "Spol", shape = "Pripadnost\nmanjšini",
       size = "Dosežek pri\nmatematiki",
       title = "Povezava med SES in dosežki pri matematiki",
       subtitle = "Prikazani so učenci z dosežki v zgornjih 5 %")

# 4. Histogrami MEANSES
osnova4 <- ggplot(MathAchieve, aes(x = MEANSES)) +
  labs(x = "Povprečni SES na šoli (MEANSES)", y = "Število")

g4.1 <- osnova4 +
  geom_histogram(binwidth = 0.15, fill = "lightblue", colour = "darkblue") +
  ggtitle("Porazdelitev povprečnega SES na šoli")

g4.2 <- osnova4 +
  geom_histogram(bins = 10, fill = "lightblue", colour = "darkblue") +
  ggtitle("Porazdelitev povprečnega SES na šoli")

g4.3 <- osnova4 +
  geom_histogram(aes(fill = Sex), binwidth = 0.15, colour = "darkblue") +
  scale_fill_manual(values = barvi_spol, labels = oznake_spol) +
  labs(fill = "Spol", title = "Porazdelitev povprečnega SES glede na spol")

# 5. Škatla z brki (diagram kvantilov) MathAch po spolu
mediane5 <- MathAchieve %>%
  group_by(Sex) %>%
  summarise(mediana = median(MathAch))

g5 <- ggplot(MathAchieve, aes(x = Sex, y = MathAch)) +
  geom_boxplot(fill = "lightgreen", alpha = 0.5, colour = "darkgreen", coef = Inf) +
  geom_text(data = mediane5, aes(y = mediana, label = round(mediana, 2)),
            vjust = -0.5, size = 3) +
  scale_x_discrete(labels = oznake_spol) +
  labs(x = "Spol", y = "Dosežek pri matematiki (MathAch)",
       title = "Porazdelitev dosežkov pri matematiki glede na spol") +
  theme(plot.title = element_text(hjust = 0.5),
        axis.title = element_text(colour = "darkgreen", face = "bold"),
        axis.text.x = element_text(colour = "darkgreen", face = "bold"))

# 6. MEANSES za 10 šol z najvišjim povprečnim MathAch
top_10_schools <- MathAchieve %>%
  group_by(School) %>%
  summarise(avg_math_ach = mean(MathAch, na.rm = TRUE)) %>%
  arrange(desc(avg_math_ach)) %>%
  slice_head(n = 10) %>%
  pull(School) %>%
  as.character()

data_g6 <- MathAchieve %>%
  filter(School %in% top_10_schools) %>%
  group_by(School) %>%
  summarise(MEANSES = first(MEANSES)) %>%
  mutate(School = factor(School, levels = top_10_schools))

g6 <- ggplot(data_g6, aes(x = School, y = MEANSES, fill = School)) +
  geom_col(show.legend = FALSE) +
  geom_text(aes(label = round(MEANSES, 2)), vjust = -0.4, size = 3) +
  scale_fill_brewer(palette = "Paired") +
  labs(x = "Šola (urejeno po povprečnem dosežku pri matematiki)",
       y = "Povprečni SES na šoli (MEANSES)",
       title = "Povprečni SES za 10 šol z najvišjim dosežkom pri matematiki") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

# 7. Škatle z brki za teh 10 šol, z mediano (črno) in povprečjem (rdeče)
data_g7 <- MathAchieve %>%
  filter(School %in% top_10_schools) %>%
  mutate(School = factor(School, levels = top_10_schools))

statistike7 <- data_g7 %>%
  group_by(School) %>%
  summarise(mediana = median(MathAch), povprecje = mean(MathAch))

g7 <- ggplot(data_g7, aes(x = School, y = MathAch, fill = School)) +
  geom_boxplot(show.legend = FALSE) +
  geom_text(data = statistike7, aes(y = mediana, label = round(mediana, 1)),
            vjust = -0.5, size = 3) +
  geom_text(data = statistike7, aes(y = povprecje, label = round(povprecje, 1)),
            vjust = 1.5, size = 2.5, colour = "darkred", fontface = "bold") +
  scale_fill_brewer(palette = "Set3") +
  labs(x = "Šola (urejeno po povprečnem dosežku)",
       y = "Dosežek pri matematiki (MathAch)",
       title = "Porazdelitev dosežkov pri matematiki za 10 najboljših šol",
       caption = "Opomba: Zgornja vrednost je mediana, spodnja rdeča vrednost pa povprečje.") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        plot.caption = element_text(hjust = 0, face = "italic"))
