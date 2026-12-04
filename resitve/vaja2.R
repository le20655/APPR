# Vaja 2 in 3 – seznami in funkcije
# teme: osnove, funkcije, seznami, vektorizacija
# Navodila nalog so tu le na kratko povzeta; izvirnik je na spletni učilnici.

library(dplyr)

# 1. Seznam s
s <- list(x = 1:5, y = 2:6, z = 3:7)
length(unique(sapply(s, length))) == 1   # a) vsi elementi enako dolgi? TRUE
sapply(s, sum)                           # b) x 15, y 20, z 25
s$norms <- rnorm(10)                     # c)
str(s)

# 2. Komponente na sodih mestih
sodi <- function(v) v[seq_along(v) %% 2 == 0]
sodi(c(3, 7, 1, 5, 9, 5, 5))             # 7 5 5

# 3. Ime datoteke s privzeto končnico
ime_datoteke <- function(ime, koncnica = "csv") paste(ime, koncnica, sep = ".")
ime_datoteke("vaje2", "R")               # "vaje2.R"
ime_datoteke("tabela")                   # "tabela.csv"

# 4. Praštevila med m in n
je_prastevilo <- function(x) x >= 2 && all(x %% seq_len(floor(sqrt(x)))[-1] != 0)
prastevila.med <- function(m, n) {
  kandidati <- m:n
  kandidati[sapply(kandidati, je_prastevilo)]
}
prastevila.med(1, 30)                    # 2 3 5 7 11 13 17 19 23 29

# 5. Vsota praštevil med m in n
vsota.prastevil.med <- function(m, n) sum(prastevila.med(m, n))
vsota.prastevil.med(1, 100)              # 1060

# 6. DDV za eno kategorijo
DDV <- function(kategorija) {
  switch(kategorija,
         A = "5%",
         B = "9.5%",
         C = "22%",
         "neznan vhod")
}
DDV("A")                                 # "5%"
DDV("E")                                 # "neznan vhod"

# 7. DDV za vektor kategorij
DDV.v <- function(kategorije) {
  case_when(
    kategorije == "A" ~ "5%",
    kategorije == "B" ~ "9.5%",
    kategorije == "C" ~ "22%",
    .default = "neznan vhod"
  )
}
DDV.v(c("A", "A", "C", "B", "C", "D"))
# Alternativi: sapply(kategorije, DDV) ali Vectorize(DDV)(kategorije)

# 8. Kvalitativni odvodi: predznak razlike sosednjih elementov
kvalitativni_odvodi <- function(x) sign(diff(x))
kvalitativni_odvodi(c(3, 1, 1, 2))       # -1 0 1

# 9. Ekstremi: element, večji ali manjši od obeh sosedov.
#    Lokalni ekstrem je tam, kjer se predznak odvoda spremeni (produkt < 0).
ekstremi <- function(x, indeksi = FALSE) {
  odv <- sign(diff(x))
  mesta <- which(head(odv, -1) * tail(odv, -1) < 0) + 1
  # Navodilo dobesedno pravi obratno (TRUE -> vrednosti), a ime argumenta
  # kaže, da gre za tipkarsko napako: indeksi = TRUE vrne indekse.
  if (indeksi) mesta else x[mesta]
}
x <- c(-1, -3, -5, -3, -1, 1, 3, 5, 3, 1)
ekstremi(x)                              # -5 5
ekstremi(x, indeksi = TRUE)              # 3 8

# 10. Drseče povprečje širine 3 (brez zanke)
drsece_povprecje_3 <- function(x) {
  n <- length(x)
  (x[1:(n - 2)] + x[2:(n - 1)] + x[3:n]) / 3
}
drsece_povprecje_3(c(1:5, 6:1))          # 2 3 4 5 5.333 5 4 3 2

# 11. Drseče povprečje širine k z razliko kumulativnih vsot
drsece_povprecje <- function(x, k) {
  kum <- cumsum(c(0, x))
  (kum[(k + 1):length(kum)] - kum[1:(length(kum) - k)]) / k
}
drsece_povprecje(c(1:5, 6:1), 3)         # enako kot zgoraj
drsece_povprecje(1:10, 4)                # 2.5 3.5 ... 8.5
