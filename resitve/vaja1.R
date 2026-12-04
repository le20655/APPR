# Vaja 1 – vektorji, indeksi, matrike, datumi
# teme: osnove, vektorji, matrike, datumi
# Navodila nalog so tu le na kratko povzeta; izvirnik je na spletni učilnici.

# 1. Vsota kvadratov 1^2 + ... + n^2 za n = 100
n <- 100
sum((1:n)^2)                      # 338350 = n(n+1)(2n+1)/6

# 2. Na sodih mestih nasprotne vrednosti: 2, 5, 1, 7 -> 2, -5, 1, -7
v <- c(2, 5, 1, 7)
v * c(1, -1)                      # krajši vektor se ciklično ponovi

# 3. Komponente na sodih mestih (deluje za lihe in sode dolžine)
v <- c(3, 7, 1, 5, 9, 5, 5)
v[seq(2, length(v), by = 2)]      # 7 5 5
v[c(FALSE, TRUE)]                 # isto: logični indeks se ciklično ponovi

# 4. Samo pozitivne komponente
v <- -5:5
v[v > 0]

# 5. Obresti: pozitivna stanja +5 %, negativna +10 % (dolg se poveča)
stanja <- c(150, 50, -20, 0, 70, -60, 200)
stanja * ifelse(stanja > 0, 1.05, 1.10)
# 157.5 52.5 -22.0 0.0 73.5 -66.0 210.0

# 6. Matrika n × n z vektorjem d na diagonali in i izven nje
n <- 10
d <- seq(2, 11, length.out = n)
i <- 10
M <- matrix(i, n, n)
diag(M) <- d
M

# 7. Kolikokrat je 29. februar 1925–2025 padel na soboto ali nedeljo?
#    as.Date() z izrecnim formatom vrne NA za neobstoječ datum (neprestopna leta).
datumi <- as.Date(paste0(1925:2025, "-02-29"), format = "%Y-%m-%d")
datumi <- datumi[!is.na(datumi)]
# format(x, "%u") vrne dan v tednu kot število 1-7 (6 = sobota, 7 = nedelja),
# neodvisno od jezika sistema (weekdays() bi vrnil slovenska ali angleška imena)
sum(format(datumi, "%u") %in% c("6", "7"))   # 7 (vse sobote: 1936, 1948, ..., 2020)

# 8. Vsi petki 13. od rojstnega dne do danes
rojstni_dan <- as.Date("2006-01-01")          # vstavi svoj datum
dnevi <- seq(rojstni_dan, Sys.Date(), by = "day")
petki13 <- dnevi[format(dnevi, "%d") == "13" & format(dnevi, "%u") == "5"]
petki13

# 9. Vektorji
(3^(1:50)) / (1:50)                           # a)
paste0("A", 1:50)                             # b)
x <- seq(3, 6, by = 0.1)
exp(x) * sin(x)                               # c)

# 10. Ali je x > 2 praštevilo?
x <- 97
!(0 %in% (x %% 2:(x - 1)))                    # TRUE
# hitreje: delitelje je dovolj preveriti do sqrt(x)
all(x %% 2:floor(sqrt(x)) != 0)

# 11. Naključna vektorja x, y dolžine 250 s celimi števili iz [0, 999]
set.seed(1)
x <- sample(0:999, 250, replace = TRUE)
y <- sample(0:999, 250, replace = TRUE)
y[-1] - x[-250]                               # a) y2-x1, ..., y250-x249
sum(exp(-x[-1]) / (x[-250] + 10))             # b)

# 12. Črke
v <- LETTERS[1:4]
rep(v, each = 3)                              # a) A A A B B B ...
rep(v, times = 3)                             #    A B C D A B C D ...
sort(sample(letters, 10))                     # b)
izbor <- c(sample(letters, 5), sample(LETTERS, 5))
sort(izbor)                                   # c) sort ureja po jeziku (a A b B ...)
sort(izbor, decreasing = TRUE)                # d)

# 13. Zaporedna številka stolpca v Excelu (npr. XFD)
#     expand.grid spreminja PRVI stolpec najhitreje, zato zadnjo črko damo prvo.
ena <- LETTERS
dve <- with(expand.grid(b = LETTERS, a = LETTERS), paste0(a, b))
tri <- with(expand.grid(c = LETTERS, b = LETTERS, a = LETTERS), paste0(a, b, c))
stolpci <- c(ena, dve, tri)
which(stolpci == "XFD")                       # 16384
# Brez seznama: črke so števke v "26-iškem" sistemu brez ničle
stolpec_v_stevilko <- function(s) {
  cifre <- match(strsplit(s, "")[[1]], LETTERS)
  sum(cifre * 26^(rev(seq_along(cifre)) - 1))
}
stolpec_v_stevilko("XFD")                     # 16384
