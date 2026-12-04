# Vaja 0 – delo v konzoli, aritmetika, posebne vrednosti
# teme: osnove, stevila

# 1.
12345679 * 9          # 111111111
7 * (1 + 2 + 3)       # 42

# 2. Vnos "3 + (4" ostane odprt (konzola kaže "+").
#    Zaključimo ga z ")" in Enter; prekinemo ga z Esc (RStudio) oz. Ctrl+C (terminal).

# 3. Puščici gor/dol brskata po zgodovini; Ctrl+R / zavihek History v RStudiu.

# 4.
9 * 98765432          # 888888888
(1 + 2 + 3) * (3 + 4) # 42
sin(pi / 4)           # 0.7071068 = sqrt(2)/2

# 5. ?rnorm – generira n naključnih števil iz normalne porazdelitve N(mean, sd).
rnorm(5)
rnorm(3, mean = 10, sd = 2)

# 6.
x <- 5
y <- 6
z <- x + y
z                     # 11

# 7.
a <- sqrt(2) / 2
fi <- asin(a)          # pi/4
4 * fi                 # pi
sin(fi)^2 + cos(fi)^2  # 1
sin(fi)^2 + cos(fi)^2 - 1   # ~1e-16 ali 0: napaka zaokroževanja v plavajoči vejici

# 8. round – najbližje; ceiling – navzgor; floor – navzdol;
#    trunc – proti 0; signif – na dano število značilnih mest.
c(round(13.2), round(13.7), ceiling(13.2), ceiling(13.7), floor(13.2), floor(13.7))
c(trunc(-1.8), floor(-1.8))     # -1  -2  (razlika pri negativnih)
signif(123456, 2)               # 120000

# 9. IEC 60559: polovice se zaokrožijo na sodo število ("banker's rounding").
round(c(12.5, 13.5, 14.5, 15.5))  # 12 14 14 16

# 10.
round(1 / pi, digits = 3)       # 0.318

# 11.–12. Kompleksna števila
1 + 3i
sqrt(3i)
exp(pi * 1i)            # -1+0i (Eulerjeva identiteta, imaginarni del ~1e-16)
sqrt(-1)                # NaN (z opozorilom) ...
sqrt(as.complex(-1))    # ... toda 0+1i
3 + (2 + 3i) - (4 + 3i) # 1+0i

# 13. Inf
c(3 + Inf, 1 / 0, -3 * Inf, Inf + Inf, 2^10000)
is.finite(c(1, Inf, NA, NaN))   # TRUE FALSE FALSE FALSE

# 14. NaN in NA
c(Inf - Inf, 0 * Inf, 0 / 0)    # NaN NaN NaN
NaN * 0                         # NaN
is.na(NaN)                      # TRUE  – NaN je tudi "manjkajoč"
is.nan(NA)                      # FALSE – NA pa ni NaN
NA > 1                          # NA
sum(c(1, NA, 3))                # NA
sum(c(1, NA, 3), na.rm = TRUE)  # 4
