# ==========================================
# 1) ZALICZENIE LAB
# Zadanie 1: oblicz całkę z wybranej funkcji
# Funkcja: logistyczna N(t) (jak w materiałach)
# Dane z Excela: data/dane_do_zaliczenia.xlsx, arkusz CALKA
# ==========================================

rm(list = ls())
library(readxl)

# 1) Wczytanie parametrów
param <- read_excel("data/dane_do_zaliczenia.xlsx", sheet = "CALKA")

K    <- as.numeric(param$wartosc[param$parametr == "K"])
N0   <- as.numeric(param$wartosc[param$parametr == "N0"])
R    <- as.numeric(param$wartosc[param$parametr == "R"])
tmin <- as.numeric(param$wartosc[param$parametr == "t_min"])
tmax <- as.numeric(param$wartosc[param$parametr == "t_max"])

# 2) Definicja funkcji logistycznej (zgodna z materiałami)
N_logistic <- function(t) {
  (K * N0 * exp(R * t)) / (K + N0 * (exp(R * t) - 1))
}

# 3) Obliczenie całki
wynik <- integrate(N_logistic, lower = tmin, upper = tmax, subdivisions = 1000L)

print(wynik)
cat("\nWartość całki (pole pod krzywą) =", wynik$value, "\n")
cat("Szacowany błąd bezwzględny       =", wynik$abs.error, "\n")

# 4) Wykres (do screena)
t_seq <- seq(tmin, tmax, by = 1)
plot(t_seq, N_logistic(t_seq),
     type = "l", lwd = 3, col = "blue",
     main = "Funkcja logistyczna N(t) i przedział całkowania",
     xlab = "t", ylab = "N(t)")
abline(v = c(tmin, tmax), lty = 2, col = "gray40")
mtext(paste0("Całka ≈ ", round(wynik$value, 3)), side = 3, line = 0.5)

