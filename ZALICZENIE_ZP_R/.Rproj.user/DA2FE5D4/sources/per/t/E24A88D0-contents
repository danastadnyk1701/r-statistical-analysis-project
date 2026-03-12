# ==========================================
# 2) ZALICZENIE LAB
# Zadanie 2: wybierz dane liczbowe i dopasuj najlepszy rozkład
# Dane z Excela: data/dane_do_zaliczenia.xlsx, arkusz ROZKLAD
# Kryterium: AIC (najmniejsze = najlepsze)
# ==========================================

rm(list = ls())
library(readxl)
library(MASS)

# 1) Wczytanie danych
df <- read_excel("data/dane_do_zaliczenia.xlsx", sheet = "ROZKLAD")
x <- as.numeric(df$x)
x <- x[is.finite(x)]
x <- x[!is.na(x)]

cat("Liczba obserwacji:", length(x), "\n")
cat("Min/Max:", min(x), "/", max(x), "\n\n")

# 2) Dane dodatnie (potrzebne dla lognormal/gamma/weibull/exponential)
x_pos <- x[x > 0]

# 3) AIC dla fitdistr (liczymy ręcznie)
AIC_fitdistr <- function(fit) {
  k <- length(fit$estimate)
  2*k - 2*fit$loglik
}

safe_fit <- function(expr) {
  tryCatch(expr, error = function(e) NULL)
}

fits <- list()
aic  <- c()

# Dopasowania
fits$normal <- safe_fit(fitdistr(x, "normal"))
if (!is.null(fits$normal)) aic["normal"] <- AIC_fitdistr(fits$normal)

fits$lognormal <- safe_fit(fitdistr(x_pos, "lognormal"))
if (!is.null(fits$lognormal)) aic["lognormal"] <- AIC_fitdistr(fits$lognormal)

fits$exponential <- safe_fit(fitdistr(x_pos, "exponential"))
if (!is.null(fits$exponential)) aic["exponential"] <- AIC_fitdistr(fits$exponential)

fits$gamma <- safe_fit(fitdistr(x_pos, "gamma"))
if (!is.null(fits$gamma)) aic["gamma"] <- AIC_fitdistr(fits$gamma)

fits$weibull <- safe_fit(fitdistr(x_pos, "weibull"))
if (!is.null(fits$weibull)) aic["weibull"] <- AIC_fitdistr(fits$weibull)

# 4) Wynik AIC i wybór najlepszego rozkładu
aic_sorted <- sort(aic)
print(aic_sorted)

best <- names(aic_sorted)[1]
cat("\nNajlepszy rozkład wg AIC:", best, "\n")
cat("Parametry dopasowania:\n")
print(fits[[best]])

# 5) Wykres histogram + gęstość dopasowania (do screena)
hist(x, breaks = "FD", probability = TRUE,
     main = paste("Histogram danych + dopasowanie:", best),
     xlab = "x", col = "gray90", border = "white")

xx <- seq(min(x), max(x), length.out = 400)

if (best == "normal") {
  mu <- fits$normal$estimate["mean"]
  sd <- fits$normal$estimate["sd"]
  lines(xx, dnorm(xx, mean = mu, sd = sd), col = "blue", lwd = 3)
}

if (best == "lognormal") {
  mlog <- fits$lognormal$estimate["meanlog"]
  slog <- fits$lognormal$estimate["sdlog"]
  lines(xx, dlnorm(xx, meanlog = mlog, sdlog = slog), col = "blue", lwd = 3)
}

if (best == "exponential") {
  rate <- fits$exponential$estimate["rate"]
  lines(xx, dexp(xx, rate = rate), col = "blue", lwd = 3)
}

if (best == "gamma") {
  shape <- fits$gamma$estimate["shape"]
  rate  <- fits$gamma$estimate["rate"]
  lines(xx, dgamma(xx, shape = shape, rate = rate), col = "blue", lwd = 3)
}

if (best == "weibull") {
  shape <- fits$weibull$estimate["shape"]
  scale <- fits$weibull$estimate["scale"]
  lines(xx, dweibull(xx, shape = shape, scale = scale), col = "blue", lwd = 3)
}

legend("topright", legend = "gęstość dopasowania", lwd = 3, col = "blue", bty = "n")

# --- WERYFIKACJA: ECDF vs CDF dla rozkładu gamma (SCREEN do raportu) ---
shape <- fits$gamma$estimate["shape"]
rate  <- fits$gamma$estimate["rate"]

plot(ecdf(x), main="ECDF (empiryczna) vs CDF (gamma)",
     xlab="x", ylab="F(x)")
xx <- seq(min(x), max(x), length.out = 400)
lines(xx, pgamma(xx, shape=shape, rate=rate), lwd=2)
legend("bottomright", legend=c("ECDF (dane)", "CDF gamma (model)"),
       lwd=c(1,2), bty="n")
