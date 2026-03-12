# ==========================================
# ZAL ZP – pełna analiza danych
# Metoda: regresja liniowa (zgodnie z materiałami prowadzącego)
# Dane: data/dane_do_zaliczenia.xlsx, arkusz REGRESJA
# ==========================================

rm(list = ls())

library(readxl)
library(lmtest)
library(MASS)
library(car)
rmse <- function(actual, predicted) sqrt(mean((actual - predicted)^2))


# 1) Wczytanie danych
dane <- read_excel("data/dane_do_zaliczenia.xlsx", sheet = "REGRESJA")
dane <- na.omit(data.frame(dane))

cat("Wymiary danych (wiersze, kolumny): ", nrow(dane), ncol(dane), "\n\n")
print(head(dane))

# 2) Macierz korelacji pomiędzy zmiennymi niezależnymi
l1 <- ncol(dane)
D <- cor(na.omit(dane[2:l1]), method = "pearson")
D_det <- det(as.matrix(D))

cat("\nDeterminant macierzy korelacji zmiennych X (det(D)) =", D_det, "\n")
if (D_det != 0) cat("Z1 spełnione: brak idealnej zależności liniowej.\n")
if (D_det == 0) cat("Uwaga: zależność liniowa między zmiennymi niezależnymi.\n")

# 3) Korelacje Xi vs Y (jak w materiale)
K <- data.frame(cecha = names(dane)[2:l1], R = NA, p_value = NA, istotny = NA)

for (i in 2:l1) {
  test <- cor.test(dane[,1], dane[,i], method = "pearson")
  K$R[i-1] <- round(test$estimate, 3)
  K$p_value[i-1] <- round(test$p.value, 5)
  K$istotny[i-1] <- ifelse(test$p.value < 0.05, "yes", "no")
}

cat("\nKorelacje Xi vs y:\n")
print(K)

# 4) Model bazowy (z wyrazem wolnym)
model_full <- lm(y ~ ., data = dane)
cat("\n--- PODSUMOWANIE: model pełny ---\n")
print(summary(model_full))

# 5) Selekcja zmiennych – stepAIC (direction = both)
step_model <- stepAIC(model_full, direction = "both", trace = FALSE)
cat("\n--- PODSUMOWANIE: model po selekcji stepAIC ---\n")
print(summary(step_model))

# 6) Współliniowość – VIF
cat("\n--- VIF (Variance Inflation Factor) ---\n")
print(vif(step_model))

# 7) Testy założeń (jak w materiale)
cat("\n--- Shapiro-Wilk normalność reszt ---\n")
SW <- shapiro.test(step_model$residuals)
print(SW)
cat(ifelse(SW$p.value > 0.05, "Wniosek: reszty ~ normalne.\n", "Wniosek: reszty nienormalne.\n"))

cat("\n--- Breusch-Pagan heteroskedastyczność ---\n")
BP <- bptest(step_model)
print(BP)
cat(ifelse(BP$p.value > 0.05, "Wniosek: brak heteroskedastyczności.\n", "Wniosek: jest heteroskedastyczność.\n"))

cat("\n--- Durbin-Watson autokorelacja reszt ---\n")
DW <- dwtest(step_model)
print(DW)
cat(ifelse(DW$p.value > 0.05, "Wniosek: brak autokorelacji reszt.\n", "Wniosek: jest autokorelacja reszt.\n"))

# 8) Predykcja + RMSE + wykres (real vs pred)
pred <- predict(step_model, newdata = dane)
RMSE_val <- rmse(dane$y, pred)

cat("\nRMSE =", RMSE_val, "\n")

plot(dane$y, type = "l", lwd = 2,
     main = "Zestawienie: wartości rzeczywiste vs predykcja (model końcowy)",
     xlab = "Obserwacja", ylab = "y")
lines(pred, lwd = 2)
legend("topleft", legend = c("real", "pred"),
       lty = c(1,1), lwd = c(2,2), bty = "n")
