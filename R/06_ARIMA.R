# =============================================================================
# 06_ARIMA.R
# =============================================================================
# Script pour l'implémentation du modèle ARIMA
# Auteur : Data Scientist Senior
# Date : 2026-06-29
# =============================================================================

# Chargement des packages nécessaires
required_packages <- c(
  "tidyverse",
  "lubridate",
  "forecast",
  "tseries",
  "ggplot2",
  "here"
)

# Installation automatique des packages manquants
install_if_missing <- function(package) {
  if (!require(package, character.only = TRUE, quietly = TRUE)) {
    message(paste("Installation du package :", package))
    install.packages(package, repos = "https://cloud.r-project.org/")
    library(package, character.only = TRUE)
  } else {
    library(package, character.only = TRUE)
  }
}

invisible(lapply(required_packages, install_if_missing))

# =============================================================================
# CHARGEMENT DES DONNÉES
# =============================================================================

message("=== Chargement des données ===")

input_path <- here::here("data", "processed", "clean_data.rds")

if (!file.exists(input_path)) {
  stop("Fichier de données non trouvé. Exécutez d'abord 02_clean_data.R")
}

data <- readRDS(input_path)

message("Données chargées : ", nrow(data), " observations")

# =============================================================================
# PRÉPARATION DES DONNÉES POUR ARIMA
# =============================================================================

message("\n=== Préparation des données pour ARIMA ===")

# Variable cible : taux de chômage
target_var <- "unemployment_rate"

if (!target_var %in% colnames(data)) {
  stop("Variable cible non trouvée dans les données")
}

# Conversion en objet ts (time series)
ts_data <- ts(data[[target_var]], 
              frequency = 12, 
              start = c(year(min(data$date)), month(min(data$date))))

message("Série temporelle créée : ", start(ts_data), " à ", end(ts_data))

# Division en échantillon d'entraînement et de test
# 80% pour l'entraînement, 20% pour le test
n_train <- floor(0.8 * length(ts_data))
train_data <- ts_data[1:n_train]
test_data <- ts_data[(n_train + 1):length(ts_data)]

message("Échantillon d'entraînement : ", length(train_data), " observations")
message("Échantillon de test : ", length(test_data), " observations")

# =============================================================================
# ANALYSE DE LA SÉRIE
# =============================================================================

message("\n=== Analyse de la série ===")

# Décomposition saisonnière
decomp <- decompose(train_data, type = "additive")

# ACF et PACF
acf_result <- acf(train_data, main = "ACF - Taux de chômage", lag.max = 24)
pacf_result <- pacf(train_data, main = "PACF - Taux de chômage", lag.max = 24)

# =============================================================================
# SÉLECTION AUTOMATIQUE DU MODÈLE ARIMA
# =============================================================================

message("\n=== Sélection automatique du modèle ARIMA ===")

# Utilisation de auto.arima
arima_model <- auto.arima(
  train_data,
  seasonal = TRUE,
  stepwise = TRUE,
  trace = TRUE,
  approximation = FALSE,
  allowdrift = TRUE,
  allowmean = TRUE
)

message("\nModèle ARIMA sélectionné :")
print(arima_model)

message("\nParamètres du modèle :")
message("  - AR (p) : ", arima_model$arma[1])
message("  - Différenciation (d) : ", arima_model$arma[6])
message("  - MA (q) : ", arima_model$arma[2])
message("  - SAR (P) : ", arima_model$arma[3])
message("  - Différenciation saisonnière (D) : ", arima_model$arma[7])
message("  - SMA (Q) : ", arima_model$arma[4])
message("  - Période saisonnière : ", arima_model$arma[5])

# =============================================================================
# DIAGNOSTICS DU MODÈLE
# =============================================================================

message("\n=== Diagnostics du modèle ===")

# Résumé du modèle
summary(arima_model)

# Tests sur les résidus
residuals <- residuals(arima_model)

# Test de normalité des résidus (Jarque-Bera)
jarque_bera_test <- jarque.bera.test(residuals)
message("\nTest de Jarque-Bera sur les résidus :")
message("  Statistique : ", round(jarque_bera_test$statistic, 4))
message("  p-value : ", round(jarque_bera_test$p.value, 4))
message("  Interprétation : ", ifelse(jarque_bera_test$p.value < 0.05,
                                      "Résidus non normaux",
                                      "Résidus normaux"))

# Test de Ljung-Box (autocorrélation des résidus)
ljung_box_test <- Box.test(residuals, lag = 10, type = "Ljung-Box")
message("\nTest de Ljung-Box sur les résidus :")
message("  Statistique : ", round(ljung_box_test$statistic, 4))
message("  p-value : ", round(ljung_box_test$p.value, 4))
message("  Interprétation : ", ifelse(ljung_box_test$p.value < 0.05,
                                      "Autocorrélation présente",
                                      "Pas d'autocorrélation"))

# Graphiques de diagnostic
checkresiduals(arima_model)

# =============================================================================
# PRÉVISION
# =============================================================================

message("\n=== Prévision ===")

# Prévision sur l'échantillon de test
forecast_horizon <- length(test_data)
arima_forecast <- forecast(arima_model, h = forecast_horizon, level = c(80, 95))

message("Prévision sur ", forecast_horizon, " périodes")

# =============================================================================
# ÉVALUATION DU MODÈLE
# =============================================================================

message("\n=== Évaluation du modèle ===")

# Calcul des métriques d'erreur
actual_values <- as.numeric(test_data)
predicted_values <- as.numeric(arima_forecast$mean)

# RMSE
rmse <- sqrt(mean((actual_values - predicted_values)^2))
message("RMSE : ", round(rmse, 4))

# MAE
mae <- mean(abs(actual_values - predicted_values))
message("MAE : ", round(mae, 4))

# MAPE
mape <- mean(abs((actual_values - predicted_values) / actual_values)) * 100
message("MAPE : ", round(mape, 2), "%")

# MASE (Mean Absolute Scaled Error)
mase <- mae / mean(abs(diff(train_data)))
message("MASE : ", round(mase, 4))

# SMAPE
smape <- mean(2 * abs(actual_values - predicted_values) / (abs(actual_values) + abs(predicted_values))) * 100
message("SMAPE : ", round(smape, 2), "%")

# R² (coefficient de détermination)
ss_res <- sum((actual_values - predicted_values)^2)
ss_tot <- sum((actual_values - mean(actual_values))^2)
r_squared <- 1 - (ss_res / ss_tot)
message("R² : ", round(r_squared, 4))

# Sauvegarde des métriques
arima_metrics <- data.frame(
  model = "ARIMA",
  rmse = rmse,
  mae = mae,
  mape = mape,
  mase = mase,
  smape = smape,
  r_squared = r_squared,
  parameters = paste0("(", arima_model$arma[1], ",", arima_model$arma[6], ",", 
                      arima_model$arma[2], ")(", arima_model$arma[3], ",",
                      arima_model$arma[7], ",", arima_model$arma[4], ")")
)

write_csv(arima_metrics, here::here("outputs", "arima_metrics.csv"))
message("Métriques sauvegardées")

# =============================================================================
# VISUALISATIONS
# =============================================================================

message("\n=== Création des visualisations ===")

if (!dir.exists(here::here("figures"))) {
  dir.create(here::here("figures"), recursive = TRUE)
}

# Graphique de la prévision
forecast_plot <- autoplot(arima_forecast) +
  autolayer(test_data, series = "Données réelles") +
  autolayer(train_data, series = "Données d'entraînement") +
  labs(
    title = "Prévision ARIMA - Taux de chômage",
    subtitle = paste("RMSE =", round(rmse, 4), ", MAPE =", round(mape, 2), "%"),
    x = "Date",
    y = "Taux de chômage (%)"
  ) +
  theme_minimal()

ggsave(here::here("figures", "arima_forecast.png"), forecast_plot, 
       width = 14, height = 8, dpi = 300)
message("Graphique de prévision sauvegardé")

# Graphique des résidus
residuals_df <- data.frame(
  date = tail(data$date, length(residuals)),
  residuals = as.numeric(residuals)
)

residuals_plot <- ggplot(residuals_df, aes(x = date, y = residuals)) +
  geom_line(color = "steelblue") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  labs(
    title = "Résidus du modèle ARIMA",
    x = "Date",
    y = "Résidus"
  ) +
  theme_minimal()

ggsave(here::here("figures", "arima_residuals.png"), residuals_plot, 
       width = 14, height = 6, dpi = 300)
message("Graphique des résidus sauvegardé")

# =============================================================================
# PRÉVISION À LONG TERME
# =============================================================================

message("\n=== Prévision à long terme (12 mois) ===")

# Prévision sur 12 mois
long_term_forecast <- forecast(arima_model, h = 12, level = c(80, 95))

message("Prévisions à 12 mois :")
print(long_term_forecast)

# Graphique de la prévision à long terme
long_term_plot <- autoplot(long_term_forecast) +
  autolayer(ts_data, series = "Historique") +
  labs(
    title = "Prévision ARIMA à 12 mois - Taux de chômage",
    x = "Date",
    y = "Taux de chômage (%)"
  ) +
  theme_minimal()

ggsave(here::here("figures", "arima_long_term_forecast.png"), long_term_plot, 
       width = 14, height = 8, dpi = 300)
message("Graphique de prévision à long terme sauvegardé")

# =============================================================================
# SAUVEGARDE DU MODÈLE
# =============================================================================

message("\n=== Sauvegarde du modèle ===")

arima_results <- list(
  model = arima_model,
  train_data = train_data,
  test_data = test_data,
  forecast = arima_forecast,
  long_term_forecast = long_term_forecast,
  metrics = arima_metrics,
  residuals = residuals,
  diagnostics = list(
    jarque_bera = jarque_bera_test,
    ljung_box = ljung_box_test
  ),
  creation_date = Sys.time()
)

saveRDS(arima_results, here::here("outputs", "arima_model.rds"))
message("Modèle ARIMA sauvegardé")

# =============================================================================
# VALIDATION CROISÉE (Time Series Cross-Validation)
# =============================================================================

message("\n=== Validation croisée ===")

# Time Series Cross-Validation avec rolling forecast origin
cv_results <- tsCV(ts_data, 
                    forecastfunction = function(y, h) {
                      fit <- auto.arima(y)
                      forecast(fit, h = h)
                    },
                    h = 12)

# Calcul des erreurs de CV
cv_rmse <- sqrt(mean(cv_results^2, na.rm = TRUE))
cv_mae <- mean(abs(cv_results), na.rm = TRUE)

message("CV RMSE : ", round(cv_rmse, 4))
message("CV MAE : ", round(cv_mae, 4))

# Sauvegarde des résultats de CV
cv_metrics <- data.frame(
  model = "ARIMA_CV",
  cv_rmse = cv_rmse,
  cv_mae = cv_mae
)

write_csv(cv_metrics, here::here("outputs", "arima_cv_metrics.csv"))
message("Métriques de CV sauvegardées")

message("\n=== Modèle ARIMA terminé ===")
