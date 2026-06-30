# =============================================================================
# 07_ARIMAX.R
# =============================================================================
# Script pour l'implémentation du modèle ARIMAX (ARIMA avec variables exogènes)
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
# PRÉPARATION DES DONNÉES POUR ARIMAX
# =============================================================================

message("\n=== Préparation des données pour ARIMAX ===")

# Variable cible : taux de chômage
target_var <- "unemployment_rate"

if (!target_var %in% colnames(data)) {
  stop("Variable cible non trouvée dans les données")
}

# Variables exogènes potentielles
exog_vars <- c("gdp", "inflation", "interest_rate", "industrial_production", 
               "consumption", "consumer_confidence")

# Filtrer les variables disponibles
available_exog <- exog_vars[exog_vars %in% colnames(data)]
message("Variables exogènes disponibles : ", paste(available_exog, collapse = ", "))

if (length(available_exog) == 0) {
  stop("Aucune variable exogène disponible")
}

# Conversion en objet ts
ts_data <- ts(data[[target_var]], 
              frequency = 12, 
              start = c(year(min(data$date)), month(min(data$date))))

# Matrice des variables exogènes
exog_matrix <- data %>%
  select(all_of(available_exog)) %>%
  as.matrix()
ts_exog <- ts(exog_matrix, 
              frequency = 12, 
              start = c(year(min(data$date)), month(min(data$date))))

message("Série temporelle créée : ", start(ts_data), " à ", end(ts_data))

# Division en échantillon d'entraînement et de test
n_train <- floor(0.8 * length(ts_data))
train_data <- ts_data[1:n_train]
test_data <- ts_data[(n_train + 1):length(ts_data)]

train_exog <- ts_exog[1:n_train, ]
test_exog <- ts_exog[(n_train + 1):length(ts_data), ]

message("Échantillon d'entraînement : ", length(train_data), " observations")
message("Échantillon de test : ", length(test_data), " observations")

# =============================================================================
# SÉLECTION DES VARIABLES EXOGÈNES
# =============================================================================

message("\n=== Sélection des variables exogènes ===")

# Analyse de corrélation avec la variable cible
correlations <- data %>%
  select(all_of(c(target_var, available_exog))) %>%
  cor(use = "pairwise.complete.obs")

target_cor <- correlations[target_var, available_exog]
message("Corrélation avec le taux de chômage :")
print(round(target_cor, 4))

# Sélection des variables avec corrélation significative (|r| > 0.3)
selected_exog <- names(target_cor[abs(target_cor) > 0.3])
if (length(selected_exog) == 0) {
  selected_exog <- available_exog[1:min(3, length(available_exog))]
  message("Utilisation des 3 premières variables exogènes")
} else {
  message("Variables exogènes sélectionnées : ", paste(selected_exog, collapse = ", "))
}

# Mise à jour de la matrice exogène
train_exog_selected <- train_exog[, colnames(train_exog) %in% selected_exog, drop = FALSE]
test_exog_selected <- test_exog[, colnames(test_exog) %in% selected_exog, drop = FALSE]

# =============================================================================
# MODÈLE ARIMAX
# =============================================================================

message("\n=== Modèle ARIMAX ===")

# Utilisation de auto.arima avec variables exogènes
arimax_model <- auto.arima(
  train_data,
  xreg = train_exog_selected,
  seasonal = TRUE,
  stepwise = TRUE,
  trace = TRUE,
  approximation = FALSE,
  allowdrift = TRUE,
  allowmean = TRUE
)

message("\nModèle ARIMAX sélectionné :")
print(arimax_model)

message("\nParamètres du modèle :")
message("  - AR (p) : ", arimax_model$arma[1])
message("  - Différenciation (d) : ", arimax_model$arma[6])
message("  - MA (q) : ", arimax_model$arma[2])
message("  - SAR (P) : ", arimax_model$arma[3])
message("  - Différenciation saisonnière (D) : ", arimax_model$arma[7])
message("  - SMA (Q) : ", arimax_model$arma[4])
message("  - Période saisonnière : ", arimax_model$arma[5])
message("  - Variables exogènes : ", paste(colnames(train_exog_selected), collapse = ", "))

# =============================================================================
# DIAGNOSTICS DU MODÈLE
# =============================================================================

message("\n=== Diagnostics du modèle ===")

# Résumé du modèle
summary(arimax_model)

# Tests sur les résidus
residuals <- residuals(arimax_model)

# Test de normalité des résidus
jarque_bera_test <- jarque.bera.test(residuals)
message("\nTest de Jarque-Bera sur les résidus :")
message("  Statistique : ", round(jarque_bera_test$statistic, 4))
message("  p-value : ", round(jarque_bera_test$p.value, 4))
message("  Interprétation : ", ifelse(jarque_bera_test$p.value < 0.05,
                                      "Résidus non normaux",
                                      "Résidus normaux"))

# Test de Ljung-Box
ljung_box_test <- Box.test(residuals, lag = 10, type = "Ljung-Box")
message("\nTest de Ljung-Box sur les résidus :")
message("  Statistique : ", round(ljung_box_test$statistic, 4))
message("  p-value : ", round(ljung_box_test$p.value, 4))
message("  Interprétation : ", ifelse(ljung_box_test$p.value < 0.05,
                                      "Autocorrélation présente",
                                      "Pas d'autocorrélation"))

# Graphiques de diagnostic
checkresiduals(arimax_model)

# =============================================================================
# PRÉVISION
# =============================================================================

message("\n=== Prévision ===")

# Prévision sur l'échantillon de test
forecast_horizon <- length(test_data)
arimax_forecast <- forecast(arimax_model, 
                            xreg = test_exog_selected, 
                            h = forecast_horizon, 
                            level = c(80, 95))

message("Prévision sur ", forecast_horizon, " périodes")

# =============================================================================
# ÉVALUATION DU MODÈLE
# =============================================================================

message("\n=== Évaluation du modèle ===")

# Calcul des métriques d'erreur
actual_values <- as.numeric(test_data)
predicted_values <- as.numeric(arimax_forecast$mean)

# RMSE
rmse <- sqrt(mean((actual_values - predicted_values)^2))
message("RMSE : ", round(rmse, 4))

# MAE
mae <- mean(abs(actual_values - predicted_values))
message("MAE : ", round(mae, 4))

# MAPE
mape <- mean(abs((actual_values - predicted_values) / actual_values)) * 100
message("MAPE : ", round(mape, 2), "%")

# MASE
mase <- mae / mean(abs(diff(train_data)))
message("MASE : ", round(mase, 4))

# SMAPE
smape <- mean(2 * abs(actual_values - predicted_values) / (abs(actual_values) + abs(predicted_values))) * 100
message("SMAPE : ", round(smape, 2), "%")

# R²
ss_res <- sum((actual_values - predicted_values)^2)
ss_tot <- sum((actual_values - mean(actual_values))^2)
r_squared <- 1 - (ss_res / ss_tot)
message("R² : ", round(r_squared, 4))

# Importance des variables exogènes (coefficients)
if (!is.null(coef(arimax_model))) {
  message("\nCoefficients des variables exogènes :")
  exog_coefs <- coef(arimax_model)[grepl("xreg", names(coef(arimax_model)))]
  if (length(exog_coefs) > 0) {
    print(round(exog_coefs, 4))
  }
}

# Sauvegarde des métriques
arimax_metrics <- data.frame(
  model = "ARIMAX",
  rmse = rmse,
  mae = mae,
  mape = mape,
  mase = mase,
  smape = smape,
  r_squared = r_squared,
  parameters = paste0("(", arimax_model$arma[1], ",", arimax_model$arma[6], ",", 
                      arimax_model$arma[2], ")(", arimax_model$arma[3], ",",
                      arimax_model$arma[7], ",", arimax_model$arma[4], ")"),
  exog_vars = paste(selected_exog, collapse = ", ")
)

write_csv(arimax_metrics, here::here("outputs", "arimax_metrics.csv"))
message("Métriques sauvegardées")

# =============================================================================
# VISUALISATIONS
# =============================================================================

message("\n=== Création des visualisations ===")

if (!dir.exists(here::here("figures"))) {
  dir.create(here::here("figures"), recursive = TRUE)
}

# Graphique de la prévision
forecast_plot <- autoplot(arimax_forecast) +
  autolayer(test_data, series = "Données réelles") +
  autolayer(train_data, series = "Données d'entraînement") +
  labs(
    title = "Prévision ARIMAX - Taux de chômage",
    subtitle = paste("RMSE =", round(rmse, 4), ", MAPE =", round(mape, 2), "%"),
    x = "Date",
    y = "Taux de chômage (%)"
  ) +
  theme_minimal()

ggsave(here::here("figures", "arimax_forecast.png"), forecast_plot, 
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
    title = "Résidus du modèle ARIMAX",
    x = "Date",
    y = "Résidus"
  ) +
  theme_minimal()

ggsave(here::here("figures", "arimax_residuals.png"), residuals_plot, 
       width = 14, height = 6, dpi = 300)
message("Graphique des résidus sauvegardé")

# =============================================================================
# PRÉVISION À LONG TERME
# =============================================================================

message("\n=== Prévision à long terme (12 mois) ===")

# Pour la prévision à long terme, nous avons besoin des valeurs futures des variables exogènes
# Nous utiliserons les dernières valeurs disponibles comme approximation
last_exog_values <- tail(train_exog_selected, 1)
future_exog <- matrix(rep(last_exog_values, 12), nrow = 12, byrow = TRUE)
colnames(future_exog) <- colnames(train_exog_selected)
future_exog_ts <- ts(future_exog, frequency = 12, start = c(end(train_data)[1], end(train_data)[2] + 1))

long_term_forecast <- forecast(arimax_model, 
                                xreg = future_exog_ts, 
                                h = 12, 
                                level = c(80, 95))

message("Prévisions à 12 mois :")
print(long_term_forecast)

# Graphique de la prévision à long terme
long_term_plot <- autoplot(long_term_forecast) +
  autolayer(ts_data, series = "Historique") +
  labs(
    title = "Prévision ARIMAX à 12 mois - Taux de chômage",
    subtitle = paste("Variables exogènes :", paste(selected_exog, collapse = ", ")),
    x = "Date",
    y = "Taux de chômage (%)"
  ) +
  theme_minimal()

ggsave(here::here("figures", "arimax_long_term_forecast.png"), long_term_plot, 
       width = 14, height = 8, dpi = 300)
message("Graphique de prévision à long terme sauvegardé")

# =============================================================================
# SAUVEGARDE DU MODÈLE
# =============================================================================

message("\n=== Sauvegarde du modèle ===")

arimax_results <- list(
  model = arimax_model,
  train_data = train_data,
  test_data = test_data,
  train_exog = train_exog_selected,
  test_exog = test_exog_selected,
  selected_exog = selected_exog,
  forecast = arimax_forecast,
  long_term_forecast = long_term_forecast,
  metrics = arimax_metrics,
  residuals = residuals,
  diagnostics = list(
    jarque_bera = jarque_bera_test,
    ljung_box = ljung_box_test
  ),
  creation_date = Sys.time()
)

saveRDS(arimax_results, here::here("outputs", "arimax_model.rds"))
message("Modèle ARIMAX sauvegardé")

message("\n=== Modèle ARIMAX terminé ===")
