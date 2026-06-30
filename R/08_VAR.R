# =============================================================================
# 08_VAR.R
# =============================================================================
# Script pour l'implémentation du modèle VAR (Vector Autoregression)
# Auteur : Data Scientist Senior
# Date : 2026-06-29
# =============================================================================

# Chargement des packages nécessaires
required_packages <- c(
  "tidyverse",
  "lubridate",
  "vars",
  "tseries",
  "ggplot2",
  "gridExtra",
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
# PRÉPARATION DES DONNÉES POUR VAR
# =============================================================================

message("\n=== Préparation des données pour VAR ===")

# Sélection des variables pour le modèle VAR
# Variables macroéconomiques clés
var_vars <- c("unemployment_rate", "gdp", "inflation", "interest_rate", 
              "industrial_production", "consumption")

# Filtrer les variables disponibles
available_vars <- var_vars[var_vars %in% colnames(data)]
message("Variables disponibles pour VAR : ", paste(available_vars, collapse = ", "))

if (length(available_vars) < 2) {
  stop("Au moins 2 variables sont nécessaires pour un modèle VAR")
}

# Conversion en objet ts
var_data <- data %>%
  select(all_of(available_vars)) %>%
  as.matrix()

ts_var_data <- ts(var_data, 
                  frequency = 12, 
                  start = c(year(min(data$date)), month(min(data$date))))

message("Série temporelle multivariée créée : ", start(ts_var_data), " à ", end(ts_var_data))

# Division en échantillon d'entraînement et de test
n_train <- floor(0.8 * nrow(ts_var_data))
train_data <- ts_var_data[1:n_train, ]
test_data <- ts_var_data[(n_train + 1):nrow(ts_var_data), ]

message("Échantillon d'entraînement : ", nrow(train_data), " observations")
message("Échantillon de test : ", nrow(test_data), " observations")

# =============================================================================
# SÉLECTION DU LAG OPTIMAL
# =============================================================================

message("\n=== Sélection du lag optimal ===")

# Sélection du lag optimal avec différents critères
lag_selection <- VARselect(train_data, lag.max = 12, type = "both")

message("Lag optimal selon différents critères :")
message("  - AIC : ", lag_selection$selection["AIC(n)"])
message("  - HQ : ", lag_selection$selection["HQ(n)"])
message("  - SC : ", lag_selection$selection["SC(n)"])
message("  - FPE : ", lag_selection$selection["FPE(n)"])

# Utilisation du critère AIC (plus conservatif)
optimal_lag <- lag_selection$selection["AIC(n)"]
message("Lag sélectionné (AIC) : ", optimal_lag)

# =============================================================================
# ESTIMATION DU MODÈLE VAR
# =============================================================================

message("\n=== Estimation du modèle VAR ===")

var_model <- VAR(train_data, p = optimal_lag, type = "both")

message("Modèle VAR estimé avec lag = ", optimal_lag)
summary(var_model)

# =============================================================================
# DIAGNOSTICS DU MODÈLE
# =============================================================================

message("\n=== Diagnostics du modèle ===")

# Tests de stabilité
stability_test <- stability(var_model, type = "OLS-CUSUM")
message("Test de stabilité :")
print(stability_test)

# Tests de normalité des résidus
serial_test <- serial.test(var_model, lags.pt = 12, type = "PT.asymptotic")
message("\nTest d'autocorrélation (Portmanteau) :")
print(serial_test)

# Test de normalité
normality_test <- normality.test(var_model)
message("\nTest de normalité des résidus :")
print(normality_test)

# Test d'hétéroscédasticité
arch_test <- arch.test(var_model, lags.multi = 12)
message("\nTest ARCH (hétéroscédasticité) :")
print(arch_test)

# =============================================================================
# ANALYSE DE LA CAUSALITÉ DE GRANGER
# =============================================================================

message("\n=== Causalité de Granger ===")

# Test de causalité de Granger
causality_test <- causality(var_model, cause = "unemployment_rate")
message("Causalité du taux de chômage vers les autres variables :")
print(causality_test)

# =============================================================================
# FONCTIONS DE RÉPONSE IMPULSIONNELLE
# =============================================================================

message("\n=== Fonctions de réponse impulsionnelle ===")

# Réponse impulsionnelle orthogonale
irf_results <- irf(var_model, impulse = "unemployment_rate", 
                   response = available_vars, n.ahead = 24, 
                   ortho = TRUE, cumulative = FALSE)

message("Réponse impulsionnelle du taux de chômage :")
print(irf_results)

# Graphique des fonctions de réponse impulsionnelle
irf_plot <- plot(irf_results)
message("Graphique IRF généré")

# =============================================================================
# DÉCOMPOSITION DE LA VARIANCE
# =============================================================================

message("\n=== Décomposition de la variance ===")

# Décomposition de la variance de l'erreur de prévision
fevd_results <- fevd(var_model, n.ahead = 24)

message("Décomposition de la variance :")
print(fevd_results)

# Graphique de la décomposition de la variance
fevd_plot <- plot(fevd_results)
message("Graphique FEVD généré")

# =============================================================================
# PRÉVISION
# =============================================================================

message("\n=== Prévision ===")

# Prévision sur l'échantillon de test
forecast_horizon <- nrow(test_data)
var_forecast <- predict(var_model, n.ahead = forecast_horizon, ci = 0.95)

message("Prévision sur ", forecast_horizon, " périodes")

# =============================================================================
# ÉVALUATION DU MODÈLE
# =============================================================================

message("\n=== Évaluation du modèle ===")

# Évaluation pour chaque variable
evaluation_results <- data.frame(
  variable = character(),
  rmse = numeric(),
  mae = numeric(),
  mape = numeric(),
  r_squared = numeric(),
  stringsAsFactors = FALSE
)

for (i in 1:ncol(test_data)) {
  var_name <- colnames(test_data)[i]
  actual_values <- as.numeric(test_data[, i])
  predicted_values <- as.numeric(var_forecast$fcst[[i]][, "fcst"])
  
  # RMSE
  rmse <- sqrt(mean((actual_values - predicted_values)^2, na.rm = TRUE))
  
  # MAE
  mae <- mean(abs(actual_values - predicted_values), na.rm = TRUE)
  
  # MAPE
  mape <- mean(abs((actual_values - predicted_values) / actual_values), na.rm = TRUE) * 100
  
  # R²
  ss_res <- sum((actual_values - predicted_values)^2, na.rm = TRUE)
  ss_tot <- sum((actual_values - mean(actual_values, na.rm = TRUE))^2, na.rm = TRUE)
  r_squared <- 1 - (ss_res / ss_tot)
  
  evaluation_results <- rbind(evaluation_results, data.frame(
    variable = var_name,
    rmse = rmse,
    mae = mae,
    mape = mape,
    r_squared = r_squared,
    stringsAsFactors = FALSE
  ))
  
  message(paste("\nVariable :", var_name))
  message("  RMSE : ", round(rmse, 4))
  message("  MAE : ", round(mae, 4))
  message("  MAPE : ", round(mape, 2), "%")
  message("  R² : ", round(r_squared, 4))
}

# Évaluation spécifique pour le taux de chômage
if ("unemployment_rate" %in% evaluation_results$variable) {
  unemployment_eval <- evaluation_results %>%
    filter(variable == "unemployment_rate")
  
  var_metrics <- data.frame(
    model = "VAR",
    rmse = unemployment_eval$rmse,
    mae = unemployment_eval$mae,
    mape = unemployment_eval$mape,
    mase = unemployment_eval$mae / mean(abs(diff(train_data[, "unemployment_rate"]))),
    smape = mean(2 * abs(as.numeric(test_data[, "unemployment_rate"]) - 
                        as.numeric(var_forecast$fcst[["unemployment_rate"]][, "fcst"])) / 
                 (abs(as.numeric(test_data[, "unemployment_rate"])) + 
                  abs(as.numeric(var_forecast$fcst[["unemployment_rate"]][, "fcst"])))) * 100,
    r_squared = unemployment_eval$r_squared,
    parameters = paste0("VAR(", optimal_lag, ")"),
    variables = paste(available_vars, collapse = ", ")
  )
  
  write_csv(var_metrics, here::here("outputs", "var_metrics.csv"))
  message("Métriques VAR sauvegardées")
}

write_csv(evaluation_results, here::here("outputs", "var_evaluation_all.csv"))
message("Évaluation complète sauvegardée")

# =============================================================================
# VISUALISATIONS
# =============================================================================

message("\n=== Création des visualisations ===")

if (!dir.exists(here::here("figures"))) {
  dir.create(here::here("figures"), recursive = TRUE)
}

# Graphique de la prévision pour le taux de chômage
if ("unemployment_rate" %in% colnames(test_data)) {
  forecast_df <- data.frame(
    date = tail(data$date, forecast_horizon + 1),
    actual = c(tail(train_data[, "unemployment_rate"], 1), test_data[, "unemployment_rate"]),
    predicted = c(NA, var_forecast$fcst[["unemployment_rate"]][, "fcst"]),
    lower = c(NA, var_forecast$fcst[["unemployment_rate"]][, "lower"]),
    upper = c(NA, var_forecast$fcst[["unemployment_rate"]][, "upper"])
  )
  
  forecast_plot <- ggplot(forecast_df, aes(x = date)) +
    geom_line(aes(y = actual, color = "Réel"), linewidth = 1) +
    geom_line(aes(y = predicted, color = "Prévision"), linewidth = 1) +
    geom_ribbon(aes(ymin = lower, ymax = upper, fill = "IC 95%"), alpha = 0.2) +
    labs(
      title = "Prévision VAR - Taux de chômage",
      subtitle = paste("RMSE =", round(var_metrics$rmse, 4), ", MAPE =", round(var_metrics$mape, 2), "%"),
      x = "Date",
      y = "Taux de chômage (%)",
      color = "Légende",
      fill = "Légende"
    ) +
    scale_color_manual(values = c("Réel" = "steelblue", "Prévision" = "red")) +
    scale_fill_manual(values = c("IC 95%" = "gray")) +
    theme_minimal()
  
  ggsave(here::here("figures", "var_forecast.png"), forecast_plot, 
         width = 14, height = 8, dpi = 300)
  message("Graphique de prévision VAR sauvegardé")
}

# =============================================================================
# PRÉVISION À LONG TERME
# =============================================================================

message("\n=== Prévision à long terme (12 mois) ===")

long_term_forecast <- predict(var_model, n.ahead = 12, ci = 0.95)

message("Prévisions à 12 mois :")
print(long_term_forecast)

# Graphique de la prévision à long terme
if ("unemployment_rate" %in% colnames(long_term_forecast$fcst)) {
  long_term_df <- data.frame(
    horizon = 1:12,
    predicted = long_term_forecast$fcst[["unemployment_rate"]][, "fcst"],
    lower = long_term_forecast$fcst[["unemployment_rate"]][, "lower"],
    upper = long_term_forecast$fcst[["unemployment_rate"]][, "upper"]
  )
  
  long_term_plot <- ggplot(long_term_df, aes(x = horizon)) +
    geom_line(aes(y = predicted, color = "Prévision"), linewidth = 1) +
    geom_ribbon(aes(ymin = lower, ymax = upper, fill = "IC 95%"), alpha = 0.2) +
    geom_point(aes(y = predicted, color = "Prévision"), size = 3) +
    labs(
      title = "Prévision VAR à 12 mois - Taux de chômage",
      x = "Horizon (mois)",
      y = "Taux de chômage (%)",
      color = "Légende",
      fill = "Légende"
    ) +
    scale_color_manual(values = c("Prévision" = "red")) +
    scale_fill_manual(values = c("IC 95%" = "gray")) +
    theme_minimal()
  
  ggsave(here::here("figures", "var_long_term_forecast.png"), long_term_plot, 
         width = 14, height = 8, dpi = 300)
  message("Graphique de prévision à long terme sauvegardé")
}

# =============================================================================
# SAUVEGARDE DU MODÈLE
# =============================================================================

message("\n=== Sauvegarde du modèle ===")

var_results <- list(
  model = var_model,
  train_data = train_data,
  test_data = test_data,
  optimal_lag = optimal_lag,
  lag_selection = lag_selection,
  forecast = var_forecast,
  long_term_forecast = long_term_forecast,
  irf = irf_results,
  fevd = fevd_results,
  metrics = var_metrics,
  evaluation = evaluation_results,
  diagnostics = list(
    stability = stability_test,
    serial = serial_test,
    normality = normality_test,
    arch = arch_test
  ),
  creation_date = Sys.time()
)

saveRDS(var_results, here::here("outputs", "var_model.rds"))
message("Modèle VAR sauvegardé")

message("\n=== Modèle VAR terminé ===")
