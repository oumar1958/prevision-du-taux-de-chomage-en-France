# =============================================================================
# 12_forecast.R
# =============================================================================
# Script pour la prévision finale avec le meilleur modèle
# Auteur : Data Scientist Senior
# Date : 2026-06-29
# =============================================================================

# Chargement des packages nécessaires
required_packages <- c(
  "tidyverse",
  "lubridate",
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
# CHARGEMENT DES DONNÉES ET RÉSULTATS
# =============================================================================

message("=== Chargement des données et résultats ===")

# Chargement des données
data_path <- here::here("data", "processed", "clean_data.rds")
if (!file.exists(data_path)) {
  stop("Fichier de données non trouvé. Exécutez d'abord 02_clean_data.R")
}

data <- readRDS(data_path)
message("Données chargées : ", nrow(data), " observations")

# Chargement du rapport de comparaison
comparison_path <- here::here("outputs", "model_comparison_report.rds")
if (!file.exists(comparison_path)) {
  stop("Rapport de comparaison non trouvé. Exécutez d'abord 11_model_comparison.R")
}

comparison_report <- readRDS(comparison_path)
best_model_name <- comparison_report$best_model
message("Meilleur modèle identifié : ", best_model_name)

# =============================================================================
# CHARGEMENT DU MEILLEUR MODÈLE
# =============================================================================

message("\n=== Chargement du meilleur modèle ===")

# Mapping des noms de modèles vers les fichiers
model_file_mapping <- list(
  "ARIMA" = "arima_model.rds",
  "ARIMAX" = "arimax_model.rds",
  "VAR" = "var_model.rds",
  "XGBoost" = "xgboost_model.rds",
  "LSTM" = "lstm_model.rds"
)

model_file <- model_file_mapping[[best_model_name]]
if (is.null(model_file)) {
  stop("Modèle non reconnu : ", best_model_name)
}

model_path <- here::here("outputs", model_file)
if (!file.exists(model_path)) {
  stop("Fichier du modèle non trouvé : ", model_path)
}

best_model <- readRDS(model_path)
message("Modèle chargé : ", model_file)

# =============================================================================
# PRÉVISION À 12 MOIS
# =============================================================================

message("\n=== Prévision à 12 mois ===")

forecast_horizon <- 12
forecast_dates <- seq(max(data$date) + months(1), by = "month", length.out = forecast_horizon)

# Prévision selon le type de modèle
if (best_model_name %in% c("ARIMA", "ARIMAX")) {
  # Pour ARIMA/ARIMAX
  if (!is.null(best_model$long_term_forecast)) {
    forecast_values <- best_model$long_term_forecast$mean[1:forecast_horizon]
    forecast_lower <- best_model$long_term_forecast$lower[, "95%"][1:forecast_horizon]
    forecast_upper <- best_model$long_term_forecast$upper[, "95%"][1:forecast_horizon]
  } else {
    # Nouvelle prévision si nécessaire
    if (best_model_name == "ARIMA") {
      forecast_result <- forecast(best_model$model, h = forecast_horizon, level = 95)
    } else {
      # Pour ARIMAX, besoin des variables exogènes futures
      last_exog <- tail(best_model$train_exog, 1)
      future_exog <- matrix(rep(last_exog, forecast_horizon), nrow = forecast_horizon, byrow = TRUE)
      colnames(future_exog) <- colnames(best_model$train_exog)
      future_exog_ts <- ts(future_exog, frequency = 12, 
                          start = c(end(best_model$train_data)[1], end(best_model$train_data)[2] + 1))
      forecast_result <- forecast(best_model$model, xreg = future_exog_ts, h = forecast_horizon, level = 95)
    }
    forecast_values <- forecast_result$mean
    forecast_lower <- forecast_result$lower[, "95%"]
    forecast_upper <- forecast_result$upper[, "95%"]
  }
  
} else if (best_model_name == "XGBoost") {
  # Pour XGBoost
  last_values <- tail(best_model$train_data$X, 1)
  forecast_values <- numeric(forecast_horizon)
  forecast_lower <- numeric(forecast_horizon)
  forecast_upper <- numeric(forecast_horizon)
  
  for (i in 1:forecast_horizon) {
    forecast_values[i] <- predict(best_model$model, as.matrix(last_values))
    # Intervalles de confiance simplifiés (basés sur l'erreur d'entraînement)
    forecast_lower[i] <- forecast_values[i] - 1.96 * best_model$metrics$rmse
    forecast_upper[i] <- forecast_values[i] + 1.96 * best_model$metrics$rmse
  }
  
} else if (best_model_name == "LSTM") {
  # Pour LSTM
  forecast_values <- numeric(forecast_horizon)
  forecast_lower <- numeric(forecast_horizon)
  forecast_upper <- numeric(forecast_horizon)
  
  # Dénormalisation
  target_min <- best_model$scaling_params$min
  target_max <- best_model$scaling_params$max
  
  # Prévision récursive
  last_sequence <- best_model$test_data$X[1, , ]  # Utiliser la première séquence de test
  
  for (i in 1:forecast_horizon) {
    pred <- best_model$model %>% predict(array_reshape(last_sequence, c(1, best_model$sequence_length, length(best_model$feature_vars))))
    forecast_values[i] <- pred[1, 1]
    forecast_lower[i] <- forecast_values[i] - 1.96 * best_model$metrics$rmse
    forecast_upper[i] <- forecast_values[i] + 1.96 * best_model$metrics$rmse
    
    # Mise à jour de la séquence
    last_sequence <- rbind(last_sequence[-1, ], last_sequence[1, ])
  }
  
  # Dénormalisation
  forecast_values <- forecast_values * (target_max - target_min) + target_min
  forecast_lower <- forecast_lower * (target_max - target_min) + target_min
  forecast_upper <- forecast_upper * (target_max - target_min) + target_min
  
} else if (best_model_name == "VAR") {
  # Pour VAR
  forecast_result <- predict(best_model$model, n.ahead = forecast_horizon, ci = 0.95)
  forecast_values <- forecast_result$fcst[["unemployment_rate"]][, "fcst"]
  forecast_lower <- forecast_result$fcst[["unemployment_rate"]][, "lower"]
  forecast_upper <- forecast_result$fcst[["unemployment_rate"]][, "upper"]
}

message("Prévisions générées pour ", forecast_horizon, " mois")

# =============================================================================
# CRÉATION DU DATAFRAME DE PRÉVISION
# =============================================================================

forecast_df <- data.frame(
  date = forecast_dates,
  forecast = as.numeric(forecast_values),
  lower_95 = as.numeric(forecast_lower),
  upper_95 = as.numeric(forecast_upper),
  model = best_model_name
)

print(forecast_df)

# =============================================================================
# VISUALISATIONS
# =============================================================================

message("\n=== Création des visualisations ===")

if (!dir.exists(here::here("figures"))) {
  dir.create(here::here("figures"), recursive = TRUE)
}

# Données historiques
historical_data <- data %>%
  select(date, unemployment_rate) %>%
  tail(24)  # 24 derniers mois

# Graphique de la prévision finale
final_forecast_plot <- ggplot() +
  geom_line(data = historical_data, aes(x = date, y = unemployment_rate, 
                                        color = "Historique"), linewidth = 1) +
  geom_line(data = forecast_df, aes(x = date, y = forecast, 
                                    color = "Prévision"), linewidth = 1, linetype = "dashed") +
  geom_ribbon(data = forecast_df, aes(x = date, ymin = lower_95, ymax = upper_95, 
                                       fill = "IC 95%"), alpha = 0.2) +
  geom_point(data = forecast_df, aes(x = date, y = forecast, color = "Prévision"), size = 3) +
  labs(
    title = paste("Prévision finale du taux de chômage -", best_model_name),
    subtitle = paste("Horizon :", forecast_horizon, "mois"),
    x = "Date",
    y = "Taux de chômage (%)",
    color = "Légende",
    fill = "Légende"
  ) +
  scale_color_manual(values = c("Historique" = "steelblue", "Prévision" = "red")) +
  scale_fill_manual(values = c("IC 95%" = "gray")) +
  theme_minimal()

ggsave(here::here("figures", "final_forecast.png"), final_forecast_plot, 
       width = 14, height = 8, dpi = 300)
message("Graphique de prévision finale sauvegardé")

# Graphique zoomé sur la prévision
zoomed_plot <- ggplot(forecast_df, aes(x = date, y = forecast)) +
  geom_line(color = "red", linewidth = 1) +
  geom_ribbon(aes(ymin = lower_95, ymax = upper_95), fill = "gray", alpha = 0.3) +
  geom_point(color = "red", size = 3) +
  geom_errorbar(aes(ymin = lower_95, ymax = upper_95), width = 5) +
  labs(
    title = paste("Prévision détaillée -", best_model_name),
    subtitle = paste("Horizon :", forecast_horizon, "mois"),
    x = "Date",
    y = "Taux de chômage (%)"
  ) +
  theme_minimal()

ggsave(here::here("figures", "final_forecast_zoomed.png"), zoomed_plot, 
       width = 14, height = 6, dpi = 300)
message("Graphique zoomé sauvegardé")

# =============================================================================
# ANALYSE DES PRÉVISIONS
# =============================================================================

message("\n=== Analyse des prévisions ===")

# Statistiques des prévisions
forecast_stats <- forecast_df %>%
  summarise(
    mean_forecast = mean(forecast),
    min_forecast = min(forecast),
    max_forecast = max(forecast),
    sd_forecast = sd(forecast),
    trend = ifelse(forecast[forecast_horizon] > forecast[1], "Hausse", "Baisse"),
    change_pct = ((forecast[forecast_horizon] - forecast[1]) / forecast[1]) * 100
  )

message("Statistiques des prévisions :")
print(forecast_stats)

# =============================================================================
# SAUVEGARDE DES PRÉVISIONS
# =============================================================================

message("\n=== Sauvegarde des prévisions ===")

# Sauvegarde en CSV
write_csv(forecast_df, here::here("outputs", "final_forecast.csv"))
message("Prévisions sauvegardées en CSV")

# Sauvegarde en RDS
final_forecast_results <- list(
  forecast = forecast_df,
  model = best_model_name,
  model_file = model_file,
  forecast_horizon = forecast_horizon,
  forecast_stats = forecast_stats,
  historical_data = historical_data,
  creation_date = Sys.time()
)

saveRDS(final_forecast_results, here::here("outputs", "final_forecast.rds"))
message("Résultats de prévision sauvegardés")

# =============================================================================
# EXPORT POUR EXCEL
# =============================================================================

message("\n=== Export pour Excel ===")

# Création d'un fichier Excel avec plusieurs feuilles
tryCatch({
  library(writexl)
  
  # Préparation des données pour Excel
  excel_data <- list(
    "Prévisions" = forecast_df,
    "Historique" = historical_data,
    "Statistiques" = forecast_stats
  )
  
  write_xlsx(excel_data, here::here("outputs", "forecast_report.xlsx"))
  message("Export Excel créé")
  
}, error = function(e) {
  warning("Package writexl non disponible, export Excel non effectué")
})

# =============================================================================
# RAPPORT DE PRÉVISION
# =============================================================================

message("\n=== Rapport de prévision ===")

forecast_report <- paste0(
  "=== RAPPORT DE PRÉVISION ===\n\n",
  "Date de génération : ", Sys.time(), "\n",
  "Modèle utilisé : ", best_model_name, "\n",
  "Horizon de prévision : ", forecast_horizon, " mois\n\n",
  "=== STATISTIQUES ===\n",
  "Moyenne prévue : ", round(forecast_stats$mean_forecast, 2), "%\n",
  "Minimum prévu : ", round(forecast_stats$min_forecast, 2), "%\n",
  "Maximum prévu : ", round(forecast_stats$max_forecast, 2), "%\n",
  "Écart-type : ", round(forecast_stats$sd_forecast, 4), "\n",
  "Tendance : ", forecast_stats$trend, "\n",
  "Variation : ", round(forecast_stats$change_pct, 2), "%\n\n",
  "=== PRÉVISIONS MENSUELLES ===\n"
)

for (i in 1:nrow(forecast_df)) {
  forecast_report <- paste0(forecast_report,
                           forecast_df$date[i], " : ",
                           round(forecast_df$forecast[i], 2), "% [",
                           round(forecast_df$lower_95[i], 2), "% - ",
                           round(forecast_df$upper_95[i], 2), "%]\n")
}

# Sauvegarde du rapport texte
writeLines(forecast_report, here::here("outputs", "forecast_report.txt"))
message("Rapport texte sauvegardé")

message("\n=== Prévision finale terminée ===")
message("Fichiers générés :")
message("  - final_forecast.csv")
message("  - final_forecast.rds")
message("  - forecast_report.txt")
message("  - forecast_report.xlsx (si writexl disponible)")
