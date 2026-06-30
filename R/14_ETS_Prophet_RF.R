# =============================================================================
# 14_ETS_Prophet_RF.R
# =============================================================================
# Script pour les modèles additionnels : ETS, Prophet, Random Forest
# Auteur : Data Scientist Senior
# Date : 2026-06-29
# =============================================================================

# Chargement des packages nécessaires
required_packages <- c(
  "tidyverse",
  "lubridate",
  "forecast",
  "prophet",
  "randomForest",
  "caret",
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
# PRÉPARATION DES DONNÉES
# =============================================================================

message("\n=== Préparation des données ===")

target_var <- "unemployment_rate"

if (!target_var %in% colnames(data)) {
  stop("Variable cible non trouvée")
}

# Conversion en objet ts
ts_data <- ts(data[[target_var]], 
              frequency = 12, 
              start = c(year(min(data$date)), month(min(data$date))))

# Division en échantillon d'entraînement et de test
n_train <- floor(0.8 * length(ts_data))
train_data <- ts_data[1:n_train]
test_data <- ts_data[(n_train + 1):length(ts_data)]

message("Échantillon d'entraînement : ", length(train_data), " observations")
message("Échantillon de test : ", length(test_data), " observations")

# =============================================================================
# MODÈLE ETS (Error, Trend, Seasonal)
# =============================================================================

message("\n=== Modèle ETS ===")

# Entraînement du modèle ETS
ets_model <- ets(train_data)

message("Modèle ETS sélectionné :")
print(ets_model)

# Prévision
ets_forecast <- forecast(ets_model, h = length(test_data), level = c(80, 95))

# Évaluation
actual_values <- as.numeric(test_data)
predicted_values <- as.numeric(ets_forecast$mean)

rmse_ets <- sqrt(mean((actual_values - predicted_values)^2))
mae_ets <- mean(abs(actual_values - predicted_values))
mape_ets <- mean(abs((actual_values - predicted_values) / actual_values)) * 100
mase_ets <- mae_ets / mean(abs(diff(train_data)))
smape_ets <- mean(2 * abs(actual_values - predicted_values) / 
                   (abs(actual_values) + abs(predicted_values))) * 100
ss_res <- sum((actual_values - predicted_values)^2)
ss_tot <- sum((actual_values - mean(actual_values))^2)
r_squared_ets <- 1 - (ss_res / ss_tot)

message("RMSE : ", round(rmse_ets, 4))
message("MAE : ", round(mae_ets, 4))
message("MAPE : ", round(mape_ets, 2), "%")

# Sauvegarde des résultats
ets_metrics <- data.frame(
  model = "ETS",
  rmse = rmse_ets,
  mae = mae_ets,
  mape = mape_ets,
  mase = mase_ets,
  smape = smape_ets,
  r_squared = r_squared_ets,
  parameters = as.character(ets_model$method)
)

write_csv(ets_metrics, here::here("outputs", "ets_metrics.csv"))

ets_results <- list(
  model = ets_model,
  train_data = train_data,
  test_data = test_data,
  forecast = ets_forecast,
  metrics = ets_metrics,
  creation_date = Sys.time()
)

saveRDS(ets_results, here::here("outputs", "ets_model.rds"))
message("Modèle ETS sauvegardé")

# =============================================================================
# MODÈLE PROPHET
# =============================================================================

message("\n=== Modèle Prophet ===")

# Préparation des données pour Prophet
prophet_data <- data %>%
  select(date, unemployment_rate) %>%
  rename(ds = date, y = unemployment_rate)

# Division
n_train_prophet <- floor(0.8 * nrow(prophet_data))
train_prophet <- prophet_data[1:n_train_prophet, ]
test_prophet <- prophet_data[(n_train_prophet + 1):nrow(prophet_data), ]

# Entraînement du modèle Prophet
prophet_model <- prophet(train_prophet, yearly.seasonality = TRUE, 
                         weekly.seasonality = FALSE, daily.seasonality = FALSE)

# Prévision
future <- make_future_dataframe(prophet_model, periods = nrow(test_prophet), freq = "month")
prophet_forecast <- predict(prophet_model, future)

# Extraction des prévisions sur la période de test
prophet_pred <- tail(prophet_forecast$yhat, nrow(test_prophet))
prophet_lower <- tail(prophet_forecast$yhat_lower, nrow(test_prophet))
prophet_upper <- tail(prophet_forecast$yhat_upper, nrow(test_prophet))

# Évaluation
actual_values_prophet <- test_prophet$y

rmse_prophet <- sqrt(mean((actual_values_prophet - prophet_pred)^2))
mae_prophet <- mean(abs(actual_values_prophet - prophet_pred))
mape_prophet <- mean(abs((actual_values_prophet - prophet_pred) / actual_values_prophet)) * 100
mase_prophet <- mae_prophet / mean(abs(diff(train_prophet$y)))
smape_prophet <- mean(2 * abs(actual_values_prophet - prophet_pred) / 
                       (abs(actual_values_prophet) + abs(prophet_pred))) * 100
ss_res <- sum((actual_values_prophet - prophet_pred)^2)
ss_tot <- sum((actual_values_prophet - mean(actual_values_prophet))^2)
r_squared_prophet <- 1 - (ss_res / ss_tot)

message("RMSE : ", round(rmse_prophet, 4))
message("MAE : ", round(mae_prophet, 4))
message("MAPE : ", round(mape_prophet, 2), "%")

# Sauvegarde des résultats
prophet_metrics <- data.frame(
  model = "Prophet",
  rmse = rmse_prophet,
  mae = mae_prophet,
  mape = mape_prophet,
  mase = mase_prophet,
  smape = smape_prophet,
  r_squared = r_squared_prophet,
  parameters = "yearly.seasonality=TRUE"
)

write_csv(prophet_metrics, here::here("outputs", "prophet_metrics.csv"))

prophet_results <- list(
  model = prophet_model,
  train_data = train_prophet,
  test_data = test_prophet,
  forecast = prophet_forecast,
  predictions = prophet_pred,
  metrics = prophet_metrics,
  creation_date = Sys.time()
)

saveRDS(prophet_results, here::here("outputs", "prophet_model.rds"))
message("Modèle Prophet sauvegardé")

# =============================================================================
# MODÈLE RANDOM FOREST
# =============================================================================

message("\n=== Modèle Random Forest ===")

# Préparation des données pour Random Forest
feature_data <- readRDS(here::here("data", "processed", "feature_data.rds"))

# Sélection des features
exclude_vars <- c("date", target_var, "month_name", "gdp_cycle")
feature_vars <- setdiff(colnames(feature_data), exclude_vars)
feature_vars <- feature_vars[sapply(feature_data[, feature_vars], is.numeric)]

# Suppression des NA
na_threshold <- 0.2
na_counts <- colSums(is.na(feature_data[, feature_vars])) / nrow(feature_data)
feature_vars <- feature_vars[na_counts < na_threshold]

# Imputation
for (var in feature_vars) {
  if (any(is.na(feature_data[[var]]))) {
    feature_data[[var]] <- ifelse(is.na(feature_data[[var]]), 
                                 mean(feature_data[[var]], na.rm = TRUE), 
                                 feature_data[[var]])
  }
}

# Préparation
X <- feature_data[, feature_vars]
y <- feature_data[[target_var]]

# Division
set.seed(42)
train_indices <- sample(1:nrow(feature_data), size = floor(0.8 * nrow(feature_data)))

X_train <- X[train_indices, ]
X_test <- X[-train_indices, ]
y_train <- y[train_indices]
y_test <- y[-train_indices]

# Entraînement du modèle Random Forest
rf_model <- randomForest(x = X_train, y = y_train, ntree = 500, mtry = sqrt(ncol(X_train)))

message("Modèle Random Forest entraîné")

# Prévision
rf_pred <- predict(rf_model, X_test)

# Évaluation
rmse_rf <- sqrt(mean((y_test - rf_pred)^2))
mae_rf <- mean(abs(y_test - rf_pred))
mape_rf <- mean(abs((y_test - rf_pred) / y_test)) * 100
mase_rf <- mae_rf / mean(abs(diff(y_train)))
smape_rf <- mean(2 * abs(y_test - rf_pred) / (abs(y_test) + abs(rf_pred))) * 100
ss_res <- sum((y_test - rf_pred)^2)
ss_tot <- sum((y_test - mean(y_test))^2)
r_squared_rf <- 1 - (ss_res / ss_tot)

message("RMSE : ", round(rmse_rf, 4))
message("MAE : ", round(mae_rf, 4))
message("MAPE : ", round(mape_rf, 2), "%")

# Importance des variables
rf_importance <- importance(rf_model)

# Sauvegarde des résultats
rf_metrics <- data.frame(
  model = "RandomForest",
  rmse = rmse_rf,
  mae = mae_rf,
  mape = mape_rf,
  mase = mase_rf,
  smape = smape_rf,
  r_squared = r_squared_rf,
  parameters = paste0("ntree=500, mtry=", round(sqrt(ncol(X_train)), 0)),
  n_features = length(feature_vars)
)

write_csv(rf_metrics, here::here("outputs", "randomforest_metrics.csv"))

rf_results <- list(
  model = rf_model,
  train_data = list(X = X_train, y = y_train),
  test_data = list(X = X_test, y = y_test),
  predictions = rf_pred,
  metrics = rf_metrics,
  importance = rf_importance,
  feature_vars = feature_vars,
  creation_date = Sys.time()
)

saveRDS(rf_results, here::here("outputs", "randomforest_model.rds"))
message("Modèle Random Forest sauvegardé")

# =============================================================================
# VISUALISATIONS
# =============================================================================

message("\n=== Création des visualisations ===")

if (!dir.exists(here::here("figures"))) {
  dir.create(here::here("figures"), recursive = TRUE)
}

# Graphique ETS
ets_plot <- autoplot(ets_forecast) +
  autolayer(test_data, series = "Réel") +
  autolayer(train_data, series = "Entraînement") +
  labs(
    title = "Prévision ETS",
    subtitle = paste("RMSE =", round(rmse_ets, 4)),
    x = "Date",
    y = "Taux de chômage (%)"
  ) +
  theme_minimal()

ggsave(here::here("figures", "ets_forecast.png"), ets_plot, width = 14, height = 8, dpi = 300)

# Graphique Prophet
prophet_plot <- plot(prophet_model, prophet_forecast) +
  labs(title = "Prévision Prophet")
ggsave(here::here("figures", "prophet_forecast.png"), prophet_plot, width = 14, height = 8, dpi = 300)

# Graphique Random Forest
rf_forecast_df <- data.frame(
  actual = y_test,
  predicted = rf_pred
)

rf_plot <- ggplot(rf_forecast_df, aes(x = actual, y = predicted)) +
  geom_point(alpha = 0.5, color = "steelblue") +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "red") +
  labs(
    title = "Prévision Random Forest",
    subtitle = paste("RMSE =", round(rmse_rf, 4), ", R² =", round(r_squared_rf, 4)),
    x = "Valeurs réelles",
    y = "Valeurs prédites"
  ) +
  theme_minimal()

ggsave(here::here("figures", "randomforest_forecast.png"), rf_plot, width = 10, height = 8, dpi = 300)

# Importance des variables Random Forest
rf_imp_df <- data.frame(
  variable = rownames(rf_importance),
  importance = rf_importance[, 1]
)

rf_imp_plot <- ggplot(rf_imp_df, aes(x = reorder(variable, importance), y = importance)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  coord_flip() +
  labs(
    title = "Importance des variables - Random Forest",
    x = "Variable",
    y = "Importance"
  ) +
  theme_minimal()

ggsave(here::here("figures", "randomforest_importance.png"), rf_imp_plot, width = 12, height = 8, dpi = 300)

message("\n=== Modèles additionnels terminés ===")
message("Modèles créés : ETS, Prophet, Random Forest")
