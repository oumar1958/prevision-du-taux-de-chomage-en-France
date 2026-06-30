# =============================================================================
# 10_LSTM.R
# =============================================================================
# Script pour l'implémentation du modèle LSTM (Long Short-Term Memory)
# Auteur : Data Scientist Senior
# Date : 2026-06-29
# =============================================================================

# Chargement des packages nécessaires
required_packages <- c(
  "tidyverse",
  "lubridate",
  "keras",
  "tensorflow",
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

input_path <- here::here("data", "processed", "feature_data.rds")

if (!file.exists(input_path)) {
  stop("Fichier de données avec features non trouvé. Exécutez d'abord 05_feature_engineering.R")
}

data <- readRDS(input_path)

message("Données chargées : ", nrow(data), " observations")

# =============================================================================
# PRÉPARATION DES DONNÉES POUR LSTM
# =============================================================================

message("\n=== Préparation des données pour LSTM ===")

# Variable cible
target_var <- "unemployment_rate"

if (!target_var %in% colnames(data)) {
  stop("Variable cible non trouvée")
}

# Sélection des features
exclude_vars <- c("date", target_var, "month_name", "gdp_cycle")
feature_vars <- setdiff(colnames(data), exclude_vars)
feature_vars <- feature_vars[sapply(data[, feature_vars], is.numeric)]

message("Nombre de features : ", length(feature_vars))

# Suppression des colonnes avec trop de NA
na_threshold <- 0.2
na_counts <- colSums(is.na(data[, feature_vars])) / nrow(data)
feature_vars <- feature_vars[na_counts < na_threshold]

# Imputation des NA
for (var in feature_vars) {
  if (any(is.na(data[[var]]))) {
    data[[var]] <- ifelse(is.na(data[[var]]), mean(data[[var]], na.rm = TRUE), data[[var]])
  }
}

# Normalisation des données (min-max scaling)
scale_data <- function(x) {
  (x - min(x)) / (max(x) - min(x))
}

# Sélection des variables pour le modèle
model_vars <- c(target_var, feature_vars)
data_scaled <- data[, model_vars]
data_scaled[model_vars] <- lapply(data_scaled[model_vars], scale_data)

# =============================================================================
# CRÉATION DES SÉQUENCES POUR LSTM
# =============================================================================

message("\n=== Création des séquences ===")

# Paramètres de séquence
sequence_length <- 12  # Utiliser 12 mois de données pour prédire le mois suivant
forecast_horizon <- 1   # Prédire 1 mois en avant

# Fonction pour créer des séquences
create_sequences <- function(data, target_col, seq_length, forecast_horizon) {
  sequences <- list()
  targets <- list()
  
  n <- nrow(data)
  for (i in 1:(n - seq_length - forecast_horizon + 1)) {
    sequences[[i]] <- as.matrix(data[i:(i + seq_length - 1), ])
    targets[[i]] <- data[i + seq_length + forecast_horizon - 1, target_col]
  }
  
  list(
    X = array(unlist(sequences), dim = c(seq_length, ncol(data), length(sequences))),
    y = unlist(targets)
  )
}

# Création des séquences
seq_data <- create_sequences(data_scaled, target_var, sequence_length, forecast_horizon)

message("Nombre de séquences créées : ", length(seq_data$y))
message("Dimension des séquences X : ", dim(seq_data$X))
message("Dimension des séquences y : ", length(seq_data$y))

# Division en échantillon d'entraînement et de test
set.seed(42)
train_ratio <- 0.8
n_train <- floor(train_ratio * length(seq_data$y))

X_train <- seq_data$X[, , 1:n_train]
y_train <- seq_data$y[1:n_train]

X_test <- seq_data$X[, , (n_train + 1):length(seq_data$y)]
y_test <- seq_data$y[(n_train + 1):length(seq_data$y)]

# Transposition pour Keras (samples, timesteps, features)
X_train <- aperm(X_train, c(3, 1, 2))
X_test <- aperm(X_test, c(3, 1, 2))

message("Échantillon d'entraînement : ", dim(X_train)[1], " séquences")
message("Échantillon de test : ", dim(X_test)[1], " séquences")

# =============================================================================
# CONSTRUCTION DU MODÈLE LSTM
# =============================================================================

message("\n=== Construction du modèle LSTM ===")

# Définition du modèle
lstm_model <- keras_model_sequential() %>%
  layer_lstm(
    units = 50,
    return_sequences = TRUE,
    input_shape = c(sequence_length, length(model_vars))
  ) %>%
  layer_dropout(rate = 0.2) %>%
  layer_lstm(units = 50, return_sequences = FALSE) %>%
  layer_dropout(rate = 0.2) %>%
  layer_dense(units = 25, activation = "relu") %>%
  layer_dropout(rate = 0.2) %>%
  layer_dense(units = 1)

summary(lstm_model)

# Compilation du modèle
lstm_model %>% compile(
  optimizer = optimizer_adam(learning_rate = 0.001),
  loss = "mse",
  metrics = c("mae")
)

# =============================================================================
# ENTRAÎNEMENT DU MODÈLE
# =============================================================================

message("\n=== Entraînement du modèle LSTM ===")

# Callbacks
early_stopping <- callback_early_stopping(
  monitor = "val_loss",
  patience = 20,
  restore_best_weights = TRUE
)

# Entraînement
history <- lstm_model %>% fit(
  X_train, y_train,
  epochs = 100,
  batch_size = 32,
  validation_split = 0.2,
  callbacks = list(early_stopping),
  verbose = 1
)

message("Entraînement terminé")
message("Meilleur loss de validation : ", round(min(history$metrics$val_loss), 6))

# =============================================================================
# PRÉVISION
# =============================================================================

message("\n=== Prévision ===")

# Prévision sur l'échantillon de test
lstm_pred <- lstm_model %>% predict(X_test)

# =============================================================================
# ÉVALUATION DU MODÈLE
# =============================================================================

message("\n=== Évaluation du modèle ===")

# Dénormalisation des prédictions et des valeurs réelles
# Nous devons inverser la normalisation pour obtenir les valeurs originales
target_min <- min(data[[target_var]])
target_max <- max(data[[target_var]])

y_test_original <- y_test * (target_max - target_min) + target_min
lstm_pred_original <- lstm_pred * (target_max - target_min) + target_min

# Calcul des métriques
rmse <- sqrt(mean((y_test_original - lstm_pred_original)^2))
mae <- mean(abs(y_test_original - lstm_pred_original))
mape <- mean(abs((y_test_original - lstm_pred_original) / y_test_original)) * 100
mase <- mae / mean(abs(diff(y_train * (target_max - target_min) + target_min)))
smape <- mean(2 * abs(y_test_original - lstm_pred_original) / 
                (abs(y_test_original) + abs(lstm_pred_original))) * 100
ss_res <- sum((y_test_original - lstm_pred_original)^2)
ss_tot <- sum((y_test_original - mean(y_test_original))^2)
r_squared <- 1 - (ss_res / ss_tot)

message("RMSE : ", round(rmse, 4))
message("MAE : ", round(mae, 4))
message("MAPE : ", round(mape, 2), "%")
message("MASE : ", round(mase, 4))
message("SMAPE : ", round(smape, 2), "%")
message("R² : ", round(r_squared, 4))

# Sauvegarde des métriques
lstm_metrics <- data.frame(
  model = "LSTM",
  rmse = rmse,
  mae = mae,
  mape = mape,
  mase = mase,
  smape = smape,
  r_squared = r_squared,
  parameters = paste0("LSTM(50,50), seq_length=", sequence_length),
  n_features = length(model_vars)
)

write_csv(lstm_metrics, here::here("outputs", "lstm_metrics.csv"))
message("Métriques sauvegardées")

# =============================================================================
# VISUALISATIONS
# =============================================================================

message("\n=== Création des visualisations ===")

if (!dir.exists(here::here("figures"))) {
  dir.create(here::here("figures"), recursive = TRUE)
}

# Graphique de l'historique d'entraînement
history_df <- data.frame(
  epoch = 1:length(history$metrics$loss),
  loss = history$metrics$loss,
  val_loss = history$metrics$val_loss,
  mae = history$metrics$mae,
  val_mae = history$metrics$val_mae
)

loss_plot <- ggplot(history_df, aes(x = epoch)) +
  geom_line(aes(y = loss, color = "Train")) +
  geom_line(aes(y = val_loss, color = "Validation")) +
  labs(
    title = "Historique d'entraînement LSTM - Loss",
    x = "Epoch",
    y = "Loss (MSE)",
    color = "Échantillon"
  ) +
  theme_minimal()

ggsave(here::here("figures", "lstm_training_loss.png"), loss_plot, 
       width = 12, height = 6, dpi = 300)
message("Graphique d'entraînement (loss) sauvegardé")

mae_plot <- ggplot(history_df, aes(x = epoch)) +
  geom_line(aes(y = mae, color = "Train")) +
  geom_line(aes(y = val_mae, color = "Validation")) +
  labs(
    title = "Historique d'entraînement LSTM - MAE",
    x = "Epoch",
    y = "MAE",
    color = "Échantillon"
  ) +
  theme_minimal()

ggsave(here::here("figures", "lstm_training_mae.png"), mae_plot, 
       width = 12, height = 6, dpi = 300)
message("Graphique d'entraînement (MAE) sauvegardé")

# Graphique des prévisions vs réalité
forecast_df <- data.frame(
  actual = y_test_original,
  predicted = lstm_pred_original,
  residual = y_test_original - lstm_pred_original
)

forecast_plot <- ggplot(forecast_df, aes(x = actual, y = predicted)) +
  geom_point(alpha = 0.5, color = "steelblue") +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "red") +
  labs(
    title = "Prévisions LSTM vs Réalité",
    subtitle = paste("RMSE =", round(rmse, 4), ", R² =", round(r_squared, 4)),
    x = "Valeurs réelles",
    y = "Valeurs prédites"
  ) +
  theme_minimal()

ggsave(here::here("figures", "lstm_forecast.png"), forecast_plot, 
       width = 10, height = 8, dpi = 300)
message("Graphique de prévision sauvegardé")

# Graphique des résidus
residuals_plot <- ggplot(forecast_df, aes(x = predicted, y = residual)) +
  geom_point(alpha = 0.5, color = "steelblue") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  labs(
    title = "Résidus du modèle LSTM",
    x = "Valeurs prédites",
    y = "Résidus"
  ) +
  theme_minimal()

ggsave(here::here("figures", "lstm_residuals.png"), residuals_plot, 
       width = 10, height = 8, dpi = 300)
message("Graphique des résidus sauvegardé")

# Graphique temporel des prévisions
time_test_df <- data.frame(
  index = 1:length(y_test_original),
  actual = y_test_original,
  predicted = lstm_pred_original
)

time_plot <- ggplot(time_test_df, aes(x = index)) +
  geom_line(aes(y = actual, color = "Réel")) +
  geom_line(aes(y = predicted, color = "Prévision")) +
  labs(
    title = "Prévisions LSTM dans le temps",
    x = "Index",
    y = "Taux de chômage (%)",
    color = "Légende"
  ) +
  theme_minimal()

ggsave(here::here("figures", "lstm_time_series.png"), time_plot, 
       width = 14, height = 6, dpi = 300)
message("Graphique temporel sauvegardé")

# =============================================================================
# PRÉVISION À LONG TERME
# =============================================================================

message("\n=== Prévision à long terme ===")

# Prévision récursive sur 12 mois
future_predictions <- numeric(12)
last_sequence <- seq_data$X[, , nrow(seq_data$X)]

for (i in 1:12) {
  # Prédiction
  pred <- lstm_model %>% predict(array_reshape(last_sequence, c(1, sequence_length, length(model_vars))))
  future_predictions[i] <- pred[1, 1]
  
  # Mise à jour de la séquence (simplification)
  last_sequence <- rbind(last_sequence[-1, ], last_sequence[1, ])
}

# Dénormalisation
future_predictions_original <- future_predictions * (target_max - target_min) + target_min

message("Prévisions à 12 mois :")
print(round(future_predictions_original, 2))

# =============================================================================
# SAUVEGARDE DU MODÈLE
# =============================================================================

message("\n=== Sauvegarde du modèle ===")

lstm_results <- list(
  model = lstm_model,
  train_data = list(X = X_train, y = y_train),
  test_data = list(X = X_test, y = y_test),
  predictions = lstm_pred,
  predictions_original = lstm_pred_original,
  metrics = lstm_metrics,
  history = history,
  sequence_length = sequence_length,
  feature_vars = model_vars,
  scaling_params = list(min = target_min, max = target_max),
  creation_date = Sys.time()
)

saveRDS(lstm_results, here::here("outputs", "lstm_model.rds"))
message("Modèle LSTM sauvegardé (RDS)")

# Sauvegarde du modèle au format Keras
save_model_hdf5(lstm_model, here::here("outputs", "lstm_model.h5"))
message("Modèle LSTM sauvegardé (HDF5)")

message("\n=== Modèle LSTM terminé ===")
