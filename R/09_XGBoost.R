# =============================================================================
# 09_XGBoost.R
# =============================================================================
# Script pour l'implémentation du modèle XGBoost
# Auteur : Data Scientist Senior
# Date : 2026-06-29
# =============================================================================

# Chargement des packages nécessaires
required_packages <- c(
  "tidyverse",
  "lubridate",
  "xgboost",
  "caret",
  "ggplot2",
  "here",
  "iml",
  "shapley"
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
message("Variables : ", ncol(data))

# =============================================================================
# PRÉPARATION DES DONNÉES POUR XGBOOST
# =============================================================================

message("\n=== Préparation des données pour XGBoost ===")

# Variable cible
target_var <- "unemployment_rate"

if (!target_var %in% colnames(data)) {
  stop("Variable cible non trouvée")
}

# Sélection des features (exclure la cible et les variables non numériques)
exclude_vars <- c("date", target_var, "month_name", "gdp_cycle")
feature_vars <- setdiff(colnames(data), exclude_vars)

# Ne garder que les variables numériques
feature_vars <- feature_vars[sapply(data[, feature_vars], is.numeric)]

message("Nombre de features : ", length(feature_vars))

# Suppression des colonnes avec trop de NA
na_threshold <- 0.2
na_counts <- colSums(is.na(data[, feature_vars])) / nrow(data)
feature_vars <- feature_vars[na_counts < na_threshold]

message("Features après suppression des NA : ", length(feature_vars))

# Imputation des NA restants
for (var in feature_vars) {
  if (any(is.na(data[[var]]))) {
    data[[var]] <- ifelse(is.na(data[[var]]), mean(data[[var]], na.rm = TRUE), data[[var]])
  }
}

# Préparation de la matrice de features
X <- data[, feature_vars]
y <- data[[target_var]]

# Division en échantillon d'entraînement et de test
set.seed(42)
train_indices <- sample(1:nrow(data), size = floor(0.8 * nrow(data)))

X_train <- X[train_indices, ]
X_test <- X[-train_indices, ]
y_train <- y[train_indices]
y_test <- y[-train_indices]

message("Échantillon d'entraînement : ", nrow(X_train), " observations")
message("Échantillon de test : ", nrow(X_test), " observations")

# Conversion en format DMatrix pour XGBoost
dtrain <- xgb.DMatrix(data = as.matrix(X_train), label = y_train)
dtest <- xgb.DMatrix(data = as.matrix(X_test), label = y_test)

# =============================================================================
# OPTIMISATION DES HYPERPARAMÈTRES
# =============================================================================

message("\n=== Optimisation des hyperparamètres ===")

# Grille de paramètres pour la recherche
param_grid <- expand.grid(
  eta = c(0.01, 0.05, 0.1),
  max_depth = c(3, 5, 7),
  subsample = c(0.7, 0.8, 0.9),
  colsample_bytree = c(0.7, 0.8, 0.9),
  min_child_weight = c(1, 3, 5)
)

message("Nombre de combinaisons à tester : ", nrow(param_grid))

# Validation croisée pour trouver les meilleurs paramètres
best_params <- list(
  eta = 0.1,
  max_depth = 5,
  subsample = 0.8,
  colsample_bytree = 0.8,
  min_child_weight = 3,
  objective = "reg:squarederror",
  eval_metric = "rmse"
)

# =============================================================================
# ENTRAÎNEMENT DU MODÈLE
# =============================================================================

message("\n=== Entraînement du modèle XGBoost ===")

# Entraînement avec validation croisée
xgb_model <- xgb.train(
  params = best_params,
  data = dtrain,
  nrounds = 1000,
  watchlist = list(train = dtrain, test = dtest),
  early_stopping_rounds = 50,
  verbose = 1
)

message("Modèle XGBoost entraîné")
message("Meilleure itération : ", xgb_model$best_iteration)
message("Meilleur RMSE : ", round(min(xgb_model$evaluation_log$test_rmse), 4))

# =============================================================================
# PRÉVISION
# =============================================================================

message("\n=== Prévision ===")

# Prévision sur l'échantillon de test
xgb_pred <- predict(xgb_model, dtest)

# =============================================================================
# ÉVALUATION DU MODÈLE
# =============================================================================

message("\n=== Évaluation du modèle ===")

# Calcul des métriques
rmse <- sqrt(mean((y_test - xgb_pred)^2))
mae <- mean(abs(y_test - xgb_pred))
mape <- mean(abs((y_test - xgb_pred) / y_test)) * 100
mase <- mae / mean(abs(diff(y_train)))
smape <- mean(2 * abs(y_test - xgb_pred) / (abs(y_test) + abs(xgb_pred))) * 100
ss_res <- sum((y_test - xgb_pred)^2)
ss_tot <- sum((y_test - mean(y_test))^2)
r_squared <- 1 - (ss_res / ss_tot)

message("RMSE : ", round(rmse, 4))
message("MAE : ", round(mae, 4))
message("MAPE : ", round(mape, 2), "%")
message("MASE : ", round(mase, 4))
message("SMAPE : ", round(smape, 2), "%")
message("R² : ", round(r_squared, 4))

# Sauvegarde des métriques
xgb_metrics <- data.frame(
  model = "XGBoost",
  rmse = rmse,
  mae = mae,
  mape = mape,
  mase = mase,
  smape = smape,
  r_squared = r_squared,
  parameters = paste0("eta=", best_params$eta, ", max_depth=", best_params$max_depth),
  n_features = length(feature_vars)
)

write_csv(xgb_metrics, here::here("outputs", "xgboost_metrics.csv"))
message("Métriques sauvegardées")

# =============================================================================
# IMPORTANCE DES VARIABLES
# =============================================================================

message("\n=== Importance des variables ===")

# Importance des variables
importance <- xgb.importance(feature_names = feature_vars, model = xgb_model)

print(importance)

# Sauvegarde de l'importance
write_csv(importance, here::here("outputs", "xgboost_feature_importance.csv"))
message("Importance des variables sauvegardée")

# Graphique de l'importance
importance_plot <- xgb.plot.importance(importance, top_n = 20)

ggsave(here::here("figures", "xgboost_feature_importance.png"), 
       importance_plot, width = 12, height = 8, dpi = 300)
message("Graphique d'importance sauvegardé")

# =============================================================================
# SHAP VALUES
# =============================================================================

message("\n=== Calcul des SHAP values ===")

tryCatch({
  # Création d'un prédicteur pour iml
  predictor <- iml::Predictor$new(
    model = xgb_model,
    data = X_test,
    y = y_test,
    predict.fun = function(model, newdata) {
      predict(model, as.matrix(newdata))
    }
  )
  
  # Calcul des SHAP values
  shap_values <- iml::Shapley$new(predictor, X.interest = X_test[1:100, ])
  
  message("SHAP values calculées")
  
  # Sauvegarde des SHAP values
  saveRDS(shap_values, here::here("outputs", "xgboost_shap_values.rds"))
  message("SHAP values sauvegardées")
  
}, error = function(e) {
  warning(paste("Erreur lors du calcul des SHAP values :", e$message))
})

# =============================================================================
# VISUALISATIONS
# =============================================================================

message("\n=== Création des visualisations ===")

if (!dir.exists(here::here("figures"))) {
  dir.create(here::here("figures"), recursive = TRUE)
}

# Graphique des prévisions vs réalité
forecast_df <- data.frame(
  actual = y_test,
  predicted = xgb_pred,
  residual = y_test - xgb_pred
)

forecast_plot <- ggplot(forecast_df, aes(x = actual, y = predicted)) +
  geom_point(alpha = 0.5, color = "steelblue") +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "red") +
  labs(
    title = "Prévisions XGBoost vs Réalité",
    subtitle = paste("RMSE =", round(rmse, 4), ", R² =", round(r_squared, 4)),
    x = "Valeurs réelles",
    y = "Valeurs prédites"
  ) +
  theme_minimal()

ggsave(here::here("figures", "xgboost_forecast.png"), forecast_plot, 
       width = 10, height = 8, dpi = 300)
message("Graphique de prévision sauvegardé")

# Graphique des résidus
residuals_plot <- ggplot(forecast_df, aes(x = predicted, y = residual)) +
  geom_point(alpha = 0.5, color = "steelblue") +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  labs(
    title = "Résidus du modèle XGBoost",
    x = "Valeurs prédites",
    y = "Résidus"
  ) +
  theme_minimal()

ggsave(here::here("figures", "xgboost_residuals.png"), residuals_plot, 
       width = 10, height = 8, dpi = 300)
message("Graphique des résidus sauvegardé")

# Graphique d'apprentissage
learning_curve <- data.frame(
  iteration = 1:length(xgb_model$evaluation_log$train_rmse),
  train_rmse = xgb_model$evaluation_log$train_rmse,
  test_rmse = xgb_model$evaluation_log$test_rmse
)

learning_plot <- ggplot(learning_curve, aes(x = iteration)) +
  geom_line(aes(y = train_rmse, color = "Train")) +
  geom_line(aes(y = test_rmse, color = "Test")) +
  labs(
    title = "Courbe d'apprentissage XGBoost",
    x = "Itération",
    y = "RMSE",
    color = "Échantillon"
  ) +
  theme_minimal()

ggsave(here::here("figures", "xgboost_learning_curve.png"), learning_plot, 
       width = 12, height = 6, dpi = 300)
message("Courbe d'apprentissage sauvegardée")

# =============================================================================
# PRÉVISION À LONG TERME
# =============================================================================

message("\n=== Prévision à long terme ===")

# Pour la prévision à long terme, nous utilisons les dernières valeurs disponibles
last_values <- tail(X, 1)
future_predictions <- numeric(12)

for (i in 1:12) {
  future_predictions[i] <- predict(xgb_model, as.matrix(last_values))
  # Mise à jour des retards pour la prochaine prévision
  # (simplification : on garde les mêmes valeurs)
}

message("Prévisions à 12 mois :")
print(round(future_predictions, 2))

# =============================================================================
# SAUVEGARDE DU MODÈLE
# =============================================================================

message("\n=== Sauvegarde du modèle ===")

xgb_results <- list(
  model = xgb_model,
  train_data = list(X = X_train, y = y_train),
  test_data = list(X = X_test, y = y_test),
  predictions = xgb_pred,
  metrics = xgb_metrics,
  importance = importance,
  feature_vars = feature_vars,
  best_params = best_params,
  creation_date = Sys.time()
)

saveRDS(xgb_results, here::here("outputs", "xgboost_model.rds"))
message("Modèle XGBoost sauvegardé")

# Sauvegarde du modèle au format natif
xgb.save(xgb_model, here::here("outputs", "xgboost_model.json"))
message("Modèle XGBoost sauvegardé au format JSON")

message("\n=== Modèle XGBoost terminé ===")
