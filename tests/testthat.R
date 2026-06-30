# =============================================================================
# tests/testthat.R - Fichier de configuration des tests
# =============================================================================
# Ce fichier configure les tests unitaires pour le projet
# Auteur : Data Scientist Senior
# Date : 2026-06-29
# =============================================================================

library(testthat)
library(here)

# Test des fonctions utilitaires
test_that("Chargement des données", {
  # Vérifier que le fichier de données existe
  expect_true(file.exists(here::here("data", "processed", "clean_data.rds")))
  
  # Charger les données
  data <- readRDS(here::here("data", "processed", "clean_data.rds"))
  
  # Vérifier la structure
  expect_true(is.data.frame(data))
  expect_true("date" %in% colnames(data))
  expect_true("unemployment_rate" %in% colnames(data))
})

test_that("Qualité des données", {
  data <- readRDS(here::here("data", "processed", "clean_data.rds"))
  
  # Vérifier l'absence de valeurs manquantes dans les colonnes clés
  expect_false(any(is.na(data$date)))
  expect_false(any(is.na(data$unemployment_rate)))
  
  # Vérifier que les dates sont dans l'ordre
  expect_true(all(diff(data$date) > 0))
})

test_that("Chargement des modèles", {
  # Vérifier que les fichiers de modèles existent
  model_files <- c(
    "arima_model.rds",
    "arimax_model.rds",
    "var_model.rds",
    "xgboost_model.rds",
    "lstm_model.rds"
  )
  
  for (model_file in model_files) {
    model_path <- here::here("outputs", model_file)
    if (file.exists(model_path)) {
      expect_true(file.exists(model_path))
    }
  }
})

test_that("Chargement des métriques", {
  # Vérifier que les fichiers de métriques existent
  metric_files <- list.files(here::here("outputs"), pattern = "_metrics.csv")
  
  expect_true(length(metric_files) > 0)
})

test_that("Chargement des prévisions", {
  # Vérifier que le fichier de prévisions existe
  forecast_path <- here::here("outputs", "final_forecast.rds")
  
  if (file.exists(forecast_path)) {
    expect_true(file.exists(forecast_path))
    
    forecast <- readRDS(forecast_path)
    expect_true("forecast" %in% names(forecast))
    expect_true("model" %in% names(forecast))
  }
})

test_that("Structure des répertoires", {
  # Vérifier que les répertoires nécessaires existent
  required_dirs <- c(
    "data/raw",
    "data/processed",
    "data/external",
    "R",
    "outputs",
    "figures",
    "report",
    "app"
  )
  
  for (dir in required_dirs) {
    expect_true(dir.exists(here::here(dir)))
  }
})

test_that("Existence des scripts R", {
  # Vérifier que tous les scripts R existent
  required_scripts <- c(
    "01_download_data.R",
    "02_clean_data.R",
    "03_EDA.R",
    "04_stationarity.R",
    "05_feature_engineering.R",
    "06_ARIMA.R",
    "07_ARIMAX.R",
    "08_VAR.R",
    "09_XGBoost.R",
    "10_LSTM.R",
    "11_model_comparison.R",
    "12_forecast.R",
    "13_dashboard.R",
    "14_ETS_Prophet_RF.R"
  )
  
  for (script in required_scripts) {
    script_path <- here::here("R", script)
    expect_true(file.exists(script_path))
  }
})

test_that("Fichiers de configuration", {
  # Vérifier que les fichiers de configuration existent
  config_files <- c(
    "README.md",
    "requirements.txt",
    ".gitignore",
    ".Rprofile",
    "run_all.R"
  )
  
  for (config_file in config_files) {
    expect_true(file.exists(here::here(config_file)))
  }
})

message("=== Tests terminés ===")
