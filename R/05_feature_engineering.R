# =============================================================================
# 05_feature_engineering.R
# =============================================================================
# Script pour la création de features et transformations
# Auteur : Data Scientist Senior
# Date : 2026-06-29
# =============================================================================

# Chargement des packages nécessaires
required_packages <- c(
  "tidyverse",
  "lubridate",
  "zoo",
  "xts",
  "forecast",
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

message("=== Chargement des données nettoyées ===")

input_path <- here::here("data", "processed", "clean_data.rds")

if (!file.exists(input_path)) {
  stop("Fichier de données nettoyées non trouvé. Exécutez d'abord 02_clean_data.R")
}

data <- readRDS(input_path)

message("Données chargées : ", nrow(data), " observations")

# Variables numériques
numeric_vars <- data %>%
  select(where(is.numeric)) %>%
  select(-year, -month, -quarter) %>%
  colnames()

message("Variables transformées : ", paste(numeric_vars, collapse = ", "))

# =============================================================================
# FONCTIONS DE TRANSFORMATION
# =============================================================================

#' Créer des variables retardées
#' @param data Dataframe
#' @param var Variable à transformer
#' @param lags Vecteur des retards à créer
#' @return Dataframe avec variables retardées
create_lags <- function(data, var, lags = 1:12) {
  for (lag in lags) {
    data[[paste0(var, "_lag", lag)]] <- lag(data[[var]], lag)
  }
  return(data)
}

#' Créer des différences
#' @param x Vecteur numérique
#' @param differences Nombre de différences
#' @return Vecteur différencié
create_differences <- function(x, differences = 1) {
  diff(x, differences = differences)
}

#' Créer des moyennes mobiles
#' @param x Vecteur numérique
#' @param k Taille de la fenêtre
#' @return Vecteur de moyennes mobiles
create_ma <- function(x, k = 3) {
  stats::filter(x, rep(1/k, k), sides = 2)
}

#' Créer des variables de croissance
#' @param x Vecteur numérique
#' @param period Période de croissance (1 pour mensuel, 12 pour annuel)
#' @return Vecteur de taux de croissance
create_growth <- function(x, period = 1) {
  (x / lag(x, period) - 1) * 100
}

#' Standardiser une variable (z-score)
#' @param x Vecteur numérique
#' @return Vecteur standardisé
standardize <- function(x) {
  (x - mean(x, na.rm = TRUE)) / sd(x, na.rm = TRUE)
}

#' Normaliser une variable (min-max)
#' @param x Vecteur numérique
#' @return Vecteur normalisé
normalize <- function(x) {
  (x - min(x, na.rm = TRUE)) / (max(x, na.rm = TRUE) - min(x, na.rm = TRUE))
}

# =============================================================================
# CRÉATION DES RETARDS
# =============================================================================

message("\n=== Création des variables retardées ===")

# Création de retards pour toutes les variables (1 à 12 mois)
for (var in numeric_vars) {
  message(paste("  - Création des retards pour", var))
  data <- create_lags(data, var, lags = 1:12)
}

# =============================================================================
# DIFFÉRENCIATION
# =============================================================================

message("\n=== Différenciation ===")

# Création des différences premières
for (var in numeric_vars) {
  data[[paste0(var, "_diff1")]] <- create_differences(data[[var]], differences = 1)
}

# Création des différences secondes
for (var in numeric_vars) {
  data[[paste0(var, "_diff2")]] <- create_differences(data[[var]], differences = 2)
}

# Création des différences saisonnières (12 mois)
for (var in numeric_vars) {
  data[[paste0(var, "_diff12")]] <- create_differences(data[[var]], differences = 12)
}

message("Différenciations créées (diff1, diff2, diff12)")

# =============================================================================
# TRANSFORMATION LOGARITHMIQUE
# =============================================================================

message("\n=== Transformation logarithmique ===")

for (var in numeric_vars) {
  # Vérifier si toutes les valeurs sont positives
  if (all(data[[var]] > 0, na.rm = TRUE)) {
    data[[paste0(var, "_log")]] <- log(data[[var]])
    message(paste("  - Log transform créé pour", var))
  } else {
    # Ajouter une constante si nécessaire
    min_val <- min(data[[var]], na.rm = TRUE)
    if (min_val <= 0) {
      data[[paste0(var, "_log")]] <- log(data[[var]] - min_val + 1)
      message(paste("  - Log transform créé pour", var, "(avec constante)"))
    }
  }
}

# =============================================================================
# VARIABLES DE CROISSANCE
# =============================================================================

message("\n=== Variables de croissance ===")

# Croissance mensuelle
for (var in numeric_vars) {
  data[[paste0(var, "_growth_m")]] <- create_growth(data[[var]], period = 1)
}

# Croissance annuelle
for (var in numeric_vars) {
  data[[paste0(var, "_growth_y")]] <- create_growth(data[[var]], period = 12)
}

message("Variables de croissance créées (mensuelle et annuelle)")

# =============================================================================
# MOYENNES MOBILES
# =============================================================================

message("\n=== Moyennes mobiles ===")

# Moyenne mobile 3 mois
for (var in numeric_vars) {
  data[[paste0(var, "_ma3")]] <- create_ma(data[[var]], k = 3)
}

# Moyenne mobile 6 mois
for (var in numeric_vars) {
  data[[paste0(var, "_ma6")]] <- create_ma(data[[var]], k = 6)
}

# Moyenne mobile 12 mois
for (var in numeric_vars) {
  data[[paste0(var, "_ma12")]] <- create_ma(data[[var]], k = 12)
}

message("Moyennes mobiles créées (3, 6, 12 mois)")

# =============================================================================
# VARIABLES SAISONNIÈRES
# =============================================================================

message("\n=== Variables saisonnières ===")

# Variables indicatrices pour les mois
month_dummies <- model.matrix(~ factor(month) - 1, data = data)
colnames(month_dummies) <- paste0("month_", month.abb)
data <- cbind(data, as.data.frame(month_dummies))

# Variables indicatrices pour les trimestres
quarter_dummies <- model.matrix(~ factor(quarter) - 1, data = data)
colnames(quarter_dummies) <- paste0("quarter_", 1:4)
data <- cbind(data, as.data.frame(quarter_dummies))

# Variable pour les cycles économiques (basée sur le PIB)
if ("gdp" %in% numeric_vars) {
  data <- data %>%
    mutate(
      gdp_cycle = ifelse(gdp_growth_y > 0, "expansion", "recession"),
      gdp_cycle = factor(gdp_cycle)
    )
  message("Variable de cycle économique créée")
}

# =============================================================================
# VARIABLES CALENDAIRES AVANCÉES
# =============================================================================

message("\n=== Variables calendaires avancées ===")

data <- data %>%
  mutate(
    # Semaine de l'année
    week_of_year = week(date),
    
    # Jour de la semaine
    day_of_week = wday(date),
    
    # Indicateur début d'année
    is_year_start = month(date) == 1,
    
    # Indicateur fin d'année
    is_year_end = month(date) == 12,
    
    # Indicateur trimestre
    quarter = quarter(date),
    
    # Nombre de jours dans le mois
    days_in_month = days_in_month(date),
    
    # Indicateur mois impair/pair
    is_odd_month = month(date) %% 2 == 1
  )

message("Variables calendaires avancées créées")

# =============================================================================
# INTERACTIONS
# =============================================================================

message("\n=== Création des interactions ===")

# Interaction entre inflation et taux d'intérêt
if (all(c("inflation", "interest_rate") %in% numeric_vars)) {
  data$inflation_interest_interaction <- data$inflation * data$interest_rate
  message("Interaction inflation * taux d'intérêt créée")
}

# Interaction entre PIB et consommation
if (all(c("gdp", "consumption") %in% numeric_vars)) {
  data$gdp_consumption_interaction <- data$gdp * data$consumption
  message("Interaction PIB * consommation créée")
}

# Interaction entre exportations et importations
if (all(c("exports", "imports") %in% numeric_vars)) {
  data$trade_balance <- data$exports - data$imports
  data$trade_ratio <- data$exports / data$imports
  message("Variables de commerce extérieur créées")
}

# =============================================================================
# VARIABLES DE VOLATILITÉ
# =============================================================================

message("\n=== Variables de volatilité ===")

# Volatilité sur 3 mois (écart-type mobile)
for (var in numeric_vars) {
  data[[paste0(var, "_vol3")]] <- rollapplyr(data[[var]], width = 3, 
                                            FUN = sd, fill = NA)
}

# Volatilité sur 6 mois
for (var in numeric_vars) {
  data[[paste0(var, "_vol6")]] <- rollapplyr(data[[var]], width = 6, 
                                            FUN = sd, fill = NA)
}

# Volatilité sur 12 mois
for (var in numeric_vars) {
  data[[paste0(var, "_vol12")]] <- rollapplyr(data[[var]], width = 12, 
                                             FUN = sd, fill = NA)
}

message("Variables de volatilité créées (3, 6, 12 mois)")

# =============================================================================
# NORMALISATION ET STANDARDISATION
# =============================================================================

message("\n=== Normalisation et standardisation ===")

# Standardisation (z-score) des variables originales
for (var in numeric_vars) {
  data[[paste0(var, "_std")]] <- standardize(data[[var]])
}

# Normalisation (min-max) des variables originales
for (var in numeric_vars) {
  data[[paste0(var, "_norm")]] <- normalize(data[[var]])
}

message("Variables standardisées et normalisées créées")

# =============================================================================
# VARIABLES COMPOSÉES
# =============================================================================

message("\n=== Variables composées ===")

# Indicateur de santé économique (composite)
if (all(c("gdp", "inflation", "unemployment_rate") %in% numeric_vars)) {
  data <- data %>%
    mutate(
      economic_health_index = (
        scale(gdp) + 
        scale(-inflation) +  # Inflation basse = positif
        scale(-unemployment_rate)  # Chômage bas = positif
      ) / 3
    )
  message("Indice de santé économique créé")
}

# Indicateur de confiance composite
if (all(c("consumer_confidence", "industrial_production") %in% numeric_vars)) {
  data <- data %>%
    mutate(
      confidence_index = (
        scale(consumer_confidence) + 
        scale(industrial_production)
      ) / 2
    )
  message("Indice de confiance créé")
}

# =============================================================================
# NETTOYAGE DES VARIABLES
# =============================================================================

message("\n=== Nettoyage des variables créées ===")

# Suppression des colonnes avec trop de NA
na_threshold <- 0.3  # 30% de NA maximum
na_counts <- colSums(is.na(data)) / nrow(data)
vars_to_keep <- names(na_counts)[na_counts < na_threshold]
data <- data[, vars_to_keep]

message("Variables conservées : ", ncol(data))
message("Variables supprimées (trop de NA) : ", sum(na_counts >= na_threshold))

# Imputation des NA restants avec la dernière valeur
for (col in colnames(data)) {
  if (is.numeric(data[[col]])) {
    data[[col]] <- zoo::na.locf(data[[col]], na.rm = FALSE)
    data[[col]] <- zoo::na.locf(data[[col]], fromLast = TRUE, na.rm = FALSE)
  }
}

# =============================================================================
# SAUVEGARDE DES DONNÉES AVEC FEATURES
# =============================================================================

message("\n=== Sauvegarde des données avec features ===")

output_path <- here::here("data", "processed", "feature_data.csv")
write_csv(data, output_path)
message("Données avec features sauvegardées : ", output_path)

output_path_rds <- here::here("data", "processed", "feature_data.rds")
saveRDS(data, output_path_rds)
message("Données avec features sauvegardées (RDS) : ", output_path_rds)

# =============================================================================
# RAPPORT DE FEATURE ENGINEERING
# =============================================================================

message("\n=== Rapport de feature engineering ===")

feature_report <- list(
  original_variables = numeric_vars,
  n_original = length(numeric_vars),
  n_final = ncol(data),
  n_created = ncol(data) - length(numeric_vars) - 4,  # -4 pour date, year, month, quarter
  feature_types = c(
    "lags" = "Variables retardées (1-12 mois)",
    "differences" = "Différences (1, 2, 12)",
    "log" = "Transformations logarithmiques",
    "growth" = "Taux de croissance (mensuel, annuel)",
    "ma" = "Moyennes mobiles (3, 6, 12 mois)",
    "seasonal" = "Variables saisonnières",
    "calendar" = "Variables calendaires",
    "interactions" = "Interactions entre variables",
    "volatility" = "Mesures de volatilité",
    "normalization" = "Standardisation et normalisation",
    "composite" = "Indices composites"
  ),
  creation_date = Sys.time()
)

saveRDS(feature_report, here::here("data", "processed", "feature_report.rds"))
message("Rapport de feature engineering sauvegardé")

message("\n=== Feature engineering terminé ===")
message("Variables finales : ", ncol(data))
message("Observations : ", nrow(data))
