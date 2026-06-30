# =============================================================================
# 02_clean_data.R
# =============================================================================
# Script pour le nettoyage et la préparation des données
# Auteur : Data Scientist Senior
# Date : 2026-06-29
# =============================================================================

# Chargement des packages nécessaires
required_packages <- c(
  "tidyverse",
  "lubridate",
  "zoo",
  "xts",
  "tseries",
  "imputeTS",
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
# CHARGEMENT DES DONNÉES BRUTES
# =============================================================================

message("=== Chargement des données brutes ===")

input_path <- here::here("data", "raw", "macroeconomic_data.rds")

if (!file.exists(input_path)) {
  stop("Fichier de données brutes non trouvé. Exécutez d'abord 01_download_data.R")
}

raw_data <- readRDS(input_path)

message("Données chargées : ", nrow(raw_data), " observations")
message("Période : ", min(raw_data$date), " à ", max(raw_data$date))

# =============================================================================
# FONCTIONS DE NETTOYAGE
# =============================================================================

#' Détecter les valeurs aberrantes avec la méthode IQR
#' @param x Vecteur numérique
#' @param threshold Seuil pour les valeurs aberrantes (multiplicateur de IQR)
#' @return Vecteur logique indiquant les valeurs aberrantes
detect_outliers_iqr <- function(x, threshold = 1.5) {
  Q1 <- quantile(x, 0.25, na.rm = TRUE)
  Q3 <- quantile(x, 0.75, na.rm = TRUE)
  IQR <- Q3 - Q1
  lower_bound <- Q1 - threshold * IQR
  upper_bound <- Q3 + threshold * IQR
  x < lower_bound | x > upper_bound
}

#' Imputer les valeurs manquantes avec interpolation linéaire
#' @param x Vecteur numérique
#' @return Vecteur imputé
impute_linear <- function(x) {
  na_interpolation(x, option = "linear")
}

#' Imputer les valeurs manquantes avec moyenne mobile
#' @param x Vecteur numérique
#' @param k Taille de la fenêtre pour la moyenne mobile
#' @return Vecteur imputé
impute_ma <- function(x, k = 3) {
  na_ma(x, k = k, weighting = "simple")
}

#' Transformer en logarithme avec gestion des valeurs négatives
#' @param x Vecteur numérique
#' @return Vecteur transformé
log_transform <- function(x) {
  if (any(x <= 0, na.rm = TRUE)) {
    warning("Valeurs non positives détectées. Ajout d'une constante.")
    x <- x - min(x, na.rm = TRUE) + 1
  }
  log(x)
}

# =============================================================================
# ANALYSE DES DONNÉES MANQUANTES
# =============================================================================

message("\n=== Analyse des données manquantes ===")

missing_summary <- raw_data %>%
  summarise(across(-date, ~ sum(is.na(.)))) %>%
  pivot_longer(cols = -date, names_to = "variable", values_to = "missing_count") %>%
  mutate(missing_pct = missing_count / nrow(raw_data) * 100)

print(missing_summary)

# =============================================================================
# NETTOYAGE DES DONNÉES
# =============================================================================

message("\n=== Nettoyage des données ===")

clean_data <- raw_data

# 1. Conversion des types
clean_data <- clean_data %>%
  mutate(across(-date, as.numeric))

# 2. Imputation des valeurs manquantes
message("Imputation des valeurs manquantes...")

numeric_cols <- colnames(clean_data)[colnames(clean_data) != "date"]

for (col in numeric_cols) {
  missing_count <- sum(is.na(clean_data[[col]]))
  if (missing_count > 0) {
    message(paste("  -", col, ":", missing_count, "valeurs manquantes"))
    
    # Utiliser l'interpolation linéaire pour les séries temporelles
    clean_data[[col]] <- impute_linear(clean_data[[col]])
    
    # Si仍有 des NA, utiliser la moyenne mobile
    if (any(is.na(clean_data[[col]]))) {
      clean_data[[col]] <- impute_ma(clean_data[[col]])
    }
    
    # Si encore des NA, utiliser la dernière valeur observée
    if (any(is.na(clean_data[[col]]))) {
      clean_data[[col]] <- na.locf(clean_data[[col]], na.rm = FALSE)
      clean_data[[col]] <- na.locf(clean_data[[col]], fromLast = TRUE, na.rm = FALSE)
    }
  }
}

# 3. Détection et traitement des valeurs aberrantes
message("\nDétection des valeurs aberrantes...")

outlier_summary <- data.frame(
  variable = character(),
  outlier_count = integer(),
  outlier_pct = numeric(),
  stringsAsFactors = FALSE
)

for (col in numeric_cols) {
  outliers <- detect_outliers_iqr(clean_data[[col]], threshold = 3)
  outlier_count <- sum(outliers, na.rm = TRUE)
  
  if (outlier_count > 0) {
    message(paste("  -", col, ":", outlier_count, "valeurs aberrantes détectées"))
    
    # Winsorisation : remplacer les valeurs aberrantes par les bornes
    Q1 <- quantile(clean_data[[col]], 0.25, na.rm = TRUE)
    Q3 <- quantile(clean_data[[col]], 0.75, na.rm = TRUE)
    IQR <- Q3 - Q1
    lower_bound <- Q1 - 3 * IQR
    upper_bound <- Q3 + 3 * IQR
    
    clean_data[[col]] <- ifelse(clean_data[[col]] < lower_bound, lower_bound, 
                                ifelse(clean_data[[col]] > upper_bound, upper_bound, 
                                       clean_data[[col]]))
  }
  
  outlier_summary <- rbind(outlier_summary, data.frame(
    variable = col,
    outlier_count = outlier_count,
    outlier_pct = round(outlier_count / nrow(clean_data) * 100, 2),
    stringsAsFactors = FALSE
  ))
}

print(outlier_summary)

# 4. Vérification de la fréquence des données
message("\nVérification de la fréquence des données...")

clean_data <- clean_data %>%
  arrange(date)

# Détection des dates manquantes
date_range <- seq(min(clean_data$date), max(clean_data$date), by = "month")
missing_dates <- setdiff(date_range, clean_data$date)

if (length(missing_dates) > 0) {
  message("Dates manquantes détectées : ", length(missing_dates))
  
  # Création d'un dataframe complet avec toutes les dates
  complete_data <- data.frame(date = date_range)
  clean_data <- complete_data %>%
    left_join(clean_data, by = "date")
  
  # Imputation pour les nouvelles dates
  for (col in numeric_cols) {
    clean_data[[col]] <- impute_linear(clean_data[[col]])
  }
  
  message("Dates manquantes ajoutées et imputées")
} else {
  message("Aucune date manquante détectée")
}

# 5. Création de variables calendaires
message("\nCréation des variables calendaires...")

clean_data <- clean_data %>%
  mutate(
    year = year(date),
    month = month(date),
    quarter = quarter(date),
    month_name = month(date, label = TRUE),
    is_quarter_end = month(date) %in% c(3, 6, 9, 12),
    is_year_end = month(date) == 12
  )

# =============================================================================
# STATISTIQUES DESCRIPTIVES APRÈS NETTOYAGE
# =============================================================================

message("\n=== Statistiques descriptives après nettoyage ===")

summary_stats <- clean_data %>%
  select(-date, -month_name) %>%
  summarise(across(everything(), list(
    mean = ~mean(., na.rm = TRUE),
    sd = ~sd(., na.rm = TRUE),
    min = ~min(., na.rm = TRUE),
    max = ~max(., na.rm = TRUE),
    median = ~median(., na.rm = TRUE)
  ), .names = "{col}_{fn}"))

print(summary_stats)

# Vérification finale des valeurs manquantes
final_missing <- colSums(is.na(clean_data))
message("\nValeurs manquantes après nettoyage :")
print(final_missing)

if (sum(final_missing) > 0) {
  warning("Il reste des valeurs manquantes après nettoyage")
}

# =============================================================================
# SAUVEGARDE DES DONNÉES NETTOYÉES
# =============================================================================

message("\n=== Sauvegarde des données nettoyées ===")

# Création du répertoire processed si nécessaire
if (!dir.exists(here::here("data", "processed"))) {
  dir.create(here::here("data", "processed"), recursive = TRUE)
}

# Sauvegarde en CSV
output_path <- here::here("data", "processed", "clean_data.csv")
write_csv(clean_data, output_path)
message("Données nettoyées sauvegardées : ", output_path)

# Sauvegarde en RDS
output_path_rds <- here::here("data", "processed", "clean_data.rds")
saveRDS(clean_data, output_path_rds)
message("Données nettoyées sauvegardées (RDS) : ", output_path_rds)

# Sauvegarde du rapport de nettoyage
cleaning_report <- list(
  original_observations = nrow(raw_data),
  final_observations = nrow(clean_data),
  missing_before = colSums(is.na(raw_data)),
  missing_after = colSums(is.na(clean_data)),
  outlier_summary = outlier_summary,
  summary_stats = summary_stats,
  cleaning_date = Sys.time()
)

saveRDS(cleaning_report, here::here("data", "processed", "cleaning_report.rds"))
message("Rapport de nettoyage sauvegardé")

message("\n=== Nettoyage terminé avec succès ===")
message("Observations finales : ", nrow(clean_data))
message("Période : ", min(clean_data$date), " à ", max(clean_data$date))
