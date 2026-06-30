# =============================================================================
# 03_EDA.R
# =============================================================================
# Script pour l'analyse exploratoire des données
# Auteur : Data Scientist Senior
# Date : 2026-06-29
# =============================================================================

# Chargement des packages nécessaires
required_packages <- c(
  "tidyverse",
  "lubridate",
  "ggplot2",
  "ggcorrplot",
  "gridExtra",
  "patchwork",
  "GGally",
  "factoextra",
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
message("Période : ", min(data$date), " à ", max(data$date))

# Création du répertoire figures si nécessaire
if (!dir.exists(here::here("figures"))) {
  dir.create(here::here("figures"), recursive = TRUE)
}

# Variables numériques (excluant date et variables calendaires)
numeric_vars <- data %>%
  select(where(is.numeric)) %>%
  select(-year, -month, -quarter) %>%
  colnames()

message("Variables numériques analysées : ", paste(numeric_vars, collapse = ", "))

# =============================================================================
# STATISTIQUES DESCRIPTIVES
# =============================================================================

message("\n=== Statistiques descriptives ===")

desc_stats <- data %>%
  select(all_of(numeric_vars)) %>%
  summarise(across(everything(), list(
    n = ~sum(!is.na(.)),
    mean = ~mean(., na.rm = TRUE),
    sd = ~sd(., na.rm = TRUE),
    min = ~min(., na.rm = TRUE),
    q25 = ~quantile(., 0.25, na.rm = TRUE),
    median = ~median(., na.rm = TRUE),
    q75 = ~quantile(., 0.75, na.rm = TRUE),
    max = ~max(., na.rm = TRUE),
    skewness = ~moments::skewness(., na.rm = TRUE),
    kurtosis = ~moments::kurtosis(., na.rm = TRUE)
  ), .names = "{col}_{fn}"))

print(desc_stats)

# Sauvegarde des statistiques descriptives
write_csv(desc_stats, here::here("outputs", "descriptive_statistics.csv"))
message("Statistiques descriptives sauvegardées")

# =============================================================================
# VALEURS MANQUANTES
# =============================================================================

message("\n=== Analyse des valeurs manquantes ===")

missing_data <- data %>%
  select(all_of(numeric_vars)) %>%
  summarise(across(everything(), ~sum(is.na(.)))) %>%
  pivot_longer(cols = everything(), names_to = "variable", values_to = "missing_count") %>%
  mutate(missing_pct = missing_count / nrow(data) * 100)

print(missing_data)

# Visualisation des valeurs manquantes
missing_plot <- missing_data %>%
  ggplot(aes(x = reorder(variable, -missing_count), y = missing_count)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  coord_flip() +
  labs(
    title = "Valeurs manquantes par variable",
    x = "Variable",
    y = "Nombre de valeurs manquantes"
  ) +
  theme_minimal()

ggsave(here::here("figures", "01_missing_values.png"), missing_plot, width = 10, height = 6, dpi = 300)
message("Graphique des valeurs manquantes sauvegardé")

# =============================================================================
# ÉVOLUTION TEMPORELLE
# =============================================================================

message("\n=== Évolution temporelle ===")

# Conversion en format long pour les graphiques
data_long <- data %>%
  select(date, all_of(numeric_vars)) %>%
  pivot_longer(cols = -date, names_to = "variable", values_to = "value")

# Graphique d'évolution temporelle pour toutes les variables
time_series_plot <- data_long %>%
  ggplot(aes(x = date, y = value)) +
  geom_line(color = "steelblue", linewidth = 0.8) +
  facet_wrap(~variable, scales = "free_y", ncol = 3) +
  labs(
    title = "Évolution temporelle des variables macroéconomiques",
    x = "Date",
    y = "Valeur"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    strip.text = element_text(size = 10)
  )

ggsave(here::here("figures", "02_time_series_evolution.png"), time_series_plot, 
       width = 16, height = 12, dpi = 300)
message("Graphique d'évolution temporelle sauvegardé")

# =============================================================================
# DISTRIBUTIONS
# =============================================================================

message("\n=== Analyse des distributions ===")

# Histogrammes
histogram_plot <- data_long %>%
  ggplot(aes(x = value)) +
  geom_histogram(bins = 30, fill = "steelblue", color = "white") +
  facet_wrap(~variable, scales = "free", ncol = 3) +
  labs(
    title = "Distribution des variables",
    x = "Valeur",
    y = "Fréquence"
  ) +
  theme_minimal()

ggsave(here::here("figures", "03_histograms.png"), histogram_plot, 
       width = 16, height = 12, dpi = 300)
message("Histogrammes sauvegardés")

# Boxplots
boxplot_plot <- data_long %>%
  ggplot(aes(x = variable, y = value)) +
  geom_boxplot(fill = "steelblue", outlier.color = "red", outlier.shape = 1) +
  coord_flip() +
  labs(
    title = "Boxplots des variables",
    x = "Variable",
    y = "Valeur"
  ) +
  theme_minimal()

ggsave(here::here("figures", "04_boxplots.png"), boxplot_plot, 
       width = 10, height = 8, dpi = 300)
message("Boxplots sauvegardés")

# Densités
density_plot <- data_long %>%
  ggplot(aes(x = value, fill = variable)) +
  geom_density(alpha = 0.3) +
  facet_wrap(~variable, scales = "free", ncol = 3) +
  labs(
    title = "Densités des variables",
    x = "Valeur",
    y = "Densité"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

ggsave(here::here("figures", "05_densities.png"), density_plot, 
       width = 16, height = 12, dpi = 300)
message("Densités sauvegardées")

# =============================================================================
# CORRÉLATIONS
# =============================================================================

message("\n=== Analyse des corrélations ===")

# Matrice de corrélation
cor_matrix <- data %>%
  select(all_of(numeric_vars)) %>%
  cor(use = "pairwise.complete.obs")

print(cor_matrix)

# Heatmap de corrélation
cor_heatmap <- ggcorrplot(
  cor_matrix,
  method = "circle",
  type = "lower",
  lab = TRUE,
  lab_size = 3,
  colors = c("blue", "white", "red"),
  title = "Matrice de corrélation",
  ggtheme = theme_minimal()
)

ggsave(here::here("figures", "06_correlation_heatmap.png"), cor_heatmap, 
       width = 10, height = 8, dpi = 300)
message("Heatmap de corrélation sauvegardée")

# Sauvegarde de la matrice de corrélation
write_csv(as.data.frame(cor_matrix), here::here("outputs", "correlation_matrix.csv"))
message("Matrice de corrélation sauvegardée")

# =============================================================================
# PAIRS PLOT
# =============================================================================

message("\n=== Pairs plot ===")

# Sélection d'un sous-ensemble de variables pour le pairs plot
selected_vars <- numeric_vars[1:min(6, length(numeric_vars))]

pairs_data <- data %>%
  select(all_of(selected_vars))

pairs_plot <- ggpairs(pairs_data, 
                      upper = list(continuous = wrap("cor", size = 3)),
                      lower = list(continuous = wrap("points", alpha = 0.3)))

ggsave(here::here("figures", "07_pairs_plot.png"), pairs_plot, 
       width = 12, height = 12, dpi = 300)
message("Pairs plot sauvegardé")

# =============================================================================
# ANALYSE EN COMPOSANTES PRINCIPALES (ACP)
# =============================================================================

message("\n=== Analyse en Composantes Principales ===")

# Préparation des données pour l'ACP
pca_data <- data %>%
  select(all_of(numeric_vars)) %>%
  scale() %>%
  na.omit()

# ACP
pca_result <- prcomp(pca_data, center = TRUE, scale. = TRUE)

# Variance expliquée
variance_explained <- summary(pca_result)$importance[, "Proportion of Variance"]
cumulative_variance <- summary(pca_result)$importance[, "Cumulative Proportion"]

# Graphique des éboulis
scree_plot <- fviz_eig(pca_result, 
                       addlabels = TRUE,
                       ylim = c(0, 100),
                       main = "Éboulis des valeurs propres")

ggsave(here::here("figures", "08_scree_plot.png"), scree_plot, 
       width = 8, height = 6, dpi = 300)
message("Éboulis des valeurs propres sauvegardé")

# Graphique des individus sur les 2 premiers axes
indiv_plot <- fviz_pca_ind(pca_result,
                           axes = c(1, 2),
                           geom = "point",
                           habillage = NULL,
                           addEllipses = FALSE,
                           alpha.ind = 0.5,
                           title = "Projection des individus sur PC1 et PC2")

ggsave(here::here("figures", "09_pca_individuals.png"), indiv_plot, 
       width = 10, height = 8, dpi = 300)
message("Projection des individus sauvegardée")

# Graphique des variables
var_plot <- fviz_pca_var(pca_result,
                         axes = c(1, 2),
                         col.var = "cos2",
                         gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"),
                         repel = TRUE,
                         title = "Cercle des corrélations")

ggsave(here::here("figures", "10_pca_variables.png"), var_plot, 
       width = 10, height = 8, dpi = 300)
message("Cercle des corrélations sauvegardé")

# Sauvegarde des résultats de l'ACP
pca_results <- list(
  variance_explained = variance_explained,
  cumulative_variance = cumulative_variance,
  loadings = pca_result$rotation,
  scores = pca_result$x
)

saveRDS(pca_results, here::here("outputs", "pca_results.rds"))
message("Résultats de l'ACP sauvegardés")

# =============================================================================
# DÉTECTION DES ANOMALIES
# =============================================================================

message("\n=== Détection des anomalies ===")

# Méthode : Z-score
detect_anomalies_zscore <- function(x, threshold = 3) {
  z_scores <- abs(scale(x))
  z_scores > threshold
}

anomaly_summary <- data.frame(
  variable = character(),
  anomaly_count = integer(),
  anomaly_pct = numeric(),
  stringsAsFactors = FALSE
)

for (var in numeric_vars) {
  anomalies <- detect_anomalies_zscore(data[[var]], threshold = 3)
  anomaly_count <- sum(anomalies, na.rm = TRUE)
  
  anomaly_summary <- rbind(anomaly_summary, data.frame(
    variable = var,
    anomaly_count = anomaly_count,
    anomaly_pct = round(anomaly_count / nrow(data) * 100, 2),
    stringsAsFactors = FALSE
  ))
}

print(anomaly_summary)

# Visualisation des anomalies
data_with_anomalies <- data_long %>%
  group_by(variable) %>%
  mutate(
    z_score = abs(scale(value)),
    is_anomaly = z_score > 3
  ) %>%
  ungroup()

anomaly_plot <- data_with_anomalies %>%
  ggplot(aes(x = date, y = value)) +
  geom_line(color = "steelblue", linewidth = 0.5) +
  geom_point(data = filter(data_with_anomalies, is_anomaly), 
             color = "red", size = 2, shape = 1) +
  facet_wrap(~variable, scales = "free_y", ncol = 3) +
  labs(
    title = "Détection des anomalies (Z-score > 3)",
    x = "Date",
    y = "Valeur"
  ) +
  theme_minimal() +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1),
    strip.text = element_text(size = 10)
  )

ggsave(here::here("figures", "11_anomaly_detection.png"), anomaly_plot, 
       width = 16, height = 12, dpi = 300)
message("Graphique de détection des anomalies sauvegardé")

# =============================================================================
# ANALYSE SAISONNIÈRE
# =============================================================================

message("\n=== Analyse saisonnière ===")

# Décomposition saisonnière du taux de chômage
if ("unemployment_rate" %in% numeric_vars) {
  unemployment_ts <- ts(data$unemployment_rate, 
                       frequency = 12, 
                       start = c(year(min(data$date)), month(min(data$date))))
  
  # Décomposition additive
  decomp_add <- decompose(unemployment_ts, type = "additive")
  
  # Graphique de décomposition
  decomp_plot <- autoplot(decomp_add) +
    labs(title = "Décomposition saisonnière du taux de chômage (additive)") +
    theme_minimal()
  
  ggsave(here::here("figures", "12_seasonal_decomposition.png"), decomp_plot, 
         width = 12, height = 8, dpi = 300)
  message("Décomposition saisonnière sauvegardée")
  
  # Analyse par mois
  monthly_avg <- data %>%
    mutate(month = month(date, label = TRUE)) %>%
    group_by(month) %>%
    summarise(
      avg_unemployment = mean(unemployment_rate, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    mutate(month = factor(month, levels = month.abb))
  
  monthly_plot <- monthly_avg %>%
    ggplot(aes(x = month, y = avg_unemployment)) +
    geom_bar(stat = "identity", fill = "steelblue") +
    labs(
      title = "Moyenne mensuelle du taux de chômage",
      x = "Mois",
      y = "Taux de chômage moyen"
    ) +
    theme_minimal()
  
  ggsave(here::here("figures", "13_monthly_pattern.png"), monthly_plot, 
         width = 10, height = 6, dpi = 300)
  message("Pattern mensuel sauvegardé")
}

# =============================================================================
# RAPPORT EDA
# =============================================================================

message("\n=== Rapport EDA ===")

eda_report <- list(
  n_observations = nrow(data),
  date_range = c(min(data$date), max(data$date)),
  n_variables = length(numeric_vars),
  descriptive_stats = desc_stats,
  missing_data = missing_data,
  correlation_matrix = summary(cor_matrix),
  anomaly_summary = anomaly_summary,
  pca_variance = variance_explained,
  analysis_date = Sys.time()
)

saveRDS(eda_report, here::here("outputs", "eda_report.rds"))
message("Rapport EDA sauvegardé")

message("\n=== Analyse exploratoire terminée ===")
message("Tous les graphiques ont été sauvegardés dans le répertoire figures/")
