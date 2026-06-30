# =============================================================================
# 11_model_comparison.R
# =============================================================================
# Script pour la comparaison des modèles et sélection du meilleur modèle
# Auteur : Data Scientist Senior
# Date : 2026-06-29
# =============================================================================

# Chargement des packages nécessaires
required_packages <- c(
  "tidyverse",
  "lubridate",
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
# CHARGEMENT DES RÉSULTATS DES MODÈLES
# =============================================================================

message("=== Chargement des résultats des modèles ===")

# Liste des modèles à comparer
model_files <- c(
  "arima_model.rds",
  "arimax_model.rds",
  "var_model.rds",
  "xgboost_model.rds",
  "lstm_model.rds"
)

# Chargement des métriques
all_metrics <- data.frame()

for (model_file in model_files) {
  model_path <- here::here("outputs", model_file)
  
  if (file.exists(model_path)) {
    model_results <- readRDS(model_path)
    
    if (!is.null(model_results$metrics)) {
      if (is.data.frame(model_results$metrics)) {
        all_metrics <- rbind(all_metrics, model_results$metrics)
      } else if (is.list(model_results$metrics)) {
        # Convertir en dataframe si nécessaire
        metrics_df <- as.data.frame(model_results$metrics)
        all_metrics <- rbind(all_metrics, metrics_df)
      }
    }
    message(paste("Modèle chargé :", model_file))
  } else {
    warning(paste("Fichier non trouvé :", model_path))
  }
}

# Vérification des données chargées
if (nrow(all_metrics) == 0) {
  stop("Aucune métrique de modèle trouvée. Exécutez d'abord les scripts de modélisation.")
}

message("\nMétriques chargées pour ", nrow(all_metrics), " modèles")

# =============================================================================
# CHARGEMENT DES MÉTRIQUES ADDITIONNELLES
# =============================================================================

message("\n=== Chargement des métriques additionnelles ===")

# Chargement des fichiers CSV de métriques
metric_files <- list.files(here::here("outputs"), pattern = "_metrics.csv", full.names = TRUE)

for (metric_file in metric_files) {
  tryCatch({
    metrics <- read_csv(metric_file, show_col_types = FALSE)
    all_metrics <- rbind(all_metrics, metrics)
  }, error = function(e) {
    warning(paste("Erreur lors du chargement de", metric_file, ":", e$message))
  })
}

# Nettoyage des données
all_metrics <- all_metrics %>%
  filter(!is.na(model)) %>%
  distinct(model, .keep_all = TRUE)

message("Nombre total de modèles après nettoyage : ", nrow(all_metrics))

# =============================================================================
# NORMALISATION DES MÉTRIQUES
# =============================================================================

message("\n=== Normalisation des métriques ===")

# Sélection des colonnes de métriques numériques
metric_cols <- c("rmse", "mae", "mape", "mase", "smape", "r_squared")
available_metrics <- metric_cols[metric_cols %in% colnames(all_metrics)]

# Pour les métriques d'erreur (RMSE, MAE, MAPE, MASE, SMAPE) : plus bas = meilleur
# Pour R² : plus haut = meilleur

# Normalisation (0-1) avec inversion pour les métriques d'erreur
normalized_metrics <- all_metrics

for (metric in available_metrics) {
  if (metric == "r_squared") {
    # Pour R², plus haut est meilleur
    min_val <- min(normalized_metrics[[metric]], na.rm = TRUE)
    max_val <- max(normalized_metrics[[metric]], na.rm = TRUE)
    normalized_metrics[[paste0(metric, "_norm")]] <- 
      (normalized_metrics[[metric]] - min_val) / (max_val - min_val)
  } else {
    # Pour les métriques d'erreur, plus bas est meilleur
    min_val <- min(normalized_metrics[[metric]], na.rm = TRUE)
    max_val <- max(normalized_metrics[[metric]], na.rm = TRUE)
    normalized_metrics[[paste0(metric, "_norm")]] <- 
      1 - (normalized_metrics[[metric]] - min_val) / (max_val - min_val)
  }
}

# =============================================================================
# CALCUL DU SCORE GLOBAL
# =============================================================================

message("\n=== Calcul du score global ===")

# Calcul d'un score composite (moyenne des métriques normalisées)
norm_cols <- paste0(available_metrics, "_norm")
normalized_metrics$composite_score <- rowMeans(normalized_metrics[, norm_cols], na.rm = TRUE)

# Classement des modèles
normalized_metrics <- normalized_metrics %>%
  arrange(desc(composite_score))

message("Classement des modèles :")
print(normalized_metrics[, c("model", "composite_score", available_metrics)])

# =============================================================================
# SÉLECTION DU MEILLEUR MODÈLE
# =============================================================================

message("\n=== Sélection du meilleur modèle ===")

best_model <- normalized_metrics[1, ]
message("Meilleur modèle : ", best_model$model)
message("Score composite : ", round(best_model$composite_score, 4))

# =============================================================================
# VISUALISATIONS
# =============================================================================

message("\n=== Création des visualisations ===")

if (!dir.exists(here::here("figures"))) {
  dir.create(here::here("figures"), recursive = TRUE)
}

# Graphique de comparaison des RMSE
if ("rmse" %in% colnames(all_metrics)) {
  rmse_plot <- ggplot(all_metrics, aes(x = reorder(model, rmse), y = rmse)) +
    geom_bar(stat = "identity", fill = "steelblue”) +
    coord_flip() +
    labs(
      title = "Comparaison des RMSE par modèle",
      x = "Modèle",
      y = "RMSE"
    ) +
    theme_minimal()
  
  ggsave(here::here("figures", "model_comparison_rmse.png"), rmse_plot, 
         width = 10, height = 6, dpi = 300)
  message("Graphique RMSE sauvegardé")
}

# Graphique de comparaison des MAE
if ("mae" %in% colnames(all_metrics)) {
  mae_plot <- ggplot(all_metrics, aes(x = reorder(model, mae), y = mae)) +
    geom_bar(stat = "identity", fill = "steelblue”) +
    coord_flip() +
    labs(
      title = "Comparaison des MAE par modèle",
      x = "Modèle",
      y = "MAE"
    ) +
    theme_minimal()
  
  ggsave(here::here("figures", "model_comparison_mae.png"), mae_plot, 
         width = 10, height = 6, dpi = 300)
  message("Graphique MAE sauvegardé")
}

# Graphique de comparaison des MAPE
if ("mape" %in% colnames(all_metrics)) {
  mape_plot <- ggplot(all_metrics, aes(x = reorder(model, mape), y = mape)) +
    geom_bar(stat = "identity", fill = "steelblue”) +
    coord_flip() +
    labs(
      title = "Comparaison des MAPE par modèle",
      x = "Modèle",
      y = "MAPE (%)"
    ) +
    theme_minimal()
  
  ggsave(here::here("figures", "model_comparison_mape.png"), mape_plot, 
         width = 10, height = 6, dpi = 300)
  message("Graphique MAPE sauvegardé")
}

# Graphique de comparaison des R²
if ("r_squared" %in% colnames(all_metrics)) {
  r2_plot <- ggplot(all_metrics, aes(x = reorder(model, r_squared), y = r_squared)) +
    geom_bar(stat = "identity", fill = "steelblue”) +
    coord_flip() +
    labs(
      title = "Comparaison des R² par modèle",
      x = "Modèle",
      y = "R²"
    ) +
    theme_minimal()
  
  ggsave(here::here("figures", "model_comparison_r2.png"), r2_plot, 
         width = 10, height = 6, dpi = 300)
  message("Graphique R² sauvegardé")
}

# Graphique radar des métriques normalisées
if (length(available_metrics) >= 3) {
  # Préparation des données pour le graphique radar
  radar_data <- normalized_metrics[, c("model", norm_cols)]
  radar_long <- radar_data %>%
    pivot_longer(cols = -model, names_to = "metric", values_to = "value")
  
  radar_plot <- ggplot(radar_long, aes(x = metric, y = value, group = model, color = model)) +
    geom_line(linewidth = 1) +
    geom_point(size = 3) +
    coord_polar(start = 0) +
    labs(
      title = "Comparaison radar des modèles",
      x = "",
      y = "Score normalisé",
      color = "Modèle"
    ) +
    theme_minimal() +
    theme(axis.text.x = element_text(angle = 45, hjust = 1))
  
  ggsave(here::here("figures", "model_comparison_radar.png"), radar_plot, 
         width = 12, height = 10, dpi = 300)
  message("Graphique radar sauvegardé")
}

# Graphique du score composite
composite_plot <- ggplot(normalized_metrics, aes(x = reorder(model, composite_score), y = composite_score)) +
  geom_bar(stat = "identity", fill = ifelse(normalized_metrics$model == best_model$model, 
                                           "darkgreen", "steelblue")) +
  coord_flip() +
  labs(
    title = "Score composite par modèle",
    subtitle = paste("Meilleur modèle :", best_model$model),
    x = "Modèle",
    y = "Score composite"
  ) +
  theme_minimal()

ggsave(here::here("figures", "model_comparison_composite.png"), composite_plot, 
       width = 10, height = 6, dpi = 300)
message("Graphique du score composite sauvegardé")

# Graphique combiné de toutes les métriques
if (length(available_metrics) >= 2) {
  combined_data <- all_metrics %>%
    select(model, all_of(available_metrics)) %>%
    pivot_longer(cols = -model, names_to = "metric", values_to = "value")
  
  combined_plot <- ggplot(combined_data, aes(x = model, y = value, fill = metric)) +
    geom_bar(stat = "identity", position = "dodge") +
    coord_flip() +
    labs(
      title = "Comparaison complète des modèles",
      x = "Modèle",
      y = "Valeur",
      fill = "Métrique"
    ) +
    theme_minimal() +
    theme(legend.position = "bottom")
  
  ggsave(here::here("figures", "model_comparison_combined.png"), combined_plot, 
         width = 14, height = 8, dpi = 300)
  message("Graphique combiné sauvegardé")
}

# =============================================================================
# TABLEAU RÉCAPITULATIF
# =============================================================================

message("\n=== Tableau récapitulatif ===")

# Création d'un tableau formaté
summary_table <- normalized_metrics %>%
  select(model, all_of(available_metrics), composite_score) %>%
  mutate(across(all_of(available_metrics), ~round(.x, 4))) %>%
  mutate(composite_score = round(composite_score, 4)) %>%
  arrange(desc(composite_score))

print(summary_table)

# Sauvegarde du tableau
write_csv(summary_table, here::here("outputs", "model_comparison_summary.csv"))
message("Tableau récapitulatif sauvegardé")

# =============================================================================
# ANALYSE STATISTIQUE DES DIFFÉRENCES
# =============================================================================

message("\n=== Analyse statistique des différences ===")

# Test de Diebold-Mariano pour comparer les prévisions
# (nécessiterait les prévisions de chaque modèle sur le même échantillon)
message("Note : Le test de Diebold-Mariano nécessite les prévisions sur le même échantillon")
message("Ce test peut être ajouté en chargeant les prévisions de chaque modèle")

# =============================================================================
# RAPPORT DE COMPARAISON
# =============================================================================

message("\n=== Rapport de comparaison ===")

comparison_report <- list(
  n_models = nrow(all_metrics),
  best_model = best_model$model,
  best_score = best_model$composite_score,
  all_metrics = all_metrics,
  normalized_metrics = normalized_metrics,
  summary_table = summary_table,
  metrics_used = available_metrics,
  comparison_date = Sys.time()
)

saveRDS(comparison_report, here::here("outputs", "model_comparison_report.rds"))
message("Rapport de comparaison sauvegardé")

# =============================================================================
# RECOMMANDATIONS
# =============================================================================

message("\n=== Recommandations ===")

message("Recommandations basées sur les résultats :")
message("1. Meilleur modèle global : ", best_model$model)
message("2. Score composite : ", round(best_model$composite_score, 4))

if ("rmse" %in% colnames(best_model)) {
  message("3. RMSE : ", round(best_model$rmse, 4))
}

if ("mape" %in% colnames(best_model)) {
  message("4. MAPE : ", round(best_model$mape, 2), "%")
}

message("\nInterprétation :")
if (best_model$composite_score > 0.7) {
  message("- Le modèle sélectionné a une performance excellente")
} else if (best_model$composite_score > 0.5) {
  message("- Le modèle sélectionné a une performance bonne")
} else {
  message("- Le modèle sélectionné a une performance modérée")
}

message("\n=== Comparaison des modèles terminée ===")
