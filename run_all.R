# =============================================================================
# run_all.R - Script principal pour exécuter tout le pipeline
# =============================================================================
# Ce script exécute tous les scripts R dans l'ordre approprié
# Auteur : Data Scientist Senior
# Date : 2026-06-29
# =============================================================================

# Chargement des packages nécessaires
required_packages <- c("here", "lubridate")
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
# FONCTIONS D'EXÉCUTION
# =============================================================================

run_script <- function(script_name) {
  script_path <- here::here("R", script_name)
  
  if (!file.exists(script_path)) {
    warning(paste("Script non trouvé :", script_path))
    return(FALSE)
  }
  
  message(paste("\n", paste(rep("=", 70), collapse = "")))
  message(paste("Exécution de", script_name))
  message(paste(rep("=", 70), collapse = "")))
  message("Heure de début : ", Sys.time())
  
  tryCatch({
    source(script_path, local = TRUE)
    message("Heure de fin : ", Sys.time())
    message(paste(script_name, "terminé avec succès ✓"))
    return(TRUE)
  }, error = function(e) {
    message("Erreur dans", script_name, ":", e$message)
    return(FALSE)
  })
}

# =============================================================================
# EXÉCUTION SÉQUENTIELLE
# =============================================================================

message("=== DÉBUT DU PIPELINE COMPLET ===")
message("Date de début : ", Sys.time())
message("Projet : Prévision du Taux de Chômage en France")

# Liste des scripts à exécuter dans l'ordre
scripts <- c(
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
  "14_ETS_Prophet_RF.R",
  "11_model_comparison.R",
  "12_forecast.R"
)

# Exécution des scripts
results <- list()
for (script in scripts) {
  results[[script]] <- run_script(script)
}

# =============================================================================
# RAPPORT D'EXÉCUTION
# =============================================================================

message("\n", paste(rep("=", 70), collapse = ""))
message("RAPPORT D'EXÉCUTION")
message(paste(rep("=", 70), collapse = "")))

successful_scripts <- names(results)[results]
failed_scripts <- names(results)[!results]

message("\nScripts exécutés avec succès :")
for (script in successful_scripts) {
  message("  ✓", script)
}

if (length(failed_scripts) > 0) {
  message("\nScripts échoués :")
  for (script in failed_scripts) {
    message("  ✗", script)
  }
}

message("\n=== STATISTIQUES ===")
message("Total des scripts : ", length(scripts))
message("Réussis : ", length(successful_scripts))
message("Échoués : ", length(failed_scripts))
message("Taux de réussite : ", round(length(successful_scripts) / length(scripts) * 100, 2), "%")

message("\n=== FIN DU PIPELINE ===")
message("Date de fin : ", Sys.time())

# =============================================================================
# OPTIONS ADDITIONNELLES
# =============================================================================

# Lancer le dashboard si demandé
if (interactive()) {
  response <- readline("\nVoulez-vous lancer le dashboard Shiny ? (y/n) : ")
  if (tolower(response) == "y") {
    message("\nLancement du dashboard...")
    shiny::runApp(here::here("R", "13_dashboard.R"))
  }
}

# Générer le rapport si demandé
if (interactive()) {
  response <- readline("\nVoulez-vous générer le rapport HTML ? (y/n) : ")
  if (tolower(response) == "y") {
    message("\nGénération du rapport...")
    rmarkdown::render(here::here("report", "rapport.Rmd"), 
                      output_format = "html_document")
    message("Rapport généré : report/rapport.html")
  }
}
