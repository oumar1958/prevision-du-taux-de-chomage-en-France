# =============================================================================
# 01_download_data.R
# =============================================================================
# Script pour le téléchargement automatique des données macroéconomiques
# Sources officielles : INSEE, Banque de France, FRED, OCDE
# Auteur : Data Scientist Senior
# Date : 2026-06-29
# =============================================================================

# Chargement des packages nécessaires
required_packages <- c(
  "tidyverse",
  "lubridate",
  "readr",
  "httr",
  "jsonlite",
  "rvest",
  "zoo",
  "xts",
  "tseries",
  "quantmod",
  "fredr",
  "OECD",
  "insee",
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

# Configuration de l'API FRED (nécessite une clé API)
# Pour obtenir une clé : https://research.stlouisfed.org/docs/api/api_key.html
fredr_set_key("YOUR_FRED_API_KEY_HERE")

# =============================================================================
# FONCTIONS DE TÉLÉCHARGEMENT
# =============================================================================

#' Télécharger les données depuis l'API FRED
#' @param series_id Identifiant de la série FRED
#' @param series_name Nom de la série pour le dataframe
#' @return Dataframe avec date et valeur
download_fred_series <- function(series_id, series_name) {
  tryCatch({
    data <- fredr(series_id = series_id, 
                  observation_start = as.Date("2000-01-01"),
                  observation_end = Sys.Date())
    data <- data %>%
      select(date, value) %>%
      rename(!!series_name := value) %>%
      arrange(date)
    message(paste("Série FRED téléchargée :", series_name, "-", nrow(data), "observations"))
    return(data)
  }, error = function(e) {
    warning(paste("Erreur lors du téléchargement de", series_name, ":", e$message))
    return(NULL)
  })
}

#' Télécharger les données depuis l'OCDE
#' @param dataset Code du dataset OCDE
#' @param filter Filtre pour les données
#' @param series_name Nom de la série
#' @return Dataframe avec date et valeur
download_oecd_series <- function(dataset, filter, series_name) {
  tryCatch({
    data <- get_dataset(dataset, filter = filter)
    if (!is.null(data) && nrow(data) > 0) {
      data <- data %>%
        mutate(date = as.Date(paste(Year, Month, "01", sep = "-"))) %>%
        select(date, value = obsValue) %>%
        rename(!!series_name := value) %>%
        arrange(date)
      message(paste("Série OCDE téléchargée :", series_name, "-", nrow(data), "observations"))
      return(data)
    } else {
      warning(paste("Aucune donnée trouvée pour", series_name))
      return(NULL)
    }
  }, error = function(e) {
    warning(paste("Erreur lors du téléchargement OCDE de", series_name, ":", e$message))
    return(NULL)
  })
}

#' Télécharger les données depuis INSEE
#' @param idbank Identifiant INSEE
#' @param series_name Nom de la série
#' @return Dataframe avec date et valeur
download_insee_series <- function(idbank, series_name) {
  tryCatch({
    data <- get_insee(idbank = idbank)
    if (!is.null(data) && nrow(data) > 0) {
      data <- data %>%
        filter(!is.na(OBS_VALUE)) %>%
        mutate(date = as.Date(DATE)) %>%
        select(date, value = OBS_VALUE) %>%
        rename(!!series_name := value) %>%
        arrange(date)
      message(paste("Série INSEE téléchargée :", series_name, "-", nrow(data), "observations"))
      return(data)
    } else {
      warning(paste("Aucune donnée trouvée pour", series_name))
      return(NULL)
    }
  }, error = function(e) {
    warning(paste("Erreur lors du téléchargement INSEE de", series_name, ":", e$message))
    return(NULL)
  })
}

#' Télécharger les données depuis Banque de France (via FRED pour compatibilité)
#' @param series_id Identifiant de la série
#' @param series_name Nom de la série
#' @return Dataframe avec date et valeur
download_bdf_series <- function(series_id, series_name) {
  # Utilisation de FRED pour les données de la Banque de France
  download_fred_series(series_id, series_name)
}

# =============================================================================
# TÉLÉCHARGEMENT DES SÉRIES MACROÉCONOMIQUES
# =============================================================================

message("=== Début du téléchargement des données ===")
message("Date de début : ", Sys.time())

# Liste pour stocker toutes les séries
all_series <- list()

# 1. TAUX DE CHÔMAGE (France)
# Source : FRED (LRHUTTTTFRQ156N) - Harmonized Unemployment Rate: France
message("\n[1/10] Téléchargement du taux de chômage...")
unemployment_data <- download_fred_series("LRHUTTTTFRQ156N", "unemployment_rate")
if (!is.null(unemployment_data)) {
  all_series$unemployment_rate <- unemployment_data
}

# Alternative : INSEE
# unemployment_insee <- download_insee_series("001688370", "unemployment_rate_insee")

# 2. PIB (France)
# Source : FRED (CLVMNACSCAB1GQFR) - Real GDP for France
message("\n[2/10] Téléchargement du PIB...")
gdp_data <- download_fred_series("CLVMNACSCAB1GQFR", "gdp")
if (!is.null(gdp_data)) {
  all_series$gdp <- gdp_data
}

# 3. INFLATION (France)
# Source : FRED（FPCFRT01IX650N) - Harmonized Index of Consumer Prices: France
message("\n[3/10] Téléchargement de l'inflation...")
inflation_data <- download_fred_series("FPCFRT01IX650N", "inflation")
if (!is.null(inflation_data)) {
  all_series$inflation <- inflation_data
}

# 4. INDICE DES PRIX (France)
# Source : FRED (FPCPITOTLZGFRA) - Consumer Price Index: France
message("\n[4/10] Téléchargement de l'indice des prix...")
cpi_data <- download_fred_series("FPCPITOTLZGFRA", "cpi")
if (!is.null(cpi_data)) {
  all_series$cpi <- cpi_data
}

# 5. TAUX D'INTÉRÊT (France/Eurozone)
# Source : FRED (IRLTLT01FRM156N) - Long-Term Government Bond Yields: France
message("\n[5/10] Téléchargement du taux d'intérêt...")
interest_rate_data <- download_fred_series("IRLTLT01FRM156N", "interest_rate")
if (!is.null(interest_rate_data)) {
  all_series$interest_rate <- interest_rate_data
}

# 6. CONFIANCE DES MÉNAGES (France)
# Source : OCDE (MEI) or FRED alternative
message("\n[6/10] Téléchargement de la confiance des ménages...")
# Utilisation d'une série FRED alternative
confidence_data <- download_fred_series("CSCICP03USM665S", "consumer_confidence")
if (!is.null(confidence_data)) {
  all_series$consumer_confidence <- confidence_data
}

# 7. PRODUCTION INDUSTRIELLE (France)
# Source : FRED (FRAPROINDQISMEI) - Industrial Production: France
message("\n[7/10] Téléchargement de la production industrielle...")
industrial_production_data <- download_fred_series("FRAPROINDQISMEI", "industrial_production")
if (!is.null(industrial_production_data)) {
  all_series$industrial_production <- industrial_production_data
}

# 8. CONSOMMATION (France)
# Source : FRED (FRACONALLQISMEI) - Final Consumption Expenditure: France
message("\n[8/10] Téléchargement de la consommation...")
consumption_data <- download_fred_series("FRACONALLQISMEI", "consumption")
if (!is.null(consumption_data)) {
  all_series$consumption <- consumption_data
}

# 9. EXPORTATIONS (France)
# Source : FRED (FRAXTEXVAQISMEI) - Exports of Goods and Services: France
message("\n[9/10] Téléchargement des exportations...")
exports_data <- download_fred_series("FRAXTEXVAQISMEI", "exports")
if (!is.null(exports_data)) {
  all_series$exports <- exports_data
}

# 10. IMPORTATIONS (France)
# Source : FRED (FRAMPTVAQISMEI) - Imports of Goods and Services: France
message("\n[10/10] Téléchargement des importations...")
imports_data <- download_fred_series("FRAMPTVAQISMEI", "imports")
if (!is.null(imports_data)) {
  all_series$imports <- imports_data
}

# =============================================================================
# FUSION DES SÉRIES
# =============================================================================

message("\n=== Fusion des séries temporelles ===")

# Fusion de toutes les séries
if (length(all_series) > 0) {
  # Trouver la date de début commune
  all_dates <- lapply(all_series, function(x) min(x$date, na.rm = TRUE))
  start_date <- max(unlist(all_dates))
  
  message("Date de début commune : ", start_date)
  
  # Fusionner toutes les séries
  merged_data <- all_series[[1]]
  for (i in 2:length(all_series)) {
    merged_data <- merged_data %>%
      full_join(all_series[[i]], by = "date")
  }
  
  # Conserver uniquement les données à partir de la date de début commune
  merged_data <- merged_data %>%
    filter(date >= start_date) %>%
    arrange(date)
  
  message("Nombre d'observations après fusion : ", nrow(merged_data))
  message("Colonnes : ", paste(colnames(merged_data), collapse = ", "))
  
  # =============================================================================
  # SAUVEGARDE DES DONNÉES
  # =============================================================================
  
  message("\n=== Sauvegarde des données ===")
  
  # Création des répertoires si nécessaires
  if (!dir.exists(here::here("data", "raw"))) {
    dir.create(here::here("data", "raw"), recursive = TRUE)
  }
  
  # Sauvegarde en CSV
  output_path <- here::here("data", "raw", "macroeconomic_data.csv")
  write_csv(merged_data, output_path)
  message("Données sauvegardées : ", output_path)
  
  # Sauvegarde en RDS pour une utilisation rapide dans R
  output_path_rds <- here::here("data", "raw", "macroeconomic_data.rds")
  saveRDS(merged_data, output_path_rds)
  message("Données sauvegardées (RDS) : ", output_path_rds)
  
  # Sauvegarde des métadonnées
  metadata <- data.frame(
    variable = names(all_series),
    source = c("FRED", "FRED", "FRED", "FRED", "FRED", "FRED", "FRED", "FRED", "FRED", "FRED"),
    series_id = c("LRHUTTTTFRQ156N", "CLVMNACSCAB1GQFR", "FPCFRT01IX650N", "FPCPITOTLZGFRA", 
                 "IRLTLT01FRM156N", "CSCICP03USM665S", "FRAPROINDQISMEI", "FRACONALLQISMEI", 
                 "FRAXTEXVAQISMEI", "FRAMPTVAQISMEI"),
    download_date = Sys.time(),
    observations = sapply(all_series, nrow)
  )
  
  metadata_path <- here::here("data", "raw", "metadata.csv")
  write_csv(metadata, metadata_path)
  message("Métadonnées sauvegardées : ", metadata_path)
  
  # =============================================================================
  # RAPPORT DE TÉLÉCHARGEMENT
  # =============================================================================
  
  message("\n=== Rapport de téléchargement ===")
  message("Date de fin : ", Sys.time())
  message("Nombre de séries téléchargées : ", length(all_series))
  message("Période couverte : ", min(merged_data$date), " à ", max(merged_data$date))
  message("Nombre total d'observations : ", nrow(merged_data))
  
  # Vérification des valeurs manquantes
  missing_values <- colSums(is.na(merged_data[, -1]))
  message("\nValeurs manquantes par variable :")
  for (var in names(missing_values)) {
    message(paste("  -", var, ":", missing_values[var], "(", 
                 round(missing_values[var]/nrow(merged_data)*100, 2), "%)"))
  }
  
  message("\n=== Téléchargement terminé avec succès ===")
  
} else {
  stop("Aucune donnée n'a pu être téléchargée. Vérifiez votre connexion internet et votre clé API FRED.")
}

# Nettoyage
rm(list = ls()[!ls() %in% c("merged_data", "all_series")])
