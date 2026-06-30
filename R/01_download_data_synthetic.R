# =============================================================================
# 01_download_data_synthetic.R
# =============================================================================
# Script pour générer des données macroéconomiques synthétiques réalistes
# Alternative au téléchargement depuis les API officielles
# Auteur : Data Scientist Senior
# Date : 2026-06-29
# =============================================================================

# Ce script génère des données synthétiques basées sur les caractéristiques 
# économiques françaises réelles pour permettre de tester le pipeline complet

# =============================================================================
# GÉNÉRATION DES DONNÉES SYNTHÉTIQUES
# =============================================================================

message("=== Génération de données macroéconomiques synthétiques ===")

# Paramètres de simulation
set.seed(42)  # Pour la reproductibilité

# Période : 2000-2024 (mensuel)
start_year <- 2000
end_year <- 2024
dates <- seq(as.Date(paste0(start_year, "-01-01")), 
             as.Date(paste0(end_year, "-12-31")), 
             by = "month")

n_observations <- length(dates)
message("Nombre d'observations : ", n_observations)
message("Période : ", min(dates), " à ", max(dates))

# =============================================================================
# GÉNÉRATION DES VARIABLES MACROÉCONOMIQUES
# =============================================================================

# 1. Taux de chômage (variable cible)
# Caractéristiques : tendance à la baisse après 2015, saisonnalité légère
time <- 1:n_observations
trend_unemployment <- 9 - 0.03 * time + 0.0005 * time^2  # Tendance quadratique
seasonal_unemployment <- 0.3 * sin(2 * pi * time / 12)  # Saisonnalité annuelle
cycle_unemployment <- 1.5 * sin(2 * pi * time / 60)  # Cycle économique (5 ans)
noise_unemployment <- rnorm(n_observations, 0, 0.3)

unemployment_rate <- trend_unemployment + seasonal_unemployment + 
                     cycle_unemployment + noise_unemployment

# Ajustement pour avoir des valeurs réalistes (entre 5% et 12%)
unemployment_rate <- pmax(pmin(unemployment_rate, 12), 5)

# 2. PIB (Produit Intérieur Brut)
# Caractéristiques : croissance tendancielle, récession en 2008-2009 et 2020
trend_gdp <- 100 + 0.15 * time  # Croissance tendancielle
shock_2008 <- ifelse(dates >= as.Date("2008-01-01") & dates <= as.Date("2009-12-31"), 
                    -5 * exp(-(time[dates >= as.Date("2008-01-01") & dates <= as.Date("2009-12-31")] - 
                              which(dates == as.Date("2008-01-01"))[1]) / 10), 0)
shock_2020 <- ifelse(dates >= as.Date("2020-01-01") & dates <= as.Date("2021-06-30"), 
                    -8 * exp(-(time[dates >= as.Date("2020-01-01") & dates <= as.Date("2021-06-30")] - 
                              which(dates == as.Date("2020-01-01"))[1]) / 8), 0)
seasonal_gdp <- 0.5 * sin(2 * pi * time / 12)
noise_gdp <- rnorm(n_observations, 0, 0.5)

gdp <- trend_gdp + shock_2008 + shock_2020 + seasonal_gdp + noise_gdp
gdp <- pmax(gdp, 80)  # PIB minimum réaliste

# 3. Inflation
# Caractéristiques : volatilité, pics en 2008 et 2022
trend_inflation <- 2 + 0.01 * time
shock_inflation_2008 <- ifelse(dates >= as.Date("2008-06-01") & dates <= as.Date("2009-06-01"), 
                           2 * exp(-(time[dates >= as.Date("2008-06-01") & dates <= as.Date("2009-06-01")] - 
                                     which(dates == as.Date("2008-06-01"))[1]) / 6), 0)
shock_inflation_2022 <- ifelse(dates >= as.Date("2021-09-01") & dates <= as.Date("2023-06-01"), 
                           4 * exp(-(time[dates >= as.Date("2021-09-01") & dates <= as.Date("2023-06-01")] - 
                                     which(dates == as.Date("2021-09-01"))[1]) / 10), 0)
seasonal_inflation <- 0.2 * sin(2 * pi * time / 12)
noise_inflation <- rnorm(n_observations, 0, 0.3)

inflation <- trend_inflation + shock_inflation_2008 + shock_inflation_2022 + 
             seasonal_inflation + noise_inflation
inflation <- pmax(pmin(inflation, 6), -1)  # Inflation entre -1% et 6%

# 4. Indice des prix (CPI)
# Dérivé de l'inflation avec accumulation
cpi <- 100
for (i in 2:n_observations) {
  cpi[i] <- cpi[i-1] * (1 + inflation[i]/100/12)
}

# 5. Taux d'intérêt
# Caractéristiques : corrélation avec l'inflation, baisse après 2008
trend_interest <- 4 - 0.02 * time
seasonal_interest <- 0.1 * sin(2 * pi * time / 12)
noise_interest <- rnorm(n_observations, 0, 0.2)

interest_rate <- trend_interest + seasonal_interest + noise_interest
interest_rate <- pmax(pmin(interest_rate, 5), 0)  # Taux entre 0% et 5%

# 6. Confiance des ménages
# Caractéristiques : corrélation négative avec le chômage
confidence <- 100 - 3 * (unemployment_rate - mean(unemployment_rate)) + 
              rnorm(n_observations, 0, 3)
confidence <- pmax(pmin(confidence, 110), 70)  # Entre 70 et 110

# 7. Production industrielle
# Caractéristiques : corrélation avec le PIB
industrial_production <- gdp * 0.8 + rnorm(n_observations, 0, 2)
industrial_production <- pmax(industrial_production, 60)

# 8. Consommation
# Caractéristiques : plus stable que le PIB
consumption <- gdp * 0.6 + rnorm(n_observations, 0, 1.5)
consumption <- pmax(consumption, 50)

# 9. Exportations
# Caractéristiques : volatilité, dépendance de la demande mondiale
exports <- gdp * 0.25 + rnorm(n_observations, 0, 3)
exports <- pmax(exports, 20)

# 10. Importations
# Caractéristiques : corrélation avec les exportations et la consommation
imports <- (exports + consumption * 0.3) * 0.8 + rnorm(n_observations, 0, 2)
imports <- pmax(imports, 20)

# =============================================================================
# CRÉATION DU DATAFRAME
# =============================================================================

data <- data.frame(
  date = dates,
  unemployment_rate = round(unemployment_rate, 2),
  gdp = round(gdp, 2),
  inflation = round(inflation, 2),
  cpi = round(cpi, 2),
  interest_rate = round(interest_rate, 2),
  consumer_confidence = round(confidence, 2),
  industrial_production = round(industrial_production, 2),
  consumption = round(consumption, 2),
  exports = round(exports, 2),
  imports = round(imports, 2)
)

message("\n=== Statistiques descriptives ===")
print(summary(data))

# =============================================================================
# VÉRIFICATION DES DONNÉES
# =============================================================================

message("\n=== Vérification des données ===")
message("Valeurs manquantes : ", sum(is.na(data)))
message("Valeurs aberrantes détectées : ", sum(data$unemployment_rate > 15 | data$unemployment_rate < 0))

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
write.csv(data, output_path, row.names = FALSE)
message("Données sauvegardées : ", output_path)

# Sauvegarde en RDS
output_path_rds <- here::here("data", "raw", "macroeconomic_data.rds")
saveRDS(data, output_path_rds)
message("Données sauvegardées (RDS) : ", output_path_rds)

# Sauvegarde des métadonnées
metadata <- data.frame(
  variable = colnames(data)[-1],
  source = "Synthetic",
  description = c(
    "Taux de chômage harmonisé (%)",
    "PIB réel (indice base 100)",
    "Inflation annuelle (%)",
    "Indice des prix à la consommation",
    "Taux d'intérêt long terme (%)",
    "Indicateur de confiance des ménages",
    "Indice de production industrielle",
    "Consommation finale (indice)",
    "Exportations (indice)",
    "Importations (indice)"
  ),
  download_date = Sys.time(),
  observations = nrow(data)
)

metadata_path <- here::here("data", "raw", "metadata.csv")
write.csv(metadata, metadata_path, row.names = FALSE)
message("Métadonnées sauvegardées : ", metadata_path)

# =============================================================================
# RAPPORT DE GÉNÉRATION
# =============================================================================

message("\n=== Rapport de génération ===")
message("Date de génération : ", Sys.time())
message("Nombre de variables : ", ncol(data) - 1)
message("Période couverte : ", min(data$date), " à ", max(data$date))
message("Nombre total d'observations : ", nrow(data))

message("\n=== Données synthétiques générées avec succès ===")
message("Les données sont prêtes à être utilisées dans le pipeline")
