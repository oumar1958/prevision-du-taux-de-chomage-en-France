"""
 =============================================================================
 01_download_data.py
 =============================================================================
 Script Python pour générer des données macroéconomiques synthétiques réalistes
 Alternative au téléchargement depuis les API officielles
 Auteur : Data Scientist Senior
 Date : 2026-06-29
 =============================================================================

 Ce script génère des données synthétiques basées sur les caractéristiques 
 économiques françaises réelles pour permettre de tester le pipeline complet
"""

import numpy as np
import pandas as pd
from datetime import datetime, timedelta
import os

# =============================================================================
# GÉNÉRATION DES DONNÉES SYNTHÉTIQUES
# =============================================================================

print("=== Génération de données macroéconomiques synthétiques ===")

# Paramètres de simulation
np.random.seed(42)  # Pour la reproductibilité

# Période : 2000-2024 (mensuel)
start_date = datetime(2000, 1, 1)
end_date = datetime(2024, 12, 31)

dates = pd.date_range(start=start_date, end=end_date, freq='M')
n_observations = len(dates)

print(f"Nombre d'observations : {n_observations}")
print(f"Période : {min(dates)} à {max(dates)}")

# =============================================================================
# GÉNÉRATION DES VARIABLES MACROÉCONOMIQUES
# =============================================================================

time = np.arange(1, n_observations + 1)

# 1. Taux de chômage (variable cible)
trend_unemployment = 9 - 0.03 * time + 0.0005 * time**2
seasonal_unemployment = 0.3 * np.sin(2 * np.pi * time / 12)
cycle_unemployment = 1.5 * np.sin(2 * np.pi * time / 60)
noise_unemployment = np.random.normal(0, 0.3, n_observations)

unemployment_rate = trend_unemployment + seasonal_unemployment + cycle_unemployment + noise_unemployment
unemployment_rate = np.clip(unemployment_rate, 5, 12)

# 2. PIB
trend_gdp = 100 + 0.15 * time
shock_2008 = np.zeros(n_observations)
shock_2020 = np.zeros(n_observations)

idx_2008 = np.where(dates >= datetime(2008, 1, 1))[0][0]
idx_2009 = np.where(dates >= datetime(2009, 12, 31))[0][0]
shock_2008[idx_2008:idx_2009] = -5 * np.exp(-(np.arange(idx_2009 - idx_2008)) / 10)

idx_2020 = np.where(dates >= datetime(2020, 1, 1))[0][0]
idx_2021 = np.where(dates >= datetime(2021, 6, 30))[0][0]
shock_2020[idx_2020:idx_2021] = -8 * np.exp(-(np.arange(idx_2021 - idx_2020)) / 8)

seasonal_gdp = 0.5 * np.sin(2 * np.pi * time / 12)
noise_gdp = np.random.normal(0, 0.5, n_observations)

gdp = trend_gdp + shock_2008 + shock_2020 + seasonal_gdp + noise_gdp
gdp = np.clip(gdp, 80, None)

# 3. Inflation
trend_inflation = 2 + 0.01 * time
shock_inflation_2008 = np.zeros(n_observations)
shock_inflation_2022 = np.zeros(n_observations)

idx_inf_2008 = np.where(dates >= datetime(2008, 6, 1))[0][0]
idx_inf_2009 = np.where(dates >= datetime(2009, 6, 1))[0][0]
shock_inflation_2008[idx_inf_2008:idx_inf_2009] = 2 * np.exp(-(np.arange(idx_inf_2009 - idx_inf_2008)) / 6)

idx_inf_2021 = np.where(dates >= datetime(2021, 9, 1))[0][0]
idx_inf_2023 = np.where(dates >= datetime(2023, 6, 1))[0][0]
shock_inflation_2022[idx_inf_2021:idx_inf_2023] = 4 * np.exp(-(np.arange(idx_inf_2023 - idx_inf_2021)) / 10)

seasonal_inflation = 0.2 * np.sin(2 * np.pi * time / 12)
noise_inflation = np.random.normal(0, 0.3, n_observations)

inflation = trend_inflation + shock_inflation_2008 + shock_inflation_2022 + seasonal_inflation + noise_inflation
inflation = np.clip(inflation, -1, 6)

# 4. Indice des prix (CPI)
cpi = np.zeros(n_observations)
cpi[0] = 100
for i in range(1, n_observations):
    cpi[i] = cpi[i-1] * (1 + inflation[i]/100/12)

# 5. Taux d'intérêt
trend_interest = 4 - 0.02 * time
seasonal_interest = 0.1 * np.sin(2 * np.pi * time / 12)
noise_interest = np.random.normal(0, 0.2, n_observations)

interest_rate = trend_interest + seasonal_interest + noise_interest
interest_rate = np.clip(interest_rate, 0, 5)

# 6. Confiance des ménages
confidence = 100 - 3 * (unemployment_rate - np.mean(unemployment_rate)) + np.random.normal(0, 3, n_observations)
confidence = np.clip(confidence, 70, 110)

# 7. Production industrielle
industrial_production = gdp * 0.8 + np.random.normal(0, 2, n_observations)
industrial_production = np.clip(industrial_production, 60, None)

# 8. Consommation
consumption = gdp * 0.6 + np.random.normal(0, 1.5, n_observations)
consumption = np.clip(consumption, 50, None)

# 9. Exportations
exports = gdp * 0.25 + np.random.normal(0, 3, n_observations)
exports = np.clip(exports, 20, None)

# 10. Importations
imports = (exports + consumption * 0.3) * 0.8 + np.random.normal(0, 2, n_observations)
imports = np.clip(imports, 20, None)

# =============================================================================
# CRÉATION DU DATAFRAME
# =============================================================================

data = pd.DataFrame({
    'date': dates,
    'unemployment_rate': np.round(unemployment_rate, 2),
    'gdp': np.round(gdp, 2),
    'inflation': np.round(inflation, 2),
    'cpi': np.round(cpi, 2),
    'interest_rate': np.round(interest_rate, 2),
    'consumer_confidence': np.round(confidence, 2),
    'industrial_production': np.round(industrial_production, 2),
    'consumption': np.round(consumption, 2),
    'exports': np.round(exports, 2),
    'imports': np.round(imports, 2)
})

print("\n=== Statistiques descriptives ===")
print(data.describe())

# =============================================================================
# VÉRIFICATION DES DONNÉES
# =============================================================================

print("\n=== Vérification des données ===")
print(f"Valeurs manquantes : {data.isnull().sum().sum()}")
print(f"Valeurs aberrantes détectées : {((data['unemployment_rate'] > 15) | (data['unemployment_rate'] < 0)).sum()}")

# =============================================================================
# SAUVEGARDE DES DONNÉES
# =============================================================================

print("\n=== Sauvegarde des données ===")

# Création des répertoires si nécessaires
os.makedirs('../data/raw', exist_ok=True)

# Sauvegarde en CSV
output_path = '../data/raw/macroeconomic_data.csv'
data.to_csv(output_path, index=False)
print(f"Données sauvegardées : {output_path}")

# Sauvegarde des métadonnées
metadata = pd.DataFrame({
    'variable': data.columns[1:],
    'source': 'Synthetic',
    'description': [
        'Taux de chômage harmonisé (%)',
        'PIB réel (indice base 100)',
        'Inflation annuelle (%)',
        'Indice des prix à la consommation',
        'Taux d\'intérêt long terme (%)',
        'Indicateur de confiance des ménages',
        'Indice de production industrielle',
        'Consommation finale (indice)',
        'Exportations (indice)',
        'Importations (indice)'
    ],
    'download_date': datetime.now().strftime('%Y-%m-%d %H:%M:%S'),
    'observations': n_observations
})

metadata_path = '../data/raw/metadata.csv'
metadata.to_csv(metadata_path, index=False)
print(f"Métadonnées sauvegardées : {metadata_path}")

# =============================================================================
# RAPPORT DE GÉNÉRATION
# =============================================================================

print("\n=== Rapport de génération ===")
print(f"Date de génération : {datetime.now().strftime('%Y-%m-%d %H:%M:%S')}")
print(f"Nombre de variables : {len(data.columns) - 1}")
print(f"Période couverte : {min(data['date'])} à {max(data['date'])}")
print(f"Nombre total d'observations : {n_observations}")

print("\n=== Données synthétiques générées avec succès ===")
print("Les données sont prêtes à être utilisées dans le pipeline")
