"""
 =============================================================================
 02_clean_data.py
 =============================================================================
 Script Python pour le nettoyage et la préparation des données
 Auteur : Data Scientist Senior
 Date : 2026-06-29
 =============================================================================
"""

import numpy as np
import pandas as pd
from datetime import datetime
import os

print("=== Chargement des données brutes ===")

# Chargement des données
input_path = '../data/raw/macroeconomic_data.csv'
data = pd.read_csv(input_path)

print(f"Données chargées : {len(data)} observations")
print(f"Période : {min(data['date'])} à {max(data['date'])}")

# =============================================================================
# NETTOYAGE DES DONNÉES
# =============================================================================

print("\n=== Nettoyage des données ===")

# 1. Conversion des types
data['date'] = pd.to_datetime(data['date'])

numeric_cols = ['unemployment_rate', 'gdp', 'inflation', 'cpi', 'interest_rate', 
                'consumer_confidence', 'industrial_production', 'consumption', 
                'exports', 'imports']

for col in numeric_cols:
    data[col] = pd.to_numeric(data[col], errors='coerce')

# 2. Vérification des valeurs manquantes
print("\nValeurs manquantes par variable :")
missing_counts = data[numeric_cols].isnull().sum()
print(missing_counts)

# 3. Imputation des valeurs manquantes (interpolation linéaire)
for col in numeric_cols:
    if missing_counts[col] > 0:
        print(f"Imputation pour {col} : {missing_counts[col]} valeurs manquantes")
        data[col] = data[col].interpolate(method='linear')
        
        # Si encore des NA, utiliser forward fill puis backward fill
        if data[col].isnull().any():
            data[col] = data[col].fillna(method='ffill')
            if data[col].isnull().any():
                data[col] = data[col].fillna(method='bfill')

# 4. Détection et traitement des valeurs aberrantes (méthode IQR)
print("\nDétection des valeurs aberrantes :")

outlier_summary = []

for col in numeric_cols:
    Q1 = data[col].quantile(0.25)
    Q3 = data[col].quantile(0.75)
    IQR = Q3 - Q1
    lower_bound = Q1 - 3 * IQR
    upper_bound = Q3 + 3 * IQR
    
    outliers = (data[col] < lower_bound) | (data[col] > upper_bound)
    outlier_count = outliers.sum()
    
    if outlier_count > 0:
        print(f"  {col} : {outlier_count} valeurs aberrantes détectées")
        
        # Winsorisation
        data[col] = np.where(data[col] < lower_bound, lower_bound, data[col])
        data[col] = np.where(data[col] > upper_bound, upper_bound, data[col])
    
    outlier_summary.append({
        'variable': col,
        'outlier_count': outlier_count,
        'outlier_pct': round(outlier_count / len(data) * 100, 2)
    })

# 5. Vérification de la fréquence des données
print("\nVérification de la fréquence des données :")

data = data.sort_values('date')

# Détection des dates manquantes
date_range = pd.date_range(start=min(data['date']), end=max(data['date']), freq='M')
missing_dates = set(date_range) - set(data['date'])

if len(missing_dates) > 0:
    print(f"Dates manquantes détectées : {len(missing_dates)}")
    
    # Création d'un dataframe complet
    complete_data = pd.DataFrame({'date': date_range})
    data = complete_data.merge(data, on='date', how='left')
    
    # Imputation pour les nouvelles dates
    for col in numeric_cols:
        data[col] = data[col].interpolate(method='linear')
        if data[col].isnull().any():
            data[col] = data[col].fillna(method='ffill')
            if data[col].isnull().any():
                data[col] = data[col].fillna(method='bfill')
    
    print("Dates manquantes ajoutées et imputées")
else:
    print("Aucune date manquante détectée")

# 6. Création de variables calendaires
print("\nCréation des variables calendaires :")

data['year'] = data['date'].dt.year
data['month'] = data['date'].dt.month
data['quarter'] = data['date'].dt.quarter
data['month_name'] = data['date'].dt.strftime('%b')
data['is_quarter_end'] = data['month'].isin([3, 6, 9, 12])
data['is_year_end'] = data['month'] == 12

print("Variables calendaires créées")

# =============================================================================
# STATISTIQUES DESCRIPTIVES APRÈS NETTOYAGE
# =============================================================================

print("\n=== Statistiques descriptives après nettoyage ===")

summary_stats = data[numeric_cols].describe()
print(summary_stats)

# Vérification finale des valeurs manquantes
final_missing = data[numeric_cols].isnull().sum()
print("\nValeurs manquantes après nettoyage :")
print(final_missing)

if final_missing.sum() > 0:
    print("ATTENTION : Il reste des valeurs manquantes après nettoyage")

# =============================================================================
# SAUVEGARDE DES DONNÉES NETTOYÉES
# =============================================================================

print("\n=== Sauvegarde des données nettoyées ===")

# Création du répertoire processed si nécessaire
os.makedirs('../data/processed', exist_ok=True)

# Sauvegarde en CSV
output_path = '../data/processed/clean_data.csv'
data.to_csv(output_path, index=False)
print(f"Données nettoyées sauvegardées : {output_path}")

# =============================================================================
# RAPPORT DE NETTOYAGE
# =============================================================================

print("\n=== Rapport de nettoyage ===")

cleaning_report = {
    'original_observations': len(data),
    'final_observations': len(data),
    'missing_before': missing_counts.to_dict(),
    'missing_after': final_missing.to_dict(),
    'outlier_summary': outlier_summary,
    'cleaning_date': datetime.now().strftime('%Y-%m-%d %H:%M:%S')
}

print(f"Observations finales : {len(data)}")
print(f"Période : {min(data['date'])} à {max(data['date'])}")

print("\n=== Nettoyage terminé avec succès ===")
