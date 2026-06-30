"""
 =============================================================================
 03_EDA.py
 =============================================================================
 Script Python pour l'analyse exploratoire des données
 Auteur : Data Scientist Senior
 Date : 2026-06-29
 =============================================================================
"""

import numpy as np
import pandas as pd
import matplotlib.pyplot as plt
import seaborn as sns
from datetime import datetime
import os

print("=== Chargement des données nettoyées ===")

# Chargement des données
input_path = '../data/processed/clean_data.csv'
data = pd.read_csv(input_path)
data['date'] = pd.to_datetime(data['date'])

print(f"Données chargées : {len(data)} observations")

# Création des répertoires si nécessaires
os.makedirs('../figures', exist_ok=True)
os.makedirs('../outputs', exist_ok=True)

# Variables numériques
numeric_vars = ['unemployment_rate', 'gdp', 'inflation', 'cpi', 'interest_rate', 
                'consumer_confidence', 'industrial_production', 'consumption', 
                'exports', 'imports']

print(f"Variables numériques analysées : {', '.join(numeric_vars)}")

# =============================================================================
# STATISTIQUES DESCRIPTIVES
# =============================================================================

print("\n=== Statistiques descriptives ===")

desc_stats = data[numeric_vars].describe()
print(desc_stats)

# Sauvegarde des statistiques
desc_stats.to_csv('../outputs/descriptive_statistics.csv')
print("Statistiques descriptives sauvegardées")

# =============================================================================
# VALEURS MANQUANTES
# =============================================================================

print("\n=== Analyse des valeurs manquantes ===")

missing_data = data[numeric_vars].isnull().sum()
missing_pct = (missing_data / len(data) * 100).round(2)

missing_summary = pd.DataFrame({
    'variable': numeric_vars,
    'missing_count': missing_data.values,
    'missing_pct': missing_pct.values
})

print(missing_summary)

# =============================================================================
# ÉVOLUTION TEMPORELLE
# =============================================================================

print("\n=== Évolution temporelle ===")

fig, axes = plt.subplots(4, 3, figsize=(18, 12))
axes = axes.flatten()

for i, var in enumerate(numeric_vars):
    axes[i].plot(data['date'], data[var], linewidth=1)
    axes[i].set_title(var)
    axes[i].tick_params(axis='x', rotation=45)

plt.tight_layout()
plt.savefig('../figures/02_time_series_evolution.png', dpi=300, bbox_inches='tight')
print("Graphique d'évolution temporelle sauvegardé")
plt.close()

# =============================================================================
# DISTRIBUTIONS
# =============================================================================

print("\n=== Analyse des distributions ===")

fig, axes = plt.subplots(4, 3, figsize=(18, 12))
axes = axes.flatten()

for i, var in enumerate(numeric_vars):
    axes[i].hist(data[var], bins=30, edgecolor='black', alpha=0.7)
    axes[i].set_title(f'Distribution - {var}')
    axes[i].set_xlabel('Valeur')
    axes[i].set_ylabel('Fréquence')

plt.tight_layout()
plt.savefig('../figures/03_histograms.png', dpi=300, bbox_inches='tight')
print("Histogrammes sauvegardés")
plt.close()

# =============================================================================
# BOXPLOTS
# =============================================================================

fig, axes = plt.subplots(4, 3, figsize=(18, 12))
axes = axes.flatten()

for i, var in enumerate(numeric_vars):
    axes[i].boxplot(data[var])
    axes[i].set_title(f'Boxplot - {var}')

plt.tight_layout()
plt.savefig('../figures/04_boxplots.png', dpi=300, bbox_inches='tight')
print("Boxplots sauvegardés")
plt.close()

# =============================================================================
# CORRÉLATIONS
# =============================================================================

print("\n=== Analyse des corrélations ===")

cor_matrix = data[numeric_vars].corr()

plt.figure(figsize=(12, 10))
sns.heatmap(cor_matrix, annot=True, cmap='coolwarm', center=0, 
            square=True, linewidths=1, cbar_kws={"shrink": 0.8})
plt.title('Matrice de corrélation')
plt.tight_layout()
plt.savefig('../figures/06_correlation_heatmap.png', dpi=300, bbox_inches='tight')
print("Heatmap de corrélation sauvegardée")
plt.close()

# Sauvegarde de la matrice de corrélation
cor_matrix.to_csv('../outputs/correlation_matrix.csv')
print("Matrice de corrélation sauvegardée")

# =============================================================================
# PAIRS PLOT
# =============================================================================

print("\n=== Pairs plot ===")

# Sélection d'un sous-ensemble de variables
selected_vars = numeric_vars[:6]

# Création du pairs plot
plt.figure(figsize=(15, 15))
pd.plotting.scatter_matrix(data[selected_vars], alpha=0.5, figsize=(15, 15), 
                          diagonal='hist', marker='o', hist_kwds={'bins': 20})
plt.suptitle('Pairs Plot', y=1.02)
plt.tight_layout()
plt.savefig('../figures/07_pairs_plot.png', dpi=300, bbox_inches='tight')
print("Pairs plot sauvegardé")
plt.close()

# =============================================================================
# DÉTECTION DES ANOMALIES
# =============================================================================

print("\n=== Détection des anomalies ===")

anomaly_summary = []

for var in numeric_vars:
    z_scores = np.abs((data[var] - data[var].mean()) / data[var].std())
    anomalies = z_scores > 3
    anomaly_count = anomalies.sum()
    
    anomaly_summary.append({
        'variable': var,
        'anomaly_count': anomaly_count,
        'anomaly_pct': round(anomaly_count / len(data) * 100, 2)
    })

anomaly_df = pd.DataFrame(anomaly_summary)
print(anomaly_df)

# =============================================================================
# ANALYSE SAISONNIÈRE DU TAUX DE CHÔMAGE
# =============================================================================

print("\n=== Analyse saisonnière du taux de chômage ===")

# Moyenne mensuelle
data['month'] = data['date'].dt.month
monthly_avg = data.groupby('month')['unemployment_rate'].mean()

plt.figure(figsize=(10, 6))
monthly_avg.plot(kind='bar', color='steelblue')
plt.title('Moyenne mensuelle du taux de chômage')
plt.xlabel('Mois')
plt.ylabel('Taux de chômage moyen (%)')
plt.xticks(range(12), ['Jan', 'Fév', 'Mar', 'Avr', 'Mai', 'Juin', 
                      'Juil', 'Août', 'Sep', 'Oct', 'Nov', 'Déc'], rotation=45)
plt.tight_layout()
plt.savefig('../figures/13_monthly_pattern.png', dpi=300, bbox_inches='tight')
print("Pattern mensuel sauvegardé")
plt.close()

# =============================================================================
# RAPPORT EDA
# =============================================================================

print("\n=== Rapport EDA ===")

eda_report = {
    'n_observations': len(data),
    'date_range': [str(min(data['date'])), str(max(data['date']))],
    'n_variables': len(numeric_vars),
    'descriptive_stats': desc_stats.to_dict(),
    'missing_data': missing_summary.to_dict(),
    'correlation_matrix': cor_matrix.to_dict(),
    'anomaly_summary': anomaly_df.to_dict(),
    'analysis_date': datetime.now().strftime('%Y-%m-%d %H:%M:%S')
}

print(f"Nombre d'observations : {len(data)}")
print(f"Période : {min(data['date'])} à {max(data['date'])}")

print("\n=== Analyse exploratoire terminée ===")
print("Tous les graphiques ont été sauvegardés dans le répertoire figures/")
