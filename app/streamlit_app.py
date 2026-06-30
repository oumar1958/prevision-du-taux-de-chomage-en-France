"""
 =============================================================================
 streamlit_app.py
 =============================================================================
 Application Streamlit pour le dashboard interactif
 Projet : Prévision du Taux de Chômage en France
 Auteur : Data Scientist Senior
 Date : 2026-06-29
 =============================================================================
"""

import streamlit as st
import pandas as pd
import numpy as np
import matplotlib.pyplot as plt
import seaborn as sns
from datetime import datetime
import os
import sys

# Configuration de la page
st.set_page_config(
    page_title="Prévision du Taux de Chômage",
    page_icon="📊",
    layout="wide",
    initial_sidebar_state="expanded"
)

# =============================================================================
# FONCTIONS UTILITAIRES
# =============================================================================

@st.cache_data
def load_data():
    """Charger les données nettoyées"""
    try:
        # Essayer différents chemins possibles
        possible_paths = [
            '../data/processed/clean_data.csv',
            'data/processed/clean_data.csv',
            './data/processed/clean_data.csv',
            'C:/Users/oumar/CascadeProjects/Projet_Chomage/data/processed/clean_data.csv'
        ]
        
        for path in possible_paths:
            if os.path.exists(path):
                data = pd.read_csv(path)
                data['date'] = pd.to_datetime(data['date'])
                return data
        
        st.error("Fichier de données non trouvé. Exécutez d'abord les scripts de traitement.")
        return None
    except Exception as e:
        st.error(f"Erreur lors du chargement des données : {e}")
        return None

@st.cache_data
def load_correlation_matrix():
    """Charger la matrice de corrélation"""
    try:
        possible_paths = [
            '../outputs/correlation_matrix.csv',
            'outputs/correlation_matrix.csv',
            './outputs/correlation_matrix.csv',
            'C:/Users/oumar/CascadeProjects/Projet_Chomage/outputs/correlation_matrix.csv'
        ]
        
        for path in possible_paths:
            if os.path.exists(path):
                corr_matrix = pd.read_csv(path, index_col=0)
                return corr_matrix
        
        return None
    except Exception as e:
        return None

@st.cache_data
def load_descriptive_stats():
    """Charger les statistiques descriptives"""
    try:
        possible_paths = [
            '../outputs/descriptive_statistics.csv',
            'outputs/descriptive_statistics.csv',
            './outputs/descriptive_statistics.csv',
            'C:/Users/oumar/CascadeProjects/Projet_Chomage/outputs/descriptive_statistics.csv'
        ]
        
        for path in possible_paths:
            if os.path.exists(path):
                stats = pd.read_csv(path, index_col=0)
                return stats
        
        return None
    except Exception as e:
        return None

# =============================================================================
# SIDEBAR
# =============================================================================

st.sidebar.title("📊 Prévision du Taux de Chômage")
st.sidebar.markdown("---")

# Navigation
page = st.sidebar.radio(
    "Navigation",
    ["🏠 Vue d'ensemble", "📈 Données", "🔍 Analyse", "📉 Prévisions", "ℹ️ À propos"]
)

st.sidebar.markdown("---")
st.sidebar.markdown("### Statut du projet")
st.sidebar.success("✓ Données générées")
st.sidebar.success("✓ Analyse EDA terminée")
st.sidebar.info("⏳ Modèles à implémenter")

# =============================================================================
# PAGE: VUE D'ENSEMBLE
# =============================================================================

if page == "🏠 Vue d'ensemble":
    st.title("🏠 Vue d'ensemble")
    st.markdown("---")
    
    # Chargement des données
    data = load_data()
    
    if data is not None:
        # KPIs
        col1, col2, col3, col4 = st.columns(4)
        
        with col1:
            st.metric(
                label="Taux de chômage actuel",
                value=f"{data['unemployment_rate'].iloc[-1]:.2f}%",
                delta=f"{data['unemployment_rate'].iloc[-1] - data['unemployment_rate'].iloc[-2]:.2f}%"
            )
        
        with col2:
            st.metric(
                label="PIB actuel",
                value=f"{data['gdp'].iloc[-1]:.2f}",
                delta=f"{data['gdp'].iloc[-1] - data['gdp'].iloc[-2]:.2f}"
            )
        
        with col3:
            st.metric(
                label="Inflation actuelle",
                value=f"{data['inflation'].iloc[-1]:.2f}%",
                delta=f"{data['inflation'].iloc[-1] - data['inflation'].iloc[-2]:.2f}%"
            )
        
        with col4:
            st.metric(
                label="Nombre d'observations",
                value=len(data),
                delta="300 mois"
            )
        
        st.markdown("---")
        
        # Graphique principal
        st.subheader("Évolution du taux de chômage")
        
        fig, ax = plt.subplots(figsize=(12, 6))
        ax.plot(data['date'], data['unemployment_rate'], linewidth=2, color='steelblue')
        ax.set_xlabel('Date')
        ax.set_ylabel('Taux de chômage (%)')
        ax.set_title('Évolution du taux de chômage en France (2000-2024)')
        ax.grid(True, alpha=0.3)
        plt.xticks(rotation=45)
        st.pyplot(fig)
        
        # Statistiques rapides
        st.subheader("Statistiques rapides")
        
        col1, col2 = st.columns(2)
        
        with col1:
            st.write("**Taux de chômage**")
            st.write(f"- Moyenne : {data['unemployment_rate'].mean():.2f}%")
            st.write(f"- Minimum : {data['unemployment_rate'].min():.2f}%")
            st.write(f"- Maximum : {data['unemployment_rate'].max():.2f}%")
            st.write(f"- Écart-type : {data['unemployment_rate'].std():.2f}%")
        
        with col2:
            st.write("**Période analysée**")
            st.write(f"- Début : {data['date'].min().strftime('%B %Y')}")
            st.write(f"- Fin : {data['date'].max().strftime('%B %Y')}")
            st.write(f"- Durée : {(data['date'].max() - data['date'].min()).days / 365:.1f} années")

# =============================================================================
# PAGE: DONNÉES
# =============================================================================

elif page == "📈 Données":
    st.title("📈 Données macroéconomiques")
    st.markdown("---")
    
    data = load_data()
    
    if data is not None:
        # Filtres
        st.sidebar.subheader("Filtres")
        
        # Sélection des colonnes
        numeric_vars = ['unemployment_rate', 'gdp', 'inflation', 'cpi', 'interest_rate', 
                       'consumer_confidence', 'industrial_production', 'consumption', 
                       'exports', 'imports']
        
        selected_vars = st.sidebar.multiselect(
            "Sélectionner les variables",
            numeric_vars,
            default=numeric_vars[:5]
        )
        
        # Filtre de date
        min_date = data['date'].min().to_pydatetime()
        max_date = data['date'].max().to_pydatetime()
        
        date_range = st.sidebar.date_input(
            "Période",
            [min_date, max_date],
            min_value=min_date,
            max_value=max_date
        )
        
        # Application des filtres
        filtered_data = data.copy()
        
        if len(date_range) == 2:
            filtered_data = filtered_data[
                (filtered_data['date'] >= pd.to_datetime(date_range[0])) &
                (filtered_data['date'] <= pd.to_datetime(date_range[1]))
            ]
        
        # Affichage des données
        st.subheader("Tableau des données")
        st.dataframe(
            filtered_data[['date'] + selected_vars].tail(100),
            use_container_width=True
        )
        
        # Statistiques descriptives
        st.subheader("Statistiques descriptives")
        st.dataframe(
            filtered_data[selected_vars].describe(),
            use_container_width=True
        )
        
        # Téléchargement
        st.subheader("Téléchargement")
        csv = filtered_data[['date'] + selected_vars].to_csv(index=False)
        st.download_button(
            label="Télécharger les données (CSV)",
            data=csv,
            file_name='macroeconomic_data.csv',
            mime='text/csv'
        )

# =============================================================================
# PAGE: ANALYSE
# =============================================================================

elif page == "🔍 Analyse":
    st.title("🔍 Analyse exploratoire")
    st.markdown("---")
    
    data = load_data()
    
    if data is not None:
        # Onglets
        tab1, tab2, tab3, tab4 = st.tabs(["Corrélations", "Distributions", "Évolution", "Saisonnalité"])
        
        with tab1:
            st.subheader("Matrice de corrélation")
            
            corr_matrix = load_correlation_matrix()
            
            if corr_matrix is not None:
                fig, ax = plt.subplots(figsize=(10, 8))
                sns.heatmap(corr_matrix, annot=True, cmap='coolwarm', center=0, 
                           square=True, linewidths=1, ax=ax)
                ax.set_title('Matrice de corrélation')
                st.pyplot(fig)
            else:
                # Calculer à la volée
                numeric_vars = ['unemployment_rate', 'gdp', 'inflation', 'cpi', 'interest_rate', 
                               'consumer_confidence', 'industrial_production', 'consumption', 
                               'exports', 'imports']
                corr_matrix = data[numeric_vars].corr()
                
                fig, ax = plt.subplots(figsize=(10, 8))
                sns.heatmap(corr_matrix, annot=True, cmap='coolwarm', center=0, 
                           square=True, linewidths=1, ax=ax)
                ax.set_title('Matrice de corrélation')
                st.pyplot(fig)
        
        with tab2:
            st.subheader("Distributions des variables")
            
            numeric_vars = ['unemployment_rate', 'gdp', 'inflation', 'cpi', 'interest_rate', 
                           'consumer_confidence', 'industrial_production', 'consumption', 
                           'exports', 'imports']
            
            selected_var = st.selectbox("Sélectionner une variable", numeric_vars)
            
            fig, axes = plt.subplots(1, 2, figsize=(12, 4))
            
            # Histogramme
            axes[0].hist(data[selected_var], bins=30, edgecolor='black', alpha=0.7)
            axes[0].set_title(f'Histogramme - {selected_var}')
            axes[0].set_xlabel('Valeur')
            axes[0].set_ylabel('Fréquence')
            
            # Boxplot
            axes[1].boxplot(data[selected_var])
            axes[1].set_title(f'Boxplot - {selected_var}')
            
            plt.tight_layout()
            st.pyplot(fig)
        
        with tab3:
            st.subheader("Évolution temporelle")
            
            numeric_vars = ['unemployment_rate', 'gdp', 'inflation', 'cpi', 'interest_rate', 
                           'consumer_confidence', 'industrial_production', 'consumption', 
                           'exports', 'imports']
            
            selected_vars_evol = st.multiselect(
                "Sélectionner les variables à afficher",
                numeric_vars,
                default=['unemployment_rate', 'gdp', 'inflation']
            )
            
            if selected_vars_evol:
                fig, ax = plt.subplots(figsize=(12, 6))
                
                for var in selected_vars_evol:
                    ax.plot(data['date'], data[var], label=var, linewidth=2)
                
                ax.set_xlabel('Date')
                ax.set_ylabel('Valeur')
                ax.set_title('Évolution temporelle des variables sélectionnées')
                ax.legend()
                ax.grid(True, alpha=0.3)
                plt.xticks(rotation=45)
                st.pyplot(fig)
        
        with tab4:
            st.subheader("Analyse saisonnière")
            
            # Moyenne mensuelle du taux de chômage
            data['month'] = data['date'].dt.month
            monthly_avg = data.groupby('month')['unemployment_rate'].mean()
            
            fig, ax = plt.subplots(figsize=(10, 6))
            monthly_avg.plot(kind='bar', color='steelblue', ax=ax)
            ax.set_title('Moyenne mensuelle du taux de chômage')
            ax.set_xlabel('Mois')
            ax.set_ylabel('Taux de chômage moyen (%)')
            ax.set_xticks(range(12))
            ax.set_xticklabels(['Jan', 'Fév', 'Mar', 'Avr', 'Mai', 'Juin', 
                               'Juil', 'Août', 'Sep', 'Oct', 'Nov', 'Déc'], rotation=45)
            plt.tight_layout()
            st.pyplot(fig)

# =============================================================================
# PAGE: PRÉVISIONS
# =============================================================================

elif page == "📉 Prévisions":
    st.title("📉 Prévisions")
    st.markdown("---")
    
    st.info("🚧 Les modèles de prévision sont en cours de développement.")
    st.info("Les fonctionnalités suivantes seront bientôt disponibles :")
    st.info("- Modèles ARIMA, ARIMAX, VAR")
    st.info("- Modèles XGBoost, LSTM")
    st.info("- Prévisions à 12 mois")
    st.info("- Comparaison des modèles")
    
    st.markdown("---")
    
    # Placeholder pour les prévisions
    st.subheader("Prévision simulée")
    
    data = load_data()
    
    if data is not None:
        # Créer une prévision simulée basée sur la tendance
        last_values = data.tail(12)
        future_dates = pd.date_range(
            start=data['date'].iloc[-1] + pd.DateOffset(months=1),
            periods=12,
            freq='M'
        )
        
        # Simulation simple (tendance linéaire)
        trend = np.polyfit(range(len(last_values)), last_values['unemployment_rate'], 1)
        future_values = [trend[0] * (len(last_values) + i) + trend[1] for i in range(1, 13)]
        
        # Créer le dataframe de prévision
        forecast_df = pd.DataFrame({
            'date': future_dates,
            'forecast': future_values,
            'lower': [v - 0.5 for v in future_values],
            'upper': [v + 0.5 for v in future_values]
        })
        
        # Graphique
        fig, ax = plt.subplots(figsize=(12, 6))
        
        # Données historiques
        ax.plot(data['date'][-24:], data['unemployment_rate'][-24:], 
               label='Historique', linewidth=2, color='steelblue')
        
        # Prévisions
        ax.plot(forecast_df['date'], forecast_df['forecast'], 
               label='Prévision', linewidth=2, color='red', linestyle='--')
        ax.fill_between(forecast_df['date'], forecast_df['lower'], forecast_df['upper'],
                       alpha=0.2, color='red', label='Intervalle de confiance')
        
        ax.set_xlabel('Date')
        ax.set_ylabel('Taux de chômage (%)')
        ax.set_title('Prévision du taux de chômage (simulée)')
        ax.legend()
        ax.grid(True, alpha=0.3)
        plt.xticks(rotation=45)
        st.pyplot(fig)
        
        st.warning("⚠️ Ceci est une prévision simulée. Les prévisions réelles nécessitent l'implémentation des modèles.")

# =============================================================================
# PAGE: À PROPOS
# =============================================================================

elif page == "ℹ️ À propos":
    st.title("ℹ️ À propos du projet")
    st.markdown("---")
    
    st.markdown("""
    ## 📊 Prévision du Taux de Chômage en France
    
    Ce projet vise à construire un pipeline complet pour la prévision du taux de chômage 
    français à partir d'indicateurs macroéconomiques.
    
    ### 🎯 Objectifs
    
    - Collecte automatisée de données macroéconomiques officielles
    - Analyse exploratoire complète
    - Tests économétriques rigoureux
    - Modélisation avec différentes approches
    - Comparaison systématique des modèles
    - Prévision à court terme
    
    ### 📈 Variables analysées
    
    - Taux de chômage (variable cible)
    - PIB (Produit Intérieur Brut)
    - Inflation
    - Indice des prix à la consommation
    - Taux d'intérêt
    - Confiance des ménages
    - Production industrielle
    - Consommation
    - Exportations
    - Importations
    
    ### 🔬 Méthodologie
    
    Le projet suit une approche méthodologique rigoureuse :
    
    1. **Collecte des données** : Sources officielles (INSEE, Banque de France, FRED)
    2. **Nettoyage** : Imputation, détection des valeurs aberrantes
    3. **Analyse exploratoire** : Statistiques descriptives, visualisations
    4. **Tests économétriques** : Stationnarité, autocorrélation, cointégration
    5. **Feature engineering** : Transformations, variables calendaires
    6. **Modélisation** : ARIMA, VAR, XGBoost, LSTM, etc.
    7. **Comparaison** : Sélection du meilleur modèle
    8. **Prévision** : Génération de prévisions avec intervalles de confiance
    
    ### 🚀 Technologies
    
    - **Python** : pandas, numpy, matplotlib, seaborn
    - **Streamlit** : Dashboard interactif
    - **Machine Learning** : scikit-learn, statsmodels
    - **Deep Learning** : tensorflow, keras
    
    ### 👨‍💻 Auteur
    
    **Oumar Abdramane ALLAWAN** - ETUDIANT EN MASTER STATISTIQUE POUR L'EVALUATION ET LA PREVISION.
    
    """)

# ======
