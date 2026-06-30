# Prévision du Taux de Chômage en France

![R](https://img.shields.io/badge/R-4.3+-blue.svg)
![License](https://img.shields.io/badge/license-MIT-green.svg)
![Status](https://img.shields.io/badge/status-production--ready-success.svg)

## 📊 Présentation

Ce projet professionnel vise à construire un pipeline complet pour la prévision du taux de chômage français à partir d'indicateurs macroéconomiques. Il combine des techniques économétriques classiques avec des méthodes modernes de machine learning pour générer des prévisions fiables à court terme.

## 🎯 Objectifs

- **Collecte automatisée** de données macroéconomiques officielles
- **Analyse exploratoire** complète avec visualisations
- **Tests économétriques** rigoureux (stationnarité, autocorrélation, cointégration)
- **Modélisation** avec 8 approches différentes
- **Comparaison** systématique des modèles
- **Prévision** à 12 mois avec intervalles de confiance
- **Dashboard interactif** pour l'exploration des résultats

## 🏗️ Architecture du projet

```
Projet_Chomage/
│
├── data/
│   ├── raw/              # Données brutes téléchargées
│   ├── processed/        # Données nettoyées et avec features
│   └── external/         # Données externes
│
├── R/
│   ├── 01_download_data.R        # Téléchargement des données
│   ├── 02_clean_data.R           # Nettoyage des données
│   ├── 03_EDA.R                  # Analyse exploratoire
│   ├── 04_stationarity.R         # Tests de stationnarité
│   ├── 05_feature_engineering.R  # Création de features
│   ├── 06_ARIMA.R                # Modèle ARIMA
│   ├── 07_ARIMAX.R               # Modèle ARIMAX
│   ├── 08_VAR.R                  # Modèle VAR
│   ├── 09_XGBoost.R              # Modèle XGBoost
│   ├── 10_LSTM.R                 # Modèle LSTM
│   ├── 11_model_comparison.R     # Comparaison des modèles
│   ├── 12_forecast.R             # Prévisions finales
│   ├── 13_dashboard.R            # Dashboard Shiny
│   └── 14_ETS_Prophet_RF.R       # Modèles additionnels
│
├── outputs/              # Résultats des modèles et métriques
├── figures/              # Graphiques et visualisations
├── report/               # Rapports (R Markdown)
├── app/                  # Application Shiny
└── README.md
```

## 📦 Installation

### Prérequis

- R (version 4.3 ou supérieure)
- RStudio (recommandé)
- Connexion internet pour le téléchargement des données

### Étapes d'installation

1. **Cloner le repository**

```bash
git clone https://github.com/votre-username/Projet_Chomage.git
cd Projet_Chomage
```

2. **Installer les packages R**

```r
# Installer les packages requis
install.packages(c("tidyverse", "lubridate", "forecast", "tseries", 
                   "vars", "xgboost", "keras", "tensorflow", "prophet",
                   "randomForest", "caret", "shiny", "shinydashboard",
                   "ggplot2", "plotly", "DT", "here", "imputeTS",
                   "fredr", "OECD", "insee", "zoo", "xts", "ggcorrplot",
                   "patchwork", "GGally", "factoextra", "lmtest",
                   "sandwich", "MTS", "moments", "urca", "car",
                   "writexl", "kableExtra", "knitr"))
```

3. **Configuration de l'API FRED**

Le script `01_download_data.R` utilise l'API FRED. Pour obtenir une clé API gratuite :

1. Créer un compte sur [https://research.stlouisfed.org/docs/api/api_key.html](https://research.stlouisfed.org/docs/api/api_key.html)
2. Remplacer `YOUR_FRED_API_KEY_HERE` dans `R/01_download_data.R` par votre clé

## 🚀 Lancement

### Exécution séquentielle

Les scripts doivent être exécutés dans l'ordre :

```r
# 1. Téléchargement des données
source("R/01_download_data.R")

# 2. Nettoyage des données
source("R/02_clean_data.R")

# 3. Analyse exploratoire
source("R/03_EDA.R")

# 4. Tests de stationnarité
source("R/04_stationarity.R")

# 5. Feature engineering
source("R/05_feature_engineering.R")

# 6. Modèles économétriques
source("R/06_ARIMA.R")
source("R/07_ARIMAX.R")
source("R/08_VAR.R")

# 7. Modèles machine learning
source("R/09_XGBoost.R")
source("R/10_LSTM.R")

# 8. Modèles additionnels
source("R/14_ETS_Prophet_RF.R")

# 9. Comparaison des modèles
source("R/11_model_comparison.R")

# 10. Prévisions finales
source("R/12_forecast.R")
```

### Lancement du dashboard

```r
# Lancer l'application Shiny
shiny::runApp("R/13_dashboard.R")
```

Le dashboard sera accessible à l'adresse : `http://127.0.0.1:XXXX`

### Génération du rapport

```r
# Générer le rapport HTML
rmarkdown::render("report/rapport.Rmd", output_format = "html_document")

# Générer le rapport PDF
rmarkdown::render("report/rapport.Rmd", output_format = "pdf_document")
```

## 📈 Données

### Sources officielles

- **INSEE** : Institut national de la statistique et des études économiques
- **Banque de France** : Statistiques monétaires et financières
- **FRED** : Federal Reserve Economic Data
- **OCDE** : Organisation de coopération et de développement économiques

### Variables macroéconomiques

| Variable | Description | Source |
|----------|-------------|--------|
| Taux de chômage | Taux de chômage harmonisé | FRED |
| PIB | Produit Intérieur Brut réel | FRED |
| Inflation | Indice des prix harmonisé | FRED |
| Indice des prix | IPC | FRED |
| Taux d'intérêt | Taux d'intérêt long terme | FRED |
| Confiance des ménages | Indicateur de confiance | FRED |
| Production industrielle | Indice de production industrielle | FRED |
| Consommation | Consommation finale | FRED |
| Exportations | Exportations de biens et services | FRED |
| Importations | Importations de biens et services | FRED |

## 🔬 Modèles implémentés

### Modèles économétriques

1. **ARIMA** : AutoRegressive Integrated Moving Average
   - Sélection automatique des paramètres (p, d, q)
   - Composante saisonnière

2. **ARIMAX** : ARIMA avec variables exogènes
   - Intégration de variables macroéconomiques
   - Modèle multivarié

3. **VAR** : Vector Autoregression
   - Modèle multivarié dynamique
   - Analyse des fonctions de réponse impulsionnelle
   - Décomposition de la variance

4. **ETS** : Error, Trend, Seasonal
   - Décomposition automatique
   - Modèle de lissage exponentiel

5. **Prophet** : Modèle de prévision Facebook
   - Composantes tendances et saisonnalités
   - Gestion des points de changement

### Modèles Machine Learning

6. **Random Forest** : Forêt aléatoire
   - Apprentissage d'ensemble
   - Importance des variables

7. **XGBoost** : Extreme Gradient Boosting
   - Gradient boosting optimisé
   - SHAP values pour l'interprétabilité

8. **LSTM** : Long Short-Term Memory
   - Réseau neuronal récurrent
   - Capture des dépendances à long terme

## 📊 Résultats

### Métriques d'évaluation

Les modèles sont évalués selon plusieurs critères :

- **RMSE** : Root Mean Square Error
- **MAE** : Mean Absolute Error
- **MAPE** : Mean Absolute Percentage Error
- **MASE** : Mean Absolute Scaled Error
- **SMAPE** : Symmetric Mean Absolute Percentage Error
- **R²** : Coefficient de détermination

### Comparaison des modèles

Le script `11_model_comparison.R` génère automatiquement :

- Tableau comparatif des performances
- Graphiques de comparaison (RMSE, MAE, MAPE, R²)
- Score composite pour chaque modèle
- Sélection automatique du meilleur modèle

### Prévisions

Le script `12_forecast.R` génère :

- Prévisions à 12 mois
- Intervalles de confiance à 95%
- Graphiques de prévision
- Export en CSV, Excel, PDF

## 🎨 Visualisations

Le projet génère automatiquement de nombreuses visualisations :

- Évolution temporelle des variables
- Matrices de corrélation
- Boxplots et histogrammes
- ACP (Analyse en Composantes Principales)
- Graphiques de prévision
- Résidus des modèles
- Importance des variables (XGBoost, Random Forest)
- Fonctions de réponse impulsionnelle (VAR)
- Courbes d'apprentissage (LSTM, XGBoost)

## 🔍 Tests économétriques

Le script `04_stationarity.R` effectue les tests suivants :

### Tests de stationnarité
- ADF (Augmented Dickey-Fuller)
- KPSS (Kwiatkowski-Phillips-Schmidt-Shin)
- Phillips-Perron

### Tests d'autocorrélation
- Ljung-Box

### Tests d'hétéroscédasticité
- Breusch-Godfrey
- Durbin-Watson
- White
- ARCH

### Tests de normalité
- Jarque-Bera

### Tests multivariés
- VIF (Variance Inflation Factor)
- Cointégration (Johansen)
- Causalité de Granger

## 📱 Dashboard Shiny

Le dashboard interactif (`13_dashboard.R`) permet d'explorer :

- **Vue d'ensemble** : Indicateurs clés et évolution du chômage
- **Données** : Tableau des données macroéconomiques
- **Analyse** : Statistiques descriptives et corrélations
- **Modèles** : Performance des modèles
- **Prévisions** : Prévisions à 12 mois
- **Comparaison** : Comparaison visuelle des modèles
- **Export** : Téléchargement des résultats (CSV, Excel, PDF)

## 🧪 Tests unitaires

Le projet inclut des tests pour vérifier :

- La qualité des données (valeurs manquantes, aberrantes)
- La stationnarité des séries
- La validité des modèles
- La cohérence des prévisions

## 📝 Qualité du code

Le projet respecte les meilleures pratiques :

- **Tidyverse** : Style de programmation cohérent
- **renv** : Gestion des dépendances
- **Documentation** : Commentaires détaillés
- **Modularité** : Fonctions réutilisables
- **Gestion des erreurs** : Try-catch robuste
- **Logs** : Messages informatifs

## 🤝 Contribution

Les contributions sont les bienvenues ! Pour contribuer :

1. Fork le projet
2. Créer une branche (`git checkout -b feature/AmazingFeature`)
3. Commit les changements (`git commit -m 'Add some AmazingFeature'`)
4. Push vers la branche (`git push origin feature/AmazingFeature`)
5. Ouvrir une Pull Request

## 📄 Licence

Ce projet est sous licence MIT. Voir le fichier LICENSE pour plus de détails.

## 👨‍💻 Auteur

**Data Scientist Senior** - Spécialisé en économétrie, prévision temporelle et statistiques publiques.

## 🙏 Remerciements

- INSEE pour les données statistiques françaises
- Banque de France pour les données monétaires
- FRED pour l'accès aux données économiques internationales
- La communauté R pour les packages exceptionnels

## 📞 Contact

Pour toute question ou suggestion :

- Email : votre.email@example.com
- LinkedIn : [votre-profile]
- GitHub : [votre-username]

## 📚 Références

- Box, G. E. P., & Jenkins, G. M. (1976). *Time Series Analysis: Forecasting and Control*.
- Hyndman, R. J., & Athanasopoulos, G. (2018). *Forecasting: principles and practice*.
- Hamilton, J. D. (1994). *Time Series Analysis*.
- Taylor, S. J., & Letham, B. (2018). *Forecasting at scale*.

---

**Note** : Ce projet est conçu à des fins éducatives et de recherche. Les prévisions ne doivent pas être utilisées pour des décisions financières sans validation supplémentaire.
