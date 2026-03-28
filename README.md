# Malaria AI Decision System

> **Auteur :** Yimga Wandji Kevin — [github.com/yimgakevin](https://github.com/yimgakevin)  
> **Organisation :** DSAMID Data Science & Analysis  
> **Dépôt :** [github.com/yimgakevin/malariaAISystem](https://github.com/yimgakevin/malariaAISystem)

Système décisionnel IA de niveau professionnel pour la **surveillance épidémiologique du paludisme en Afrique francophone**.  
Développé par **DSAMID Data Science & Analysis**.

---

## 🎯 Objectifs

Ce système permet de :
- **Surveiller** l'épidémiologie du paludisme en temps réel
- **Prédire** les risques épidémiques avec l'intelligence artificielle (RF, XGBoost)
- **Prévoir** les tendances avec des modèles de séries temporelles (ARIMA, ETS, Holt-Winters)
- **Détecter** les anomalies et hotspots spatiaux
- **Simuler** l'impact des interventions sanitaires
- **Générer** des rapports automatisés (PDF, HTML, Word)

---

## 🏗️ Architecture

```
malariaAISystem/
├── R/                          # Code R (40+ modules Shiny)
│   ├── app_ui.R               # Interface utilisateur (bs4Dash)
│   ├── app_server.R           # Serveur principal
│   ├── app_config.R           # Configuration
│   ├── run_app.R              # Point d'entrée (future::plan multisession)
│   ├── utils.R                # Fonctions utilitaires
│   ├── utils_metrics.R        # 18 métriques ML standard
│   ├── utils_ts_analysis.R    # Analyse TS : ACF/PACF/STL/tests
│   ├── db_utils.R             # DuckDB
│   ├── mod_dashboard.R        # Module Dashboard
│   ├── mod_predictions.R      # ML asynchrone (RF/XGBoost)
│   ├── mod_forecast.R         # Prévisions TS asynchrones
│   ├── mod_carte_interactive.R
│   ├── mod_hotspots.R
│   ├── mod_survie.R / mod_cox.R
│   ├── mod_simulation.R
│   └── ...                    # 30+ modules supplémentaires
├── tests/testthat/            # 64 tests unitaires
│   ├── helper-fixtures.R
│   ├── test-utils.R
│   ├── test-db_utils.R
│   └── test-data_dictionary.R
├── .github/workflows/         # CI/CD GitHub Actions
│   └── tests.yaml
├── DESCRIPTION
└── renv.lock
```

---

## 🚀 Démarrage rapide

### Prérequis

- R >= 4.2.0
- Packages gérés via `renv` (voir `renv.lock`)

### Installation

```r
# Cloner le dépôt
# git clone https://github.com/yimgakevin/malariaAISystem.git

# Restaurer l'environnement renv
renv::restore()

# Charger le package
devtools::load_all()
```

### Lancer l'application

```r
# Mode développement
source("dev_run.R")

# Mode production
Sys.setenv(APP_ENV = "production")
malariaAISystem::run_app(options = list(host = "0.0.0.0", port = 3838))
```

---

## 📊 Fonctionnalités

### Intelligence Artificielle & ML
| Module | Modèles | Visualisations |
|--------|---------|----------------|
| **Prédictions ML** | Random Forest, XGBoost | Scatter 1:1, ROC, courbe d'apprentissage, diagnostics résidus |
| **Prévisions TS** | ARIMA, ETS, Holt-Winters, Ensemble | Intervalles 80/95%, backtesting k-fold, 12 métriques |
| **Analyses TS** | STL, ACF/PACF | Décomposition, saisonnalité, 5 tests statistiques |

### Métriques calculées (18 métriques ML standard)
ME, MAE, MdAE, MSE, RMSE, RMSLE, MAPE, MdAPE, MPE, SMAPE, MASE,
R², R² ajusté, Pearson r, Theil U², DA, Couverture IC 80%/95%

### Diagnostics statistiques (séries temporelles)
- **Stationnarité :** ADF (Dickey-Fuller), KPSS
- **Autocorrélation :** Ljung-Box
- **Saisonnalité :** Test de Friedman
- **Normalité :** Shapiro-Wilk sur résidus STL

### Analyses Épidémiologiques
- **Tendances temporelles** : comparaisons inter-annuelles, saisonnalité
- **Tests statistiques** : t-test, ANOVA, corrélation, Chi², Wilcoxon
- **Analyses de survie** : Kaplan-Meier, modèle de Cox
- **Corrélations climatiques** : précipitations, température, humidité

### Analyses Spatiales
- **Carte interactive** (Leaflet) : cercles proportionnels, heatmap, clusters
- **Hotspots** : DBSCAN, K-means, indice de Moran local (LISA)
- **Palette viridis** : colorblind-safe, conformité WCAG

### Administration
- **Import** : CSV, Excel, KoBoToolbox, DHIS2
- **Contrôle qualité** : validation automatique pointblank
- **Audit trail** : traçabilité complète des actions (DuckDB)
- **Rapports automatisés** : PDF, HTML, Word (R Markdown)

---

## ⚡ Architecture technique

| Composant | Technologie |
|-----------|-------------|
| Frontend | Shiny + bs4Dash (Bootstrap 5) |
| Base de données | DuckDB (colonne, in-process) |
| ML asynchrone | `future` + `promises` (multisession workers) |
| Modèles ML | `ranger` (RF), `xgboost` |
| Séries temporelles | `forecast` (ARIMA/ETS/HW) |
| Cartographie | `leaflet`, `sf`, `spdep` |
| Tests | `testthat` (64 tests) |
| CI/CD | GitHub Actions |
| Reproductibilité | `renv` |

---

## 🧪 Tests

```r
# Exécuter tous les tests
devtools::test()
# Résultat attendu : 64 tests OK, 0 failures, 0 warnings
```

Le CI/CD GitHub Actions exécute automatiquement les tests sur chaque push/PR.

---

## 📦 Déploiement

### Docker

```bash
docker build -t malaria-ai-system .
docker run -p 3838:3838 malaria-ai-system
```

### Posit Connect / Shiny Server

```r
golem::add_dockerfile_with_renv()
```

---

## 📚 Documentation

- Documentation des fonctions : `?malariaAISystem`
- Vignettes : `vignette("installation", package = "malariaAISystem")`

---

## 🙏 Remerciements

- Organisation Mondiale de la Santé (OMS) — seuils épidémiologiques
- Communauté R-Shiny — packages golem et bs4Dash
- Équipe forecast — modèles ARIMA/ETS

---

**Développé par [Yimga Wandji Kevin](https://github.com/yimgakevin) — DSAMID Data Science & Analysis**  
*Pour la santé publique en Afrique francophone*
