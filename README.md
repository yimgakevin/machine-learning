# Malaria AI Decision System

Système décisionnel IA pour la surveillance du paludisme.

## 🎯 Objectifs

Ce système permet de :
- **Surveiller** l'épidémiologie du paludisme en temps réel
- **Prédire** les risques épidémiques avec l'intelligence artificielle
- **Détecter** les anomalies et hotspots spatiaux
- **Simuler** l'impact des interventions
- **Générer** des rapports automatisés

## 🏗️ Architecture

```
malariaAISystem/
├── R/                          # Code R (frontend Shiny)
│   ├── app_ui.R               # Interface utilisateur
│   ├── app_server.R           # Serveur principal
│   ├── app_config.R           # Configuration
│   ├── run_app.R              # Point d'entrée
│   ├── utils.R                # Fonctions utilitaires
│   ├── db_utils.R             # Fonctions de base de données
│   ├── api_client.R           # Client API Python
│   ├── mod_dashboard.R        # Module Dashboard
│   ├── mod_tendances.R        # Module Tendances
│   ├── mod_stats_descriptives.R
│   ├── mod_tests_statistiques.R
│   ├── mod_carte_interactive.R
│   ├── mod_carte_statique.R
│   ├── mod_hotspots.R
│   ├── mod_predictions.R
│   ├── mod_risque.R
│   ├── mod_anomalies.R
│   ├── mod_survie.R
│   ├── mod_cox.R
│   ├── mod_climat.R
│   ├── mod_simulation.R
│   ├── mod_alertes.R
│   ├── mod_import.R
│   ├── mod_qualite.R
│   ├── mod_audit.R
│   └── mod_rapports.R
├── app/                        # Configuration golem
│   └── www/                   # Ressources statiques
├── dev/                        # Scripts de développement
│   ├── 01_start.R
│   ├── 02_dev.R
│   └── generate_test_data.R
├── inst/                       # Fichiers d'installation
│   └── golem-config.yml
├── man/                        # Documentation
├── DESCRIPTION                 # Métadonnées du package
├── NAMESPACE                   # Exportations
└── README.md                   # Ce fichier
```

## 🚀 Démarrage rapide

### Prérequis

- R >= 4.2.0
- Python >= 3.9 (pour l'API ML)

### Installation

```r
# Cloner le repository
git clone https://github.com/votre-org/malariaAISystem.git
cd malariaAISystem

# Installer les dépendances R
renv::restore()

# Charger le package
devtools::load_all()
```

### Lancer l'application

```r
# Mode développement
Sys.setenv(APP_ENV = "development")
malariaAISystem::run_app()

# Avec options personnalisées
malariaAISystem::run_app(options = list(host = "0.0.0.0", port = 3838))
```

## 🔧 Configuration

Le fichier `inst/golem-config.yml` contient les paramètres configurables :

```yaml
default:
  duckdb_path: "data/malaria.duckdb"
  log_level: "INFO"
  python_api_url: "http://localhost:8000"
  alerte_seuil_tpr: 0.15
  alerte_seuil_cas_hebdo: 500
```

## 📊 Fonctionnalités

### Dashboard Principal
- KPIs en temps réel (TPR, incidence, mortalité)
- Carte interactive Leaflet
- Séries temporelles Plotly
- Narration automatique de la situation

### Analyses Épidémiologiques
- **Tendances temporelles** : saisons, comparaisons inter-annuelles
- **Statistiques descriptives** : distributions, résumés
- **Tests statistiques** : t-test, ANOVA, corrélation, Chi²

### Analyses Spatiales
- **Carte interactive** : cercles proportionnels, heatmap, clusters
- **Carte statique** : export PDF/PNG
- **Hotspots** : DBSCAN, K-means, Moran local

### Intelligence Artificielle
- **Prédictions de risque** : Random Forest + XGBoost
- **Séries temporelles** : Prophet avec saisonnalité
- **Détection d'anomalies** : IQR, Z-score, Isolation Forest
- **Score de risque composite**

### Analyses Avancées
- **Survie** : Kaplan-Meier, modèle de Cox
- **Climat** : corrélation avec précipitations, température
- **Simulation** : what-if pour interventions

### Administration
- **Import de données** : CSV, Excel
- **Contrôle qualité** : validation automatique
- **Audit trail** : traçabilité des actions
- **Génération de rapports** : PDF, HTML, Word

## 🔌 API Python (Backend ML)

L'application communique avec une API FastAPI pour les prédictions ML.

### Démarrer l'API

```bash
cd python_api
pip install -r requirements.txt
uvicorn app.main:app --reload
```

### Endpoints principaux

- `GET /api/v1/health` - Vérification de l'état
- `POST /api/v1/predict/risk` - Prédiction de risque
- `POST /api/v1/predict/risk/batch` - Scoring batch
- `POST /api/v1/predict/timeseries` - Prévision temporelle
- `POST /api/v1/train` - Entraînement des modèles

## 🧪 Tests

```r
# Exécuter tous les tests
devtools::test()

# Tester un fichier spécifique
testthat::test_file("tests/testthat/test-data_ingestion.R")
```

## 📦 Déploiement

### Docker

```bash
# Construire l'image
docker build -t malaria-ai-system .

# Exécuter
docker run -p 3838:3838 malaria-ai-system
```

### Shiny Server

```r
# Générer le Dockerfile
golem::add_dockerfile_with_renv()
```

## 📚 Documentation

- Documentation des fonctions : `?malariaAISystem`
- Vignettes : `vignette("malariaAISystem")`

## 🤝 Contribution

Les contributions sont les bienvenues ! Veuillez :
1. Forker le projet
2. Créer une branche (`git checkout -b feature/AmazingFeature`)
3. Commiter vos changements (`git commit -m 'Add some AmazingFeature'`)
4. Pusher sur la branche (`git push origin feature/AmazingFeature`)
5. Ouvrir une Pull Request

## 📝 License

Ce projet est sous licence MIT. Voir le fichier `LICENSE` pour plus de détails.

## 🙏 Remerciements

- Organisation Mondiale de la Santé (OMS) pour les seuils épidémiologiques
- Communauté R-Shiny pour les packages golem et bs4Dash
- Équipe de Prophet pour les prédictions de séries temporelles

---

**Développé avec ❤️ pour la santé publique**
