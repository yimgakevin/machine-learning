# 🦟 Malaria AI Decision System (DSAMID)

![Version](https://img.shields.io/badge/version-1.0.0-blue)
![R Version](https://img.shields.io/badge/R-%3E%3D%204.2.0-blue.svg)
![License](https://img.shields.io/badge/License-MIT-green.svg)
![Status](https://img.shields.io/badge/Status-Production%20Ready-success.svg)

Le **Malaria AI Decision System (DSAMID)** est une plateforme applicative complexe (développée en R/Shiny) dédiée à l'épidémiologie spatio-temporelle, la modélisation statistique, l'Intelligence Artificielle et la prise de décision stratégique. 

Initialement ciblant le paludisme, l'architecture a été **entièrement refondue pour être 100% Data-Agnostique**. L'application est aujourd'hui un véritable **SaaS d'Aide à la Décision en Santé Publique**, capable d'ingérer n'importe quelle base de données (fichier plat ou SGBD), d'en détecter la typologie des variables, et d'adapter ses calculs mathématiques instantanément sans nécessiter de recodage.

---

## 🌟 Fonctionnalités Avancées (Modules)

L'application est découpée en plus de 15 modules experts indépendants :

### 1. Ingestion de Données & Moteur SQL (DuckDB)
- Import très haute performance en mémoire via `vroom` et `DuckDB`. L'application gère des millions de lignes de patients ou de cas rapportés sans saturer la RAM.
- Lecture des formats `.csv`, `.xlsx`, `.rds`.

### 2. Dashboard Dynamique "PowerBI-Style"
- Les variables d'analyse (Numériques vs Textuelles) sont scannées automatiquement.
- Les filtres latéraux (Groupe d'âge, Région, Sexe, etc.) se créent organiquement selon vos données.
- Personnalisation en 1 clic des 4 widgets graphiques et des 4 indicateurs de performance (KPIs) de la page d'accueil.

### 3. Modélisation Spatiale & SIG (Cartographie Numérique)
Un moteur d'information géographique (SIG) complet propulsé par `geodata`, `rnaturalearth`, `leaflet` et `sf` :
- **Choroplèthes Infra-nationales GADM** : Entrez simplement un code ISO3 (ex: `CMR` pour le Cameroun, `CIV` pour la Côte d'Ivoire). L'application télécharge à la volée les découpages administratifs (Régions, Départements, Arrondissements).
- **Jointure Sémantique Intelligente** : Il n'est plus nécessaire d'avoir des colonnes de latitude/longitude. Si vous avez une colonne texte "Nom_du_District", le moteur fait une jointure par correspondance textuelle.
- **Cache Local & Offline** : Tolérant à la déconnexion ; une fois la géographie téléchargée, elle est stockée indéfiniment en local.
- **Normes Visuelles** : Palettes *OMS* (Stratification du risque endémique), *USAID* (Bleu/Rouge divergent) et *Viridis* (WCAG Daltonisme). Export haute résolution vectoriel (PDF) des polygones tracés.

### 4. Agent IA : "Code Interpreter R" intégré
Propulsé par le modèle LLM **Gemini 1.5 Pro** de Google, l'Agent IA de DSAMID est révolutionnaire pour une application R :
- Il reçoit silencieusement en contexte le nom et le typage des colonnes de votre dataset importé.
- Donnez des instructions en langage naturel (*"Traite la variable X et fais-moi un diagramme circulaire"*).
- L'IA **génère du code R**, l'application l'exécute de façon sandboxée en local, et vous affiche le résultat console ET le graphique `ggplot2` directement dans le Web-Chat interne.

### 5. Modélisation Prédictive & Machine Learning
- **Machine Learning pur** : Entraînement interactif de modèles de *Random Forest* ou *XGBoost* avec sélection de la variable cible. Tableau VIP (Variable Importance Plot) et courbes ROC inclus.
- **Analyse de Survie** : Construction des estimateurs de *Kaplan-Meier*. Calcul des durées et affichage des tables de risque. Dynamisation totale des strates.
- **Régression de Cox** : Modèles à risques proportionnels avec sélection à la volée des dizaines de covariables disponibles, test des résidus multi-variables (C-index).

### 6. Statistiques Inférentielles & Séries Temporelles
- **Tests paramétriques/non-paramétriques** automatisés pour toutes vos variables (ANOVA, Kruskal-Wallis, Chi-Deux, Régression Linéaire simple/multiple).
- **Prévisions (Forecasting)** : Analyse des tendances mensuelles/hebdomadaires avec choix de l'agrégation (Sommes, Moyennes, Médianes) sur n'importe quelle variable numérique. Projection via ARIMA et Holt-Winters.

### 7. Module de Reporting (Génération de Documents Spécifiques)
- Configuration du "Mappage des Variables" pour dire à l'application quelles colonnes correspondent aux indicateurs clés de votre ONG/Ministère.
- Génération automatique sans manipulation en documents `.docx` et `.html` pour retransmission hiérarchique.

---

## 🏗️ Architecture Technologique

Cette application repose sur le framework **Golem** (Framework de création pour la mise en production des applications Shiny R).

* **Interface Utilisateur (UI)** : `bs4Dash` (Bootstrap 4 orienté Dashboard UI/UX moderne).
* **Moteur d'Optimisation** : Traitement asynchrone pour les calculs lourds, utilisation de `waiter` pour l'UX.
* **Système Modulaire** : Chaque fonctionnalité de la barre latérale a été éclatée dans un fichier de module R (`mod_nom_du_module.R`) doté de son propre espace de noms (`shiny::NS`). Cela garantit que le logiciel est maintenable, scalable et prêt pour les tests unitaires.

---

## 🛠️ Installation Spécifique (Sysadmins & Data Scientists)

### 1. Dépendances Système
Pour faire fonctionner le puissant moteur de cartographie (`sf`, `terra`), votre ordinateur/serveur nécessite quelques outils systèmes sous le capot.
* **Sous Windows** : Ces outils sont généralement installés avec Rtools. RStudio gérera les compilations avec le package `.exe` ou binaire.
* **Sous Ubuntu/Debian** :
  ```bash
  sudo apt-get update
  sudo apt-get install -y libgdal-dev libgeos-dev libproj-dev libsqlite3-dev
  ```

### 2. Dépendances R
Depuis R >= 4.2.0, ouvrez RStudio et exécutez la configuration initiale via la console :

```r
install.packages("remotes")

# Installation des packages géospatiaux (Critiques pour le module SIG GADM)
install.packages(c("sf", "geodata", "rnaturalearth", "rnaturalearthdata"))

# Installation du reste des dépendances fonctionnelles
install.packages(c(
  "shiny", "bs4Dash", "golem", "shinyWidgets", "waiter", "duckdb",
  "dplyr", "tidyr", "lubridate", "stringr", "purrr", "glue",
  "ggplot2", "plotly", "leaflet", "DT", "readxl", "readr", "vroom",
  "httr2", "jsonlite", "survival", "survminer", "forecast", "R6"
))
```

### 3. Exécution de Plateforme
Le projet étant construit comme un package R (Golem), la meilleure façon de le lancer est par les outils de développement ou sa fonction encapsulée :

```r
# Chargement du projet
devtools::load_all()

# Lancement de l'application
run_app()
```

---

## 📖 Manuels / Workflows Avancés

### Configuration de l'Agent IA (Code Interpreter)
1. Procurez-vous une clé API gratuite depuis la plateforme [Google AI Studio (Gemini)](https://aistudio.google.com/).
2. Dans le panneau du Dashboard ou de l'Agent IA, renseignez cette clé (qui restera sécurisée au niveau de votre session).
3. Pensez à toujours bien nettoyer la donnée pour laquelle vous demandez un traitement à l'IA (Si votre variable contient des "Âges" à 150 ans, l'Agent tracera l'aberration sans sourciller : il compte sur votre discrétion d'expert).

### Base GADM & Cache Offline
L'application ne pèse pas 50 Giga-octets à l'installation car elle télécharge les cartes à la demande. 
Le Cache Géographique permanent est stocké dans `./data/gadm_cache/`. N'effacez pas ce dossier si vous souhaitez travailler hors connexion Internet sur les cartes des pays déjà consultés.

---

## 👥 Auteur et Contact

**DSAMID Data Science & Analysis**  
Développé et architecturé par **Kevin Yimga Wandji**  
*Ingénierie Epidémiologique et Intelligence Artificielle Décisionnelle*

Pour toute question technique, bug ou déploiement sur Serveur Linux RStudio Connect/Shiny Server, veuillez ouvrir une [Issue GitHub](https://github.com/yimgakevin/malariaAISystem/issues).

---
## 📜 Licence
Code distribué sous la Licence **MIT**. Librement réutilisable et modifiable avec mention de l'auteur d'origine.
