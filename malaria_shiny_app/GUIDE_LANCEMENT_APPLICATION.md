# 🚀 Guide de Lancement - Malaria AI Decision System

**Date** : 28 mars 2026  
**Statut** : Application complète avec données réelles  
**Données** : 10,965 cas de paludisme chargés

---

## Démarrage Rapide

### Option 1 : Lancement Direct (Recommandé)

```r
source("LANCER_APPLICATION.R")
```

**Durée estimée** : 30-60 secondes  
**Résultat attendu** : Application Shiny ouverte à http://127.0.0.1:5898

---

### Option 2 : Lancement Classique

Si vous préférez le script original :

```r
source("dev_run.R")
```

---

## À Tester - Checklist de Validation

Après le lancement, explorez les fonctionnalités principales :

### 1. **Dashboard Principal**
- [ ] KPIs affichés (cas confirmés, TPR, décès, guérisons)
- [ ] Graphiques interactifs chargés
- [ ] Tableau de données réactif

### 2. **Analyse des Tendances**
- [ ] Filtres par district fonctionnels
- [ ] Séries temporelles visibles
- [ ] Comparaison multi-districts opérationnelle

### 3. **Cartes Interactives**
- [ ] Carte des districts affichée
- [ ] Hotspots identifiés (clusters)
- [ ] Intensité colorée par zone

### 4. **Prédictions & Forecast**
- [ ] Modèles XGBoost entraînés
- [ ] Courbes de prévision visibles
- [ ] Intervalles de confiance affichés

### 5. **Surveillance Épidémiologique**
- [ ] Indicateurs OMS calculés
- [ ] Anomalies détectées
- [ ] Alertes affichées (12 dans les données)

### 6. **Analyses Statistiques**
- [ ] Tests d'hypothèse disponibles
- [ ] Résultats calculés en temps réel
- [ ] Visualisations appropriées

### 7. **Importation de Données**
- [ ] Formulaire d'import accessible
- [ ] Validation des uploads
- [ ] Intégration à la BD

### 8. **Rapports**
- [ ] Génération de rapports
- [ ] Export PDF/Excel fonctionnels
- [ ] Qualité de formatage acceptée

---

## Performance Attendue

| Metrique | Attente | Note |
|----------|---------|------|
| **Temps de démarrage** | < 2 min | Chargement 40+ modules |
| **Temps de réaction UI** | < 1 sec | Filtres, graphiques |
| **Temps de forecast** | 2-5 sec | Modèles XGBoost |
| **Temps d'import** | < 10 sec | 1000 lignes |
| **Usage RAM** | 200-500 MB | Sans limites de croissance |

---

## Diagnostic - En Cas de Problème

### Problème : Application ne démarre pas

**Solution 1 :** Vérifiez les erreurs de module
```r
# Rerun avec détail des erreurs
source("LANCER_APPLICATION.R")
```

**Solution 2 :** Testez la BD manuellement
```r
con <- DBI::dbConnect(duckdb::duckdb(), "data/malaria.duckdb")
DBI::dbListTables(con)
DBI::dbDisconnect(con)
```

### Problème : Graphiques ne s'affichent pas

**Cause probable** : Package Plotly manquant
```r
install.packages("plotly")
```

### Problème : Lenteur lors du filtrage

**Cause probable** : Cache applicatif vide ou requête non optimisée
```r
# Relancer le script de lancement
source("LANCER_APPLICATION.R")
```

### Problème : Erreur DuckDB

**Solution** : Fermez les autres connexions
```r
# Terminez RStudio complètement
# Supprimez les fichiers .lock dans data/
# Relancez
```

---

## Architecture de l'Application

### Modules Principaux (40+)

**TIER 1 - Production ⭐⭐⭐⭐⭐**
- `mod_dashboard.R` - KPIs centraux
- `mod_forecast.R` - Prédictions ARIMA/XGBoost
- `mod_predictions.R` - ML avancé
- `mod_epidemio.R` - Surveillance OMS
- `mod_carte_interactive.R` - Mapping Leaflet

**TIER 2 - Advanced ⭐⭐⭐⭐**
- `mod_tendances.R` - Analyses temporelles
- `mod_hotspots.R` - Clustering spatial
- `mod_anomalies.R` - Détection anomalies
- `mod_tests_statistiques.R` - Tests paramétriques
- `mod_forecast.R` - Time series

**TIER 3 - Intermediate ⭐⭐⭐**
- `mod_import.R` - Import de données
- `mod_rapports.R` - Génération de rapports
- `mod_authentification.R` - Gestion d'accès
- `mod_alertes.R` - Système d'alertes

**TIER 4 - Foundational ⭐⭐**
- `mod_audit.R` - Logs et audit
- `mod_aide.R` - Documentation in-app

### Base de Données (DuckDB)

**Tables actuellement chargées :**
- `cas_paludisme` (10,965 lignes) - Données principales
- `donnees_climat` (10,965 lignes) - Données climatiques
- `ref_districts` (15 lignes) - Référentiel géographique
- `alertes` (12 lignes) - Alertes système
- Tables TES (vides) - Pour études thérapeutiques futures

**Optimisations appliquées :**
- 4 threads parallèles
- Limite mémoire : 512 MB
- Cache d'objets activé
- Optimiseur de requêtes automatique

---

## Données Actuelles

### Distribution Géographique
- **Districts** : 15
- **Régions** : 5
- **Couverture** : Multi-pays, Afrique francophone

### Horizon Temporel
- **Période** : 2 ans (730 jours)
- **Granularité** : Quotidienne
- **Total** : 10,965 observations

### Variables Principales
```
Sanitaires : 
  - Cas confirmés
  - Décès
  - Guérisons
  - Tests effectués (TPR)

Climatiques :
  - Température (°C)
  - Pluviométrie (mm)
  - Humidité (%)
  - NDVI (verdure)

Spatio-temporelles :
  - District, région
  - Semaine, mois
  - Agrégats multiples
```

---

## Optimisation & Tuning

### Pour des sessions longues

**Augmentez la limite mémoire** (dans `db_utils.R`) :
```r
"SET memory_limit = '1GB'"  # au lieu de 512MB
```

### Pour gestion de données volumineuses

**Augmentez les threads** (dans `db_utils.R`) :
```r
"SET threads = 8"  # au lieu de 4
```

### Pour prédictions rapides

**Cache les modèles en RAM** (dans `run_app.R`) :
```r
cache_models <- TRUE
```

---

## Contact & Support

- **Documentation** : Voir `README.md` et guides dans le repo
- **Issues** : Consultez les logs dans le dossier `logs/`
- **Tests** : Lancez `VALIDATE_SETUP.R` pour un diagnostic complet

---

## Étapes Suivantes

Après validation de l'application :

1. **Phase 2 - Intelligence** (Nowcasting, SHAP, WebSocket)
2. **Phase 3 - Enterprise** (Sécurité, PWA, Performance)
3. **Phase 4 - Scaling** (Cloud, Kubernetes, i18n)

Bon test! 🎯
