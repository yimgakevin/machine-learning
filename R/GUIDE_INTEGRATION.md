# Guide d'Intégration - Application Shiny Dynamique

Ce guide explique comment intégrer les nouveaux modules dynamiques dans votre application existante.

---

## 1. Structure des Fichiers

Copiez ces fichiers dans le répertoire `R/` de votre application :

```
R/
├── data_profiler.R              # NOUVEAU - Profilage intelligent
├── mod_selecteur_variables.R    # NOUVEAU - Sélecteur universel
├── validation_module.R          # NOUVEAU - Système de validation
├── mod_ml_predictions.R         # NOUVEAU - ML dynamique (remplace mod_predictions.R)
├── mod_ts_forecast.R            # NOUVEAU - Séries temporelles dynamiques
└── ... (vos fichiers existants)
```

---

## 2. Modifications dans app_server.R

### 2.1 Ajouter l'état global des métadonnées

```r
app_server <- function(input, output, session) {
  
  # === État global existant ===
  rv_global <- shiny::reactiveValues(
    user = NULL,
    date_debut = as.Date("2019-01-01"),
    date_fin = Sys.Date(),
    # ... autres valeurs existantes
  )
  
  # === NOUVEAU : État des données et métadonnées ===
  rv_data <- shiny::reactiveValues(
    data_raw = NULL,           # Données brutes importées
    data_processed = NULL,     # Données après traitement
    metadata = NULL            # Métadonnées (sortie du data_profiler)
  )
  
  # === Fonction de mise à jour centralisée ===
  update_dataset <- function(new_data, source = "import") {
    rv_data$data_raw <- new_data
    rv_data$data_processed <- new_data
    
    # Profiler automatiquement les nouvelles données
    if (!is.null(new_data) && nrow(new_data) > 0) {
      rv_data$metadata <- profiler_dataset(new_data)
      logger::log_info("Dataset mis à jour : {nrow(new_data)} lignes, {ncol(new_data)} colonnes")
    }
  }
  
  # ... reste du code existant
}
```

### 2.2 Modifier le module d'import pour utiliser update_dataset

Dans `mod_import_server`, remplacez la logique d'import par :

```r
# Après l'import réussi
df_mapped <- ... # vos données traitées

# Mettre à jour le dataset global
update_dataset(df_mapped, source = "import")

# Déclencher le rafraîchissement
trigger_refresh(trigger_refresh() + 1L)
```

---

## 3. Modifications dans mod_authentification.R

### 3.1 Propager les métadonnées aux modules

Dans la section où vous appelez les modules serveur, modifiez :

```r
# === ANCIENNE VERSION (statique) ===
mod_predictions_server("predictions", df = df)
mod_forecast_server("forecast", df = df, rv_global = rv_global)

# === NOUVELLE VERSION (dynamique) ===
# Utiliser les données du data_profiler
mod_data_profiler_server("profiler", data_r = reactive(rv_data$data_processed))

# Les modules ML et TS utilisent les métadonnées
mod_ml_predictions_server(
  "predictions", 
  data_r = reactive(rv_data$data_processed),
  metadata_r = reactive(rv_data$metadata)
)

mod_ts_forecast_server(
  "forecast",
  data_r = reactive(rv_data$data_processed),
  metadata_r = reactive(rv_data$metadata)
)
```

---

## 4. Intégration du Data Profiler dans l'UI

### 4.1 Ajouter un onglet "Données" dans le menu

Dans `mod_authentification_ui` (section sidebar) :

```r
bs4Dash::menuItem(
  "Données", icon = shiny::icon("database"),
  bs4Dash::menuSubItem("Import", tabName = "import"),
  bs4Dash::menuSubItem("Profil", tabName = "profiler"),  # NOUVEAU
  bs4Dash::menuSubItem("Qualité", tabName = "qualite")
)
```

### 4.2 Ajouter le contenu de l'onglet

Dans la section `bs4Dash::tabItems` :

```r
bs4Dash::tabItem(
  tabName = "profiler",
  mod_data_profiler_ui(ns("profiler"))
)
```

---

## 5. Migration des Modules Existants

### 5.1 Remplacer mod_predictions par mod_ml_predictions

**Ancien code dans mod_authentification_server :**
```r
mod_predictions_server("predictions", df = df)
```

**Nouveau code :**
```r
mod_ml_predictions_server(
  "predictions",
  data_r = reactive(rv_data$data_processed),
  metadata_r = reactive(rv_data$metadata)
)
```

### 5.2 Remplacer mod_forecast par mod_ts_forecast

**Ancien code :**
```r
mod_forecast_server("forecast", df = df, rv_global = rv_global)
```

**Nouveau code :**
```r
mod_ts_forecast_server(
  "forecast",
  data_r = reactive(rv_data$data_processed),
  metadata_r = reactive(rv_data$metadata)
)
```

---

## 6. Adaptation des Autres Modules

Pour adapter un module existant au nouveau système dynamique, suivez ce template :

### 6.1 Template de Module Dynamique

```r
# R/mod_mon_module.R

#' UI du module
mod_mon_module_ui <- function(id) {
  ns <- shiny::NS(id)
  
  shiny::tagList(
    # Validation
    mod_validation_status_ui(ns("validation")),
    
    # Sélecteurs de variables
    mod_selecteur_variable_unique_ui(
      ns("var_y"),
      label = "Variable dépendante",
      types_autorises = c("numerique", "binaire")
    ),
    
    mod_selecteur_variables_ui(
      ns("var_x"),
      label = "Variables indépendantes",
      multiple = TRUE,
      types_autorises = c("tous")
    ),
    
    # Bouton d'action conditionnel
    shiny::uiOutput(ns("ui_btn_action"))
  )
}

#' Server du module
mod_mon_module_server <- function(id, data_r, metadata_r) {
  shiny::moduleServer(id, function(input, output, session) {
    
    # Validation
    validation <- mod_validation_status_server(
      "validation",
      nom_module = "mon_module",
      metadata_r = metadata_r
    )
    
    # Sélecteurs
    var_y <- mod_selecteur_variable_unique_server(
      "var_y",
      metadata_r = metadata_r,
      types_autorises = c("numerique", "binaire")
    )
    
    var_x <- mod_selecteur_variables_server(
      "var_x",
      metadata_r = metadata_r,
      types_autorises = c("tous"),
      variables_exclues = reactive(var_y()$variables)
    )
    
    # Interface conditionnelle
    output$ui_btn_action <- renderUI({
      if (var_y()$valide && var_x()$valide && validation()$peut_fonctionner) {
        actionButton(session$ns("btn_action"), "Lancer l'analyse")
      }
    })
    
    # Logique du module...
  })
}
```

---

## 7. Configuration Requise par Module

Pour chaque module, définissez sa configuration dans `validation_module.R` :

```r
# Exemple pour un module de régression
get_config_module_defaut <- function(nom_module) {
  configs <- list(
    
    # Votre nouveau module
    mon_module = list(
      variables_requises = list(
        list(
          nom = "variable dépendante",
          types = c("numerique", "binaire"),
          obligatoire = TRUE,
          min_vars = 1
        ),
        list(
          nom = "variables indépendantes",
          types = c("tous"),
          obligatoire = TRUE,
          min_vars = 1
        )
      ),
      min_observations = 10,
      types_etude_compatibles = c("tous")
    )
  )
  
  configs[[nom_module]] %||% configs$default
}
```

---

## 8. Gestion des Erreurs et Transitions

### 8.1 Gestion gracieuse des changements de dataset

```r
# Dans chaque module server
shiny::observeEvent(data_r(), {
  # Réinitialiser l'état quand les données changent
  rv$resultats <- NULL
  rv$erreur <- NULL
  
  # Notifier l'utilisateur
  if (!is.null(data_r()) && nrow(data_r()) > 0) {
    showNotification("Nouveau dataset détecté - Configuration mise à jour", type = "message")
  }
})
```

### 8.2 Validation avant calcul

```r
observeEvent(input$btn_calculer, {
  # Vérifier que tout est valide
  if (!validation()$peut_fonctionner) {
    showNotification("Module non disponible avec les données actuelles", type = "error")
    return()
  }
  
  if (!var_y()$valide || is.null(var_y()$variables)) {
    showNotification("Sélectionnez une variable dépendante", type = "error")
    return()
  }
  
  # Continuer avec le calcul...
})
```

---

## 9. Tests et Validation

### 9.1 Test d'autonomie

```r
# Test : Charger différents datasets et vérifier que l'application s'adapte

test_datasets <- list(
  # Dataset 1 : Essai clinique
  data.frame(
    subject_id = 1:100,
    treatment = sample(c("A", "B"), 100, replace = TRUE),
    outcome = rbinom(100, 1, 0.3),
    date_inclusion = Sys.Date() - sample(1:365, 100, replace = TRUE)
  ),
  
  # Dataset 2 : Série temporelle
  data.frame(
    date = seq(as.Date("2020-01-01"), by = "month", length.out = 36),
    value = cumsum(rnorm(36)),
    category = sample(c("A", "B"), 36, replace = TRUE)
  ),
  
  # Dataset 3 : Cas-témoin
  data.frame(
    case_status = sample(c("case", "control"), 200, replace = TRUE),
    exposure = sample(c("yes", "no"), 200, replace = TRUE),
    age = rnorm(200, 50, 10),
    sex = sample(c("M", "F"), 200, replace = TRUE)
  )
)

# Pour chaque dataset, vérifier :
# 1. Le type d'étude est correctement détecté
# 2. Les modules suggèrent les bonnes analyses
# 3. Les sélecteurs de variables sont peuplés correctement
# 4. Les calculs fonctionnent sans erreur
```

---

## 10. Checklist de Migration

### Phase 1 : Fondations
- [ ] Copier `data_profiler.R`
- [ ] Copier `mod_selecteur_variables.R`
- [ ] Copier `validation_module.R`
- [ ] Modifier `app_server.R` pour ajouter `rv_data`
- [ ] Modifier `mod_import.R` pour utiliser `update_dataset()`

### Phase 2 : Modules ML/TS
- [ ] Copier `mod_ml_predictions.R`
- [ ] Copier `mod_ts_forecast.R`
- [ ] Modifier `mod_authentification.R` pour utiliser les nouveaux modules
- [ ] Tester avec différents datasets

### Phase 3 : Autres Modules
- [ ] Adapter `mod_regression_expert.R`
- [ ] Adapter `mod_tes.R`
- [ ] Adapter `mod_cas_temoin.R`
- [ ] Adapter `mod_longitudinales.R`

### Phase 4 : Tests
- [ ] Test avec dataset essai clinique
- [ ] Test avec dataset série temporelle
- [ ] Test avec dataset cas-témoin
- [ ] Test avec dataset transversale
- [ ] Test de transition entre datasets

---

## 11. Dépannage

### Problème : Les sélecteurs de variables sont vides

**Cause probable :** Les métadonnées ne sont pas correctement propagées.

**Solution :**
```r
# Vérifier que metadata_r() retourne bien une liste
observe({
  print(str(metadata_r()))  # Debug
})
```

### Problème : Le module dit "indisponible"

**Cause probable :** La configuration du module ne correspond pas aux données.

**Solution :**
```r
# Vérifier la validation
observe({
  print(validation())  # Voir les erreurs détaillées
})
```

### Problème : Le calcul ML échoue

**Cause probable :** Variables incompatibles (ex: trop de catégories).

**Solution :**
```r
# Ajouter une étape de préparation robuste
tryCatch({
  X_prep <- ml_preparer_features(X)
}, error = function(e) {
  showNotification(paste("Erreur de préparation:", e$message), type = "error")
})
```

---

## 12. Ressources Additionnelles

- Documentation du package `promises` pour les calculs asynchrones
- Documentation de `future` pour le parallélisme
- Guide de style Shiny pour la cohérence UI

---

*Document créé pour la migration vers une architecture dynamique*
*Version : 1.0*
