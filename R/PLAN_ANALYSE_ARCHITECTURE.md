# Plan d'Analyse et Architecture - Application Shiny Essais Cliniques

## Résumé Exécutif

Cette analyse identifie les problèmes fondamentaux empêchant l'application de fonctionner comme un système autonome adaptable à n'importe quel jeu de données. L'architecture actuelle contient **52+ modules** avec des dépendances fortes à des variables codées en dur, rendant l'application rigide et sujette aux erreurs.

---

## 1. Diagnostic des Problèmes Critiques

### 1.1 Problème : Variables Codées en Dur (HARD-CODED)

**Modules affectés :** 34/58 modules

**Exemples identifiés :**

```r
# mod_forecast.R - Lignes 196-205
shinyWidgets::pickerInput(
  ns("variable"), "Indicateur",
  choices = c(
    "Cas confirmés"    = "cas_confirmes",
    "Cas testés"       = "cas_testes",
    "Décès"            = "deces",
    "Hospitalisés"     = "cas_hospitalises"
  ),
  selected = "cas_confirmes"
)
```

**Impact :** Si le dataset utilisateur n'a pas ces colonnes exactes, le module plante ou affiche des erreurs.

### 1.2 Problème : Détection de Type de Données Incomplète

**Fichier :** `utils_data_adapter.R`

```r
# Marqueurs de données individuelles (essai clinique / enquête)
marqueurs_individuel <- c(
  "subject_id", "individu_id", "menage_id", "randomisation_id",
  "protocol_id", "bras_etude", "test_tdr", "goutte_epaisse",
  "hemoglobine_g_dl", "temperature_axillaire_c", "evolution_clinique"
)
```

**Problème :** La détection repose sur une liste statique de noms de colonnes. Si l'utilisateur utilise d'autres conventions de nommage (ex: "patient_id", "treatment_arm", "outcome"), la détection échoue.

### 1.3 Problème : Modules ML/Prédictions - Sélection Limitée

**Fichier :** `mod_predictions.R` - Lignes 126-136

```r
# Mises à jour variables dynamiques
shiny::observeEvent(df(), {
  d <- df()
  shiny::req(is.data.frame(d), nrow(d) > 0)
  cols_num <- names(d)[sapply(d, is.numeric)]
  if (length(cols_num) > 0) {
    shinyWidgets::updatePickerInput(
      session, "cible", choices = cols_num, selected = cols_num[1]
    )
  }
})
```

**Problèmes :**
1. Seules les variables numériques sont proposées
2. Pas de possibilité de sélectionner des variables catégorielles comme prédicteurs
3. Pas de sélection multi-variables pour l'entraînement
4. Les features sont hard-codées dans le worker (lignes 543-544)

### 1.4 Problème : Architecture de Données Monolithique

**Fichier :** `mod_authentification.R` - Lignes 493-515

```r
df <- shiny::reactive({
  trigger_refresh()
  if (is.null(con) || !DBI::dbIsValid(con)) return(tibble::tibble())
  tryCatch(
    requeter_cas(con, date_debut_r(), date_fin_r()),
    error = function(e) {
      logger::log_warn(e$message)
      tibble::tibble()
    }
  )
})
```

**Problème :** L'application suppose toujours une connexion DuckDB avec des tables spécifiques. Elle ne peut pas fonctionner avec un simple dataframe en mémoire.

### 1.5 Problème : Gestion d'État Fragmentée

Chaque module gère son propre état réactif sans mécanisme centralisé de partage des métadonnées du dataset.

---

## 2. Architecture Cible : Système Autonome et Adaptatif

### 2.1 Vue d'Ensemble de l'Architecture

```
┌─────────────────────────────────────────────────────────────────────────────┐
│                           COUCHE PRÉSENTATION                                │
│  ┌─────────────┐ ┌─────────────┐ ┌─────────────┐ ┌─────────────────────────┐│
│  │  Modules    │ │  Modules    │ │  Modules    │ │    Modules ML/TS        ││
│  │  Import     │ │  Dashboard  │ │  Stats      │ │    Prédictions          ││
│  └──────┬──────┘ └──────┬──────┘ └──────┬──────┘ └───────────┬─────────────┘│
│         │               │               │                    │              │
└─────────┼───────────────┼───────────────┼────────────────────┼──────────────┘
          │               │               │                    │
          └───────────────┴───────┬───────┴────────────────────┘
                                  │
┌─────────────────────────────────▼────────────────────────────────────────────┐
│                      COUCHE MÉTADONNÉES DYNAMIQUES                           │
│  ┌─────────────────────────────────────────────────────────────────────────┐ │
│  │              DATA PROFILER (Nouveau Module Central)                      │ │
│  │  ┌─────────────┐ ┌─────────────┐ ┌─────────────┐ ┌─────────────────────┐ │
│  │  │ Détection   │ │ Typage      │ │ Relations   │ │ Suggestions         │ │
│  │  │ automatique │ │ intelligent │ │ entre vars  │ │ d'analyse           │ │
│  │  └─────────────┘ └─────────────┘ └─────────────┘ └─────────────────────┘ │
│  └─────────────────────────────────────────────────────────────────────────┘ │
└──────────────────────────────────────────────────────────────────────────────┘
                                  │
          ┌───────────────────────┼───────────────────────┐
          │                       │                       │
┌─────────▼──────────┐ ┌──────────▼──────────┐ ┌─────────▼──────────┐
│   DONNÉES BRUTES   │ │   MÉTADONNÉES       │ │   CONFIGURATION    │
│   (DataFrame)      │ │   (Structure)       │ │   Utilisateur      │
└────────────────────┘ └─────────────────────┘ └────────────────────┘
```

### 2.2 Composants Clés de la Nouvelle Architecture

#### A. Data Profiler Central (Nouveau)

```r
# R/data_profiler.R

#' Profil complet d'un jeu de données
#' 
#' Analyse automatiquement la structure, les types, les relations
#' et suggère des analyses appropriées
#' 
#' @param df Data frame à analyser
#' @return Liste structurée avec métadonnées complètes
profiler_dataset <- function(df) {
  list(
    # Structure de base
    structure = list(
      n_rows = nrow(df),
      n_cols = ncol(df),
      colnames = names(df),
      memory_usage = as.numeric(object.size(df))
    ),
    
    # Typage intelligent
    variables = lapply(names(df), function(col) {
      detecter_type_variable(df[[col]], col)
    }) |> setNames(names(df)),
    
    # Détection du type d'étude
    type_etude = detecter_type_etude(df),
    
    # Variables spéciales détectées
    variables_speciales = list(
      date = detecter_colonnes_date(df),
      identifiant = detecter_colonnes_id(df),
      geographique = detecter_colonnes_geo(df),
      outcome = detecter_colonnes_outcome(df),
      traitement = detecter_colonnes_traitement(df)
    ),
    
    # Suggestions d'analyse
    suggestions = generer_suggestions(df)
  )
}
```

#### B. Système de Typage Intelligent

```r
#' Détection fine du type de variable
#' 
#' Au-delà de is.numeric() / is.factor()
#' Détecte : continue, discrète, ordinale, nominale, binaire, date, identifiant
#'
detecter_type_variable <- function(vec, nom_col) {
  n_unique <- length(unique(na.omit(vec)))
  n_total <- length(na.omit(vec))
  ratio_unique <- n_unique / n_total
  
  # Détection date (même si format character)
  if (is.character(vec) && peut_etre_date(vec)) {
    return(list(
      type = "date",
      sous_type = "date",
      format_detecte = inferer_format_date(vec),
      peut_etre_utilisee_comme = c("tendance", "série_temporelle", "filtrage")
    ))
  }
  
  # Détection identifiant
  if (ratio_unique > 0.9 && n_total > 20) {
    return(list(
      type = "identifiant",
      sous_type = if (is.numeric(vec)) "numerique" else "texte",
      peut_etre_utilisee_comme = c("grouping", "panel_data")
    ))
  }
  
  # Numérique : continue vs discrète
  if (is.numeric(vec)) {
    if (n_unique <= 10 && all(vec == floor(vec), na.rm = TRUE)) {
      return(list(
        type = "numerique",
        sous_type = "discret",
        n_levels = n_unique,
        peut_etre_utilisee_comme = c("outcome", "predictor", "grouping")
      ))
    } else {
      return(list(
        type = "numerique",
        sous_type = "continu",
        distribution = detecter_distribution(vec),
        peut_etre_utilisee_comme = c("outcome", "predictor", "feature_ml")
      ))
    }
  }
  
  # Factor/Character : ordinale vs nominale
  if (is.factor(vec) || is.character(vec)) {
    levels <- unique(na.omit(vec))
    
    # Détection ordinale (ex: "faible", "moyen", "fort")
    if (peut_etre_ordinale(levels)) {
      return(list(
        type = "categoriel",
        sous_type = "ordinal",
        levels = levels,
        ordre_suggere = ordonner_levels(levels),
        peut_etre_utilisee_comme = c("outcome_ordinal", "predictor", "stratification")
      ))
    } else {
      return(list(
        type = "categoriel",
        sous_type = "nominal",
        levels = levels,
        n_levels = length(levels),
        peut_etre_utilisee_comme = c("outcome", "predictor", "stratification", "grouping")
      ))
    }
  }
  
  # Logique binaire
  if (is.logical(vec) || (n_unique == 2 && all(vec %in% c(0, 1, NA)))) {
    return(list(
      type = "binaire",
      sous_type = "logique",
      peut_etre_utilisee_comme = c("outcome_binary", "predictor", "feature_ml")
    ))
  }
}
```

#### C. Détection Automatique du Type d'Étude

```r
#' Détecte automatiquement le type d'étude épidémiologique
detecter_type_etude <- function(df) {
  noms <- tolower(names(df))
  
  scores <- list(
    essai_clinique = score_essai_clinique(df, noms),
    cohorte = score_cohorte(df, noms),
    cas_temoin = score_cas_temoin(df, noms),
    transversale = score_transversale(df, noms),
    serie_temporelle = score_serie_temporelle(df, noms),
    agrégé_routine = score_agrege_routine(df, noms)
  )
  
  type_detecte <- names(which.max(scores))
  confiance <- max(unlist(scores))
  
  list(
    type = type_detecte,
    confiance = confiance,
    scores_detailles = scores,
    implications = implications_type_etude(type_detecte)
  )
}

# Fonctions de scoring spécifiques
score_essai_clinique <- function(df, noms) {
  marqueurs <- c("subject_id", "patient_id", "randomisation", "treatment", 
                 "arm", "baseline", "follow_up", "visit", "outcome")
  score_marqueurs <- sum(marqueurs %in% noms) / length(marqueurs)
  
  # Bonus si présence de dates de visite multiples
  dates_visites <- sum(grepl("date.*visit|visit.*date|jour|day", noms))
  
  score_marqueurs + min(dates_visites * 0.1, 0.3)
}

score_cas_temoin <- function(df, noms) {
  marqueurs <- c("case", "control", "cas", "temoin", "match", "appariement",
                 "exposure", "exposition", "odds_ratio")
  sum(marqueurs %in% noms) / length(marqueurs)
}
```

### 2.3 Système de Configuration Dynamique par Module

Chaque module doit recevoir un **descripteur de configuration** plutôt que des noms de colonnes hard-codés.

```r
# Configuration type pour un module
config_module <- list(
  # Variables requises avec types acceptables
  variables_requises = list(
    outcome = list(types = c("numerique", "binaire", "categoriel")),
    date = list(types = c("date"), optional = TRUE),
    id = list(types = c("identifiant"), optional = TRUE)
  ),
  
  # Variables optionnelles qui enrichissent l'analyse
  variables_optionnelles = list(
    stratification = list(types = c("categoriel"), max_vars = 3),
    covariables = list(types = c("numerique", "categoriel"), max_vars = 20)
  ),
  
  # Suggestions basées sur le profil
  suggestions = function(profil) {
    # Logique de suggestion personnalisée
  }
)
```

---

## 3. Plan d'Implémentation par Phases

### Phase 1 : Fondations (Semaine 1-2)

#### 1.1 Créer le module Data Profiler

**Fichier :** `R/data_profiler.R`

```r
#' Module UI pour le profilage de données
mod_data_profiler_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    fluidRow(
      column(12,
        bs4Card(
          title = "Profil du Jeu de Données",
          status = "primary",
          width = 12,
          
          # Résumé
          uiOutput(ns("resume_profile")),
          
          # Tableau des variables
          DTOutput(ns("table_variables")),
          
          # Type d'étude détecté
          uiOutput(ns("type_etude_detecte"))
        )
      )
    )
  )
}

#' Module Server
mod_data_profiler_server <- function(id, data_r) {
  moduleServer(id, function(input, output, session) {
    
    # Profil réactif - recalculé quand les données changent
    profil_r <- reactive({
      req(data_r())
      profiler_dataset(data_r())
    })
    
    # Métadonnées partagées avec tous les modules
    metadata_r <- reactive({
      profil <- profil_r()
      list(
        noms_variables = profil$structure$colnames,
        types_variables = sapply(profil$variables, `[[`, "type"),
        variables_numeriques = names(profil$variables)[
          sapply(profil$variables, function(v) v$type == "numerique")
        ],
        variables_categorielles = names(profil$variables)[
          sapply(profil$variables, function(v) v$type == "categoriel")
        ],
        variables_date = profil$variables_speciales$date,
        type_etude = profil$type_etude$type
      )
    })
    
    # Retourner les métadonnées pour utilisation par autres modules
    return(metadata_r)
  })
}
```

#### 1.2 Créer le système de sélection de variables universel

**Fichier :** `R/mod_selecteur_variables.R`

```r
#' Sélecteur de variables intelligent et universel
#' 
#' Permet à l'utilisateur de sélectionner n'importe quelle variable
#' de son dataset pour l'utiliser dans un module

mod_selecteur_variables_ui <- function(id, 
                                        label = "Sélectionner des variables",
                                        multiple = TRUE,
                                        types_autorises = c("tous")) {
  ns <- NS(id)
  
  tagList(
    pickerInput(
      ns("selection"),
      label = label,
      choices = NULL,  # Sera mis à jour par le serveur
      multiple = multiple,
      options = list(
        `live-search` = TRUE,
        `actions-box` = multiple,
        title = "Cliquez pour sélectionner..."
      )
    ),
    # Info sur les variables sélectionnées
    uiOutput(ns("info_selection"))
  )
}

mod_selecteur_variables_server <- function(id, 
                                           metadata_r,
                                           types_autorises = c("tous"),
                                           min_select = 1,
                                           max_select = Inf) {
  moduleServer(id, function(input, output, session) {
    
    # Mettre à jour les choix quand les métadonnées changent
    observeEvent(metadata_r(), {
      meta <- metadata_r()
      
      # Filtrer selon les types autorisés
      if ("tous" %in% types_autorises) {
        vars_disponibles <- meta$noms_variables
      } else {
        vars_disponibles <- c()
        if ("numerique" %in% types_autorises) {
          vars_disponibles <- c(vars_disponibles, meta$variables_numeriques)
        }
        if ("categoriel" %in% types_autorises) {
          vars_disponibles <- c(vars_disponibles, meta$variables_categorielles)
        }
        if ("date" %in% types_autorises) {
          vars_disponibles <- c(vars_disponibles, meta$variables_date)
        }
      }
      
      # Grouper par type pour affichage
      choices_grouped <- list()
      if (length(meta$variables_numeriques) > 0) {
        choices_grouped[["Numériques"]] <- meta$variables_numeriques
      }
      if (length(meta$variables_categorielles) > 0) {
        choices_grouped[["Catégorielles"]] <- meta$variables_categorielles
      }
      if (length(meta$variables_date) > 0) {
        choices_grouped[["Dates"]] <- meta$variables_date
      }
      
      updatePickerInput(session, "selection", 
                        choices = choices_grouped,
                        selected = if (length(vars_disponibles) > 0) vars_disponibles[1])
    })
    
    # Validation de la sélection
    selection_valide <- reactive({
      sel <- input$selection
      if (is.null(sel)) return(FALSE)
      n_sel <- if (is.vector(sel)) length(sel) else 1
      n_sel >= min_select && n_sel <= max_select
    })
    
    # Retourner la sélection
    return(reactive({
      list(
        variables = input$selection,
        valide = selection_valide()
      )
    }))
  })
}
```

### Phase 2 : Refonte des Modules ML/Prédictions (Semaine 3-4)

#### 2.1 Nouveau module de prédiction ML

**Fichier :** `R/mod_ml_predictions.R`

```r
mod_ml_predictions_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    fluidRow(
      column(3,
        bs4Card(
          title = "Configuration ML",
          status = "primary",
          width = 12,
          
          # Sélection de la variable cible
          mod_selecteur_variables_ui(
            ns("var_cible"),
            label = "Variable à prédire (Y)",
            multiple = FALSE,
            types_autorises = c("numerique", "binaire", "categoriel")
          ),
          
          # Sélection des features
          mod_selecteur_variables_ui(
            ns("var_features"),
            label = "Variables explicatives (X)",
            multiple = TRUE,
            types_autorises = c("tous")
          ),
          
          # Type de problème (auto-détecté mais modifiable)
          selectInput(ns("type_probleme"),
                      "Type de problème",
                      choices = c(
                        "Auto-détecté" = "auto",
                        "Régression (continu)" = "regression",
                        "Classification binaire" = "binary",
                        "Classification multi-classe" = "multiclass"
                      )),
          
          # Algorithmes
          pickerInput(ns("algorithmes"),
                      "Algorithmes à tester",
                      choices = c(
                        "Random Forest" = "rf",
                        "XGBoost" = "xgb",
                        "Régression linéaire/Ridge/Lasso" = "glmnet",
                        "SVM" = "svm"
                      ),
                      multiple = TRUE,
                      selected = c("rf", "xgb")),
          
          actionButton(ns("btn_entrainer"), "Entraîner les modèles",
                       class = "btn-success btn-block")
        )
      ),
      
      column(9,
        # Résultats
        uiOutput(ns("ui_resultats"))
      )
    )
  )
}

mod_ml_predictions_server <- function(id, data_r, metadata_r) {
  moduleServer(id, function(input, output, session) {
    
    # Sélecteurs de variables
    var_cible <- mod_selecteur_variables_server(
      "var_cible", metadata_r,
      types_autorises = c("numerique", "binaire", "categoriel"),
      multiple = FALSE
    )
    
    var_features <- mod_selecteur_variables_server(
      "var_features", metadata_r,
      types_autorises = c("tous"),
      multiple = TRUE
    )
    
    # Auto-détection du type de problème
    type_probleme_detecte <- reactive({
      req(var_cible()$variables)
      
      y <- data_r()[[var_cible()$variables]]
      
      if (is.numeric(y) && length(unique(y)) > 5) {
        "regression"
      } else if (length(unique(y)) == 2) {
        "binary"
      } else {
        "multiclass"
      }
    })
    
    # Entraînement asynchrone
    observeEvent(input$btn_entrainer, {
      req(var_cible()$valide, var_features()$valide)
      
      # Capturer les valeurs pour le worker
      df <- data_r()
      cible <- var_cible()$variables
      features <- var_features()$variables
      type_prob <- if (input$type_probleme == "auto") 
                      type_probleme_detecte() 
                   else input$type_probleme
      algos <- input$algorithmes
      
      promises::future_promise({
        # Préparation des données
        df_model <- df[, c(cible, features)] |> drop_na()
        
        X <- df_model[, features, drop = FALSE]
        y <- df_model[[cible]]
        
        # Encodage des variables catégorielles
        X_prep <- preparer_features(X)
        
        # Split train/test
        set.seed(42)
        idx_train <- sample(nrow(df_model), 0.8 * nrow(df_model))
        
        # Entraînement des modèles demandés
        results <- list()
        
        if ("rf" %in% algos) {
          results$rf <- entrainer_rf(X_prep, y, idx_train, type_prob)
        }
        if ("xgb" %in% algos) {
          results$xgb <- entrainer_xgb(X_prep, y, idx_train, type_prob)
        }
        if ("glmnet" %in% algos) {
          results$glmnet <- entrainer_glmnet(X_prep, y, idx_train, type_prob)
        }
        
        # Comparaison des modèles
        comparer_modeles(results)
        
      }) |> promises::then(
        onFulfilled = function(result) {
          # Afficher les résultats
          rv$resultats <- result
        },
        onRejected = function(e) {
          showNotification(paste("Erreur:", e$message), type = "error")
        }
      )
    })
  })
}
```

### Phase 3 : Refonte des Modules de Séries Temporelles (Semaine 5-6)

#### 3.1 Détection automatique de la structure temporelle

```r
#' Détecte automatiquement la structure temporelle d'un dataset
detecter_structure_temporelle <- function(df, metadata_r) {
  
  # Chercher une colonne date
  cols_date <- metadata_r()$variables_date
  
  if (length(cols_date) == 0) {
    return(list(
      est_temporel = FALSE,
      message = "Aucune colonne date détectée"
    ))
  }
  
  # Utiliser la première colonne date trouvée
  col_date <- cols_date[1]
  dates <- df[[col_date]]
  
  # Détecter la fréquence
  freq_detectee <- detecter_frequence(dates)
  
  # Chercher des variables de regroupement (géographie, catégorie)
  vars_groupement <- metadata_r()$variables_categorielles[
    sapply(metadata_r()$variables_categorielles, function(v) {
      length(unique(df[[v]])) < sqrt(nrow(df))  # Heuristique
    })
  ]
  
  list(
    est_temporel = TRUE,
    colonne_date = col_date,
    frequence = freq_detectee,
    vars_groupement = vars_groupement,
    variables_ts = metadata_r()$variables_numeriques
  )
}
```

#### 3.2 Module de prévision TS adaptable

```r
mod_forecast_v2_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    fluidRow(
      column(12,
        bs4Card(
          title = "Configuration de la Série Temporelle",
          width = 12,
          
          # Sélection de la variable à prévoir
          mod_selecteur_variables_ui(
            ns("var_ts"),
            label = "Variable à prévoir",
            multiple = FALSE,
            types_autorises = c("numerique")
          ),
          
          # Sélection du regroupement (optionnel)
          mod_selecteur_variables_ui(
            ns("var_groupe"),
            label = "Regrouper par (optionnel)",
            multiple = TRUE,
            types_autorises = c("categoriel")
          ),
          
          # Fréquence (auto-détectée mais modifiable)
          selectInput(ns("frequence"),
                      "Fréquence",
                      choices = c(
                        "Auto-détectée" = "auto",
                        "Quotidienne" = "daily",
                        "Hebdomadaire" = "weekly",
                        "Mensuelle" = "monthly",
                        "Annuelle" = "yearly"
                      )),
          
          # Méthodes de prévision
          pickerInput(ns("methodes"),
                      "Méthodes",
                      choices = c(
                        "ARIMA" = "arima",
                        "ETS" = "ets",
                        "Prophet" = "prophet",
                        "Ensemble" = "ensemble"
                      ),
                      multiple = TRUE,
                      selected = "ensemble")
        )
      )
    )
  )
}
```

### Phase 4 : Refonte des Modules d'Étude (Semaine 7-8)

#### 4.1 Module Essai Clinique/Intervention adaptatif

```r
mod_essai_clinique_ui <- function(id) {
  ns <- NS(id)
  
  tagList(
    fluidRow(
      column(3,
        bs4Card(
          title = "Configuration Essai Clinique",
          width = 12,
          
          # Variables requises - sélection libre
          mod_selecteur_variables_ui(
            ns("var_subject"),
            label = "Identifiant sujet",
            multiple = FALSE,
            types_autorises = c("identifiant", "categoriel", "numerique")
          ),
          
          mod_selecteur_variables_ui(
            ns("var_bras"),
            label = "Bras de traitement",
            multiple = FALSE,
            types_autorises = c("categoriel")
          ),
          
          mod_selecteur_variables_ui(
            ns("var_outcome"),
            label = "Outcome principal",
            multiple = FALSE,
            types_autorises = c("tous")
          ),
          
          mod_selecteur_variables_ui(
            ns("var_temps"),
            label = "Variable temporelle (visites)",
            multiple = FALSE,
            types_autorises = c("date", "numerique", "categoriel")
          ),
          
          # Analyses disponibles selon le type d'outcome
          uiOutput(ns("analyses_disponibles"))
        )
      )
    )
  )
}
```

### Phase 5 : Intégration et Tests (Semaine 9-10)

---

## 4. Structure de Données Partagées (ReactiveValues Globaux)

```r
# Dans app_server.R ou un module dédié

# État global de l'application
rv_global <- reactiveValues(
  # Données
  data_raw = NULL,           # Données brutes importées
  data_processed = NULL,     # Données après nettoyage
  
  # Métadonnées (provenant du Data Profiler)
  metadata = NULL,           # Profil complet du dataset
  
  # Configuration utilisateur
  config = list(
    type_etude = NULL,       # Type détecté ou choisi
    mapping_variables = list()  # Mapping choisi par l'utilisateur
  ),
  
  # État des modules
  modules_ready = list(),
  
  # Utilisateur
  user = NULL,
  permissions = NULL
)

# Fonction de mise à jour centralisée
update_data <- function(new_data, source = "import") {
  rv_global$data_raw <- new_data
  rv_global$metadata <- profiler_dataset(new_data)
  rv_global$config$type_etude <- rv_global$metadata$type_etude$type
  
  # Notifier tous les modules que les données ont changé
  rv_global$data_processed <- new_data
}
```

---

## 5. Système de Validation et Gestion d'Erreurs

```r
#' Valide qu'un module peut fonctionner avec les données actuelles
valider_module <- function(nom_module, metadata, config_requise) {
  
  erreurs <- c()
  avertissements <- c()
  
  # Vérifier les variables requises
  for (var_req in config_requise$variables_requises) {
    types_ok <- var_req$types
    vars_disponibles <- names(metadata$types_variables)[
      metadata$types_variables %in% types_ok
    ]
    
    if (length(vars_disponibles) == 0) {
      erreurs <- c(erreurs, 
        sprintf("Aucune variable de type %s disponible", 
                paste(types_ok, collapse = " ou ")))
    }
  }
  
  # Vérifier le type d'étude
  if (!is.null(config_requise$types_etude_compatibles)) {
    if (!(metadata$type_etude$type %in% config_requise$types_etude_compatibles)) {
      avertissements <- c(avertissements,
        sprintf("Ce module est optimisé pour %s, mais vos données suggèrent %s",
                paste(config_requise$types_etude_compatibles, collapse = ", "),
                metadata$type_etude$type))
    }
  }
  
  list(
    valide = length(erreurs) == 0,
    erreurs = erreurs,
    avertissements = avertissements
  )
}
```

---

## 6. Exemple d'Utilisation dans un Module

```r
mod_mon_module_server <- function(id, rv_global) {
  moduleServer(id, function(input, output, session) {
    
    # Attendre que les métadonnées soient disponibles
    metadata <- reactive(rv_global$metadata)
    
    # Valider que le module peut fonctionner
    validation <- reactive({
      req(metadata())
      valider_module("mon_module", metadata(), config_module)
    })
    
    # Afficher un message si le module ne peut pas fonctionner
    output$message_validation <- renderUI({
      val <- validation()
      
      if (!val$valide) {
        div(class = "alert alert-danger",
            h4("Module indisponible"),
            p("Ce module nécessite des données spécifiques :"),
            tags$ul(lapply(val$erreurs, tags$li)))
      } else if (length(val$avertissements) > 0) {
        div(class = "alert alert-warning",
            h4("Avertissement"),
            tags$ul(lapply(val$avertissements, tags$li)))
      }
    })
    
    # Interface conditionnelle
    output$ui_principal <- renderUI({
      req(validation()$valide)
      # ... interface normale
    })
  })
}
```

---

## 7. Priorités de Correction Immédiates

### Priorité 1 : Critique (Bloquant)

1. **Créer le Data Profiler** - Sans cela, impossible d'avoir une application autonome
2. **Créer le sélecteur de variables universel** - Composant réutilisable partout
3. **Refondre mod_predictions.R** - Le module ML actuel est trop rigide

### Priorité 2 : Haute (Fonctionnalité limitée)

4. **Refondre mod_forecast.R** - Doit s'adapter à n'importe quelle série temporelle
5. **Refondre les modules d'étude** (TES, cas-témoin, longitudinales)
6. **Créer le système de validation de modules**

### Priorité 3 : Moyenne (Expérience utilisateur)

7. **Améliorer la détection du type d'étude**
8. **Ajouter des suggestions contextuelles**
9. **Créer des templates de configuration par type d'étude**

---

## 8. Livrables Attendus

### Fichiers à Créer/Modifier

**Nouveaux fichiers :**
- `R/data_profiler.R` - Module central de profilage
- `R/mod_selecteur_variables.R` - Composant de sélection universel
- `R/validation_module.R` - Système de validation
- `R/types_variables.R` - Définitions des types et détecteurs

**Fichiers à refondre :**
- `R/mod_predictions.R` - Refonte complète
- `R/mod_forecast.R` - Refonte complète
- `R/mod_tes.R` - Adaptation au système dynamique
- `R/mod_cas_temoin.R` - Adaptation au système dynamique
- `R/mod_longitudinales.R` - Adaptation au système dynamique

**Fichiers à modifier :**
- `R/app_server.R` - Intégration du système global
- `R/mod_authentification.R` - Propagation des métadonnées

---

## 9. Métriques de Succès

L'implémentation sera considérée comme réussie si :

1. **Test d'autonomie** : L'application peut charger n'importe quel dataset CSV et proposer des analyses pertinentes sans erreur
2. **Test d'adaptabilité** : Les modules ML et TS fonctionnent avec n'importe quelle combinaison de variables sélectionnées par l'utilisateur
3. **Test de robustesse** : Aucune erreur lors du changement de dataset (gestion gracieuse des transitions)
4. **Test de couverture** : Tous les types d'étude (essai clinique, cohorte, cas-témoin, transversale) sont correctement détectés et analysés

---

## 10. Conclusion

Cette refonte transformera l'application d'un système rigide basé sur des hypothèses fixes à une plateforme d'analyse épidémiologique véritablement autonome et adaptable. Le coût initial est élevé (10 semaines estimées), mais le résultat sera une application :

- **Autonome** : Fonctionne avec n'importe quel dataset
- **Intelligente** : Détecte automatiquement la structure des données
- **Flexible** : Permet à l'utilisateur de choisir ses variables d'analyse
- **Robuste** : Gère gracieusement les cas limites et transitions
- **Extensible** : Facile d'ajouter de nouveaux modules ou types d'analyse

---

*Document créé le : 2026-01-18*
*Version : 1.0*
*Auteur : Analyse IA*
