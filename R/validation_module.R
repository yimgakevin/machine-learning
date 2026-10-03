# =============================================================================
# R/validation_module.R
# Système de validation des modules selon les données disponibles
# =============================================================================

#' Valide qu'un module peut fonctionner avec les métadonnées actuelles
#' 
#' @param nom_module Nom du module à valider
#' @param metadata Métadonnées du dataset (sortie du data_profiler)
#' @param config_requise Configuration requise par le module
#' @return Liste avec statut de validation, erreurs et avertissements
#' @export
valider_module <- function(nom_module, metadata, config_requise = NULL) {
  
  if (is.null(metadata)) {
    return(list(
      valide = FALSE,
      erreurs = c("Aucune donnée disponible"),
      avertissements = character(0),
      peut_fonctionner = FALSE
    ))
  }
  
  # Configuration par défaut si non spécifiée
  if (is.null(config_requise)) {
    config_requise <- get_config_module_defaut(nom_module)
  }
  
  erreurs <- character(0)
  avertissements <- character(0)
  suggestions <- character(0)
  
  # === Vérification des variables requises ===
  if (!is.null(config_requise$variables_requises)) {
    for (var_req in config_requise$variables_requises) {
      
      types_ok <- var_req$types
      vars_disponibles <- character(0)
      
      # Chercher les variables correspondant aux types requis
      for (type in types_ok) {
        vars_type <- switch(type,
          "numerique" = metadata$variables_numeriques,
          "categoriel" = metadata$variables_categorielles,
          "binaire" = metadata$variables_binaires,
          "date" = metadata$variables_date,
          "identifiant" = metadata$variables_identifiant,
          "tous" = metadata$noms_variables,
          character(0)
        )
        vars_disponibles <- c(vars_disponibles, vars_type)
      }
      
      vars_disponibles <- unique(vars_disponibles)
      
      if (length(vars_disponibles) == 0) {
        msg <- sprintf(
          "Aucune variable de type '%s' disponible (requis pour '%s')",
          paste(types_ok, collapse = " ou "),
          var_req$nom %||% "analyse"
        )
        
        if (isTRUE(var_req$obligatoire)) {
          erreurs <- c(erreurs, msg)
        } else {
          avertissements <- c(avertissements, msg)
        }
      } else if (length(vars_disponibles) < (var_req$min_vars %||% 1)) {
        msg <- sprintf(
          "Seulement %d variable(s) de type '%s' disponible(s) (minimum %d requis)",
          length(vars_disponibles),
          paste(types_ok, collapse = " ou "),
          var_req$min_vars %||% 1
        )
        erreurs <- c(erreurs, msg)
      }
    }
  }
  
  # === Vérification du type d'étude ===
  if (!is.null(config_requise$types_etude_compatibles)) {
    type_detecte <- metadata$type_etude

    # type_etude peut être absent des métadonnées : on ignore le contrôle
    # plutôt que de planter sur if(logical(0)).
    if (!is.null(type_detecte)) {
      if (!isTRUE(type_detecte %in% config_requise$types_etude_compatibles)) {
        avertissements <- c(avertissements, sprintf(
          "Ce module est optimisé pour %s, mais vos données suggèrent '%s'",
          paste(config_requise$types_etude_compatibles, collapse = ", "),
          type_detecte
        ))

        suggestions <- c(suggestions,
          "Vous pouvez quand même utiliser ce module, mais certaines fonctionnalités peuvent être limitées",
          "Vérifiez que le type d'étude détecté est correct"
        )
      }
    }
  }
  
  # === Vérification de la taille du dataset ===
  if (!is.null(config_requise$min_observations)) {
    n_obs <- metadata$structure$n_rows %||% 0
    if (n_obs < config_requise$min_observations) {
      erreurs <- c(erreurs, sprintf(
        "Dataset trop petit (%d observations, minimum %d requis)",
        n_obs, config_requise$min_observations
      ))
    }
  }
  
  # === Vérification de la qualité des données ===
  if (!is.null(metadata$qualite)) {
    qual <- metadata$qualite
    
    if (length(qual$pct_donnees_manquantes) > 0 &&
        isTRUE(any(qual$pct_donnees_manquantes > 50, na.rm = TRUE))) {
      avertissements <- c(avertissements, 
        "Plus de 50% de données manquantes - les résultats peuvent être non fiables")
    }
  }
  
  # === Vérification de variables spécifiques ===
  if (!is.null(config_requise$variables_specifiques)) {
    for (var_spec in config_requise$variables_specifiques) {
      pattern <- var_spec$pattern
      vars_trouvees <- grep(pattern, metadata$noms_variables, value = TRUE, ignore.case = TRUE)
      
      if (length(vars_trouvees) == 0) {
        msg <- sprintf("Aucune variable correspondant au pattern '%s' trouvée", pattern)
        
        if (isTRUE(var_spec$obligatoire)) {
          erreurs <- c(erreurs, msg)
        } else {
          avertissements <- c(avertissements, msg)
          suggestions <- c(suggestions, 
            sprintf("Vous devrez mapper manuellement une variable pour '%s'", var_spec$description))
        }
      }
    }
  }
  
  list(
    valide = length(erreurs) == 0,
    erreurs = erreurs,
    avertissements = avertissements,
    suggestions = suggestions,
    peut_fonctionner = length(erreurs) == 0 || !any(sapply(config_requise$variables_requises, function(v) isTRUE(v$obligatoire)))
  )
}

#' Retourne la configuration par défaut pour un module
#' @param nom_module Nom du module
#' @return Configuration requise
eget_config_module_defaut <- function(nom_module) {
  configs <- list(
    
    # === Modules ML ===
    predictions = list(
      variables_requises = list(
        list(nom = "variable cible", types = c("numerique", "binaire"), obligatoire = TRUE, min_vars = 1),
        list(nom = "variables explicatives", types = c("tous"), obligatoire = TRUE, min_vars = 1)
      ),
      min_observations = 30,
      types_etude_compatibles = c("essai_clinique", "cohorte", "cas_temoin", "transversale", "agrege_routine")
    ),
    
    # === Modules Séries Temporelles ===
    forecast = list(
      variables_requises = list(
        list(nom = "date", types = c("date"), obligatoire = TRUE, min_vars = 1),
        list(nom = "valeur", types = c("numerique"), obligatoire = TRUE, min_vars = 1)
      ),
      min_observations = 12,
      types_etude_compatibles = c("serie_temporelle", "agrege_routine")
    ),
    
    # === Modules Régression ===
    regression = list(
      variables_requises = list(
        list(nom = "variable dépendante", types = c("numerique", "binaire"), obligatoire = TRUE, min_vars = 1),
        list(nom = "variables indépendantes", types = c("tous"), obligatoire = TRUE, min_vars = 1)
      ),
      min_observations = 10,
      types_etude_compatibles = c("essai_clinique", "cohorte", "cas_temoin", "transversale")
    ),
    
    # === Modules Essai Clinique ===
    tes = list(
      variables_requises = list(
        list(nom = "identifiant sujet", types = c("identifiant", "categoriel", "numerique"), obligatoire = TRUE, min_vars = 1),
        list(nom = "bras de traitement", types = c("categoriel", "binaire"), obligatoire = TRUE, min_vars = 1),
        list(nom = "outcome", types = c("tous"), obligatoire = FALSE, min_vars = 1)
      ),
      min_observations = 10,
      types_etude_compatibles = c("essai_clinique"),
      variables_specifiques = list(
        list(pattern = "visit|visite|jour|day|semaine|week", description = "visites de suivi", obligatoire = FALSE),
        list(pattern = "date.*inclusion|inclusion.*date|baseline", description = "date d'inclusion", obligatoire = FALSE)
      )
    ),
    
    # === Modules Cas-Témoin ===
    cas_temoin = list(
      variables_requises = list(
        list(nom = "statut cas/témoin", types = c("binaire", "categoriel"), obligatoire = TRUE, min_vars = 1),
        list(nom = "exposition", types = c("tous"), obligatoire = TRUE, min_vars = 1)
      ),
      min_observations = 20,
      types_etude_compatibles = c("cas_temoin")
    ),
    
    # === Modules Cohorte ===
    cohorte = list(
      variables_requises = list(
        list(nom = "exposition", types = c("tous"), obligatoire = TRUE, min_vars = 1),
        list(nom = "outcome", types = c("binaire", "numerique"), obligatoire = TRUE, min_vars = 1),
        list(nom = "temps de suivi", types = c("numerique", "date"), obligatoire = FALSE, min_vars = 1)
      ),
      min_observations = 20,
      types_etude_compatibles = c("cohorte", "essai_clinique")
    ),
    
    # === Modules Cartographie ===
    cartographie = list(
      variables_requises = list(
        list(nom = "coordonnées géographiques", types = c("numerique"), obligatoire = TRUE, min_vars = 2)
      ),
      variables_specifiques = list(
        list(pattern = "lat|latitude", description = "latitude", obligatoire = TRUE),
        list(pattern = "lon|long|longitude", description = "longitude", obligatoire = TRUE)
      ),
      min_observations = 5,
      types_etude_compatibles = c("tous")
    ),
    
    # === Modules Statistiques Descriptives ===
    stats_descriptives = list(
      variables_requises = list(
        list(nom = "variables à décrire", types = c("tous"), obligatoire = TRUE, min_vars = 1)
      ),
      min_observations = 1,
      types_etude_compatibles = c("tous")
    ),
    
    # === Modules Tests Statistiques ===
    tests_statistiques = list(
      variables_requises = list(
        list(nom = "variables à comparer", types = c("tous"), obligatoire = TRUE, min_vars = 1)
      ),
      min_observations = 5,
      types_etude_compatibles = c("tous")
    ),
    
    # === Modules Survie ===
    survie = list(
      variables_requises = list(
        list(nom = "temps jusqu'à l'événement", types = c("numerique"), obligatoire = TRUE, min_vars = 1),
        list(nom = "statut événement", types = c("binaire"), obligatoire = TRUE, min_vars = 1)
      ),
      min_observations = 10,
      types_etude_compatibles = c("cohorte", "essai_clinique")
    ),
    
    # === Modules Tendances ===
    tendances = list(
      variables_requises = list(
        list(nom = "date", types = c("date"), obligatoire = TRUE, min_vars = 1),
        list(nom = "valeur", types = c("numerique"), obligatoire = TRUE, min_vars = 1)
      ),
      min_observations = 5,
      types_etude_compatibles = c("serie_temporelle", "agrege_routine", "cohorte", "essai_clinique")
    ),
    
    # === Modules Anomalies ===
    anomalies = list(
      variables_requises = list(
        list(nom = "variable à surveiller", types = c("numerique"), obligatoire = TRUE, min_vars = 1)
      ),
      min_observations = 20,
      types_etude_compatibles = c("serie_temporelle", "agrege_routine")
    ),
    
    # === Modules Risque ===
    risque = list(
      variables_requises = list(
        list(nom = "outcome", types = c("binaire", "numerique"), obligatoire = TRUE, min_vars = 1),
        list(nom = "facteurs de risque", types = c("tous"), obligatoire = TRUE, min_vars = 1)
      ),
      min_observations = 20,
      types_etude_compatibles = c("cohorte", "cas_temoin", "transversale", "essai_clinique")
    ),
    
    # === Modules Épidémiologiques ===
    epidemio = list(
      variables_requises = list(
        list(nom = "date", types = c("date"), obligatoire = TRUE, min_vars = 1),
        list(nom = "cas", types = c("numerique"), obligatoire = TRUE, min_vars = 1)
      ),
      min_observations = 10,
      types_etude_compatibles = c("serie_temporelle", "agrege_routine")
    ),
    
    # === Configuration par défaut ===
    default = list(
      variables_requises = list(
        list(nom = "variables", types = c("tous"), obligatoire = TRUE, min_vars = 1)
      ),
      min_observations = 1,
      types_etude_compatibles = c("tous")
    )
  )
  
  configs[[nom_module]] %||% configs$default
}

# =============================================================================
# MODULE SHINY - AFFICHAGE DE VALIDATION
# =============================================================================

#' UI pour afficher le statut de validation d'un module
#' @param id Namespace
#' @export
mod_validation_status_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::uiOutput(ns("status_validation"))
}

#' Server pour afficher et gérer la validation
#' 
#' @param id Namespace
#' @param nom_module Nom du module à valider
#' @param metadata_r Reactive - métadonnées
#' @param config_requise Configuration requise (optionnel)
#' @return Reactive avec le résultat de validation
#' @export
mod_validation_status_server <- function(id, nom_module, metadata_r, config_requise = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # Validation réactive
    validation_r <- shiny::reactive({
      shiny::req(metadata_r())
      valider_module(nom_module, metadata_r(), config_requise)
    })
    
    # Affichage du statut
    output$status_validation <- shiny::renderUI({
      val <- validation_r()
      
      if (!val$peut_fonctionner) {
        # Module complètement bloqué
        shiny::div(
          class = "alert alert-danger",
          shiny::h4(shiny::icon("ban"), " Module indisponible"),
          shiny::p("Ce module ne peut pas fonctionner avec les données actuelles :"),
          shiny::tags$ul(
            lapply(val$erreurs, shiny::tags$li)
          ),
          if (length(val$suggestions) > 0) {
            shiny::div(
              shiny::h5("Suggestions :"),
              shiny::tags$ul(
                lapply(val$suggestions, shiny::tags$li)
              )
            )
          }
        )
      } else if (length(val$avertissements) > 0 || length(val$erreurs) > 0) {
        # Module fonctionnel avec avertissements
        shiny::div(
          class = "alert alert-warning",
          shiny::h4(shiny::icon("exclamation-triangle"), " Fonctionnement limité"),
          
          if (length(val$erreurs) > 0) {
            shiny::tagList(
              shiny::p("Problèmes détectés :"),
              shiny::tags$ul(
                lapply(val$erreurs, shiny::tags$li)
              )
            )
          },
          
          if (length(val$avertissements) > 0) {
            shiny::tagList(
              shiny::p("Avertissements :"),
              shiny::tags$ul(
                lapply(val$avertissements, shiny::tags$li)
              )
            )
          },
          
          if (length(val$suggestions) > 0) {
            shiny::div(
              shiny::h5("Suggestions :"),
              shiny::tags$ul(
                lapply(val$suggestions, shiny::tags$li)
              )
            )
          }
        )
      } else {
        # Module pleinement fonctionnel
        shiny::div(
          class = "alert alert-success",
          shiny::icon("check-circle"), " Module prêt à l'emploi"
        )
      }
    })
    
    # La validation vit dans des panes/cartes tardives : désactiver la
    # suspension (bs4Dash ne réveille pas fiablement ces sorties).
    for (o in names(output)) {
      tryCatch(shiny::outputOptions(output, o, suspendWhenHidden = FALSE),
               error = function(e) NULL)
    }

    # Retourner la validation
    return(validation_r)
  })
}

# =============================================================================
# FONCTIONS UTILITAIRES
# =============================================================================

#' Vérifie si un module est prêt à fonctionner
#' @param validation_r Résultat de validation (reactive)
#' @return TRUE si le module peut fonctionner
#' @export
module_est_valide <- function(validation_r) {
  val <- validation_r()
  if (is.null(val)) return(FALSE)
  val$peut_fonctionner
}

#' Retourne les variables suggérées pour un rôle spécifique
#' 
#' @param metadata Métadonnées du dataset
#' @param role Rôle recherché ("outcome", "exposition", "covariable", "temps", "groupement")
#' @param n_max Nombre maximum de suggestions
#' @return Vecteur de noms de variables suggérées
#' @export
suggere_variables_role <- function(metadata, role = "outcome", n_max = 5) {
  if (is.null(metadata)) return(character(0))
  
  suggestions <- switch(role,
    "outcome" = c(
      metadata$outcomes_potentiels,
      metadata$variables_binaires,
      head(metadata$variables_numeriques, 3)
    ),
    
    "exposition" = c(
      metadata$traitements_potentiels,
      metadata$variables_categorielles,
      metadata$variables_binaires
    ),
    
    "covariable" = c(
      metadata$variables_numeriques,
      metadata$variables_categorielles
    ),
    
    "temps" = c(
      metadata$variables_date
    ),
    
    "groupement" = c(
      metadata$variables_categorielles,
      metadata$variables_identifiant
    ),
    
    character(0)
  )
  
  # Supprimer les doublons et limiter
  suggestions <- unique(suggestions)
  head(suggestions, n_max)
}
