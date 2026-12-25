# =============================================================================
# R/data_profiler.R
# Module de profilage intelligent des données
# Détection automatique des types, structures et suggestions d'analyse
# =============================================================================

#' Opérateur de coalescence NULL (définition locale si non disponible)
`%||%` <- function(x, y) if (is.null(x)) y else x

# =============================================================================
# FONCTIONS DE DÉTECTION DE TYPE
# =============================================================================

#' Détecte si un vecteur peut être une date
#' @param vec Vecteur à tester
#' @return TRUE si le vecteur peut être converti en date
peut_etre_date <- function(vec) {
  if (inherits(vec, c("Date", "POSIXct", "POSIXt"))) return(TRUE)
  if (!is.character(vec)) return(FALSE)
  
  # Échantillon pour performance
  sample_vec <- sample(vec, min(100, length(vec)))
  sample_vec <- sample_vec[!is.na(sample_vec)]
  
  if (length(sample_vec) == 0) return(FALSE)
  
  # Patterns de date communs
  patterns_date <- c(
    "^[0-9]{4}-[0-9]{2}-[0-9]{2}$",           # 2024-01-15
    "^[0-9]{2}/[0-9]{2}/[0-9]{4}$",           # 15/01/2024
    "^[0-9]{2}-[0-9]{2}-[0-9]{4}$",           # 15-01-2024
    "^[0-9]{4}/[0-9]{2}/[0-9]{2}$",           # 2024/01/15
    "^[0-9]{1,2}/[0-9]{1,2}/[0-9]{2,4}$"      # 1/15/24
  )
  
  # Tester si au moins 80% des valeurs correspondent à un pattern de date
  matches <- sapply(sample_vec, function(x) {
    any(sapply(patterns_date, function(p) grepl(p, x)))
  })
  
  mean(matches, na.rm = TRUE) > 0.8
}

#' Infère le format de date
#' @param vec Vecteur de dates (character ou Date)
#' @return Format détecté ou NULL
inferer_format_date <- function(vec) {
  if (inherits(vec, c("Date", "POSIXct"))) return("ISO")
  if (!is.character(vec)) return(NULL)
  
  sample_val <- vec[!is.na(vec)][1]
  if (is.na(sample_val)) return(NULL)
  
  if (grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", sample_val)) return("%Y-%m-%d")
  if (grepl("^[0-9]{2}/[0-9]{2}/[0-9]{4}$", sample_val)) return("%d/%m/%Y")
  if (grepl("^[0-9]{2}-[0-9]{2}-[0-9]{4}$", sample_val)) return("%d-%m-%Y")
  if (grepl("^[0-9]{4}/[0-9]{2}/[0-9]{2}$", sample_val)) return("%Y/%m/%d")
  
  NULL
}

#' Détecte si des niveaux peuvent être ordinaux
#' @param levels Vecteur de niveaux uniques
#' @return TRUE si les niveaux suggèrent un ordre
peut_etre_ordinale <- function(levels) {
  levels_lower <- tolower(as.character(levels))
  
  # Mots-clés ordinaux communs (multilingues)
  ordinaux <- c(
    "faible", "moyen", "fort", "élevé", "low", "medium", "high",
    "léger", "modéré", "sévère", "mild", "moderate", "severe",
    "bon", "mauvais", "good", "bad",
    "oui", "non", "yes", "no",
    "positif", "négatif", "positive", "negative",
    "présent", "absent", "present", "absent",
    "j0", "j1", "j2", "j3", "day 0", "day 1", "day 2",
    "baseline", "followup", "follow-up",
    "contrôle", "cas", "control", "case"
  )
  
  # Vérifier si plusieurs niveaux contiennent des mots ordinaux
  matches <- sum(levels_lower %in% ordinaux)
  matches >= 2 || any(grepl("^[0-9]+$", levels))
}

#' Ordonne les niveaux selon une logique ordinale
#' @param levels Vecteur de niveaux
#' @return Niveaux ordonnés
ordonner_levels <- function(levels) {
  # Détection de patterns numériques
  nums <- suppressWarnings(as.numeric(gsub("[^0-9.-]", "", levels)))
  
  if (!all(is.na(nums))) {
    # Ordonner par valeur numérique extraite
    return(levels[order(nums)])
  }
  
  # Ordre logique pour les mots-clés
  ordre_logique <- c(
    "absent", "absent", "non", "no", "negative", "négatif",
    "control", "contrôle", "baseline", "j0", "day 0",
    "mild", "léger", "faible", "low",
    "moderate", "modéré", "moyen", "medium",
    "severe", "sévère", "fort", "high", "élevé",
    "present", "présent", "oui", "yes", "positive", "positif",
    "case", "cas", "followup", "follow-up"
  )
  
  levels_lower <- tolower(levels)
  ordre <- match(levels_lower, ordre_logique)
  ordre[is.na(ordre)] <- 999
  
  levels[order(ordre)]
}

#' Détecte la distribution d'une variable numérique
#' @param vec Vecteur numérique
#' @return Type de distribution détecté
detecter_distribution <- function(vec) {
  vec_clean <- na.omit(vec)
  if (length(vec_clean) < 10) return("inconnue")
  
  # Test de normalité (Shapiro-Wilk sur échantillon)
  if (length(vec_clean) > 5000) vec_clean <- sample(vec_clean, 5000)
  
  shapiro_p <- tryCatch({
    stats::shapiro.test(vec_clean)$p.value
  }, error = function(e) NA)
  
  # Asymétrie
  skew <- moments::skewness(vec_clean)
  
  if (!is.na(shapiro_p) && shapiro_p > 0.05) {
    return("normale")
  } else if (abs(skew) > 2) {
    if (skew > 0) return("asymetrique_droite")
    else return("asymetrique_gauche")
  } else {
    return("non_normale")
  }
}

# =============================================================================
# FONCTION PRINCIPALE : PROFILAGE DE VARIABLE
# =============================================================================

#' Détecte le type détaillé d'une variable
#' 
#' @param vec Vecteur à analyser
#' @param nom_col Nom de la colonne (pour heuristiques)
#' @return Liste avec type, sous-type et métadonnées
detecter_type_variable <- function(vec, nom_col = NULL) {
  n_total <- length(vec)
  n_na <- sum(is.na(vec))
  n_unique <- length(unique(na.omit(vec)))
  ratio_unique <- n_unique / (n_total - n_na)
  ratio_na <- n_na / n_total
  
  # Inférence depuis le nom de colonne
  nom_lower <- tolower(nom_col %||% "")
  
  # Détection date
  if (peut_etre_date(vec)) {
    fmt <- inferer_format_date(vec)
    return(list(
      type = "date",
      sous_type = "date",
      format_detecte = fmt,
      n_unique = n_unique,
      pct_na = round(ratio_na * 100, 2),
      peut_etre_utilisee_comme = c("tendance", "serie_temporelle", "filtrage", "variable_temps"),
      est_temporelle = TRUE
    ))
  }
  
  # Détection identifiant (ID, subject, patient, etc.)
  if ((ratio_unique > 0.9 && n_total > 20) || 
      grepl("id$|_id$|subject|patient|participant|code|numero|number", nom_lower)) {
    return(list(
      type = "identifiant",
      sous_type = if (is.numeric(vec)) "numerique" else "texte",
      n_unique = n_unique,
      pct_na = round(ratio_na * 100, 2),
      peut_etre_utilisee_comme = c("grouping", "panel_data", "nesting"),
      est_identifiant = TRUE
    ))
  }
  
  # Numérique
  if (is.numeric(vec)) {
    # Détection binaire encodée numériquement
    if (n_unique == 2 && all(vec %in% c(0, 1, NA), na.rm = TRUE)) {
      vals <- sort(unique(na.omit(vec)))
      return(list(
        type = "binaire",
        sous_type = "numerique",
        levels = vals,
        n_unique = 2,
        pct_na = round(ratio_na * 100, 2),
        peut_etre_utilisee_comme = c("outcome_binary", "predictor", "feature_ml", "stratification"),
        est_binaire = TRUE
      ))
    }
    
    # Discrète vs Continue
    if (n_unique <= 15 && all(vec == floor(vec), na.rm = TRUE)) {
      return(list(
        type = "numerique",
        sous_type = "discret",
        n_levels = n_unique,
        min = min(vec, na.rm = TRUE),
        max = max(vec, na.rm = TRUE),
        pct_na = round(ratio_na * 100, 2),
        peut_etre_utilisee_comme = c("outcome_count", "predictor", "grouping", "feature_ml")
      ))
    } else {
      dist <- detecter_distribution(vec)
      return(list(
        type = "numerique",
        sous_type = "continu",
        distribution = dist,
        moyenne = mean(vec, na.rm = TRUE),
        mediane = median(vec, na.rm = TRUE),
        ecart_type = sd(vec, na.rm = TRUE),
        min = min(vec, na.rm = TRUE),
        max = max(vec, na.rm = TRUE),
        pct_na = round(ratio_na * 100, 2),
        peut_etre_utilisee_comme = c("outcome", "predictor", "feature_ml", "covariable")
      ))
    }
  }
  
  # Logique/Facteur
  if (is.logical(vec)) {
    return(list(
      type = "binaire",
      sous_type = "logique",
      levels = c(FALSE, TRUE),
      n_unique = 2,
      pct_na = round(ratio_na * 100, 2),
      peut_etre_utilisee_comme = c("outcome_binary", "predictor", "feature_ml", "filtrage"),
      est_binaire = TRUE
    ))
  }
  
  # Character/Factor
  if (is.factor(vec) || is.character(vec)) {
    levels_vec <- unique(na.omit(vec))
    
    # Détection binaire textuelle
    if (length(levels_vec) == 2) {
      return(list(
        type = "binaire",
        sous_type = "categoriel",
        levels = levels_vec,
        n_unique = 2,
        pct_na = round(ratio_na * 100, 2),
        peut_etre_utilisee_comme = c("outcome_binary", "predictor", "stratification", "grouping"),
        est_binaire = TRUE
      ))
    }
    
    # Ordinal vs Nominal
    if (peut_etre_ordinale(levels_vec)) {
      ordre <- ordonner_levels(levels_vec)
      return(list(
        type = "categoriel",
        sous_type = "ordinal",
        levels = ordre,
        n_levels = length(levels_vec),
        pct_na = round(ratio_na * 100, 2),
        peut_etre_utilisee_comme = c("outcome_ordinal", "predictor", "stratification", "grouping"),
        est_ordinal = TRUE
      ))
    } else {
      return(list(
        type = "categoriel",
        sous_type = "nominal",
        levels = levels_vec,
        n_levels = length(levels_vec),
        pct_na = round(ratio_na * 100, 2),
        peut_etre_utilisee_comme = c("outcome", "predictor", "stratification", "grouping"),
        est_nominal = TRUE
      ))
    }
  }
  
  # Type non reconnu
  list(
    type = "inconnu",
    sous_type = class(vec)[1],
    n_unique = n_unique,
    pct_na = round(ratio_na * 100, 2),
    peut_etre_utilisee_comme = character(0)
  )
}

# =============================================================================
# DÉTECTION DU TYPE D'ÉTUDE
# =============================================================================

#' Détecte automatiquement le type d'étude épidémiologique
detecter_type_etude <- function(df) {
  noms <- tolower(names(df))
  
  # Scores pour chaque type
  scores <- list(
    essai_clinique = 0,
    cohorte = 0,
    cas_temoin = 0,
    transversale = 0,
    serie_temporelle = 0,
    agrege_routine = 0
  )
  
  # === Essai Clinique ===
  marqueurs_ec <- c("subject", "patient", "participant", "randomis", "treatment", 
                    "arm", "bras", "baseline", "follow", "visit", "visite",
                    "protocol", "protocole", "inclusion", "consent")
  scores$essai_clinique <- sum(sapply(marqueurs_ec, function(m) any(grepl(m, noms)))) / length(marqueurs_ec)
  
  # Bonus pour dates de visite multiples
  dates_visites <- sum(grepl("date.*visit|visit.*date|jour|day|semaine|week|mois|month", noms))
  scores$essai_clinique <- scores$essai_clinique + min(dates_visites * 0.05, 0.25)
  
  # === Cas-Témoin ===
  marqueurs_ct <- c("case", "control", "cas", "temoin", "témoin", "match", 
                    "appariement", "exposure", "exposition", "odd", "or$", "risk")
  scores$cas_temoin <- sum(sapply(marqueurs_ct, function(m) any(grepl(m, noms)))) / length(marqueurs_ct)
  
  # === Cohorte ===
  marqueurs_cohorte <- c("cohort", "cohorte", "followup", "suivi", "survie", 
                         "survival", "time_to_event", "duree", "duration")
  scores$cohorte <- sum(sapply(marqueurs_cohorte, function(m) any(grepl(m, noms)))) / length(marqueurs_cohorte)
  
  # === Transversale ===
  marqueurs_trans <- c("survey", "enquete", "enquête", "prevalence", "prévalence",
                       "cross sectional", "transversale")
  scores$transversale <- sum(sapply(marqueurs_trans, function(m) any(grepl(m, noms)))) / length(marqueurs_trans)
  
  # === Série Temporelle ===
  marqueurs_ts <- c("date", "time", "temps", "period", "période", "week", "semaine",
                    "month", "mois", "year", "annee", "année")
  scores$serie_temporelle <- sum(sapply(marqueurs_ts, function(m) any(grepl(m, noms)))) / length(marqueurs_ts)
  
  # Bonus si beaucoup de dates
  if (any(sapply(df, function(x) inherits(x, "Date")))) {
    scores$serie_temporelle <- scores$serie_temporelle + 0.3
  }
  
  # === Agrégé Routine (DHIS2) ===
  marqueurs_agrege <- c("district", "region", "facility", "formation", "cas_confirm",
                        "tpr", "tested", "testes", "incidence", "population")
  scores$agrege_routine <- sum(sapply(marqueurs_agrege, function(m) any(grepl(m, noms)))) / length(marqueurs_agrege)
  
  # Déterminer le type dominant
  type_detecte <- names(which.max(scores))
  confiance <- max(unlist(scores))
  
  # Normaliser la confiance
  confiance <- min(confiance * 2, 1)  # Amplifier et capper
  
  list(
    type = type_detecte,
    confiance = round(confiance, 3),
    scores_detailles = lapply(scores, function(x) round(x, 3)),
    implications = implications_type_etude(type_detecte)
  )
}

#' Retourne les implications et analyses suggérées par type d'étude
implications_type_etude <- function(type) {
  switch(type,
    essai_clinique = list(
      analyses_suggerees = c("survie", "comparaison_bras", "efficacite", "securite"),
      modeles_suggeres = c("cox", "kaplan_meier", "log_rank", "regression_logistique"),
      variables_requises = c("identifiant_sujet", "bras_traitement", "outcome", "temps"),
      specificites = "Intention de traiter et per-protocol analyses recommandées"
    ),
    cohorte = list(
      analyses_suggerees = c("incidence", "survie", "rr", "taux"),
      modeles_suggeres = c("poisson", "cox", "negative_binomial"),
      variables_requises = c("exposition", "outcome", "temps_suivi"),
      specificites = "Attention au biais de sélection et confusion"
    ),
    cas_temoin = list(
      analyses_suggerees = c("odds_ratio", "appariement", "stratification"),
      modeles_suggeres = c("regression_logistique", "mantel_haenszel", "conditional_logistic"),
      variables_requises = c("statut_cas", "exposition"),
      specificites = "Vérifier l'appariement et l'évaluation de l'exposition"
    ),
    transversale = list(
      analyses_suggerees = c("prevalence", "description", "comparaisons"),
      modeles_suggeres = c("regression_logistique", "chi2", "t_test"),
      variables_requises = c("outcome", "facteurs_risque"),
      specificites = "Ne permet pas d'inférence causale directe"
    ),
    serie_temporelle = list(
      analyses_suggerees = c("tendance", "saisonnalite", "prevision", "interruption"),
      modeles_suggeres = c("arima", "ets", "prophet", "regression_interrompue"),
      variables_requises = c("date", "valeur"),
      specificites = "Vérifier la stationnarité et l'autocorrélation"
    ),
    agrege_routine = list(
      analyses_suggerees = c("surveillance", "cartographie", "alertes", "tendances"),
      modeles_suggeres = c("arima", "farrington", "cusum", "krigeage"),
      variables_requises = c("date", "lieu", "indicateur"),
      specificites = "Données de routine : attention à la complétude"
    ),
    list(
      analyses_suggerees = c("descriptif"),
      modeles_suggeres = c("descriptif"),
      variables_requises = character(0),
      specificites = "Type d'étude non déterminé - analyse descriptive recommandée"
    )
  )
}

# =============================================================================
# FONCTION PRINCIPALE : PROFILAGE COMPLET
# =============================================================================

#' Profilage complet d'un jeu de données
#' 
#' Analyse automatiquement la structure, les types, les relations
#' et suggère des analyses appropriées
#' 
#' @param df Data frame à analyser
#' @return Liste structurée avec métadonnées complètes
profiler_dataset <- function(df) {
  if (is.null(df) || nrow(df) == 0) {
    return(list(
      structure = list(n_rows = 0, n_cols = 0, colnames = character(0)),
      variables = list(),
      type_etude = list(type = "vide", confiance = 0),
      variables_speciales = list(),
      suggestions = list()
    ))
  }
  
  # Structure de base
  structure <- list(
    n_rows = nrow(df),
    n_cols = ncol(df),
    colnames = names(df),
    memory_usage_mb = round(as.numeric(object.size(df)) / 1024 / 1024, 3)
  )
  
  # Typage intelligent de chaque variable
  variables <- lapply(names(df), function(col) {
    info <- detecter_type_variable(df[[col]], col)
    info$nom_original <- col
    info
  }) |> setNames(names(df))
  
  # Détection du type d'étude
  type_etude <- detecter_type_etude(df)
  
  # Variables spéciales détectées
  variables_speciales <- list(
    date = names(variables)[sapply(variables, function(v) v$type == "date")],
    identifiant = names(variables)[sapply(variables, function(v) v$type == "identifiant")],
    binaires = names(variables)[sapply(variables, function(v) v$type == "binaire")],
    numeriques = names(variables)[sapply(variables, function(v) v$type == "numerique")],
    categorielles = names(variables)[sapply(variables, function(v) v$type == "categoriel")],
    geographiques = names(df)[grepl("lat|long|gps|coord|district|region|zone", tolower(names(df)))],
    outcomes_potentiels = detecter_outcomes_potentiels(df, variables),
    traitements_potentiels = detecter_traitements_potentiels(df, variables)
  )
  
  # Suggestions d'analyse
  suggestions <- generer_suggestions(df, variables, type_etude, variables_speciales)
  
  # Résumé exécutif
  resume <- list(
    type_donnees = type_etude$type,
    confiance_detection = type_etude$confiance,
    n_observations = structure$n_rows,
    n_variables = structure$n_cols,
    qualite_donnees = evaluer_qualite(df, variables),
    analyses_recommandees = suggestions$analyses_prioritaires
  )
  
  list(
    resume = resume,
    structure = structure,
    variables = variables,
    type_etude = type_etude,
    variables_speciales = variables_speciales,
    suggestions = suggestions
  )
}

#' Détecte les outcomes potentiels
detecter_outcomes_potentiels <- function(df, variables) {
  noms <- tolower(names(df))
  
  # Mots-clés d'outcome
  keywords <- c("outcome", "result", "resultat", "effet", "effect", 
                "deces", "death", "guerison", "recovery", "succes", "success",
                "echec", "failure", "progression", "reponse", "response")
  
  candidates <- noms[grepl(paste(keywords, collapse = "|"), noms)]
  
  # Ajouter les variables binaires (souvent des outcomes)
  binaires <- names(variables)[sapply(variables, function(v) v$type == "binaire")]
  
  unique(c(candidates, binaires))
}

#' Détecte les traitements/expositions potentiels
detecter_traitements_potentiels <- function(df, variables) {
  noms <- tolower(names(df))
  
  keywords <- c("treatment", "traitement", "intervention", "exposure", 
                "exposition", "drug", "medicament", "dose", "arm", "bras")
  
  noms[grepl(paste(keywords, collapse = "|"), noms)]
}

#' Génère des suggestions d'analyse personnalisées
generer_suggestions <- function(df, variables, type_etude, vars_speciales) {
  
  analyses_prioritaires <- type_etude$implications$analyses_suggerees
  
  # Suggestions basées sur les données disponibles
  suggestions_detaillees <- list()
  
  # Série temporelle si date disponible
  if (length(vars_speciales$date) > 0 && length(vars_speciales$numeriques) > 0) {
    suggestions_detaillees$serie_temporelle <- list(
      possible = TRUE,
      variables_requises = list(
        date = vars_speciales$date[1],
        valeur = vars_speciales$numeriques[1]
      ),
      methodes = c("ARIMA", "ETS", "Prophet", "Décomposition STL")
    )
  }
  
  # ML si assez de données
  if (nrow(df) > 100 && length(vars_speciales$numeriques) >= 2) {
    suggestions_detaillees$machine_learning <- list(
      possible = TRUE,
      variables_suggerees = list(
        cibles = c(vars_speciales$outcomes_potentiels, vars_speciales$numeriques[1:3]),
        features = vars_speciales$numeriques
      ),
      methodes = c("Random Forest", "XGBoost", "Régularisation")
    )
  }
  
  # Cartographie si coordonnées
  if (length(vars_speciales$geographiques) >= 2) {
    suggestions_detaillees$cartographie <- list(
      possible = TRUE,
      variables_detectees = vars_speciales$geographiques
    )
  }
  
  # Régression
  if (length(vars_speciales$numeriques) >= 2) {
    suggestions_detaillees$regression <- list(
      possible = TRUE,
      types_regression = c("linéaire", "logistique", "poisson"),
      variables_suggerees = vars_speciales$numeriques[1:min(5, length(vars_speciales$numeriques))]
    )
  }
  
  list(
    analyses_prioritaires = analyses_prioritaires,
    analyses_detaillees = suggestions_detaillees,
    prochaines_etapes = generer_prochaines_etapes(type_etude, vars_speciales)
  )
}

#' Génère les prochaines étapes recommandées
generer_prochaines_etapes <- function(type_etude, vars_speciales) {
  etapes <- c()
  
  if (type_etude$confiance < 0.5) {
    etapes <- c(etapes, "Vérifier et confirmer le type d'étude détecté")
  }
  
  if (length(vars_speciales$date) == 0 && type_etude$type %in% c("cohorte", "essai_clinique")) {
    etapes <- c(etapes, "Identifier la variable temporelle (date d'inclusion, visite, etc.)")
  }
  
  if (length(vars_speciales$identifiant) == 0) {
    etapes <- c(etapes, "Vérifier s'il existe un identifiant unique par sujet")
  }
  
  etapes <- c(etapes, "Revoir le mapping des variables suggéré")
  etapes <- c(etapes, "Lancer l'analyse descriptive initiale")
  
  etapes
}

#' Évalue la qualité globale des données
evaluer_qualite <- function(df, variables) {
  # Taux de données manquantes global
  pct_na_global <- mean(sapply(variables, function(v) v$pct_na))
  
  # Variables avec trop de NA
  vars_problematiques <- sum(sapply(variables, function(v) v$pct_na > 50))
  
  # Duplications
  n_doublons <- sum(duplicated(df))
  
  list(
    score_global = round(max(0, 100 - pct_na_global - vars_problematiques * 5), 1),
    pct_donnees_manquantes = round(pct_na_global, 2),
    n_variables_problematiques = vars_problematiques,
    n_lignes_dupliquees = n_doublons,
    qualite = if (pct_na_global < 5) "excellente" 
              else if (pct_na_global < 20) "bonne"
              else if (pct_na_global < 50) "moyenne"
              else "faible"
  )
}

# =============================================================================
# MODULE SHINY UI/SERVER
# =============================================================================

#' UI du module Data Profiler
#' @param id Namespace Shiny
#' @export
mod_data_profiler_ui <- function(id) {
  ns <- shiny::NS(id)
  
  shiny::tagList(
    shiny::fluidRow(
      shiny::column(12,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("magnifying-glass-chart"), " Profil du Jeu de Données"),
          status = "primary", solidHeader = TRUE, width = 12,
          
          # Résumé exécutif
          shiny::uiOutput(ns("resume_executif")),
          
          shiny::hr(),
          
          # Détails par onglets
          bs4Dash::bs4TabCard(
            id = ns("tabs_profiler"),
            title = "Détails",
            width = 12,
            
            shiny::tabPanel(
              title = shiny::tagList(shiny::icon("table"), " Variables"),
              DT::DTOutput(ns("table_variables"))
            ),
            
            shiny::tabPanel(
              title = shiny::tagList(shiny::icon("chart-pie"), " Type d'Étude"),
              shiny::uiOutput(ns("details_type_etude"))
            ),
            
            shiny::tabPanel(
              title = shiny::tagList(shiny::icon("lightbulb"), " Suggestions"),
              shiny::uiOutput(ns("suggestions_analyses"))
            ),
            
            shiny::tabPanel(
              title = shiny::tagList(shiny::icon("shield-halved"), " Qualité"),
              shiny::uiOutput(ns("qualite_donnees"))
            )
          )
        )
      )
    )
  )
}

#' Server du module Data Profiler
#' @param id Namespace
#' @param data_r Reactive - dataframe à profiler
#' @return Reactive avec les métadonnées
#' @export
mod_data_profiler_server <- function(id, data_r) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # Profil réactif - recalculé quand les données changent
    profil_r <- shiny::reactive({
      shiny::req(data_r())
      shiny::withProgress(message = "Analyse des données...", {
        profiler_dataset(data_r())
      })
    })
    
    # Résumé exécutif
    output$resume_executif <- shiny::renderUI({
      profil <- profil_r()
      resume <- profil$resume
      
      couleur_confiance <- if (resume$confiance_detection > 0.7) "success"
                          else if (resume$confiance_detection > 0.4) "warning"
                          else "danger"
      
      shiny::fluidRow(
        shiny::column(3, bs4Dash::bs4ValueBox(
          value = scales::comma(resume$n_observations),
          subtitle = "Observations",
          icon = shiny::icon("table-list"),
          color = "info", width = 12
        )),
        shiny::column(3, bs4Dash::bs4ValueBox(
          value = resume$n_variables,
          subtitle = "Variables",
          icon = shiny::icon("columns"),
          color = "info", width = 12
        )),
        shiny::column(3, bs4Dash::bs4ValueBox(
          value = tools::toTitleCase(resume$type_donnees),
          subtitle = paste0("Type détecté (confiance: ", round(resume$confiance_detection * 100), "%)"),
          icon = shiny::icon("microscope"),
          color = couleur_confiance, width = 12
        )),
        shiny::column(3, bs4Dash::bs4ValueBox(
          value = tools::toTitleCase(resume$qualite_donnees),
          subtitle = "Qualité des données",
          icon = shiny::icon("shield-halved"),
          color = if (resume$qualite_donnees == "excellente") "success"
                 else if (resume$qualite_donnees == "bonne") "info"
                 else if (resume$qualite_donnees == "moyenne") "warning"
                 else "danger",
          width = 12
        ))
      )
    })
    
    # Tableau des variables
    output$table_variables <- DT::renderDT({
      profil <- profil_r()
      
      df_vars <- data.frame(
        Variable = names(profil$variables),
        Type = sapply(profil$variables, function(v) v$type),
        SousType = sapply(profil$variables, function(v) v$sous_type),
        Unique = sapply(profil$variables, function(v) v$n_unique),
        PctNA = sapply(profil$variables, function(v) paste0(v$pct_na, "%")),
        Utilisations = sapply(profil$variables, function(v) 
          paste(head(v$peut_etre_utilisee_comme, 3), collapse = ", ")),
        stringsAsFactors = FALSE
      )
      
      DT::datatable(
        df_vars,
        rownames = FALSE,
        options = list(pageLength = 15, scrollX = TRUE),
        class = "cell-border stripe compact"
      ) |>
        DT::formatStyle(
          "PctNA",
          backgroundColor = DT::styleInterval(
            c(5, 20, 50),
            c("#d4edda", "#fff3cd", "#f8d7da", "#721c24")
          ),
          color = DT::styleInterval(c(50), c("black", "white"))
        )
    })
    
    # Détails type d'étude
    output$details_type_etude <- shiny::renderUI({
      profil <- profil_r()
      type <- profil$type_etude
      
      shiny::tagList(
        shiny::h4("Type d'étude détecté : ", shiny::strong(tools::toTitleCase(type$type))),
        shiny::p("Confiance : ", shiny::badge(paste0(round(type$confiance * 100), "%"))),
        
        shiny::h5("Scores par type :"),
        shiny::tags$ul(
          lapply(names(type$scores_detailles), function(t) {
            score <- type$scores_detailles[[t]]
            shiny::tags$li(
              tools::toTitleCase(t), " : ",
              shiny::progressBar(
                paste0("score_", t),
                value = score * 100,
                total = 100,
                display_pct = TRUE,
                size = "xs"
              )
            )
          })
        ),
        
        shiny::hr(),
        shiny::h5("Analyses suggérées pour ce type d'étude :"),
        shiny::tags$ul(
          lapply(type$implications$analyses_suggerees, shiny::tags$li)
        ),
        
        shiny::div(
          class = "alert alert-info",
          shiny::icon("info-circle"), " ",
          type$implications$specificites
        )
      )
    })
    
    # Suggestions d'analyses
    output$suggestions_analyses <- shiny::renderUI({
      profil <- profil_r()
      sugg <- profil$suggestions
      
      shiny::tagList(
        shiny::h4("Analyses prioritaires recommandées"),
        shiny::tags$ul(
          lapply(sugg$analyses_prioritaires, function(a) 
            shiny::tags$li(shiny::strong(tools::toTitleCase(a))))
        ),
        
        shiny::hr(),
        shiny::h4("Analyses détaillées possibles"),
        lapply(names(sugg$analyses_detaillees), function(nom) {
          ana <- sugg$analyses_detaillees[[nom]]
          if (ana$possible) {
            shiny::div(
              class = "alert alert-success",
              shiny::h5(tools::toTitleCase(nom)),
              shiny::tags$ul(
                lapply(ana$methodes, shiny::tags$li)
              )
            )
          }
        }),
        
        shiny::hr(),
        shiny::h4("Prochaines étapes suggérées"),
        shiny::tags$ol(
          lapply(sugg$prochaines_etapes, shiny::tags$li)
        )
      )
    })
    
    # Qualité des données
    output$qualite_donnees <- shiny::renderUI({
      profil <- profil_r()
      qual <- profil$resume$qualite_donnees
      
      shiny::tagList(
        shiny::fluidRow(
          shiny::column(6,
            shiny::h5("Score de qualité global"),
            shiny::progressBar(
              ns("score_qualite"),
              value = profil$resume$qualite_donnees$score_global,
              total = 100,
              display_pct = TRUE,
              status = if (profil$resume$qualite_donnees$score_global > 80) "success"
                      else if (profil$resume$qualite_donnees$score_global > 50) "warning"
                      else "danger"
            )
          ),
          shiny::column(6,
            shiny::h5("Taux de données manquantes"),
            shiny::p(paste0(profil$resume$qualite_donnees$pct_donnees_manquantes, "%"))
          )
        ),
        
        shiny::hr(),
        shiny::h5("Variables avec >50% de données manquantes"),
        shiny::p(profil$resume$qualite_donnees$n_variables_problematiques, " variable(s)"),
        
        shiny::h5("Lignes dupliquées"),
        shiny::p(profil$resume$qualite_donnees$n_lignes_dupliquees, " ligne(s)")
      )
    })
    
    # Retourner les métadonnées simplifiées pour utilisation par autres modules
    metadata_r <- shiny::reactive({
      profil <- profil_r()
      list(
        noms_variables = profil$structure$colnames,
        types_variables = sapply(profil$variables, `[[`, "type"),
        variables_numeriques = profil$variables_speciales$numeriques,
        variables_categorielles = profil$variables_speciales$categorielles,
        variables_binaires = profil$variables_speciales$binaires,
        variables_date = profil$variables_speciales$date,
        variables_identifiant = profil$variables_speciales$identifiant,
        outcomes_potentiels = profil$variables_speciales$outcomes_potentiels,
        traitements_potentiels = profil$variables_speciales$traitements_potentiels,
        type_etude = profil$type_etude$type,
        qualite = profil$resume$qualite_donnees
      )
    })
    
    # Retourner les métadonnées
    return(metadata_r)
  })
}
