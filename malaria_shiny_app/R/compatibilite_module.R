# =============================================================================
# R/compatibilite_module.R
# Rapport de compatibilité à l'import : quelles fonctionnalités de
# l'application un dataset activera, et ce qui manque.
#
# Entrée : un data frame HARMONISÉ (harmoniser_colonnes()).
# Sortie : liste structurée + UI (bulles vertes/orange/rouges).
# =============================================================================

# Groupes fonctionnels : modules concernés + colonnes requises (toutes
# nécessaires pour le groupe ; elles peuvent venir du dataset ou de la
# génération automatique — c'est évalué plus finement ci-dessous).
.Groupes_compatibilite <- list(
  list(
    id = "qualite", label = "Qualité des données",
    modules = "Import, Qualité, Audit",
    requis = character(0),
    partiel = character(0)
  ),
  list(
    id = "descriptif", label = "Analyses descriptives",
    modules = "Dashboard, Statistiques, Tests statistiques",
    requis = c("date"),
    partiel = c("≥ 1 variable numérique")
  ),
  list(
    id = "tendances", label = "Séries temporelles",
    modules = "Tendances, Forecast, Épidémiologie (Rt, CUSUM, Farrington)",
    requis = c("date", "cas_confirmes"),
    partiel = c("cas_testes (pour le TPR)", "deces (letalité)")
  ),
  list(
    id = "cartographie", label = "Cartographie",
    modules = "Carte interactive, Carte statique, Hotspots",
    requis = c("latitude", "longitude"),
    partiel = c("ou district_nom (géocodage via la base de référence)")
  ),
  list(
    id = "survie", label = "Analyse de survie / Cox",
    modules = "Survie, Cox",
    requis = c("date_inclusion", "date_visite_2", "evolution_clinique"),
    partiel = c("delai_suivi_jours", "age", "sexe")
  ),
  list(
    id = "tes", label = "Essai thérapeutique (TES)",
    modules = "TES, KPIs avancés",
    requis = c("subject_id", "bras_etude", "date_visite_1"),
    partiel = c("date_visite_2", "evolution_clinique", "delai_suivi_jours")
  ),
  list(
    id = "cas_temoin", label = "Cas-témoins",
    modules = "Cas-Témoins (OR, régression logistique, ROC)",
    requis = c("cas_positif"),
    partiel = c("≥ 1 variable d'exposition (ex : utilisation_MII)")
  ),
  list(
    id = "ml", label = "Machine learning",
    modules = "Prédictions, ML Dynamique, Risque, Anomalies",
    requis = c("date", "≥ 2 variables numériques"),
    partiel = c("cas_confirmes (variable cible conseillée)")
  ),
  list(
    id = "climat", label = "Climat & interventions",
    modules = "Climat, Simulation",
    requis = c("district_id"),
    partiel = c("données climatiques (table dédiée)"),
    note = "La table donnees_climat est alimentée séparément."
  )
)

#' Évalue la compatibilité d'un dataset harmonisé avec les modules
#'
#' @param df Data frame harmonisé (harmoniser_colonnes)
#' @return Liste : par groupe, statut "ok" / "partiel" / "ko",
#'   colonnes présentes, manquantes ; type de données détecté.
#' @export
evaluer_compatibilite <- function(df) {
  if (is.null(df) || nrow(df) == 0) {
    return(list(type = "inconnu", groupes = list(), n_lignes = 0))
  }

  type <- tryCatch(detecter_niveau_donnees(df), error = function(e) "inconnu")
  nms  <- names(df)
  n_num <- sum(sapply(df, is.numeric))

  groupes <- lapply(.Groupes_compatibilite, function(g) {
    # Résolution fine des "requis" : certains critères sont des expressions
    if (length(g$requis) == 0) {
      statut <- "ok"; manquants <- character(0)
    } else {
      manquants <- c()
      for (r in g$requis) {
        if (r == "≥ 1 variable numérique") {
          if (n_num < 1) manquants <- c(manquants, r)
        } else if (r == "≥ 2 variables numériques") {
          if (n_num < 2) manquants <- c(manquants, r)
        } else if (grepl("^ou ", r)) {
          # critère alternatif géré dans "partiel" — ignoré ici
        } else if (!r %in% nms) {
          # tolérances connues
          if (r == "date" && any(c("date_inclusion", "date_visite_1") %in% nms)) next
          manquants <- c(manquants, r)
        }
      }
      statut <- if (length(manquants) == 0) "ok" else
        if (length(manquants) < length(g$requis)) "partiel" else "ko"
    }
    list(id = g$id, label = g$label, modules = g$modules,
         statut = statut, manquants = manquants, note = g$note %||% NULL)
  })

  list(type = type, groupes = groupes, n_lignes = nrow(df),
       n_colonnes = ncol(df), n_numeriques = n_num)
}

#' Génère l'UI du rapport de compatibilité (à embedre dans renderUI)
#'
#' @param eval Résultat de evaluer_compatibilite()
#' @return shiny.tag.list
#' @export
ui_rapport_compatibilite <- function(eval) {
  if (is.null(eval) || eval$n_lignes == 0 || length(eval$groupes) == 0) {
    return(shiny::tagList(
      shiny::p(shiny::icon("info-circle"),
               "Chargez un fichier pour afficher le rapport de compatibilité.")
    ))
  }

  badge <- function(statut) switch(statut,
    "ok"      = shiny::span(class = "badge bg-success", "Compatible"),
    "partiel" = shiny::span(class = "badge bg-warning", "Partiel"),
    shiny::span(class = "badge bg-danger", "Non disponible")
  )

  type_label <- switch(eval$type,
    "individuel" = "données individuelles (essai / enquête)",
    "agrege"     = "données agrégées (routine / DHIS2)",
    "type non détecté"
  )

  items <- lapply(eval$groupes, function(g) {
    manq <- if (length(g$manquants) > 0) {
      shiny::tags$div(
        style = "font-size:12px; color:#7a5416; margin-top:4px;",
        shiny::icon("triangle-exclamation"), " Colonnes attendues : ",
        paste(g$manquants, collapse = ", "),
        " — utilisez le mapping manuel ou les alias reconnus."
      )
    } else NULL
    note <- if (!is.null(g$note)) {
      shiny::tags$div(style = "font-size:11px; color:#7f8c8d;", g$note)
    } else NULL
    shiny::tags$li(
      style = "margin-bottom:10px;",
      badge(g$statut), " ", shiny::strong(g$label),
      shiny::br(),
      shiny::tags$small(style = "color:#607983;", g$modules),
      manq, note
    )
  })

  shiny::tagList(
    shiny::div(
      class = "alert alert-info",
      style = "margin-bottom:12px;",
      shiny::icon("clipboard-check"),
      " Dataset de ", scales::comma(eval$n_lignes), " lignes, ",
      eval$n_colonnes, " colonnes (", eval$n_numeriques, " numériques) — ",
      "détecté : ", type_label, "."
    ),
    shiny::tags$ul(style = "list-style:none; padding-left:4px;", items),
    shiny::p(
      style = "font-size:12px; color:#7f8c8d;",
      shiny::icon("lightbulb"),
      " Les alias FR/EN/DHIS2 courants sont reconnus automatiquement ",
      "(ex : CAS_POSITIFS → cas_confirmes). Les colonnes manquantes peuvent ",
      "être associées dans l'onglet Mapping manuel."
    )
  )
}
