# =============================================================================
# R/kpi_registry.R
# REGISTRE CENTRAL DES KPI — moteur géospatial décisionnel
#
# Ajouter un nouveau KPI = ajouter une entrée ici (métadonnées + calcul).
# Aucun if/else dispersé dans l'application.
#
# Métadonnées :
#   kpi_id      : identifiant technique
#   nom_fr/nom_en : libellés (i18n)
#   unite       : unité affichée en légende
#   description : aide contextuelle
#   aggreg      : méthode d'agrégation spatiale ("sum" | "mean" | "weighted")
#   poids       : colonne de pondération (pour "weighted", ex : population)
#   direction   : "lower_is_better" | "higher_is_better"
#   palette     : couleurs par défaut (classification)
#   classification : méthode par défaut ("epi_thresholds"|"quantile"|
#                   "equal"|"jenks"|"sd"|"fixed")
#   seuils      : seuils épidémiologiques documentés (si existants)
#   requis      : colonnes nécessaires dans les données agrégées
#   format      : fonction de formatage d'affichage
# =============================================================================

.registre_kpi <- list(
  list(
    kpi_id = "cas_confirmes",
    nom_fr = "Cas confirmés", nom_en = "Confirmed cases",
    unite = "cas", description = "Nombre de cas de paludisme confirmés",
    aggreg = "sum", direction = "lower_is_better",
    palette = c("#f7f7f7", "#fee08b", "#f4a582", "#d6604d", "#b2182b"),
    classification = "quantile", seuils = NULL,
    requis = "cas_confirmes",
    format = function(x) scales::comma(round(x, 0))
  ),
  list(
    kpi_id = "cas_testes",
    nom_fr = "Cas testés", nom_en = "Number of tests",
    unite = "tests", description = "Nombre de tests pratiqués",
    aggreg = "sum", direction = "higher_is_better",
    palette = c("#f7f7f7", "#bfd3e6", "#8cbbd8", "#4393c3", "#2166ac"),
    classification = "quantile", seuils = NULL,
    requis = "cas_testes",
    format = function(x) scales::comma(round(x, 0))
  ),
  list(
    kpi_id = "deces",
    nom_fr = "Décès palustres", nom_en = "Malaria deaths",
    unite = "décès", description = "Décès attribués au paludisme",
    aggreg = "sum", direction = "lower_is_better",
    palette = c("#fddbc7", "#fc8d59", "#d73027", "#b2182b", "#67001f"),
    classification = "quantile", seuils = NULL,
    requis = "deces",
    format = function(x) scales::comma(round(x, 0))
  ),
  list(
    kpi_id = "tpr",
    nom_fr = "Taux de positivité", nom_en = "Test positivity rate",
    unite = "%", description = "Part des tests positifs (TPR)",
    aggreg = "weighted", poids = "cas_testes", direction = "lower_is_better",
    palette = c("#1a9850", "#a6d96a", "#ffffbf", "#f46d43", "#d73027"),
    classification = "epi_thresholds",
    seuils = list(breaks = c(0, 5, 20, 35, 100),
                  labels = c("faible < 5 %", "5–20 %", "20–35 %", "> 35 %")),
    requis = c("cas_confirmes", "cas_testes"),
    format = function(x) paste0(round(100 * x, 1), " %")
  ),
  list(
    kpi_id = "incidence_pour_1000",
    nom_fr = "Incidence pour 1 000", nom_en = "Incidence per 1,000",
    unite = "cas / 1 000 hab.",
    description = "Incidence annuelle pour 1 000 habitants",
    aggreg = "ratio", facteur = 1000, direction = "lower_is_better",
    palette = c("#f7fcf5", "#c7e9c0", "#74c476", "#31a354", "#00441b"),
    classification = "epi_thresholds",
    seuils = list(breaks = c(0, 5, 20, 50, Inf),
                  labels = c("< 5", "5–20", "20–50", "> 50")),
    requis = c("cas_confirmes", "population_totale"),
    format = function(x) scales::comma(round(x, 1))
  ),
  list(
    kpi_id = "letalite",
    nom_fr = "Létalité (CFR)", nom_en = "Case fatality rate",
    unite = "%", description = "Décès / cas confirmés",
    aggreg = "weighted", poids = "cas_confirmes", direction = "lower_is_better",
    palette = c("#1a9850", "#fee08b", "#f46d43", "#d73027", "#a50026"),
    classification = "epi_thresholds",
    seuils = list(breaks = c(0, 1, 3, 5, 100),
                  labels = c("< 1 %", "1–3 %", "3–5 %", "> 5 %")),
    requis = c("deces", "cas_confirmes"),
    format = function(x) paste0(round(100 * x, 2), " %")
  )
)

#' Liste des KPI disponibles pour un jeu de données
#'
#' @param noms_colonnes Noms de colonnes disponibles
#' @return Liste nommée : nom affiché → kpi_id (triés)
#' @export
kpis_disponibles <- function(noms_colonnes) {
  dispo <- Filter(function(k) {
    req <- k$requis
    if (is.character(req)) all(req %in% noms_colonnes) else FALSE
  }, .registre_kpi)
  setNames(vapply(dispo, function(k) k$kpi_id, character(1)),
           vapply(dispo, function(k) k$nom_fr, character(1)))
}

#' Retourne les métadonnées d'un KPI
#' @export
kpi_meta <- function(kpi_id) {
  k <- Filter(function(x) identical(x$kpi_id, kpi_id), .registre_kpi)
  if (length(k)) k[[1]] else NULL
}

#' Nom du KPI selon la langue
#' @export
kpi_nom <- function(kpi_id, lang = "fr") {
  k <- kpi_meta(kpi_id)
  if (is.null(k)) return(kpi_id)
  if (identical(lang, "en")) k$nom_en else k$nom_fr
}

#' Calcule un KPI sur un agrégat (une ligne par unité géographique)
#'
#' @param agregat data.frame avec les colonnes de numérateurs/dénominateurs
#' @param kpi_id Identifiant du KPI
#' @return Vecteur numérique (NA si non calculable)
#' @export
calculer_kpi <- function(agregat, kpi_id) {
  k <- kpi_meta(kpi_id)
  if (is.null(k)) return(rep(NA_real_, nrow(agregat)))
  req_ok <- if (is.character(k$requis)) all(k$requis %in% names(agregat)) else FALSE
  if (!req_ok) return(rep(NA_real_, nrow(agregat)))
  if (k$aggreg == "sum") {
    as.numeric(agregat[[k$requis[1]]])
  } else {
    # ratio : numérateur / dénominateur (sommes) × facteur — TPR, CFR, incidence
    num <- k$requis[1]
    den <- k$requis[2]
    d <- agregat[[den]]
    facteur <- k$facteur %||% 1
    ifelse(is.na(d) | d <= 0, NA_real_,
           facteur * as.numeric(agregat[[num]]) / as.numeric(d))
  }
}
