# =============================================================================
# R/dashboard_fns.R
# FONCTIONS PARTAGÉES DU DASHBOARD EXPERT
# Helpers de résolution de colonnes, calculs épidémiologiques, palette OMS,
# cartes KPI, sections vides et formats numériques.
# =============================================================================

# ── Palette OMS (cohérente sur toutes les sous-vues) ──────────────────────
PAL_POS <- "#1C9950"   # positif / bon
PAL_NEG <- "#c0392b"   # alerte / défavorable
PAL_WARN <- "#e67e22"  # attention
PAL_INFO <- "#2471a3"  # neutre / information
PAL_DARK <- "#173340"  # texte / accent sombre
PAL_GREY <- "#607983"  # secondaire

# ── Résolution robuste de colonnes ────────────────────────────────────────
#' Trouve la première colonne existante parmi les candidats (exact puis flou)
#' @noRd
dash_col <- function(d, candidates) {
  for (cc in candidates) if (cc %in% names(d)) return(cc)
  for (cc in candidates) {
    hit <- names(d)[grepl(cc, names(d), ignore.case = TRUE)]
    if (length(hit)) return(hit[1])
  }
  NULL
}

#' Vecteur booléen « positif » depuis une colonne de test texte
#' @noRd
dash_positif <- function(v) {
  if (is.null(v)) return(logical(0))
  v <- as.character(v)
  !is.na(v) & (v %in% c("Positif", "POSITIF", "pos", "P") |
                 grepl("^positif", tolower(v)))
}

#' Vecteur booléen « cas positif » unifié pour un jeu de données dashboard
#'
#' Source unique de vérité (remplace les recopies par onglet) : colonne de cas
#' numérique (== 1) si présente, sinon colonne texte via `dash_positif()`,
#' sinon combinaison TDR / goutte épaisse textuelle.
#' @noRd
dash_est_positif <- function(d, col_cas = NULL) {
  if (is.null(d) || nrow(d) == 0) return(logical(0))
  col <- col_cas %||% dash_col(d, c("cas_positif", "tdr_positif", "test_tdr",
                                    "resultat_tdr", "test_positif", "tdr"))
  if (!is.null(col)) {
    v <- d[[col]]
    if (is.numeric(v)) return(!is.na(v) & v == 1)
    vc <- suppressWarnings(as.numeric(v))
    if (!all(is.na(vc))) return(!is.na(vc) & vc == 1)
    return(dash_positif(v))
  }
  ct <- dash_col(d, c("test_TDR", "tdr"))
  cg <- dash_col(d, c("goutte_epaisse"))
  r <- rep(FALSE, nrow(d))
  if (!is.null(ct)) r <- r | dash_positif(d[[ct]])
  if (!is.null(cg)) r <- r | dash_positif(d[[cg]])
  r
}

#' Libellés canoniques des tranches d'âge du filtre dashboard
#' @noRd
TRANCHE_AGE_LABELS <- c(
  "0-11m" = "0–11 mois", "12-23m" = "12–23 mois", "24-59m" = "24–59 mois",
  "5-14" = "5–14 ans", "15-24" = "15–24 ans", "25-49" = "25–49 ans",
  "50+" = "50+ ans"
)

#' Vecteur booléen « oui » depuis une colonne Oui/Non
#' @noRd
dash_oui <- function(v) {
  if (is.null(v)) return(logical(0))
  v <- as.character(v)
  !is.na(v) & tolower(v) %in% c("oui", "yes", "true", "1", "o")
}

#' Détecte les décès dans une colonne texte (evolution_clinique, statut...)
#' @noRd
dash_deces <- function(v) {
  if (is.null(v)) return(logical(0))
  v <- as.character(v)
  !is.na(v) & grepl("d[ée]c[èe]s|d[ée]c[ée]d|death", v, ignore.case = TRUE)
}

#' Classes d'âge OMS mutuellement exclusives (0-11m, 12-23m, 24-59m, 5-14, 15-24, 25-49, 50+)
#' @noRd
dash_classe_age <- function(age_ans) {
  a <- suppressWarnings(as.numeric(age_ans))
  cut(a,
      breaks = c(-Inf, 0.92, 1.92, 4.92, 14.99, 24.99, 49.99, Inf),
      labels = c("0–11 mois", "12–23 mois", "24–59 mois",
                 "5–14 ans", "15–24 ans", "25–49 ans", "50+ ans"),
      right = TRUE)
}

#' Seuil d'anémie OMS selon le sexe et la grossesse (g/dL)
#' @noRd
dash_seuil_anemie <- function(sexe, grossesse) {
  seuil <- rep(13, length(sexe))
  s <- tolower(as.character(sexe %||% rep(NA, length(sexe))))
  g <- tolower(as.character(grossesse %||% rep(NA, length(sexe))))
  seuil[s == "m"] <- 13
  seuil[s == "f" & g == "oui"] <- 11
  seuil[s == "f" & g != "oui"] <- 12
  seuil
}

# ── Cartes KPI (HTML bs4, sans valueBox pour un rendu maîtrisé) ──────────
#' Carte KPI moderne : valeur, intitulé, icône, info complémentaire,
#' comparaison avec la période précédente (si disponible)
#' @noRd
dash_kpi_card <- function(valeur, intitule, icone, couleur,
                          complement = NULL, comparaison = NULL,
                          definition = NULL) {
  tooltip <- NULL
  if (!is.null(definition)) {
    tooltip <- shiny::tags$span(
      class = "dsk-tip", shiny::icon("circle-info"),
      shiny::tags$span(class = "dsk-tip-text", definition)
    )
  }
  comp_html <- NULL
  if (!is.null(comparaison) && !is.na(comparaison) && !identical(comparaison, "—")) {
    cls <- if (grepl("^\\+", comparaison)) "dsk-comp-up" else "dsk-comp-down"
    comp_html <- shiny::tags$div(class = paste0("dsk-comparaison ", cls), comparaison)
  }
  shiny::div(
    class = sprintf("dsk-kpi dsk-kpi-%s", couleur),
    shiny::div(class = "dsk-kpi-icon", shiny::icon(icone)),
    shiny::div(class = "dsk-kpi-body",
      shiny::div(class = "dsk-kpi-value",
        shiny::HTML(echapper_html(valeur)),
        if (!is.null(definition)) tooltip
      ),
      shiny::div(class = "dsk-kpi-label", intitule),
      if (!is.null(complement)) shiny::div(class = "dsk-kpi-sub", complement),
      comp_html
    )
  )
}

#' Graphique vide élégant (données absentes / filtres sans résultat)
#' @noRd
dash_vide <- function(message = "Aucune donnée pour les filtres sélectionnés") {
  shiny::div(
    class = "dsk-vide",
    shiny::icon("chart-simple", style = "font-size:34px;color:#b0bec5;"),
    shiny::p(message, style = "color:#78909c;margin:8px 0 0;")
  )
}

#' Formats numériques
#' @noRd
dash_fmt <- function(x, digits = 0) {
  if (is.null(x) || length(x) == 0 || is.na(x)) return("—")
  formatC(round(as.numeric(x), digits), format = "f", big.mark = " ",
          digits = digits)
}

# ── Résolution des fonctions de transformation bslib ──────────────────────
# shiny::tabsetPanel (shiny >= 1.8, basé bslib) insère des FONCTIONS dans les
# enfants des tags (transformations différées selon le thème). Dans un
# renderUI, la sérialisation Shiny ne les résout pas toujours, ce qui
# provoque « cannot coerce type 'closure' to character » et un output figé.
# Ce résolveur appelle ces fonctions avec le tag parent et remplace le
# résultat dans l'arbre.
#' @noRd
dash_resoudre_transforms <- function(x) {
  if (inherits(x, "shiny.tag.list") || (is.list(x) && !inherits(x, "shiny.tag"))) {
    res <- lapply(x, dash_resoudre_transforms)
    attrs <- attributes(x)
    for (nm in setdiff(names(attrs), "names")) attr(res, nm) <- attrs[[nm]]
    return(res)
  }
  if (inherits(x, "shiny.tag")) {
    if (length(x$children) > 0) {
      enfants <- lapply(x$children, function(ch) {
        if (is.function(ch)) {
          tryCatch(ch(x), error = function(e) NULL)
        } else dash_resoudre_transforms(ch)
      })
      enfants <- Filter(function(e) !is.null(e), enfants)
      x$children <- enfants
    }
    return(x)
  }
  x
}
