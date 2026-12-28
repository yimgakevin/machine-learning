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
#'
#' Une valeur absente ou vide reste NA (jamais comptée comme négative).
#' @noRd
dash_positif <- function(v) {
  if (is.null(v)) return(logical(0))
  v <- as.character(v)
  s <- tolower(trimws(v))
  res <- rep(NA, length(v))
  renseigne <- !is.na(v) & nzchar(s)
  res[renseigne] <- v[renseigne] %in% c("Positif", "POSITIF", "pos", "P") |
    grepl("^positif", s[renseigne])
  res
}

#' Vecteur booléen « positif » NA-safe depuis une colonne de statut/test
#' @noRd
.dash_pos_vect <- function(x) {
  if (is.null(x)) return(logical(0))
  if (is.logical(x)) return(x)
  if (is.numeric(x)) return(ifelse(is.na(x), NA, x == 1))
  s <- tolower(trimws(as.character(x)))
  vc <- suppressWarnings(as.numeric(s))
  if (length(vc) > 0 && !all(is.na(vc)) &&
      all(vc[!is.na(vc)] %in% c(0, 1))) {
    return(ifelse(is.na(vc), NA, vc == 1))
  }
  res <- rep(NA, length(s))
  ok <- !is.na(s) & nzchar(s)
  res[ok] <- s[ok] %in% c("oui", "yes", "true", "o", "positif", "positive",
                          "pos", "p") |
    grepl("^positif", s[ok])
  res
}

#' Vecteur booléen « cas positif » unifié pour un jeu de données dashboard
#'
#' Source unique de vérité (remplace les recopies par onglet) : colonne de cas
#' numérique (== 1) si présente, sinon union des résultats texte TDR / goutte
#' épaisse. Une ligne sans aucun test renseigné reste NA ; elle n'est jamais
#' assimilée à un cas négatif.
#' @noRd
dash_est_positif <- function(d, col_cas = NULL) {
  if (is.null(d) || nrow(d) == 0) return(logical(0))
  n <- nrow(d)
  col <- col_cas
  if (is.null(col)) {
    col <- dash_col(d, c("cas_positif", "tdr_positif", "test_positif"))
  }
  if (!is.null(col) && col %in% names(d)) {
    return(.dash_pos_vect(d[[col]]))
  }
  ct <- dash_col(d, c("test_TDR", "tdr"))
  cg <- dash_col(d, c("goutte_epaisse"))
  if (is.null(ct) && is.null(cg)) return(rep(NA, n))
  p_tdr <- if (!is.null(ct)) .dash_pos_vect(d[[ct]]) else rep(NA, n)
  p_ge  <- if (!is.null(cg)) .dash_pos_vect(d[[cg]]) else rep(NA, n)
  res <- rep(NA, n)
  res[(!is.na(p_tdr) & p_tdr) | (!is.na(p_ge) & p_ge)] <- TRUE
  res[is.na(res) & (!is.na(p_tdr) | !is.na(p_ge))] <- FALSE
  res
}

#' Vecteur booléen « test réalisé » (au moins un résultat TDR / goutte épaisse)
#'
#' NA si aucune colonne de test n'est disponible : jamais TRUE ni FALSE inventé.
#' @noRd
dash_est_teste <- function(d) {
  if (is.null(d) || nrow(d) == 0) return(logical(0))
  n <- nrow(d)
  ct <- dash_col(d, c("test_TDR", "tdr"))
  cg <- dash_col(d, c("goutte_epaisse"))
  if (is.null(ct) && is.null(cg)) return(rep(NA, n))
  t1 <- if (!is.null(ct)) {
    x <- as.character(d[[ct]]); !is.na(x) & nzchar(trimws(x))
  } else rep(FALSE, n)
  t2 <- if (!is.null(cg)) {
    x <- as.character(d[[cg]]); !is.na(x) & nzchar(trimws(x))
  } else rep(FALSE, n)
  t1 | t2
}

#' Somme NA-safe : NA_integer_ si le vecteur est absent ou entièrement vide
#' @noRd
dash_somme <- function(x) {
  if (is.null(x)) return(NA_integer_)
  v <- suppressWarnings(as.numeric(x))
  if (length(v) == 0 || all(is.na(v))) return(NA_integer_)
  as.integer(sum(v, na.rm = TRUE))
}

#' Nombre de valeurs renseignées : NA_integer_ si colonne absente ou vide
#' @noRd
dash_n_renseigne <- function(x) {
  if (is.null(x)) return(NA_integer_)
  s <- as.character(x)
  ok <- !is.na(s) & nzchar(trimws(s))
  if (!any(ok)) return(NA_integer_)
  as.integer(sum(ok))
}

#' Moyenne / médiane NA-safe : NA_real_ si absent ou entièrement vide
#' @noRd
dash_moyenne <- function(x) {
  if (is.null(x)) return(NA_real_)
  v <- suppressWarnings(as.numeric(x))
  if (length(v) == 0 || all(is.na(v))) return(NA_real_)
  mean(v, na.rm = TRUE)
}

#' @noRd
dash_mediane <- function(x) {
  if (is.null(x)) return(NA_real_)
  v <- suppressWarnings(as.numeric(x))
  if (length(v) == 0 || all(is.na(v))) return(NA_real_)
  stats::median(v, na.rm = TRUE)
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
  s <- tolower(trimws(v))
  res <- rep(NA, length(v))
  renseigne <- !is.na(v) & nzchar(s)
  res[renseigne] <- s[renseigne] %in% c("oui", "yes", "true", "1", "o")
  res
}

#' Détecte les décès dans une colonne texte (evolution_clinique, statut...)
#' @noRd
dash_deces <- function(v) {
  if (is.null(v)) return(logical(0))
  v <- as.character(v)
  s <- trimws(v)
  res <- rep(NA, length(v))
  renseigne <- !is.na(v) & nzchar(s)
  res[renseigne] <- grepl("d[ée]c[èe]s|d[ée]c[ée]d|death",
                          s[renseigne], ignore.case = TRUE)
  res
}

#' Compte des valeurs égales à `val` : NA_integer_ si absent ou tout NA
#' @noRd
dash_compte_bin <- function(x, val = 1) {
  if (is.null(x)) return(NA_integer_)
  v <- suppressWarnings(as.numeric(x))
  if (length(v) == 0 || all(is.na(v))) return(NA_integer_)
  as.integer(sum(!is.na(v) & v == val))
}

#' Classe d'âge OMS mutuellement exclusives (0-11m, 12-23m, 24-59m, 5-14, 15-24, 25-49, 50+)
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
dash_seuil_anemie <- function(sexe, grossesse, n = NULL) {
  n <- n %||% if (is.null(sexe)) 0L else length(sexe)
  if (length(sexe) == 0) sexe <- rep(NA_character_, n)
  if (length(grossesse) == 0) grossesse <- rep(NA_character_, n)
  seuil <- rep(13, length(sexe))
  s <- tolower(as.character(sexe))
  g <- tolower(as.character(grossesse))
  s[is.na(s)] <- ""
  g[is.na(g)] <- ""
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

#' Graphique plotly vide (message explicite) pour les sorties renderPlotly
#' @noRd
dash_vide_plotly <- function(message = "Aucune donnée pour les filtres sélectionnés") {
  plotly::plot_ly() |>
    plotly::layout(
      xaxis = list(visible = FALSE),
      yaxis = list(visible = FALSE),
      annotations = list(list(
        x = 0.5, y = 0.5, xref = "paper", yref = "paper",
        text = message, showarrow = FALSE,
        font = list(size = 13, color = "#6c757d")
      ))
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
