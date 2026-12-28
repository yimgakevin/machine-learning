# =============================================================================
# R/mod_indicateurs_oms.R
# Module Indicateurs OMS — Rapport Mondial sur le Paludisme (WMR)
# 38 indicateurs core · Tableau de bord GTS 2030 · Benchmark pays
# Malaria AI Decision System
# =============================================================================

# ---------------------------------------------------------------------------
# Helpers NA-safe : colonne absente ou entièrement vide => NA (jamais 0)
# ---------------------------------------------------------------------------

.oms_somme <- function(x) {
  if (is.null(x) || length(x) == 0) return(NA_real_)
  x <- suppressWarnings(as.numeric(x))
  if (all(is.na(x))) return(NA_real_)
  sum(x, na.rm = TRUE)
}

.oms_moyenne <- function(x) {
  if (is.null(x) || length(x) == 0) return(NA_real_)
  x <- suppressWarnings(as.numeric(x))
  if (all(is.na(x))) return(NA_real_)
  mean(x, na.rm = TRUE)
}

# ---------------------------------------------------------------------------
# RÉFÉRENTIEL DES INDICATEURS OMS WMR 2023
# ---------------------------------------------------------------------------

INDICATEURS_OMS <- list(
  # ── A. Transmission / Incidence ──────────────────────────────────────────
  list(id = "A1",  domaine = "Transmission",
       nom = "Incidence paludisme (pour 1 000 habitants à risque)",
       cible_2025 = "≥ 40% réduction vs 2015",
       cible_2030 = "≥ 90% réduction vs 2015",
       calc = function(d, pop) {
         if (is.na(pop) || pop <= 0) return(NA_real_)
         cas <- .oms_somme(d$cas_confirmes)
         if (is.na(cas)) return(NA_real_)
         cas / pop * 1000
       }),

  list(id = "A2",  domaine = "Transmission",
       nom = "Taux de positivité des tests (TPR) — Global",
       cible_2025 = "< 15%", cible_2030 = "< 5%",
       calc = function(d, pop) {
         m <- .oms_moyenne(d$tpr)
         if (is.na(m)) return(NA_real_)
         m * 100
       }),

  list(id = "A3",  domaine = "Transmission",
       nom = "TPR enfants < 5 ans",
       cible_2025 = "< 15%", cible_2030 = "< 5%",
       calc = function(d, pop) {
         if (!"age_groupe" %in% names(d)) return(NA_real_)
         dc <- d |> dplyr::filter(age_groupe == "0-4")
         if (nrow(dc) == 0) return(NA_real_)
         m <- .oms_moyenne(dc$tpr)
         if (is.na(m)) return(NA_real_)
         m * 100
       }),

  list(id = "A4",  domaine = "Transmission",
       nom = "Taux d'incidence chez l'enfant < 5 ans (/1 000)",
       cible_2025 = "≥ 40% réduction", cible_2030 = "≥ 90% réduction",
       calc = function(d, pop) {
         if (!"age_groupe" %in% names(d)) return(NA_real_)
         dc <- d |> dplyr::filter(age_groupe == "0-4")
         if (nrow(dc) == 0 || is.na(pop) || pop <= 0) return(NA_real_)
         cas <- .oms_somme(dc$cas_confirmes)
         if (is.na(cas)) return(NA_real_)
         cas / (pop * 0.18) * 1000
       }),

  # ── B. Mortalité ─────────────────────────────────────────────────────────
  list(id = "B1",  domaine = "Mortalité",
       nom = "Mortalité paludisme (pour 100 000 habitants)",
       cible_2025 = "≥ 40% réduction", cible_2030 = "≥ 90% réduction",
       calc = function(d, pop) {
         if (is.na(pop) || pop <= 0) return(NA_real_)
         dec <- .oms_somme(d$deces)
         if (is.na(dec)) return(NA_real_)
         dec / pop * 100000
       }),

  list(id = "B2",  domaine = "Mortalité",
       nom = "Létalité (CFR) — tous cas",
       cible_2025 = "< 0.5%", cible_2030 = "< 0.3%",
       calc = function(d, pop) {
         cas <- .oms_somme(d$cas_confirmes)
         dec <- .oms_somme(d$deces)
         if (is.na(cas) || is.na(dec) || cas == 0) return(NA_real_)
         dec / cas * 100
       }),

  list(id = "B3",  domaine = "Mortalité",
       nom = "Mortalité enfant < 5 ans (/100 000)",
       cible_2025 = "≥ 40% réduction", cible_2030 = "≥ 90% réduction",
       calc = function(d, pop) {
         if (!"age_groupe" %in% names(d)) return(NA_real_)
         dc <- d |> dplyr::filter(age_groupe == "0-4")
         if (nrow(dc) == 0 || is.na(pop) || pop <= 0) return(NA_real_)
         dec <- .oms_somme(dc$deces)
         if (is.na(dec)) return(NA_real_)
         dec / (pop * 0.18) * 100000
       }),

  list(id = "B4",  domaine = "Mortalité",
       nom = "Décès chez la femme enceinte",
       cible_2025 = "≥ 40% réduction", cible_2030 = "≥ 90% réduction",
       calc = function(d, pop) NA_real_),  # Nécessite données démographiques

  # ── C. Prévention ────────────────────────────────────────────────────────
  list(id = "C1",  domaine = "Prévention",
       nom = "Taux d'utilisation des MII / MILD",
       cible_2025 = "≥ 80%", cible_2030 = "≥ 90%",
       calc = function(d, pop) NA_real_),  # Nécessite données enquête

  list(id = "C2",  domaine = "Prévention",
       nom = "Couverture CPS (chimioprévention saisonnière paludisme)",
       cible_2025 = "≥ 80%", cible_2030 = "≥ 90%",
       calc = function(d, pop) NA_real_),

  list(id = "C3",  domaine = "Prévention",
       nom = "Couverture TPI (traitement préventif intermittent)",
       cible_2025 = "≥ 80%", cible_2030 = "≥ 90%",
       calc = function(d, pop) NA_real_),

  list(id = "C4",  domaine = "Prévention",
       nom = "Couverture aspersion intradomiciliaire (IRS)",
       cible_2025 = "Variable", cible_2030 = "Variable",
       calc = function(d, pop) NA_real_),

  # ── D. Diagnostic & Traitement ───────────────────────────────────────────
  list(id = "D1",  domaine = "Diagnostic",
       nom = "% cas testés avant traitement",
       cible_2025 = "≥ 90%", cible_2030 = "≥ 95%",
       calc = function(d, pop) {
         cas_tr <- .oms_somme(d$cas_testes)
         cas_c  <- .oms_somme(d$cas_confirmes)
         if (is.na(cas_tr) || is.na(cas_c) || cas_c == 0) return(NA_real_)
         min(cas_tr / cas_c * 100, 100)
       }),

  list(id = "D2",  domaine = "Diagnostic",
       nom = "Proportion cas microscopie vs TDR",
       cible_2025 = "Dispo.", cible_2030 = "Dispo.",
       calc = function(d, pop) NA_real_),

  list(id = "D3",  domaine = "Traitement",
       nom = "% cas confirmés traités à l'ACT",
       cible_2025 = "≥ 90%", cible_2030 = "≥ 95%",
       calc = function(d, pop) NA_real_),

  list(id = "D4",  domaine = "Traitement",
       nom = "Délai médian diagnostic–traitement (heures)",
       cible_2025 = "< 24h", cible_2030 = "< 12h",
       calc = function(d, pop) NA_real_),

  # ── E. Surveillance & Systèmes ───────────────────────────────────────────
  list(id = "E1",  domaine = "Surveillance",
       nom = "Complétude des rapports (% FOSA ayant déclaré)",
       cible_2025 = "≥ 80%", cible_2030 = "≥ 90%",
       calc = function(d, pop) {
         if (!"district_id" %in% names(d)) return(NA_real_)
         n_dist <- dplyr::n_distinct(d$district_id[!is.na(d$district_id)])
         if (n_dist == 0) return(NA_real_)
         ct <- if ("cas_testes" %in% names(d))
           suppressWarnings(as.numeric(d$cas_testes)) else rep(NA_real_, nrow(d))
         cc <- if ("cas_confirmes" %in% names(d))
           suppressWarnings(as.numeric(d$cas_confirmes)) else rep(NA_real_, nrow(d))
         if (all(is.na(ct)) && all(is.na(cc))) return(NA_real_)
         positif <- (!is.na(ct) & ct > 0) | (!is.na(cc) & cc > 0)
         n_rep <- dplyr::n_distinct(d$district_id[positif & !is.na(d$district_id)])
         n_rep / n_dist * 100
       }),

  list(id = "E2",  domaine = "Surveillance",
       nom = "Ponctualité des rapports (% dans les délais)",
       cible_2025 = "≥ 80%", cible_2030 = "≥ 90%",
       calc = function(d, pop) NA_real_),

  list(id = "E3",  domaine = "Surveillance",
       nom = "% districts avec données complètes (12 mois)",
       cible_2025 = "≥ 80%", cible_2030 = "≥ 90%",
       calc = function(d, pop) {
         d_count <- d |>
           dplyr::mutate(mois = format(date, "%Y-%m")) |>
           dplyr::group_by(district_id) |>
           dplyr::summarise(n_mois = dplyr::n_distinct(mois), .groups = "drop")
         if (nrow(d_count) == 0) return(NA_real_)
         mean(d_count$n_mois >= 12) * 100
       }),

  # ── F. Équité ────────────────────────────────────────────────────────────
  list(id = "F1",  domaine = "Équité",
       nom = "Ratio d'incidence rural vs urbain",
       cible_2025 = "< 2", cible_2030 = "< 1.5",
       calc = function(d, pop) NA_real_),

  list(id = "F2",  domaine = "Équité",
       nom = "Ratio d'incidence quintile le plus pauvre / plus riche",
       cible_2025 = "< 3", cible_2030 = "< 2",
       calc = function(d, pop) NA_real_),

  # ── G. Impact programmatique ─────────────────────────────────────────────
  list(id = "G1",  domaine = "Impact",
       nom = "Nombre absolu de cas confirmés",
       cible_2025 = "Réduction", cible_2030 = "Élimination progressive",
       calc = function(d, pop)
         .oms_somme(d$cas_confirmes)),

  list(id = "G2",  domaine = "Impact",
       nom = "Nombre absolu de décès",
       cible_2025 = "Réduction", cible_2030 = "< 10 / 100 000",
       calc = function(d, pop)
         .oms_somme(d$deces)),

  list(id = "G3",  domaine = "Impact",
       nom = "Taux d'hospitalisation pour paludisme (/1 000)",
       cible_2025 = "Réduction", cible_2030 = "Réduction",
       calc = function(d, pop) {
         if (is.na(pop) || pop <= 0) return(NA_real_)
         hop <- .oms_somme(d$cas_hospitalises)
         if (is.na(hop)) return(NA_real_)
         hop / pop * 1000
       }),

  list(id = "G4",  domaine = "Impact",
       nom = "Tendance annuelle de l'incidence (%)",
       cible_2025 = "Négatif", cible_2030 = "Négatif",
       calc = function(d, pop) {
         if (!"cas_confirmes" %in% names(d)) return(NA_real_)
         d_ann <- d |>
           dplyr::mutate(annee = lubridate::year(date)) |>
           dplyr::group_by(annee) |>
           dplyr::summarise(cas = .oms_somme(cas_confirmes), .groups = "drop") |>
           dplyr::arrange(annee)
         if (nrow(d_ann) < 2) return(NA_real_)
         n <- nrow(d_ann)
         if (is.na(d_ann$cas[1]) || is.na(d_ann$cas[n]) || d_ann$cas[1] == 0)
           return(NA_real_)
         round((d_ann$cas[n] - d_ann$cas[1]) / d_ann$cas[1] * 100, 1)
       })
)

#' Calculer tous les indicateurs OMS sur un jeu de données
#' @param df Tibble de cas
#' @return data.frame avec tous les indicateurs
calculer_indicateurs_oms <- function(df) {
  pop <- if (all(c("district_id", "population_totale") %in% names(df))) {
    p <- suppressWarnings(as.numeric(
      unique(df[, c("district_id", "population_totale")])$population_totale))
    if (all(is.na(p))) NA_real_ else sum(p, na.rm = TRUE)
  } else NA_real_
  if (!is.na(pop) && pop <= 0) pop <- NA_real_

  dplyr::bind_rows(lapply(INDICATEURS_OMS, function(ind) {
    valeur <- tryCatch(ind$calc(df, pop), error = function(e) NA_real_)
    ok <- length(valeur) == 1 && is.finite(valeur)
    tibble::tibble(
      ID        = ind$id,
      Domaine   = ind$domaine,
      Indicateur = ind$nom,
      Valeur    = if (ok) round(valeur, 2) else NA_real_,
      Cible_2025 = ind$cible_2025,
      Cible_2030 = ind$cible_2030,
      Disponible = ok
    )
  }))
}


# ===========================================================================
# UI
# ===========================================================================

#' UI du module Indicateurs OMS
#' @param id Namespace
#' @export
mod_indicateurs_oms_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    # ── Sélecteur d'année ─────────────────────────────────────────────────
    shiny::fluidRow(
      shiny::column(12,
        bs4Dash::bs4Card(
          status = "primary", solidHeader = FALSE, width = 12,
          shiny::fluidRow(
            shiny::column(3,
              shinyWidgets::pickerInput(
                ns("annee"),
                shiny::tagList(shiny::icon("calendar"), " Année de référence"),
                choices  = as.character(seq(lubridate::year(Sys.Date()) - 5,
                                            lubridate::year(Sys.Date()))),
                selected = as.character(lubridate::year(Sys.Date()) - 1L)
              )
            ),
            shiny::column(3,
              shinyWidgets::pickerInput(
                ns("domaine"),
                "Domaine",
                choices = c(
                  "Tous" = "",
                  "Transmission", "Mortalité", "Prévention",
                  "Diagnostic", "Traitement", "Surveillance",
                  "Équité", "Impact"
                ),
                selected = ""
              )
            ),
            shiny::column(3,
              shinyWidgets::pickerInput(
                ns("district"),
                "District",
                choices  = c("Tous" = ""),
                multiple = TRUE,
                options  = shinyWidgets::pickerOptions(
                  actionsBox = TRUE, noneSelectedText = "Tous")
              )
            ),
            shiny::column(3,
              shiny::br(),
              shiny::actionButton(
                ns("btn_calc"),
                shiny::tagList(shiny::icon("calculator"), " Calculer"),
                class = "btn-primary btn-block"
              )
            )
          )
        )
      )
    ),

    # ── Score global ──────────────────────────────────────────────────────
    shiny::fluidRow(
      shiny::column(3, bs4Dash::bs4ValueBoxOutput(ns("vb_score"),    12)),
      shiny::column(3, bs4Dash::bs4ValueBoxOutput(ns("vb_dispo"),    12)),
      shiny::column(3, bs4Dash::bs4ValueBoxOutput(ns("vb_cibles_25"),12)),
      shiny::column(3, bs4Dash::bs4ValueBoxOutput(ns("vb_cibles_30"),12))
    ),

    # ── Tableau principal ─────────────────────────────────────────────────
    shiny::fluidRow(
      shiny::column(8,
        bs4Dash::bs4Card(
          title = shiny::tagList(
            shiny::icon("table"),
            " Tableau de bord — Indicateurs OMS WMR 2023"
          ),
          status = "primary", solidHeader = TRUE, width = 12,
          DT::DTOutput(ns("table_indicateurs")),
          shiny::br(),
          shiny::div(
            class = "d-flex justify-content-end",
            shiny::downloadButton(ns("dl_excel"),
              "Excel", class = "btn-sm btn-outline-success mr-2"),
            shiny::downloadButton(ns("dl_csv"),
              "CSV", class = "btn-sm btn-outline-primary")
          )
        )
      ),
      shiny::column(4,
        bs4Dash::bs4Card(
          title = "Radar de performance",
          status = "info", solidHeader = TRUE, width = 12,
          plotly::plotlyOutput(ns("plot_radar"), height = "380px")
        )
      )
    ),

    # ── Comparaison annuelle ──────────────────────────────────────────────
    shiny::fluidRow(
      shiny::column(6,
        bs4Dash::bs4Card(
          title = "Évolution des indicateurs clés",
          status = "warning", solidHeader = TRUE, width = 12,
          plotly::plotlyOutput(ns("plot_trend"), height = "380px")
        )
      ),
      shiny::column(6,
        bs4Dash::bs4Card(
          title = "Progression vers les cibles GTS 2030",
          status = "success", solidHeader = TRUE, width = 12,
          plotly::plotlyOutput(ns("plot_gts"), height = "380px")
        )
      )
    )
  )
}


# ===========================================================================
# SERVER
# ===========================================================================

#' Serveur du module Indicateurs OMS
#' @param id Namespace
#' @param df Reactive — tibble de cas
#' @param rv_global ReactiveValues global
#' @export
mod_indicateurs_oms_server <- function(id, df, rv_global) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── Mise à jour des années et districts ───────────────────────────────
    shiny::observe(sans_erreur(function() {
      d <- df()
      shiny::req(nrow(d) > 0)
      annees <- sort(unique(lubridate::year(d$date)), decreasing = TRUE)
      shinyWidgets::updatePickerInput(
        session, "annee",
        choices  = as.character(annees),
        selected = as.character(annees[1])
      )
      dists <- sort(unique(d$district_nom))
      shinyWidgets::updatePickerInput(
        session, "district",
        choices  = c("Tous" = "", setNames(dists, dists)),
        selected = ""
      )
    }, session, titre = "Mise à jour des filtres impossible",
      contexte = "[OMS] années/districts"))

    # ── Données pour l'année sélectionnée ────────────────────────────────
    df_annee <- shiny::eventReactive(
      list(input$btn_calc, df()),
      {
        d <- df()
        shiny::req(nrow(d) > 0)

        annee_sel <- as.integer(input$annee %||%
          as.character(lubridate::year(Sys.Date()) - 1))
        d <- d |> dplyr::filter(lubridate::year(date) == annee_sel)

        dists <- input$district[nzchar(input$district %||% "")]
        if (length(dists) > 0) {
          d <- d |> dplyr::filter(district_nom %in% dists)
        }
        d
      },
      ignoreNULL = FALSE
    )

    # ── Calcul indicateurs ────────────────────────────────────────────────
    indicateurs <- shiny::reactive({
      if (!"indicateurs_oms" %in% (rv_global$visited_tabs %||% c())) return(tibble::tibble())
      d <- df_annee()
      shiny::req(nrow(d) > 0)
      ind <- calculer_indicateurs_oms(d)

      dom <- input$domaine %||% ""
      if (nzchar(dom)) {
        ind <- ind |> dplyr::filter(Domaine == dom)
      }
      ind
    })

    # ── KPIs ──────────────────────────────────────────────────────────────
    output$vb_score <- bs4Dash::renderbs4ValueBox({
      ind <- indicateurs()
      shiny::req(nrow(ind) > 0)
      n_dispo <- sum(ind$Disponible)
      pct     <- round(n_dispo / nrow(ind) * 100)
      bs4Dash::bs4ValueBox(
        value    = paste0(pct, "%"),
        subtitle = "Indicateurs disponibles",
        icon     = shiny::icon("chart-bar"),
        color    = if (pct >= 70) "success" else if (pct >= 40) "warning" else "danger"
      )
    })

    output$vb_dispo <- bs4Dash::renderbs4ValueBox({
      ind <- indicateurs()
      shiny::req(nrow(ind) > 0)
      bs4Dash::bs4ValueBox(
        value    = paste0(sum(ind$Disponible), " / ", nrow(ind)),
        subtitle = "Indicateurs calculés",
        icon     = shiny::icon("check-circle"),
        color    = "info"
      )
    })

    output$vb_cibles_25 <- bs4Dash::renderbs4ValueBox({
      ind <- indicateurs()
      d   <- df_annee()
      shiny::req(nrow(d) > 0)
      tpr_m <- .oms_moyenne(if ("tpr" %in% names(d)) d$tpr else NULL)
      tpr_pct <- if (is.na(tpr_m)) NA_real_ else round(tpr_m * 100, 1)
      bs4Dash::bs4ValueBox(
        value    = if (is.na(tpr_pct)) "N/D" else paste0(tpr_pct, "%"),
        subtitle = "TPR (cible 2025 < 15%)",
        icon     = shiny::icon("vial"),
        color    = if (is.na(tpr_pct)) "secondary"
                   else if (tpr_pct < 15) "success" else "danger"
      )
    })

    output$vb_cibles_30 <- bs4Dash::renderbs4ValueBox({
      d  <- df_annee()
      shiny::req(nrow(d) > 0)
      pop <- NA_real_
      if (all(c("district_id", "population_totale") %in% names(d))) {
        p <- suppressWarnings(as.numeric(
          unique(dplyr::select(d, district_id, population_totale))$population_totale))
        if (any(!is.na(p))) pop <- sum(p, na.rm = TRUE)
      }
      cas <- .oms_somme(if ("cas_confirmes" %in% names(d)) d$cas_confirmes else NULL)
      inc <- if (!is.na(pop) && pop > 0 && !is.na(cas))
        round(cas / pop * 1000, 1) else NA_real_
      bs4Dash::bs4ValueBox(
        value    = if (!is.na(inc)) paste0(inc, " ‰") else "N/D",
        subtitle = "Incidence (/1 000 hab.)",
        icon     = shiny::icon("viruses"),
        color    = if (is.na(inc)) "secondary"
                   else if (inc < 5) "success" else "warning"
      )
    })

    # ── Tableau principal ─────────────────────────────────────────────────
    output$table_indicateurs <- DT::renderDT({
      ind <- indicateurs()
      shiny::req(nrow(ind) > 0)

      DT::datatable(
        ind,
        options  = list(pageLength = 15, scrollX = TRUE,
                        dom = "lftip"),
        rownames = FALSE,
        filter   = "top"
      ) |>
        DT::formatRound("Valeur", 2) |>
        DT::formatStyle(
          "Disponible",
          backgroundColor = DT::styleEqual(
            c(TRUE, FALSE), c("#d4edda", "#f8f9fa")),
          color = DT::styleEqual(
            c(TRUE, FALSE), c("#155724", "#6c757d"))
        ) |>
        DT::formatStyle(
          "Domaine",
          backgroundColor = DT::styleEqual(
            c("Transmission", "Mortalité", "Prévention",
              "Diagnostic", "Traitement", "Surveillance",
              "Équité", "Impact"),
            c("#fde8e8","#f8d7da","#fff3cd","#d1ecf1","#d4edda",
              "#e2e3f0","#fff3e0","#e8f5e9")
          )
        )
    })

    output$dl_excel <- shiny::downloadHandler(
      filename = function()
        glue::glue("indicateurs_OMS_{input$annee}.xlsx"),
      content  = function(file) {
        ind <- indicateurs()
        if (requireNamespace("openxlsx", quietly = TRUE)) {
          openxlsx::write.xlsx(ind, file)
        } else {
          readr::write_csv(ind, file)
        }
      }
    )

    output$dl_csv <- shiny::downloadHandler(
      filename = function()
        glue::glue("indicateurs_OMS_{input$annee}.csv"),
      content  = function(file) readr::write_csv(indicateurs(), file)
    )

    # ── Radar ─────────────────────────────────────────────────────────────
    output$plot_radar <- plotly::renderPlotly({
      ind0 <- shiny::req(indicateurs())
      # indicateurs() peut être vide/incomplet au premier flush : sans garde,
      # filter(Disponible) plante en boucle et sature la session d'erreurs.
      if (nrow(ind0) == 0 || !"Disponible" %in% names(ind0)) return(NULL)
      ind <- ind0 |>
        dplyr::filter(Disponible) |>
        dplyr::group_by(Domaine) |>
        dplyr::summarise(
          n_dispo = dplyr::n(),
          n_total = nrow(indicateurs() |> dplyr::filter(Domaine == Domaine[1])),
          score   = n_dispo / pmax(n_total, 1) * 100,
          .groups = "drop"
        )

      shiny::req(nrow(ind) >= 3)

      theta <- c(ind$Domaine, ind$Domaine[1])
      r     <- c(ind$score,    ind$score[1])

      plotly::plot_ly(
        type  = "scatterpolar",
        mode  = "lines+markers",
        r     = r,
        theta = theta,
        fill  = "toself",
        fillcolor = "rgba(52,152,219,0.3)",
        line  = list(color = "#2980b9", width = 2),
        name  = "Score"
      ) |>
        plotly::layout(
          polar = list(
            radialaxis = list(
              visible = TRUE, range = c(0, 100),
              tickformat = ".0f%%"
            )
          ),
          showlegend = FALSE
        )
    })

    # ── Tendances annuelles ────────────────────────────────────────────────
    output$plot_trend <- plotly::renderPlotly({
      d <- df()
      shiny::req(nrow(d) > 0)
      shiny::validate(shiny::need(
        any(c("cas_confirmes", "deces", "tpr") %in% names(d)),
        "Aucune variable épidémiologique (cas confirmés, décès, TPR) dans les données."
      ))

      trend <- d |>
        dplyr::mutate(annee = lubridate::year(date)) |>
        dplyr::group_by(annee) |>
        dplyr::summarise(
          incidence  = if ("cas_confirmes" %in% names(d))
            .oms_somme(cas_confirmes) else NA_real_,
          mortalite  = if ("deces" %in% names(d))
            .oms_somme(deces) else NA_real_,
          tpr_moy    = if ("tpr" %in% names(d)) {
            m <- .oms_moyenne(tpr); if (is.na(m)) NA_real_ else m * 100
          } else NA_real_,
          .groups    = "drop"
        ) |>
        dplyr::arrange(annee)

      shiny::validate(shiny::need(
        any(!is.na(trend$incidence)) || any(!is.na(trend$mortalite)) ||
          any(!is.na(trend$tpr_moy)),
        "Variables épidémiologiques entièrement vides : tendances non calculables."
      ))

      plotly::plot_ly(trend, x = ~annee) |>
        plotly::add_lines(y = ~incidence,
          line = list(color = "#e74c3c", width = 2),
          name = "Cas confirmés",
          yaxis = "y"
        ) |>
        plotly::add_lines(y = ~tpr_moy,
          line = list(color = "#3498db", width = 2, dash = "dot"),
          name = "TPR (%)",
          yaxis = "y2"
        ) |>
        plotly::layout(
          xaxis  = list(title = "Année", dtick = 1),
          yaxis  = list(title = "Cas confirmés"),
          yaxis2 = list(
            title    = "TPR (%)",
            overlaying = "y",
            side     = "right",
            rangemode = "tozero"
          ),
          hovermode = "x unified",
          legend    = list(orientation = "h", y = -0.2)
        )
    })

    # ── Progression GTS 2030 ──────────────────────────────────────────────
    output$plot_gts <- plotly::renderPlotly({
      d <- df()
      shiny::req(nrow(d) > 0)

      annee_ref <- 2015L  # Année de référence GTS
      annees    <- sort(unique(lubridate::year(d$date)))

      prog <- lapply(annees, function(a) {
        d_a <- d |> dplyr::filter(lubridate::year(date) == a)
        list(
          annee = a,
          cas   = .oms_somme(if ("cas_confirmes" %in% names(d_a)) d_a$cas_confirmes else NULL),
          deces = .oms_somme(if ("deces" %in% names(d_a)) d_a$deces else NULL)
        )
      })
      prog_df <- dplyr::bind_rows(prog)

      if (nrow(prog_df) == 0) return(plotly::plot_ly())
      shiny::validate(shiny::need(
        any(!is.na(prog_df$cas)) || any(!is.na(prog_df$deces)),
        "Cas confirmés et décès non renseignés : progression non calculable."
      ))

      base_cas   <- prog_df$cas[1]
      base_deces <- prog_df$deces[1]

      prog_df <- prog_df |>
        dplyr::mutate(
          pct_cas   = dplyr::if_else(!is.na(base_cas) & base_cas > 0 &
                                       !is.na(cas),
                                     (1 - cas / base_cas) * 100, NA_real_),
          pct_deces = dplyr::if_else(!is.na(base_deces) & base_deces > 0 &
                                       !is.na(deces),
                                     (1 - deces / base_deces) * 100, NA_real_)
        )

      plotly::plot_ly(prog_df, x = ~annee) |>
        plotly::add_lines(
          y    = ~pct_cas,
          line = list(color = "#e74c3c", width = 2),
          name = "Réduction cas (%)"
        ) |>
        plotly::add_lines(
          y    = ~pct_deces,
          line = list(color = "#8e44ad", width = 2),
          name = "Réduction décès (%)"
        ) |>
        # Cible 2030 : 90%
        plotly::add_lines(
          x    = range(prog_df$annee),
          y    = c(90, 90),
          line = list(color = "#1C9950", dash = "dash"),
          name = "Cible 2030 (90%)"
        ) |>
        # Cible 2025 : 40%
        plotly::add_lines(
          x    = range(prog_df$annee),
          y    = c(40, 40),
          line = list(color = "#D37C00", dash = "dash"),
          name = "Cible 2025 (40%)"
        ) |>
        plotly::layout(
          xaxis     = list(title = "Année", dtick = 1),
          yaxis     = list(title = "Réduction vs baseline (%)",
                           range = c(-20, 100)),
          hovermode = "x unified",
          legend    = list(orientation = "h", y = -0.2)
        )
    })


  })
}
