# =============================================================================
# R/dashboard_tab_prevention.R
# SOUS-VUE 6 — PRÉVENTION
#
# Possession ET utilisation des MII (distinguer les deux), IRS, indicateurs
# de grossesse (limités aux femmes concernées), TPIg si renseigné.
#
# LIMITES DOCUMENTÉES : le TPIg (traitement préventif intermittent) et le
# nombre de consultations prénatales ne sont pas disponibles dans les
# colonnes canoniques stockées — les indicateurs correspondants sont
# affichés « non calculable » si la variable est absente.
# =============================================================================

#' @export
dash_prevention_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::fluidRow(
    shiny::uiOutput(ns("kpi_prev")),
    shiny::column(6,
      bs4Dash::bs4Card(
        title = shiny::tagList(shiny::icon("bed"), " Utilisation des MII la nuit précédente"),
        status = "success", solidHeader = TRUE, width = 12,
        plotly::plotlyOutput(ns("mii_plot"), height = "320px")
      )
    ),
    shiny::column(6,
      bs4Dash::bs4Card(
        title = shiny::tagList(shiny::icon("spider"), " Nombre de moustiquaires par ménage"),
        status = "info", solidHeader = TRUE, width = 12,
        plotly::plotlyOutput(ns("mousti_plot"), height = "320px")
      )
    ),
    shiny::column(6,
      bs4Dash::bs4Card(
        title = shiny::tagList(shiny::icon("house"), " Pulvérisation intradomiciliaire (IRS)"),
        status = "warning", solidHeader = TRUE, width = 12,
        plotly::plotlyOutput(ns("irs_plot"), height = "300px")
      )
    ),
    shiny::column(6,
      bs4Dash::bs4Card(
        title = shiny::tagList(shiny::icon("baby-carriage"),
                               " Prévention chez les femmes enceintes"),
        status = "secondary", solidHeader = TRUE, width = 12,
        shiny::p(class = "text-muted small",
          "Indicateurs limités aux femmes enceintes déclarées. ",
          "TPIg et CPN : non calculables si variables absentes."),
        DT::DTOutput(ns("grossesse_tab"))
      )
    ),
    shiny::column(12,
      bs4Dash::bs4Card(
        title = shiny::tagList(shiny::icon("shield-virus"),
                               " MII et risque palustre — croisement prévention × cas confirmés"),
        status = "primary", solidHeader = TRUE, width = 12,
        plotly::plotlyOutput(ns("mii_paludisme"), height = "340px")
      )
    )
  )
}

#' @export
dash_prevention_server <- function(id, data) {
  shiny::moduleServer(id, function(input, output, session) {

    etat <- shiny::reactive({
      d <- data()
      shiny::req(is.data.frame(d), nrow(d) > 0)
      col_mii <- dash_col(d, c("utilisation_MII", "utilisation_mii"))
      col_nm <- dash_col(d, c("nombre_moustiquaires"))
      col_irs <- dash_col(d, c("pulverisation_IRS", "pulverisation_irs"))
      col_tpig <- dash_col(d, c("traitement_preventif_intermittent", "tpig"))

      pos <- dash_est_positif(d)

      list(d = d, col_mii = col_mii, col_nm = col_nm, col_irs = col_irs,
           col_tpig = col_tpig, pos = pos)
    })

    output$kpi_prev <- shiny::renderUI({
      e <- etat()
      d <- e$d
      v_mii <- if (!is.null(e$col_mii)) tolower(trimws(as.character(d[[e$col_mii]]))) else NULL
      mii_toujours <- if (!is.null(v_mii)) dash_somme(v_mii == "toujours") else NA_integer_
      mii_utilisateurs <- if (!is.null(v_mii)) {
        dash_somme(ifelse(is.na(v_mii), NA, v_mii %in% c("toujours", "parfois")))
      } else NA_integer_
      n_mii <- dash_n_renseigne(d[[e$col_mii]])

      v_irs <- if (!is.null(e$col_irs)) d[[e$col_irs]] else NULL
      n_irs <- dash_n_renseigne(v_irs)
      oui_irs <- dash_somme(dash_oui(v_irs))
      pct_irs <- if (!is.na(oui_irs) && !is.na(n_irs) && n_irs > 0)
        paste0(round(100 * oui_irs / n_irs, 1), "%") else "—"

      v_tpig <- if (!is.null(e$col_tpig)) d[[e$col_tpig]] else NULL
      n_tpig <- dash_n_renseigne(v_tpig)
      oui_tpig <- dash_somme(dash_oui(v_tpig))
      pct_tpig <- if (!is.na(oui_tpig) && !is.na(n_tpig) && n_tpig > 0)
        paste0(round(100 * oui_tpig / n_tpig, 1), "%") else "—"

      shiny::fluidRow(
        shiny::column(3, dash_kpi_card(
          if (is.na(mii_toujours) || is.na(n_mii) || n_mii == 0) "—" else
            paste0(round(100 * mii_toujours / n_mii, 1), "%"),
          "Utilisation systématique des MII", "shield-virus", "success",
          complement = if (!is.na(mii_toujours) && !is.na(n_mii))
            paste0(mii_toujours, " / ", dash_fmt(n_mii), " répondants") else
            "Non renseigné",
          definition = "« Toujours » / répondants à la question d'utilisation. "
        )),
        shiny::column(3, dash_kpi_card(
          if (is.na(mii_utilisateurs) || is.na(n_mii) || n_mii == 0) "—" else
            paste0(round(100 * mii_utilisateurs / n_mii, 1), "%"),
          "Utilisateurs (toujours ou parfois)", "shield", "info",
          definition = "Distinction possession / utilisation : seule l'utilisation est renseignée ici."
        )),
        shiny::column(3, dash_kpi_card(
          pct_irs, "Couverture IRS", "house", "warning",
          definition = "Pulvérisation intradomiciliaire déclarée (Oui) / ménages renseignés."
        )),
        shiny::column(3, dash_kpi_card(
          pct_tpig, "TPIg (femmes enceintes)", "baby-carriage", "secondary",
          definition = "Traitement préventif intermittent chez la femme enceinte, si renseigné."
        ))
      )
    })

    output$mii_plot <- plotly::renderPlotly({
      e <- etat()
      shiny::validate(shiny::need(
        !is.null(e$col_mii),
        "Colonne utilisation des MII absente des données."
      ))
      d <- e$d
      v <- as.character(d[[e$col_mii]])
      v <- v[!is.na(v) & nzchar(trimws(v))]
      if (length(v) == 0) return(dash_vide_plotly("Utilisation des MII non renseignée"))
      g <- data.frame(mii = v) |>
        dplyr::count(mii) |>
        dplyr::mutate(pct = round(100 * n / sum(n), 1))
      plotly::plot_ly(g, x = ~mii, y = ~n, type = "bar",
                      marker = list(color = PAL_POS),
                      text = ~paste0(pct, "%"), textposition = "outside") |>
        plotly::layout(
          xaxis = list(title = ""), yaxis = list(title = "Effectif"),
          margin = list(l = 10, r = 10, t = 10, b = 50)
        )
    })

    output$mousti_plot <- plotly::renderPlotly({
      e <- etat()
      shiny::validate(shiny::need(
        !is.null(e$col_nm),
        "Nombre de moustiquaires non renseigné dans les données."
      ))
      d <- e$d
      nm <- suppressWarnings(as.numeric(d[[e$col_nm]]))
      nm <- nm[!is.na(nm)]
      shiny::validate(shiny::need(
        length(nm) > 0,
        "Nombre de moustiquaires non renseigné dans les données."
      ))
      g <- data.frame(nm = nm) |>
        dplyr::mutate(nb = cut(nm, breaks = c(-Inf, 0, 1, 2, 3, Inf),
                               labels = c("0", "1", "2", "3", "4+"))) |>
        dplyr::count(nb)
      plotly::plot_ly(g, x = ~nb, y = ~n, type = "bar",
                      marker = list(color = PAL_INFO)) |>
        plotly::layout(
          xaxis = list(title = "Moustiquaires dans le ménage"),
          yaxis = list(title = "Effectif"),
          margin = list(l = 10, r = 10, t = 10, b = 50)
        )
    })

    output$irs_plot <- plotly::renderPlotly({
      e <- etat()
      shiny::validate(shiny::need(
        !is.null(e$col_irs),
        "Colonne de pulvérisation intradomiciliaire (IRS) absente des données."
      ))
      d <- e$d
      v <- as.character(d[[e$col_irs]])
      v <- v[!is.na(v) & nzchar(trimws(v))]
      if (length(v) == 0) return(dash_vide_plotly("IRS non renseignée"))
      g <- data.frame(irs = v) |> dplyr::count(irs)
      plotly::plot_ly(g, labels = ~irs, values = ~n, type = "pie", hole = 0.45,
                      textinfo = "label+percent",
                      marker = list(colors = c(PAL_WARN, "#d5dbdb"))) |>
        plotly::layout(showlegend = FALSE,
                       margin = list(l = 20, r = 20, t = 20, b = 20))
    })

    output$grossesse_tab <- DT::renderDT({
      e <- etat()
      d <- e$d
      shiny::validate(shiny::need(
        "grossesse" %in% names(d),
        "Colonne grossesse absente : prévention chez la femme enceinte non calculable."
      ))
      enceintes <- dash_oui(d$grossesse)
      n_enc <- dash_somme(enceintes)
      pos_enc <- dash_somme(e$pos & enceintes)
      tpig_enc <- if (!is.null(e$col_tpig)) {
        dash_somme(dash_oui(d[[e$col_tpig]]) & enceintes)
      } else NA_integer_
      g <- data.frame(
        Indicateur = c("Femmes enceintes", "Cas confirmés chez femmes enceintes",
                       "TPIg reçu (si renseigné)"),
        Valeur = c(dash_fmt(n_enc), dash_fmt(pos_enc),
                   if (is.na(tpig_enc)) "Non calculable" else dash_fmt(tpig_enc))
      )
      DT::datatable(
        g, rownames = FALSE,
        options = list(dom = "t", pageLength = 5),
        class = "table-striped table-sm"
      )
    })

    output$mii_paludisme <- plotly::renderPlotly({
      e <- etat()
      shiny::validate(shiny::need(
        !is.null(e$col_mii),
        "Colonne utilisation des MII absente des données."
      ))
      d <- e$d
      g <- data.frame(
        mii = as.character(d[[e$col_mii]]),
        pos = e$pos
      ) |>
        dplyr::filter(!is.na(mii), nzchar(trimws(mii))) |>
        dplyr::group_by(mii) |>
        dplyr::summarise(
          Confirmes = dash_somme(pos),
          Testes = as.integer(sum(!is.na(pos))),
          Consultations = dplyr::n(),
          .groups = "drop"
        ) |>
        dplyr::mutate(
          Negatifs = Testes - Confirmes,
          `Non testés` = Consultations - Testes,
          TPR = ifelse(Testes > 0, round(100 * Confirmes / Testes, 1), NA_real_)
        )
      shiny::validate(shiny::need(nrow(g) > 0, "Utilisation des MII non renseignée."))
      plotly::plot_ly(g, x = ~mii) |>
        plotly::add_bars(y = ~Confirmes, name = "Cas confirmés",
                         marker = list(color = PAL_NEG)) |>
        plotly::add_bars(y = ~Negatifs, name = "Testés négatifs",
                         marker = list(color = "#aab7b8")) |>
        plotly::add_bars(y = ~`Non testés`, name = "Non testés",
                         marker = list(color = "#e5e8e8")) |>
        plotly::layout(
          barmode = "stack",
          xaxis = list(title = "Utilisation des MII"),
          yaxis = list(title = "Effectif"),
          legend = list(orientation = "h", x = 0, y = 1.12),
          margin = list(l = 10, r = 10, t = 10, b = 50)
        )
    })
  })
}
