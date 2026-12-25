# =============================================================================
# R/dashboard_tab_issues.R
# SOUS-VUE 7 — ISSUES ET SUIVI
#
# Issues immédiates (evolution_clinique), suivi longitudinal (statut_suivi,
# guérison parasitologique J28), hospitalisations et durées, létalité
# (calculée uniquement si numérateur/dénominateur définis), stratification
# par âge, sexe, district et statut diagnostique.
# =============================================================================

#' @export
dash_issues_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::fluidRow(
    shiny::uiOutput(ns("kpi_issues")),
    shiny::column(6,
      bs4Dash::bs4Card(
        title = shiny::tagList(shiny::icon("arrow-right-long"),
                               " Issues cliniques immédiates"),
        status = "primary", solidHeader = TRUE, width = 12,
        plotly::plotlyOutput(ns("issue_plot"), height = "330px")
      )
    ),
    shiny::column(6,
      bs4Dash::bs4Card(
        title = shiny::tagList(shiny::icon("magnifying-glass-chart"),
                               " Suivi longitudinal (J28)"),
        status = "info", solidHeader = TRUE, width = 12,
        plotly::plotlyOutput(ns("suivi_plot"), height = "330px")
      )
    ),
    shiny::column(6,
      bs4Dash::bs4Card(
        title = shiny::tagList(shiny::icon("vial-circle-check"),
                               " Guérison parasitologique à J28 (cas traités)"),
        status = "success", solidHeader = TRUE, width = 12,
        plotly::plotlyOutput(ns("guerison_plot"), height = "300px")
      )
    ),
    shiny::column(6,
      bs4Dash::bs4Card(
        title = shiny::tagList(shiny::icon("chart-simple"), " Durées de suivi"),
        status = "secondary", solidHeader = TRUE, width = 12,
        plotly::plotlyOutput(ns("delai_plot"), height = "300px")
      )
    ),
    shiny::column(12,
      bs4Dash::bs4Card(
        title = shiny::tagList(shiny::icon("table-list"),
                               " Issues stratifiées par district et statut diagnostique"),
        status = "warning", solidHeader = TRUE, width = 12,
        DT::DTOutput(ns("issue_strates"))
      )
    )
  )
}

#' @export
dash_issues_server <- function(id, data) {
  shiny::moduleServer(id, function(input, output, session) {

    etat <- shiny::reactive({
      d <- data()
      shiny::req(is.data.frame(d), nrow(d) > 0)
      col_issue <- dash_col(d, c("evolution_clinique", "issue"))
      col_suivi <- dash_col(d, c("statut_suivi"))
      col_guer <- dash_col(d, c("guerison_parasitologique_j28"))
      col_delai <- dash_col(d, c("delai_suivi_jours"))

      pos <- if ("cas_positif" %in% names(d)) d$cas_positif %in% 1 else
        (dash_positif(d[[dash_col(d, c("test_TDR", "tdr"))]]) |
           dash_positif(d[[dash_col(d, c("goutte_epaisse"))]]))
      deces <- if ("deces_bin" %in% names(d)) d$deces_bin %in% 1 else
        dash_deces(d[[col_issue]])
      hosp <- if ("hospitalisation_bin" %in% names(d)) d$hospitalisation_bin %in% 1 else
        dash_oui(d[[dash_col(d, c("hospitalisation_paludisme"))]])

      list(d = d, col_issue = col_issue, col_suivi = col_suivi,
           col_guer = col_guer, col_delai = col_delai,
           pos = pos, deces = deces, hosp = hosp)
    })

    output$kpi_issues <- shiny::renderUI({
      e <- etat()
      d <- e$d
      n_guer <- if (!is.null(e$col_guer)) sum(dash_oui(d[[e$col_guer]]), na.rm = TRUE) else NA_integer_
      n_guer_den <- if (!is.null(e$col_guer)) sum(!is.na(d[[e$col_guer]]) & e$pos, na.rm = TRUE) else NA_integer_
      letalite <- if (sum(e$pos, na.rm = TRUE) > 0) {
        100 * sum(e$deces, na.rm = TRUE) / sum(e$pos, na.rm = TRUE)
      } else NA_real_
      shiny::fluidRow(
        shiny::column(3, dash_kpi_card(
          dash_fmt(sum(e$deces, na.rm = TRUE)), "Décès", "heart-pulse", "danger",
          definition = "Issues « Décès » dans la période (binaire dérivé ou texte)."
        )),
        shiny::column(3, dash_kpi_card(
          if (!is.na(letalite) && sum(e$pos, na.rm = TRUE) > 0)
            paste0(round(letalite, 2), "%") else "—",
          "Létalité (cas confirmés)", "skull", "danger",
          definition = "Décès / cas confirmés. Calculable uniquement si les deux sont définis."
        )),
        shiny::column(3, dash_kpi_card(
          dash_fmt(sum(e$hosp, na.rm = TRUE)), "Hospitalisations", "bed", "info",
          definition = "Hospitalisations enregistrées (binaire dérivé)."
        )),
        shiny::column(3, dash_kpi_card(
          if (!is.na(n_guer_den) && n_guer_den > 0)
            paste0(round(100 * n_guer / n_guer_den, 1), "%") else "—",
          "Guérison parasitologique J28", "magnifying-glass-chart", "success",
          complement = if (!is.na(n_guer_den) && n_guer_den > 0)
            paste0(n_guer, " / ", n_guer_den, " cas confirmés suivis") else NULL,
          definition = "Guérisons / cas confirmés avec résultat J28 renseigné."
        ))
      )
    })

    output$issue_plot <- plotly::renderPlotly({
      e <- etat()
      shiny::req(e$col_issue)
      d <- e$d
      g <- data.frame(issue = as.character(d[[e$col_issue]])) |>
        tidyr::drop_na() |>
        dplyr::count(issue) |>
        dplyr::arrange(dplyr::desc(n))
      couleurs <- setNames(
        c(PAL_POS, PAL_INFO, PAL_WARN, PAL_NEG, PAL_GREY),
        c("Guérison", "Amélioration", "Aggravation", "Décès", "Autre")
      )
      cols <- couleurs[ifelse(g$issue %in% names(couleurs), g$issue, "Autre")]
      plotly::plot_ly(g, labels = ~issue, values = ~n, type = "pie", hole = 0.45,
                      textinfo = "label+value+percent",
                      marker = list(colors = unname(cols))) |>
        plotly::layout(showlegend = FALSE,
                       margin = list(l = 20, r = 20, t = 20, b = 20))
    })

    output$suivi_plot <- plotly::renderPlotly({
      e <- etat()
      shiny::req(e$col_suivi)
      d <- e$d
      g <- data.frame(suivi = as.character(d[[e$col_suivi]])) |>
        tidyr::drop_na() |>
        dplyr::count(suivi)
      if (nrow(g) == 0) return(dash_vide("Statut de suivi non renseigné"))
      plotly::plot_ly(g, labels = ~suivi, values = ~n, type = "pie", hole = 0.45,
                      textinfo = "label+value+percent") |>
        plotly::layout(showlegend = FALSE,
                       margin = list(l = 20, r = 20, t = 20, b = 20))
    })

    output$guerison_plot <- plotly::renderPlotly({
      e <- etat()
      shiny::req(e$col_guer)
      d <- e$d
      guer <- dash_oui(as.character(d[[e$col_guer]]))
      renseigne <- !is.na(as.character(d[[e$col_guer]])) &
        as.character(d[[e$col_guer]]) != ""
      g <- data.frame(
        resultat = dplyr::if_else(guer, "Guéri", "Non guéri"),
        renseigne = renseigne
      ) |> dplyr::filter(renseigne) |> dplyr::count(resultat)
      if (nrow(g) == 0) return(dash_vide("Résultats J28 non renseignés"))
      plotly::plot_ly(g, labels = ~resultat, values = ~n, type = "pie",
                      hole = 0.5, textinfo = "label+value+percent",
                      marker = list(colors = c(PAL_POS, PAL_NEG))) |>
        plotly::layout(showlegend = FALSE,
                       margin = list(l = 20, r = 20, t = 20, b = 20))
    })

    output$delai_plot <- plotly::renderPlotly({
      e <- etat()
      shiny::req(e$col_delai)
      d <- e$d
      delai <- suppressWarnings(as.numeric(d[[e$col_delai]]))
      delai <- delai[!is.na(delai) & delai >= 0]
      if (length(delai) == 0) return(dash_vide("Durées de suivi non renseignées"))
      g <- data.frame(delai = delai) |>
        dplyr::mutate(tranche = cut(delai, breaks = c(0, 14, 28, 42, Inf),
                                    labels = c("≤ 14 j", "15–28 j",
                                               "29–42 j", "> 42 j"))) |>
        dplyr::count(tranche)
      plotly::plot_ly(g, x = ~tranche, y = ~n, type = "bar",
                      marker = list(color = PAL_DARK)) |>
        plotly::layout(
          xaxis = list(title = "Durée de suivi"), yaxis = list(title = "Patients"),
          margin = list(l = 10, r = 10, t = 10, b = 50)
        )
    })

    output$issue_strates <- DT::renderDT({
      e <- etat()
      d <- e$d
      col_d <- dash_col(d, c("district_nom", "district_sanitaire", "district"))
      shiny::req(col_d)
      issue <- if (!is.null(e$col_issue)) as.character(d[[e$col_issue]]) else
        rep(NA, nrow(d))
      g <- data.frame(
        District = as.character(d[[col_d]]),
        Consultations = 1,
        Confirmes = as.numeric(e$pos),
        Hospitalisations = as.numeric(e$hosp),
        Deces = as.numeric(e$deces),
        Guerisons = as.numeric(!is.na(issue) & grepl("gu[ée]r", issue, ignore.case = TRUE)),
        Aggravations = as.numeric(!is.na(issue) & grepl("aggrav", issue, ignore.case = TRUE))
      ) |>
        dplyr::group_by(District) |>
        dplyr::summarise(dplyr::across(dplyr::everything(), ~ sum(.x, na.rm = TRUE)),
                         .groups = "drop") |>
        dplyr::mutate(
          `Létalité %` = ifelse(Confirmes > 0, round(100 * Deces / Confirmes, 2), NA)
        ) |>
        dplyr::arrange(dplyr::desc(Confirmes))
      DT::datatable(
        g, rownames = FALSE,
        colnames = c("District", "Consultations", "Cas confirmés", "Hospitalisations",
                     "Décès", "Guérisons", "Aggravations", "Létalité (%)"),
        options = list(pageLength = 10, dom = "t"),
        class = "table-striped table-hover table-sm"
      ) |>
        DT::formatStyle(
          "Létalité %",
          backgroundColor = DT::styleInterval(c(1, 5),
            c("#d5f5e3", "#fdebd0", "#fadbd8"))
        )
    })
  })
}
