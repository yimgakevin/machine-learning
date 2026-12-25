# =============================================================================
# R/dashboard_tab_therapeutique.R
# SOUS-VUE 5 — PRISE EN CHARGE THÉRAPEUTIQUE
#
# Types de traitements administrés, proportion de cas traités, conformité au
# protocole (ACT pour les cas simples confirmés, Artésunate IV pour les cas
# graves), hospitalisations et durées, analyses comparatives par district.
#
# Protocole de référence retenu (OMS/PNLP) :
#   - Cas simple confirmé → ACT (Artémether-Luméfantrine, ASAQ,
#     Dihydroartémisinine-Pipéraquine)
#   - Cas grave → Artésunate IV (ou Quinine IV)
# =============================================================================

#' @export
dash_therapeutique_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::fluidRow(
    shiny::uiOutput(ns("kpi_trt")),
    shiny::column(6,
      bs4Dash::bs4Card(
        title = shiny::tagList(shiny::icon("capsules"),
                               " Traitements administrés"),
        status = "primary", solidHeader = TRUE, width = 12,
        plotly::plotlyOutput(ns("trt_plot"), height = "360px")
      )
    ),
    shiny::column(6,
      bs4Dash::bs4Card(
        title = shiny::tagList(shiny::icon("clipboard-check"),
                               " Conformité au protocole thérapeutique"),
        status = "success", solidHeader = TRUE, width = 12,
        shiny::p(class = "text-muted small",
          "Référentiel : ACT pour cas simple confirmé ; Artésunate IV pour cas grave. ",
          "La conformité n'est calculée que pour les patients avec diagnostic et traitement renseignés."),
        plotly::plotlyOutput(ns("conformite_plot"), height = "300px")
      )
    ),
    shiny::column(6,
      bs4Dash::bs4Card(
        title = shiny::tagList(shiny::icon("bed"),
                               " Hospitalisations — durée de séjour"),
        status = "info", solidHeader = TRUE, width = 12,
        plotly::plotlyOutput(ns("sejour_plot"), height = "300px")
      )
    ),
    shiny::column(6,
      bs4Dash::bs4Card(
        title = shiny::tagList(shiny::icon("syringe"), " Voie d'administration"),
        status = "secondary", solidHeader = TRUE, width = 12,
        plotly::plotlyOutput(ns("voie_plot"), height = "300px")
      )
    ),
    shiny::column(12,
      bs4Dash::bs4Card(
        title = shiny::tagList(shiny::icon("ranking-star"),
                               " Conformité et hospitalisations par district"),
        status = "warning", solidHeader = TRUE, width = 12,
        DT::DTOutput(ns("trt_district"))
      )
    )
  )
}

#' @export
dash_therapeutique_server <- function(id, data) {
  shiny::moduleServer(id, function(input, output, session) {

    ACT <- c("artémether-luméfantrine", "asaq", "dihydroartémisinine-pipéraquine")
    IV_GRAVE <- c("artésunate_iv", "quinine_iv")

    etat <- shiny::reactive({
      d <- data()
      shiny::req(is.data.frame(d), nrow(d) > 0)
      col_trt <- dash_col(d, c("traitement_recu"))
      col_d <- dash_col(d, c("district_nom", "district_sanitaire", "district"))
      col_grave <- dash_col(d, c("classification_oms"))

      pos <- if ("cas_positif" %in% names(d)) d$cas_positif %in% 1 else
        (dash_positif(d[[dash_col(d, c("test_TDR", "tdr"))]]) |
           dash_positif(d[[dash_col(d, c("goutte_epaisse"))]]))
      grave <- if (!is.null(col_grave)) {
        grepl("grave", as.character(d[[col_grave]]), ignore.case = TRUE)
      } else rep(FALSE, nrow(d))
      hosp <- if ("hospitalisation_bin" %in% names(d)) d$hospitalisation_bin %in% 1 else
        dash_oui(d[[dash_col(d, c("hospitalisation_paludisme"))]])

      trt <- tolower(as.character(d[[col_trt]]))
      trt[is.na(trt)] <- ""

      # conformité : ACT pour cas simple confirmé ; IV grave pour cas grave
      conforme <- NA
      cas_simples <- pos & !grave & nzchar(trt)
      cas_graves_trt <- grave & nzchar(trt)
      conforme <- rep(NA, nrow(d))
      conforme[cas_simples] <- trt[cas_simples] %in% ACT
      conforme[cas_graves_trt] <- trt[cas_graves_trt] %in% IV_GRAVE

      list(d = d, col_trt = col_trt, col_d = col_d, pos = pos, grave = grave,
           hosp = hosp, trt = trt, conforme = conforme,
           n_conformes = sum(which(!is.na(conforme)) %in% which(conforme)),
           n_evaluables = sum(!is.na(conforme)))
    })

    output$kpi_trt <- shiny::renderUI({
      e <- etat()
      pct_conf <- if (e$n_evaluables > 0) round(100 * e$n_conformes / e$n_evaluables, 1) else NA_real_
      shiny::fluidRow(
        shiny::column(3, dash_kpi_card(
          dash_fmt(sum(nzchar(e$trt))), "Patients traités", "capsules", "primary",
          complement = paste0("sur ", dash_fmt(nrow(e$d)), " consultations"),
          definition = "Traitements renseignés (toutes causes)."
        )),
        shiny::column(3, dash_kpi_card(
          if (is.na(pct_conf)) "—" else paste0(pct_conf, "%"),
          "Conformité au protocole", "clipboard-check", "success",
          complement = paste0(e$n_conformes, " / ", e$n_evaluables, " évaluables"),
          definition = "ACT pour cas simple confirmé ; Artésunate IV pour cas grave."
        )),
        shiny::column(3, dash_kpi_card(
          dash_fmt(sum(e$hosp, na.rm = TRUE)), "Hospitalisations", "bed", "info",
          definition = "Hospitalisations liées au paludisme (binaire dérivé)."
        )),
        shiny::column(3, dash_kpi_card(
          if ("hospitalisation_duree_jours" %in% names(e$d) &&
              sum(!is.na(e$d$hospitalisation_duree_jours)) > 0) {
            paste0(stats::median(e$d$hospitalisation_duree_jours, na.rm = TRUE), " j")
          } else "—",
          "Durée médiane de séjour", "calendar-day", "secondary",
          definition = "Durée d'hospitalisation médiane (si renseignée)."
        ))
      )
    })

    output$trt_plot <- plotly::renderPlotly({
      e <- etat()
      trt <- e$trt[nzchar(e$trt)]
      shiny::req(length(trt) > 0)
      g <- data.frame(trt = trt) |>
        dplyr::count(trt) |>
        dplyr::arrange(dplyr::desc(n))
      plotly::plot_ly(g, x = ~n, y = ~reorder(trt, n), type = "bar",
                      orientation = "h", marker = list(color = PAL_INFO),
                      hovertemplate = "%{y}: %{x}<extra></extra>") |>
        plotly::layout(
          xaxis = list(title = "Effectif"), yaxis = list(title = ""),
          margin = list(l = 10, r = 10, t = 10, b = 40)
        )
    })

    output$conformite_plot <- plotly::renderPlotly({
      e <- etat()
      conf <- e$conforme[!is.na(e$conforme)]
      if (length(conf) == 0) return(dash_vide("Aucun cas évaluable pour la conformité"))
      g <- data.frame(
        Conformite = c("Conforme", "Non conforme"),
        n = c(sum(conf %in% TRUE, na.rm = TRUE),
              sum(conf %in% FALSE, na.rm = TRUE))
      )
      plotly::plot_ly(g, labels = ~Conformite, values = ~n, type = "pie",
                      hole = 0.5, textinfo = "label+value+percent",
                      marker = list(colors = c(PAL_POS, PAL_NEG))) |>
        plotly::layout(showlegend = FALSE,
                       margin = list(l = 20, r = 20, t = 20, b = 20))
    })

    output$sejour_plot <- plotly::renderPlotly({
      e <- etat()
      d <- e$d
      if (!"hospitalisation_duree_jours" %in% names(d)) {
        return(dash_vide("Durée d'hospitalisation non disponible"))
      }
      duree <- suppressWarnings(as.numeric(d$hospitalisation_duree_jours))
      duree <- duree[!is.na(duree) & duree >= 0]
      if (length(duree) == 0) return(dash_vide("Durées non renseignées"))
      g <- data.frame(duree = duree) |>
        dplyr::mutate(tranche = cut(duree, breaks = c(0, 1, 3, 5, 7, Inf),
                                    labels = c("1 j", "2–3 j", "4–5 j",
                                               "6–7 j", "> 7 j"))) |>
        dplyr::count(tranche)
      plotly::plot_ly(g, x = ~tranche, y = ~n, type = "bar",
                      marker = list(color = PAL_INFO)) |>
        plotly::layout(
          xaxis = list(title = "Durée de séjour"), yaxis = list(title = "Séjours"),
          margin = list(l = 10, r = 10, t = 10, b = 50)
        )
    })

    output$voie_plot <- plotly::renderPlotly({
      e <- etat()
      col_v <- dash_col(e$d, c("voie_administration"))
      if (is.null(col_v)) return(dash_vide("Voie d'administration non disponible"))
      v <- as.character(e$d[[col_v]])
      v <- v[!is.na(v) & nzchar(v)]
      if (length(v) == 0) return(dash_vide("Voie d'administration non renseignée"))
      g <- data.frame(voie = v) |> dplyr::count(voie) |> dplyr::arrange(dplyr::desc(n))
      plotly::plot_ly(g, labels = ~voie, values = ~n, type = "pie", hole = 0.45,
                      textinfo = "label+percent") |>
        plotly::layout(showlegend = FALSE,
                       margin = list(l = 20, r = 20, t = 20, b = 20))
    })

    output$trt_district <- DT::renderDT({
      e <- etat()
      d <- e$d
      col_d <- e$col_d
      shiny::req(col_d)
      conf <- e$conforme
      g <- data.frame(
        District = as.character(d[[col_d]]),
        Consultations = 1,
        Traites = as.numeric(nzchar(e$trt)),
        Evaluables = as.numeric(!is.na(conf)),
        Conformes = as.numeric(ifelse(is.na(conf), 0, conf)),
        Hospitalisations = as.numeric(e$hosp)
      ) |>
        dplyr::group_by(District) |>
        dplyr::summarise(dplyr::across(dplyr::everything(), ~ sum(.x, na.rm = TRUE)),
                         .groups = "drop") |>
        dplyr::mutate(`Conformité %` = ifelse(Evaluables > 0,
                        round(100 * Conformes / Evaluables, 1), NA))
      DT::datatable(
        g, rownames = FALSE,
        colnames = c("District", "Consultations", "Traités", "Évaluables",
                     "Conformes", "Hospitalisations", "Conformité (%)"),
        options = list(pageLength = 10, dom = "t"),
        class = "table-striped table-hover table-sm"
      ) |>
        DT::formatStyle(
          "Conformité %",
          backgroundColor = DT::styleInterval(c(80, 95),
            c("#fadbd8", "#fdebd0", "#d5f5e3"))
        )
    })
  })
}
