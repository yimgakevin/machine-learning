# =============================================================================
# R/dashboard_tab_clinique.R
# SOUS-VUE 4 — PROFIL CLINIQUE ET HÉMATOLOGIQUE
#
# Température, fièvre (≥ 38 °C axillaire), hémoglobine, prévalence et
# sévérité de l'anémie (seuils OMS par population), analyses croisées
# paludisme×anémie, paludisme×fièvre, densité×hémoglobine.
#
# Seuils OMS anémie (g/dL) : Hb < 13 hommes, < 12 femmes non enceintes,
# < 11 femmes enceintes ; sévérité : léger 10–12.9, modéré 7–9.9, sévère < 7
# (s'applique aux femmes enceintes et enfants selon OMS — adapté ici à
# l'ensemble de la population par sexe/grossesse).
# =============================================================================

#' @export
dash_clinique_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::fluidRow(
    shiny::uiOutput(ns("kpi_clinique")),
    shiny::column(6,
      bs4Dash::bs4Card(
        title = shiny::tagList(shiny::icon("temperature-full"),
                               " Distribution de la température axillaire"),
        status = "danger", solidHeader = TRUE, width = 12,
        plotly::plotlyOutput(ns("temp_plot"), height = "330px")
      )
    ),
    shiny::column(6,
      bs4Dash::bs4Card(
        title = shiny::tagList(shiny::icon("droplet"),
                               " Distribution de l'hémoglobine selon le sexe"),
        status = "info", solidHeader = TRUE, width = 12,
        plotly::plotlyOutput(ns("hb_plot"), height = "330px")
      )
    ),
    shiny::column(6,
      bs4Dash::bs4Card(
        title = shiny::tagList(shiny::icon("circle-half-stroke"),
                               " Sévérité de l'anémie"),
        status = "warning", solidHeader = TRUE, width = 12,
        plotly::plotlyOutput(ns("anemie_sev"), height = "330px")
      )
    ),
    shiny::column(6,
      bs4Dash::bs4Card(
        title = shiny::tagList(shiny::icon("link"),
                               " Hémoglobine selon le statut paludisme"),
        status = "primary", solidHeader = TRUE, width = 12,
        shiny::p(class = "text-muted small",
                 "Comparaison de l'hémoglobine médiane entre cas confirmés et non confirmés."),
        plotly::plotlyOutput(ns("hb_paludisme"), height = "300px")
      )
    )
  )
}

#' @export
dash_clinique_server <- function(id, data) {
  shiny::moduleServer(id, function(input, output, session) {

    etat <- shiny::reactive({
      d <- data()
      shiny::req(is.data.frame(d), nrow(d) > 0)
      col_hb <- dash_col(d, c("hemoglobine_g_dl"))
      col_temp <- dash_col(d, c("temperature_axillaire_c"))

      hb <- if (!is.null(col_hb)) suppressWarnings(as.numeric(d[[col_hb]])) else rep(NA_real_, nrow(d))
      temp <- if (!is.null(col_temp)) suppressWarnings(as.numeric(d[[col_temp]])) else rep(NA_real_, nrow(d))
      fievre <- !is.na(temp) & temp >= 38
      seuil <- dash_seuil_anemie(d$sexe, d$grossesse)
      anemie <- !is.na(hb) & hb < seuil
      # Sévérité OMS (bandes fixes) : sévère <7 ; modérée 7–9.9 ; légère ≥10
      sev <- cut(hb, breaks = c(-Inf, 7, 10, Inf),
                 labels = c("Sévère (<7)", "Modérée (7–9.9)", "Légère (≥10)"))
      sev[!anemie] <- NA

      pos <- if ("cas_positif" %in% names(d)) d$cas_positif %in% 1 else
        (dash_positif(d[[dash_col(d, c("test_TDR", "tdr"))]]) |
           dash_positif(d[[dash_col(d, c("goutte_epaisse"))]]))

      list(d = d, hb = hb, temp = temp, fievre = fievre,
           anemie = anemie, sev = sev, pos = pos, seuil = seuil)
    })

    output$kpi_clinique <- shiny::renderUI({
      e <- etat()
      n <- sum(!is.na(e$temp))
      n_fievre <- sum(e$fievre, na.rm = TRUE)
      n_hb <- sum(!is.na(e$hb))
      n_anemie <- sum(e$anemie, na.rm = TRUE)
      shiny::fluidRow(
        shiny::column(3, dash_kpi_card(
          dash_fmt(n_fievre), "Fièvre (≥ 38 °C)", "temperature-high", "danger",
          complement = if (n > 0) paste0("sur ", dash_fmt(n), " mesurées") else NULL,
          definition = "Température axillaire ≥ 38 °C. Seuil adapté à la mesure axillaire."
        )),
        shiny::column(3, dash_kpi_card(
          if (n > 0) paste0(round(100 * n_fievre / n, 1), "%") else "—",
          "Proportion de fièvre", "virus", "warning",
          definition = "Fièvre / températures mesurées."
        )),
        shiny::column(3, dash_kpi_card(
          if (n_hb > 0) paste0(round(100 * n_anemie / n_hb, 1), "%") else "—",
          "Prévalence de l'anémie", "droplet", "secondary",
          complement = if (n_hb > 0) paste0(n_anemie, " / ", dash_fmt(n_hb), " dosées") else NULL,
          definition = "Hb < seuil OMS selon sexe et grossesse (13/12/11 g/dL)."
        )),
        shiny::column(3, dash_kpi_card(
          if (n_hb > 0) paste0(round(stats::median(e$hb, na.rm = TRUE), 1), " g/dL") else "—",
          "Hémoglobine médiane", "chart-simple", "info",
          definition = "Médiane de l'hémoglobine sur les dosages disponibles."
        ))
      )
    })

    output$temp_plot <- plotly::renderPlotly({
      e <- etat()
      t <- e$temp[!is.na(e$temp)]
      shiny::req(length(t) > 0)
      g <- data.frame(temp = t) |>
        dplyr::mutate(plage = cut(temp, breaks = c(-Inf, 37, 38, 39, 40, Inf),
                                  labels = c("< 37", "37–37.9", "38–38.9",
                                             "39–39.9", "≥ 40")))
      g <- g |> dplyr::count(plage)
      plotly::plot_ly(g, x = ~plage, y = ~n, type = "bar",
                      marker = list(color = PAL_NEG)) |>
        plotly::layout(
          xaxis = list(title = "Plage de température (°C)"),
          yaxis = list(title = "Effectif"),
          margin = list(l = 10, r = 10, t = 10, b = 60)
        )
    })

    output$hb_plot <- plotly::renderPlotly({
      e <- etat()
      shiny::req("sexe" %in% names(e$d))
      g <- data.frame(hb = e$hb, sexe = toupper(as.character(e$d$sexe))) |>
        tidyr::drop_na(hb, sexe) |>
        dplyr::mutate(sexe = dplyr::if_else(sexe == "F", "Féminin", "Masculin"))
      shiny::req(nrow(g) > 0)
      plotly::plot_ly(g, x = ~sexe, y = ~hb, type = "box",
                      color = ~sexe,
                      colors = c("Féminin" = PAL_POS, "Masculin" = PAL_INFO),
                      boxpoints = "outliers") |>
        plotly::layout(
          xaxis = list(title = ""), yaxis = list(title = "Hémoglobine (g/dL)"),
          showlegend = FALSE,
          margin = list(l = 10, r = 10, t = 10, b = 40)
        )
    })

    output$anemie_sev <- plotly::renderPlotly({
      e <- etat()
      g <- data.frame(sev = as.character(e$sev)) |>
        dplyr::filter(!is.na(sev), sev != "NA") |>
        dplyr::count(sev)
      if (nrow(g) == 0) return(dash_vide("Hémoglobine non disponible"))
      plotly::plot_ly(g, labels = ~sev, values = ~n, type = "pie", hole = 0.45,
                      textinfo = "label+value+percent",
                      marker = list(colors = c(PAL_NEG, PAL_WARN, "#f5cba7"))) |>
        plotly::layout(showlegend = FALSE,
                       margin = list(l = 20, r = 20, t = 20, b = 20))
    })

    output$hb_paludisme <- plotly::renderPlotly({
      e <- etat()
      g <- data.frame(hb = e$hb, pos = e$pos) |>
        tidyr::drop_na(hb) |>
        dplyr::mutate(statut = dplyr::if_else(pos, "Cas confirmés", "Non confirmés"))
      shiny::req(nrow(g) > 0)
      med <- tapply(g$hb, g$statut, stats::median, na.rm = TRUE)
      plotly::plot_ly(g, x = ~statut, y = ~hb, type = "box",
                      color = ~statut,
                      colors = c("Cas confirmés" = PAL_NEG, "Non confirmés" = PAL_POS),
                      boxpoints = FALSE) |>
        plotly::layout(
          xaxis = list(title = ""), yaxis = list(title = "Hémoglobine (g/dL)"),
          annotations = lapply(names(med), function(nm) {
            list(x = nm, y = med[[nm]], text = paste0("méd. ", round(med[[nm]], 1)),
                 showarrow = FALSE, yshift = 12)
          }),
          showlegend = FALSE,
          margin = list(l = 10, r = 10, t = 10, b = 40)
        )
    })
  })
}
