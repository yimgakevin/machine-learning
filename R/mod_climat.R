# =============================================================================
# R/mod_climat.R
# Module Analyse Climat & Corrélation entre variables
# Entièrement dynamique — s'adapte aux colonnes importées
# Malaria AI Decision System
# =============================================================================

#' UI du module Climat
#' @param id Namespace Shiny
#' @export
mod_climat_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::fluidRow(
      shiny::column(3,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("sliders"), " Variables"),
          status = "primary", solidHeader = TRUE, width = 12,

          shiny::uiOutput(ns("var_x_ui")),
          shiny::uiOutput(ns("var_y_ui")),

          shiny::hr(),

          shiny::sliderInput(
            ns("lag_jours"),
            "Délai (lag) en jours",
            min = 0, max = 60, value = 14
          ),

          shiny::hr(),

          shiny::actionButton(
            ns("btn_analyser"),
            "Analyser la corrélation",
            icon = shiny::icon("play"),
            class = "btn-primary btn-block"
          )
        )
      ),

      shiny::column(9,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("chart-line"), " Évolution temporelle"),
          status = "info", solidHeader = TRUE, width = 12,
          plotly::plotlyOutput(ns("plot_climat"), height = "350px")
        )
      )
    ),

    shiny::fluidRow(
      shiny::column(6,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("chart-line"), " Corrélation"),
          status = "success", solidHeader = TRUE, width = 12,
          plotly::plotlyOutput(ns("plot_correlation"), height = "350px")
        )
      ),
      shiny::column(6,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("chart-line"), " Lag analysis"),
          status = "warning", solidHeader = TRUE, width = 12,
          plotly::plotlyOutput(ns("plot_lag"), height = "350px")
        )
      )
    ),

    shiny::fluidRow(
      shiny::column(12,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("table"), " Résultats de corrélation"),
          status = "secondary", solidHeader = FALSE, width = 12,
          shiny::verbatimTextOutput(ns("resultats_cor"))
        )
      )
    )
  )
}

#' Serveur du module Climat
#' @param id Namespace
#' @param con Connexion DB (peut être NULL)
#' @param date_debut Reactive date début
#' @param date_fin Reactive date fin
#' @export
mod_climat_server <- function(id, con = NULL, date_debut = NULL, date_fin = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Données via la connexion DB ou vide
    df_data <- shiny::reactive({
      if (is.null(con) || !DBI::dbIsValid(con)) return(tibble::tibble())
      tryCatch({
        dd <- date_debut()
        df <- date_fin()
        requeter_cas(con, dd, df)
      }, error = function(e) tibble::tibble())
    })

    # Sélecteurs dynamiques
    output$var_x_ui <- shiny::renderUI({
      d <- df_data()
      shiny::req(is.data.frame(d), nrow(d) > 0)
      cols_num <- names(d)[sapply(d, is.numeric)]
      shinyWidgets::pickerInput(
        ns("var_climat"), "Variable X",
        choices = cols_num,
        selected = if (length(cols_num) > 0) cols_num[1] else NULL,
        options = list(`live-search` = TRUE)
      )
    })

    output$var_y_ui <- shiny::renderUI({
      d <- df_data()
      shiny::req(is.data.frame(d), nrow(d) > 0)
      cols_num <- names(d)[sapply(d, is.numeric)]
      shinyWidgets::pickerInput(
        ns("var_epi"), "Variable Y",
        choices = cols_num,
        selected = if (length(cols_num) > 1) cols_num[2] else cols_num[1],
        options = list(`live-search` = TRUE)
      )
    })

    # Trouver la colonne date dynamiquement
    date_col_r <- shiny::reactive({
      d <- df_data()
      shiny::req(is.data.frame(d), nrow(d) > 0)
      dc <- names(d)[sapply(d, function(x) inherits(x, "Date") || inherits(x, "POSIXt"))]
      if (length(dc) == 0) {
        dc <- names(d)[grepl("date|jour|day", names(d), ignore.case = TRUE)]
      }
      if (length(dc) > 0) dc[1] else NULL
    })

    # Analyse
    analyse_result <- shiny::eventReactive(input$btn_analyser, {
      d <- df_data()
      shiny::req(nrow(d) > 0)

      var_clim <- input$var_climat
      var_epi <- input$var_epi
      lag_val <- input$lag_jours
      shiny::req(var_clim, var_epi, var_clim %in% names(d), var_epi %in% names(d))

      dc <- date_col_r()
      if (!is.null(dc)) {
        d <- d |> dplyr::arrange(.data[[dc]])
      }

      # Appliquer le lag
      d$var_clim_lag <- dplyr::lag(d[[var_clim]], lag_val)

      # Corrélation
      cor_test <- tryCatch(
        cor.test(d[[var_epi]], d$var_clim_lag, use = "complete.obs"),
        error = function(e) NULL
      )

      # Lag analysis
      lags <- 0:30
      cors <- sapply(lags, function(l) {
        v_lag <- dplyr::lag(d[[var_clim]], l)
        tryCatch(cor(d[[var_epi]], v_lag, use = "complete.obs"), error = function(e) NA)
      })

      list(
        data = d,
        cor_test = cor_test,
        lag_analysis = data.frame(lag = lags, correlation = cors),
        var_clim = var_clim,
        var_epi = var_epi,
        date_col = dc
      )
    })

    # Plots
    output$plot_climat <- plotly::renderPlotly({
      res <- analyse_result()
      d <- res$data
      x_var <- if (!is.null(res$date_col)) res$date_col else seq_len(nrow(d))

      plotly::plot_ly() |>
        plotly::add_lines(
          data = d, x = if (!is.null(res$date_col)) ~.data[[res$date_col]] else ~seq_len(nrow(d)),
          y = ~.data[[res$var_clim]], name = res$var_clim,
          line = list(color = "#2980b9")
        ) |>
        plotly::add_lines(
          data = d, x = if (!is.null(res$date_col)) ~.data[[res$date_col]] else ~seq_len(nrow(d)),
          y = ~.data[[res$var_epi]], name = res$var_epi,
          yaxis = "y2", line = list(color = "#c0392b")
        ) |>
        plotly::layout(
          yaxis = list(title = res$var_clim),
          yaxis2 = list(title = res$var_epi, overlaying = "y", side = "right"),
          hovermode = "x unified"
        )
    })

    output$plot_correlation <- plotly::renderPlotly({
      res <- analyse_result()
      d <- res$data
      plotly::plot_ly(
        data = d, x = ~var_clim_lag, y = ~.data[[res$var_epi]],
        type = "scatter", mode = "markers",
        marker = list(color = "#1C9950", size = 8, opacity = 0.6)
      ) |> plotly::layout(
        xaxis = list(title = paste(res$var_clim, "(lag)")),
        yaxis = list(title = res$var_epi)
      )
    })

    output$plot_lag <- plotly::renderPlotly({
      res <- analyse_result()
      d <- res$lag_analysis
      plotly::plot_ly(
        data = d, x = ~lag, y = ~correlation,
        type = "bar", marker = list(color = "#e67e22")
      ) |> plotly::layout(
        xaxis = list(title = "Délai (jours)"),
        yaxis = list(title = "Corrélation")
      )
    })

    output$resultats_cor <- shiny::renderPrint({
      res <- analyse_result()
      cat("=== Corrélation avec lag ===\n\n")
      cat("Variable X:", res$var_clim, "\n")
      cat("Variable Y:", res$var_epi, "\n")
      cat("Lag:", input$lag_jours, "jours\n\n")
      if (!is.null(res$cor_test)) print(res$cor_test)
      cat("\n=== Meilleur lag ===\n")
      best_idx <- which.max(abs(res$lag_analysis$correlation))
      cat("Meilleur délai:", res$lag_analysis$lag[best_idx], "jours\n")
      cat("Corrélation maximale:", round(res$lag_analysis$correlation[best_idx], 3), "\n")
    })
  })
}
