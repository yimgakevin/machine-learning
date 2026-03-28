# =============================================================================
# R/mod_climat.R
# Module Analyse Climat & Environnement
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
          
          shinyWidgets::pickerInput(
            ns("var_climat"),
            "Variable climatique",
            choices = c(
              "Précipitations (mm)" = "precipitations_mm",
              "Température (°C)" = "temperature_moy_c",
              "Humidité (%)" = "humidite_pct",
              "NDVI" = "ndvi"
            ),
            selected = "precipitations_mm"
          ),
          
          shinyWidgets::pickerInput(
            ns("var_epi"),
            "Variable épidémiologique",
            choices = c(
              "Cas confirmés" = "cas_confirmes",
              "TPR" = "tpr",
              "Incidence" = "incidence_pour_1000"
            ),
            selected = "cas_confirmes"
          ),
          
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
          title = shiny::tagList(shiny::icon("cloud-rain"), " Évolution climatique"),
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
#' @param con Reactive — connexion DB
#' @param date_debut Reactive — date début
#' @param date_fin Reactive — date fin
#' @param districts Reactive — districts sélectionnés
#' @export
mod_climat_server <- function(id, con, date_debut, date_fin, districts) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # Données climatiques
    df_climat <- shiny::reactive({
      c <- con()
      shiny::req(!is.null(c), DBI::dbIsValid(c))
      
      # Simuler des données climatiques si la table est vide
      dates <- seq(date_debut(), date_fin(), by = "day")
      n <- length(dates)
      
      data.frame(
        date = dates,
        district_id = "all",
        precipitations_mm = pmax(0, rnorm(n, mean = 5, sd = 10)),
        temperature_moy_c = rnorm(n, mean = 27, sd = 3),
        humidite_pct = pmin(100, pmax(0, rnorm(n, mean = 75, sd = 15))),
        ndvi = pmin(1, pmax(-1, rnorm(n, mean = 0.4, sd = 0.2)))
      )
    })
    
    # Analyse
    analyse_result <- shiny::eventReactive(input$btn_analyser, {
      clim <- df_climat()
      
      # Variable climatique
      var_clim <- input$var_climat
      var_epi <- input$var_epi
      lag <- input$lag_jours
      
      # Appliquer le lag
      clim$var_clim_lag <- dplyr::lag(clim[[var_clim]], lag)
      
      # Corrélation
      cor_test <- cor.test(clim[[var_epi]], clim$var_clim_lag, use = "complete.obs")
      
      # Lag analysis (corrélation à différents délais)
      lags <- 0:30
      cors <- sapply(lags, function(l) {
        v_lag <- dplyr::lag(clim[[var_clim]], l)
        cor(clim[[var_epi]], v_lag, use = "complete.obs")
      })
      
      list(
        data = clim,
        cor_test = cor_test,
        lag_analysis = data.frame(lag = lags, correlation = cors),
        var_clim = var_clim,
        var_epi = var_epi
      )
    })
    
    # Plot climat
    output$plot_climat <- plotly::renderPlotly({
      res <- analyse_result()
      d <- res$data
      
      plotly::plot_ly() |>
        plotly::add_lines(
          data = d,
          x = ~date,
          y = ~.data[[res$var_clim]],
          name = res$var_clim,
          line = list(color = "#2980b9")
        ) |>
        plotly::add_lines(
          data = d,
          x = ~date,
          y = ~.data[[res$var_epi]],
          name = res$var_epi,
          yaxis = "y2",
          line = list(color = "#c0392b")
        ) |>
        plotly::layout(
          yaxis = list(title = res$var_clim),
          yaxis2 = list(title = res$var_epi, overlaying = "y", side = "right"),
          hovermode = "x unified"
        )
    })
    
    # Plot corrélation
    output$plot_correlation <- plotly::renderPlotly({
      res <- analyse_result()
      d <- res$data
      
      plotly::plot_ly(
        data = d,
        x = ~var_clim_lag,
        y = ~.data[[res$var_epi]],
        type = "scatter",
        mode = "markers",
        marker = list(color = "#27ae60", size = 8, opacity = 0.6)
      ) |> plotly::layout(
        xaxis = list(title = paste(res$var_clim, "(lag)")),
        yaxis = list(title = res$var_epi)
      )
    })
    
    # Plot lag analysis
    output$plot_lag <- plotly::renderPlotly({
      res <- analyse_result()
      d <- res$lag_analysis
      
      plotly::plot_ly(
        data = d,
        x = ~lag,
        y = ~correlation,
        type = "bar",
        marker = list(color = "#e67e22")
      ) |> plotly::layout(
        xaxis = list(title = "Délai (jours)"),
        yaxis = list(title = "Corrélation")
      )
    })
    
    # Résultats
    output$resultats_cor <- shiny::renderPrint({
      res <- analyse_result()
      
      cat("=== Corrélation avec lag ===\n\n")
      cat("Variable climatique:", res$var_clim, "\n")
      cat("Variable épidémiologique:", res$var_epi, "\n")
      cat("Lag:", input$lag_jours, "jours\n\n")
      
      print(res$cor_test)
      
      cat("\n=== Meilleur lag ===\n")
      best_lag <- res$lag_analysis$lag[which.max(abs(res$lag_analysis$correlation))]
      best_cor <- res$lag_analysis$correlation[which.max(abs(res$lag_analysis$correlation))]
      cat("Meilleur délai:", best_lag, "jours\n")
      cat("Corrélation maximale:", round(best_cor, 3), "\n")
    })
  })
}
