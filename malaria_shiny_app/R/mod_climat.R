# =============================================================================
# R/mod_climat.R
# Module Analyse Climat & Corrélation entre variables
# Série quotidienne agrégée depuis le df central gaté ; si des données
# climatiques sont importées (table donnees_climat), la variable X devient
# la météo jointe par date. Lag appliqué sur la série agrégée (périodes).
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
            "Délai (lag, en périodes de la série)",
            min = 0, max = 60, value = 14
          ),

          shiny::p(class = "text-muted small",
            "Corrélation sur la série quotidienne agrégée (tous districts). ",
            "Si des données climatiques sont importées (table ",
            shiny::code("donnees_climat"), "), la variable X propose la météo ",
            "jointe par date ; sinon X/Y portent sur les variables importées."),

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
#' @param df Reactive — tibble de cas (source centrale gatée, jamais la BDD directe)
#' @param con Connexion DB (données climatiques importées, peut être NULL)
#' @param date_debut Reactive date début
#' @param date_fin Reactive date fin
#' @export
mod_climat_server <- function(id, df, con = NULL, date_debut = NULL,
                              date_fin = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    cols_climat <- c("precipitations_mm", "temperature_moy_c",
                     "temperature_min_c", "temperature_max_c",
                     "humidite_pct", "ndvi")

    # Données climatiques importées (table donnees_climat), si disponibles
    source_climat <- shiny::reactive({
      if (is.null(con) ||
          !isTRUE(tryCatch(DBI::dbIsValid(con), error = function(e) FALSE)))
        return(NULL)
      dd  <- tryCatch(date_debut(), error = function(e) NULL)
      dff <- tryCatch(date_fin(), error = function(e) NULL)
      if (is.null(dd) || is.null(dff)) return(NULL)
      tryCatch(requeter_climat(con, dd, dff), error = function(e) NULL)
    })

    # Série quotidienne agrégée : cas du df central (+ météo jointe si présente)
    series <- shiny::reactive({
      tryCatch({
        d <- df()
        shiny::req(is.data.frame(d), nrow(d) > 0, "date" %in% names(d))
        d$.date <- tryCatch(as.Date(d[["date"]]), error = function(e) NULL)
        shiny::req(!is.null(d$.date))
        cols_somme <- intersect(
          c("cas_confirmes", "cas_testes", "deces", "cas_hospitalises"),
          names(d))
        cols_moy <- intersect("tpr", names(d))

        cas_agg <- d |>
          dplyr::group_by(.date) |>
          dplyr::summarise(
            dplyr::across(dplyr::all_of(cols_somme),
                          ~sum(.x, na.rm = TRUE), .names = "{.col}"),
            dplyr::across(dplyr::all_of(cols_moy),
                          ~mean(.x, na.rm = TRUE), .names = "{.col}"),
            .groups = "drop") |>
          dplyr::rename(date = .date) |>
          dplyr::arrange(date)

        clim <- source_climat()
        clim_cols <- intersect(cols_climat, names(clim %||% list()))
        if (!is.null(clim) && nrow(clim) > 0 && length(clim_cols) > 0) {
          clim_agg <- clim |>
            dplyr::group_by(date) |>
            dplyr::summarise(
              dplyr::across(dplyr::all_of(clim_cols),
                            ~mean(.x, na.rm = TRUE), .names = "{.col}"),
              .groups = "drop") |>
            dplyr::arrange(date)
          fusion <- dplyr::inner_join(cas_agg, clim_agg, by = "date")
          if (nrow(fusion) > 0) {
            attr(fusion, "avec_climat") <- TRUE
            return(fusion)
          }
        }
        cas_agg
      }, shiny.silent.error = function(e) NULL,
         error = function(e) {
           logger::log_error("[CLIMAT] construction de la série : {conditionMessage(e)}")
           NULL
         })
    })

    # Sélecteurs dynamiques (X : météo si jointe, sinon variables des cas)
    output$var_x_ui <- shiny::renderUI({
      s <- series()
      shiny::req(!is.null(s), nrow(s) > 0)
      toutes <- setdiff(names(s), "date")
      cols_meteo <- intersect(cols_climat, toutes)
      choix_x <- if (length(cols_meteo) > 0) cols_meteo else toutes
      def <- intersect(c("temperature_moy_c", "precipitations_mm",
                         "humidite_pct"), choix_x)[1]
      if (is.na(def)) def <- choix_x[1]
      shinyWidgets::pickerInput(
        ns("var_climat"), "Variable X (climat ou météo)",
        choices = choix_x, selected = def,
        options = list(`live-search` = TRUE)
      )
    })

    output$var_y_ui <- shiny::renderUI({
      s <- series()
      shiny::req(!is.null(s), nrow(s) > 0)
      toutes <- setdiff(names(s), "date")
      choix_y <- setdiff(toutes, intersect(cols_climat, toutes))
      if (length(choix_y) == 0) choix_y <- toutes
      def <- intersect("cas_confirmes", choix_y)[1]
      if (is.na(def)) def <- choix_y[1]
      shinyWidgets::pickerInput(
        ns("var_epi"), "Variable Y (épidémiologique)",
        choices = choix_y, selected = def,
        options = list(`live-search` = TRUE)
      )
    })

    # Analyse
    analyse_result <- shiny::eventReactive(input$btn_analyser, {
      s <- tryCatch(series(), shiny.silent.error = function(e) NULL)
      if (is.null(s) || nrow(s) < 10) {
        notify_warn(paste(
          "Série insuffisante : importez des données d'abord",
          "(au moins 10 dates requises pour la corrélation)."))
        return(NULL)
      }
      var_clim <- input$var_climat
      var_epi  <- input$var_epi
      lag_val  <- suppressWarnings(as.integer(input$lag_jours %||% 14))
      if (is.na(lag_val)) lag_val <- 14L
      lag_val <- max(0L, lag_val)
      if (is.null(var_clim) || is.null(var_epi) ||
          !var_clim %in% names(s) || !var_epi %in% names(s)) {
        notify_warn("Choisissez les variables X et Y dans les listes.")
        return(NULL)
      }

      s <- s |> dplyr::arrange(date)
      # Lag sur la série agrégée (périodes journalières si données quotidiennes)
      s$var_clim_lag <- dplyr::lag(s[[var_clim]], lag_val)

      cor_test <- tryCatch(
        stats::cor.test(s[[var_epi]], s$var_clim_lag, use = "complete.obs"),
        error = function(e) NULL)
      lags <- 0:30
      cors <- vapply(lags, function(l) {
        v_lag <- dplyr::lag(s[[var_clim]], l)
        tryCatch(stats::cor(s[[var_epi]], v_lag, use = "complete.obs"),
                 error = function(e) NA_real_)
      }, numeric(1))

      list(
        data = s,
        cor_test = cor_test,
        lag_analysis = data.frame(lag = lags, correlation = cors),
        var_clim = var_clim,
        var_epi = var_epi,
        lag = lag_val,
        avec_climat = isTRUE(attr(s, "avec_climat"))
      )
    })

    res_reactif <- function() {
      tryCatch(analyse_result(), shiny.silent.error = function(e) NULL)
    }

    # Plots (vecteurs explicites, étiquettes depuis le résultat stocké)
    output$plot_climat <- plotly::renderPlotly({
      res <- res_reactif()
      shiny::validate(shiny::need(!is.null(res),
        "Cliquez sur 'Analyser la corrélation' pour lancer l'analyse."))
      d <- res$data
      plotly::plot_ly() |>
        plotly::add_lines(
          x = d$date, y = d[[res$var_clim]], name = res$var_clim,
          line = list(color = "#2980b9")) |>
        plotly::add_lines(
          x = d$date, y = d[[res$var_epi]], name = res$var_epi,
          yaxis = "y2", line = list(color = "#c0392b")) |>
        plotly::layout(
          yaxis = list(title = res$var_clim),
          yaxis2 = list(title = res$var_epi, overlaying = "y", side = "right"),
          hovermode = "x unified")
    })

    output$plot_correlation <- plotly::renderPlotly({
      res <- res_reactif()
      shiny::validate(shiny::need(!is.null(res),
        "Cliquez sur 'Analyser la corrélation' pour lancer l'analyse."))
      d <- res$data
      plotly::plot_ly(
        x = d$var_clim_lag, y = d[[res$var_epi]],
        type = "scatter", mode = "markers",
        marker = list(color = "#1C9950", size = 8, opacity = 0.6)
      ) |> plotly::layout(
        xaxis = list(title = paste(res$var_clim, "(lagué)")),
        yaxis = list(title = res$var_epi))
    })

    output$plot_lag <- plotly::renderPlotly({
      res <- res_reactif()
      shiny::validate(shiny::need(!is.null(res),
        "Cliquez sur 'Analyser la corrélation' pour lancer l'analyse."))
      d <- res$lag_analysis
      plotly::plot_ly(
        data = d, x = ~lag, y = ~correlation,
        type = "bar", marker = list(color = "#e67e22")
      ) |> plotly::layout(
        xaxis = list(title = "Délai (périodes)"),
        yaxis = list(title = "Corrélation"))
    })

    output$resultats_cor <- shiny::renderPrint({
      res <- res_reactif()
      shiny::validate(shiny::need(!is.null(res),
        "Cliquez sur 'Analyser la corrélation' pour lancer l'analyse."))
      cat("=== Corrélation avec lag ===\n\n")
      cat("Variable X:", res$var_clim, "\n")
      cat("Variable Y:", res$var_epi, "\n")
      cat("Lag:", res$lag, "périodes\n\n")
      if (isTRUE(res$avec_climat))
        cat("(Variable X issue des données climatiques importées, jointe par date.)\n\n")
      if (!is.null(res$cor_test)) {
        print(res$cor_test)
      } else {
        cat("Corrélation non calculable : variance nulle ou série trop courte pour ce lag.\n")
      }
      cat("\n=== Meilleur lag ===\n")
      cors <- res$lag_analysis$correlation
      if (any(is.finite(cors))) {
        best_idx <- which.max(abs(cors))
        cat("Meilleur délai:", res$lag_analysis$lag[best_idx], "périodes\n")
        cat("Corrélation maximale:", round(cors[best_idx], 3), "\n")
      } else {
        cat("Aucun lag calculable sur cette série.\n")
      }
    })
  })
}
