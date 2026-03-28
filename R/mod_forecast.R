# =============================================================================
# R/mod_forecast.R
# Module Prévisions Épidémiologiques — Niveau Mondial
# ARIMA · ETS · Holt-Winters · Ensemble · Scénarios d'intervention
# Malaria AI Decision System
# =============================================================================

# ---------------------------------------------------------------------------
# MOTEUR DE PRÉVISION
# ---------------------------------------------------------------------------

#' Prévision ARIMA auto avec détection de saisonnalité
#' @param ts_data ts ou vecteur numérique
#' @param h Horizon de prévision
#' @return list(mean, lower80, upper80, lower95, upper95, model_name)
prevoir_arima <- function(ts_data, h = 12) {
  shiny::req(requireNamespace("forecast", quietly = TRUE))
  fit  <- forecast::auto.arima(ts_data, seasonal = TRUE, stepwise = FALSE,
                                approximation = TRUE)
  prev <- forecast::forecast(fit, h = h, level = c(80, 95))
  list(
    mean       = as.numeric(prev$mean),
    lower80    = as.numeric(prev$lower[, 1]),
    upper80    = as.numeric(prev$upper[, 1]),
    lower95    = as.numeric(prev$lower[, 2]),
    upper95    = as.numeric(prev$upper[, 2]),
    model_name = as.character(fit),
    AIC        = round(fit$aic, 1),
    BIC        = round(fit$bic, 1)
  )
}

#' Prévision ETS (Exponential Smoothing State Space)
prevoir_ets <- function(ts_data, h = 12) {
  shiny::req(requireNamespace("forecast", quietly = TRUE))
  fit  <- forecast::ets(ts_data)
  prev <- forecast::forecast(fit, h = h, level = c(80, 95))
  list(
    mean       = as.numeric(prev$mean),
    lower80    = as.numeric(prev$lower[, 1]),
    upper80    = as.numeric(prev$upper[, 1]),
    lower95    = as.numeric(prev$lower[, 2]),
    upper95    = as.numeric(prev$upper[, 2]),
    model_name = paste0("ETS(", fit$components[1], ",",
                        fit$components[2], ",", fit$components[3], ")"),
    AIC        = round(fit$aic, 1),
    BIC        = round(fit$bic, 1)
  )
}

#' Prévision Holt-Winters (tendance + saisonnalité)
prevoir_hw <- function(ts_data, h = 12) {
  shiny::req(requireNamespace("forecast", quietly = TRUE))
  tryCatch({
    fit  <- stats::HoltWinters(ts_data)
    prev <- forecast::forecast(fit, h = h, level = c(80, 95))
    list(
      mean       = as.numeric(prev$mean),
      lower80    = as.numeric(prev$lower[, 1]),
      upper80    = as.numeric(prev$upper[, 1]),
      lower95    = as.numeric(prev$lower[, 2]),
      upper95    = as.numeric(prev$upper[, 2]),
      model_name = "Holt-Winters",
      AIC        = NA_real_,
      BIC        = NA_real_
    )
  }, error = function(e) prevoir_ets(ts_data, h))
}

#' Ensemble — moyenne pondérée des 3 modèles
prevoir_ensemble <- function(ts_data, h = 12) {
  m1 <- tryCatch(prevoir_arima(ts_data, h), error = function(e) NULL)
  m2 <- tryCatch(prevoir_ets(ts_data, h),   error = function(e) NULL)
  m3 <- tryCatch(prevoir_hw(ts_data, h),    error = function(e) NULL)

  models   <- Filter(Negate(is.null), list(m1, m2, m3))
  n_models <- length(models)
  if (n_models == 0) return(NULL)

  mean_ens <- Reduce("+", lapply(models, `[[`, "mean")) / n_models
  lo80_ens <- Reduce("+", lapply(models, `[[`, "lower80")) / n_models
  hi80_ens <- Reduce("+", lapply(models, `[[`, "upper80")) / n_models
  lo95_ens <- Reduce("+", lapply(models, `[[`, "lower95")) / n_models
  hi95_ens <- Reduce("+", lapply(models, `[[`, "upper95")) / n_models

  list(
    mean       = mean_ens,
    lower80    = lo80_ens,
    upper80    = hi80_ens,
    lower95    = lo95_ens,
    upper95    = hi95_ens,
    model_name = paste0("Ensemble (", n_models, " modèles)"),
    models     = models,
    AIC        = NA_real_,
    BIC        = NA_real_
  )
}

#' Backtesting k-fold temporel
backtester <- function(ts_data, methode = "arima", n_folds = 4L, h = 4L) {
  shiny::req(requireNamespace("forecast", quietly = TRUE))
  n <- length(ts_data)
  if (n < h * 2 + n_folds) return(NULL)

  fn_pred <- switch(methode,
    "arima"    = prevoir_arima,
    "ets"      = prevoir_ets,
    "hw"       = prevoir_hw,
    "ensemble" = prevoir_ensemble,
    prevoir_ets
  )

  resultats <- lapply(seq_len(n_folds), function(k) {
    test_end   <- n - (k - 1) * h
    train_end  <- test_end - h
    if (train_end < 10) return(NULL)

    train <- stats::ts(ts_data[seq_len(train_end)],
                       frequency = stats::frequency(ts_data))
    obs   <- ts_data[seq(train_end + 1, min(test_end, n))]

    pred  <- tryCatch(fn_pred(train, length(obs)), error = function(e) NULL)
    if (is.null(pred)) return(NULL)

    mae  <- mean(abs(pred$mean - obs), na.rm = TRUE)
    rmse <- sqrt(mean((pred$mean - obs)^2, na.rm = TRUE))
    mape <- mean(abs((pred$mean - obs) / pmax(obs, 1)) * 100, na.rm = TRUE)

    list(fold = k, MAE = round(mae, 1), RMSE = round(rmse, 1),
         MAPE = round(mape, 1))
  })
  dplyr::bind_rows(Filter(Negate(is.null), resultats))
}


# ===========================================================================
# UI
# ===========================================================================

#' UI du module Prévisions
#' @param id Namespace
#' @export
mod_forecast_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    # ── Panneau de contrôle ────────────────────────────────────────────────
    shiny::fluidRow(
      shiny::column(12,
        bs4Dash::bs4Card(
          status = "primary", solidHeader = FALSE, width = 12,
          collapsible = TRUE,
          shiny::fluidRow(
            shiny::column(2,
              shinyWidgets::pickerInput(
                ns("variable"),
                "Indicateur",
                choices = c(
                  "Cas confirmés"   = "cas_confirmes",
                  "Cas testés"      = "cas_testes",
                  "Décès"           = "deces",
                  "Hospitalisés"    = "cas_hospitalises"
                ),
                selected = "cas_confirmes"
              )
            ),
            shiny::column(2,
              shinyWidgets::pickerInput(
                ns("granularite"),
                "Granularité",
                choices = c("Hebdomadaire" = "week", "Mensuelle" = "month"),
                selected = "month"
              )
            ),
            shiny::column(2,
              shiny::numericInput(ns("horizon"),
                "Horizon (périodes)", 12, min = 2, max = 52, step = 1)
            ),
            shiny::column(2,
              shinyWidgets::pickerInput(
                ns("methode"),
                "Méthode",
                choices = c(
                  "Ensemble (recommandé)" = "ensemble",
                  "ARIMA auto"           = "arima",
                  "ETS"                  = "ets",
                  "Holt-Winters"         = "hw"
                ),
                selected = "ensemble"
              )
            ),
            shiny::column(2,
              shinyWidgets::pickerInput(
                ns("district"),
                "District",
                choices  = c("Total" = ""),
                multiple = FALSE
              )
            ),
            shiny::column(2,
              shiny::br(),
              shiny::actionButton(
                ns("btn_prevision"),
                shiny::tagList(shiny::icon("chart-line"), " Prévoir"),
                class = "btn-success btn-block"
              )
            )
          )
        )
      )
    ),

    # ── Graphique principal ────────────────────────────────────────────────
    shiny::fluidRow(
      shiny::column(9,
        bs4Dash::bs4Card(
          title = shiny::tagList(
            shiny::icon("chart-line"), " Prévision épidémiologique"
          ),
          status = "success", solidHeader = TRUE, width = 12,
          shiny::uiOutput(ns("forecast_subtitle")),
          plotly::plotlyOutput(ns("plot_forecast"), height = "460px"),
          shiny::div(
            class = "d-flex justify-content-end mt-2",
            shiny::downloadButton(ns("dl_forecast_csv"),
              "CSV", class = "btn-sm btn-outline-success mr-2"),
            shiny::downloadButton(ns("dl_forecast_png"),
              "PNG", class = "btn-sm btn-outline-primary")
          )
        )
      ),
      shiny::column(3,
        bs4Dash::bs4Card(
          title = "Performance du modèle",
          status = "info", solidHeader = TRUE, width = 12,
          shiny::uiOutput(ns("model_info")),
          shiny::hr(),
          shiny::h6("Backtesting (validation croisée)"),
          DT::DTOutput(ns("backtest_table"))
        )
      )
    ),

    # ── Scénarios d'intervention ───────────────────────────────────────────
    shiny::fluidRow(
      shiny::column(12,
        bs4Dash::bs4Card(
          title = shiny::tagList(
            shiny::icon("sliders"), " Scénarios d'intervention"
          ),
          status = "warning", solidHeader = TRUE, width = 12,
          collapsible = TRUE, collapsed = FALSE,

          shiny::fluidRow(
            shiny::column(3,
              shiny::h6("Couverture MII (%)"),
              shiny::sliderInput(ns("sc_mii"), NULL, 0, 100, 60),
              shiny::h6("Aspersion intradomiciliaire (%)"),
              shiny::sliderInput(ns("sc_irs"), NULL, 0, 100, 30)
            ),
            shiny::column(3,
              shiny::h6("Traitement ACT (%)"),
              shiny::sliderInput(ns("sc_act"), NULL, 0, 100, 80),
              shiny::h6("TPI/IPTp (%)"),
              shiny::sliderInput(ns("sc_tpi"), NULL, 0, 100, 50)
            ),
            shiny::column(3,
              shiny::h6("Couverture test (%)"),
              shiny::sliderInput(ns("sc_test"), NULL, 0, 100, 70),
              shiny::h6("Délai de mise en œuvre (semaines)"),
              shiny::sliderInput(ns("sc_delai"), NULL, 0, 26, 4)
            ),
            shiny::column(3,
              shiny::br(), shiny::br(),
              shiny::actionButton(
                ns("btn_scenario"),
                shiny::tagList(
                  shiny::icon("play"), " Simuler les scénarios"
                ),
                class = "btn-warning btn-block btn-lg"
              ),
              shiny::br(),
              shiny::uiOutput(ns("scenario_kpi"))
            )
          ),
          shiny::fluidRow(
            shiny::column(12,
              plotly::plotlyOutput(ns("plot_scenarios"), height = "340px")
            )
          )
        )
      )
    ),

    # ── Tableau des prévisions ─────────────────────────────────────────────
    shiny::fluidRow(
      shiny::column(12,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("table"),
            " Tableau détaillé des prévisions"),
          status = "secondary", solidHeader = FALSE, width = 12,
          collapsible = TRUE, collapsed = TRUE,
          DT::DTOutput(ns("forecast_table"))
        )
      )
    )
  )
}


# ===========================================================================
# SERVER
# ===========================================================================

#' Serveur du module Prévisions
#' @param id Namespace
#' @param df Reactive — tibble de cas
#' @param rv_global ReactiveValues global
#' @export
mod_forecast_server <- function(id, df, rv_global) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── Mise à jour des choix ──────────────────────────────────────────────
    shiny::observe({
      d <- df()
      shiny::req(nrow(d) > 0)
      dists <- c("Total" = "", setNames(
        sort(unique(d$district_nom)),
        sort(unique(d$district_nom))
      ))
      shinyWidgets::updatePickerInput(session, "district",
                                      choices = dists, selected = "")
    })

    # ── Série temporelle préparée ─────────────────────────────────────────
    serie_ts <- shiny::reactive({
      d    <- df()
      shiny::req(nrow(d) > 0)
      var  <- input$variable  %||% "cas_confirmes"
      gran <- input$granularite %||% "month"

      if (nzchar(input$district %||% "")) {
        d <- d |> dplyr::filter(district_nom == input$district)
      }

      d_agg <- d |>
        dplyr::mutate(
          periode = lubridate::floor_date(date,
            unit = if (gran == "week") "week" else "month",
            week_start = 1)
        ) |>
        dplyr::group_by(periode) |>
        dplyr::summarise(
          valeur = sum(.data[[var]], na.rm = TRUE),
          .groups = "drop"
        ) |>
        dplyr::arrange(periode)

      freq <- if (gran == "week") 52 else 12
      list(
        data   = d_agg,
        ts_obj = stats::ts(d_agg$valeur, frequency = freq),
        freq   = freq,
        gran   = gran
      )
    })

    # ── Calcul prévision ──────────────────────────────────────────────────
    prev_result <- shiny::eventReactive(input$btn_prevision, {
      serie  <- serie_ts()
      shiny::req(length(serie$ts_obj) >= 12)

      h       <- input$horizon %||% 12L
      methode <- input$methode %||% "ensemble"

      fn <- switch(methode,
        "ensemble" = prevoir_ensemble,
        "arima"    = prevoir_arima,
        "ets"      = prevoir_ets,
        "hw"       = prevoir_hw,
        prevoir_ensemble
      )

      withProgress(message = "Calcul des prévisions…", value = 0.5, {
        prev <- tryCatch(fn(serie$ts_obj, h), error = function(e) {
          shinyWidgets::sendSweetAlert(
            session, "Erreur de prévision", e$message, "error")
          NULL
        })
      })
      shiny::req(prev)

      # Générer les dates futures
      last_date <- max(serie$data$periode)
      unit      <- if (serie$gran == "week") "week" else "month"
      dates_fut <- seq(last_date, by = unit, length.out = h + 1L)[-1L]

      prev$dates_historiques <- serie$data$periode
      prev$valeurs_hist      <- serie$data$valeur
      prev$dates_futures     <- dates_fut
      prev$methode           <- methode
      prev$variable          <- input$variable %||% "cas_confirmes"
      prev
    })

    # ── Sous-titre ─────────────────────────────────────────────────────────
    output$forecast_subtitle <- shiny::renderUI({
      p <- prev_result()
      shiny::req(p)
      shiny::div(
        class = "text-muted small mb-1",
        shiny::icon("info-circle"),
        glue::glue(
          " Modèle : {p$model_name} | AIC : {p$AIC %||% 'N/D'} | ",
          "Horizon : {length(p$mean)} périodes"
        )
      )
    })

    # ── Graphique principal ───────────────────────────────────────────────
    output$plot_forecast <- plotly::renderPlotly({
      p <- prev_result()
      shiny::req(p)

      libelle <- switch(p$variable,
        "cas_confirmes"   = "Cas confirmés",
        "cas_testes"      = "Cas testés",
        "deces"           = "Décès",
        "cas_hospitalises"= "Hospitalisés",
        p$variable
      )

      plotly::plot_ly() |>
        # IC 95%
        plotly::add_ribbons(
          x    = c(p$dates_futures, rev(p$dates_futures)),
          y    = c(p$upper95, rev(p$lower95)),
          fillcolor = "rgba(52,152,219,0.15)",
          line = list(color = "transparent"),
          name = "IC 95%", showlegend = TRUE
        ) |>
        # IC 80%
        plotly::add_ribbons(
          x    = c(p$dates_futures, rev(p$dates_futures)),
          y    = c(p$upper80, rev(p$lower80)),
          fillcolor = "rgba(52,152,219,0.30)",
          line = list(color = "transparent"),
          name = "IC 80%", showlegend = TRUE
        ) |>
        # Historique
        plotly::add_lines(
          x    = p$dates_historiques,
          y    = p$valeurs_hist,
          line = list(color = "#2c3e50", width = 2),
          name = "Historique"
        ) |>
        # Prévision
        plotly::add_lines(
          x    = p$dates_futures,
          y    = p$mean,
          line = list(color = "#27ae60", width = 2.5, dash = "dot"),
          name = "Prévision",
          hovertemplate = "<b>%{x}</b><br>%{y:,.0f}<extra></extra>"
        ) |>
        # Ligne de séparation historique/prévision
        plotly::add_vline(
          x         = as.numeric(min(p$dates_futures)) * 1000,
          line      = list(dash = "dash", color = "grey", width = 1),
          annotation = list(text = "Aujourd'hui", showarrow = FALSE)
        ) |>
        plotly::layout(
          xaxis     = list(title = ""),
          yaxis     = list(title = libelle, rangemode = "tozero"),
          hovermode = "x unified",
          legend    = list(orientation = "h", y = -0.2)
        )
    })

    # ── Infos modèle ──────────────────────────────────────────────────────
    output$model_info <- shiny::renderUI({
      p <- prev_result()
      shiny::req(p)
      shiny::tagList(
        shiny::div(class = "alert alert-success",
          shiny::icon("robot"),
          shiny::strong(paste0(" ", p$model_name))
        ),
        if (!is.null(p$models)) {
          shiny::tagList(
            shiny::h6("Composants ensemble :"),
            shiny::tags$ul(
              lapply(p$models, function(m)
                shiny::tags$li(m$model_name,
                  if (!is.na(m$AIC))
                    paste0(" (AIC: ", m$AIC, ")")
                  else "")
              )
            )
          )
        },
        shiny::div(
          class = "text-muted small",
          "Prévision sur ", length(p$mean), " périodes"
        )
      )
    })

    # ── Backtesting ──────────────────────────────────────────────────────
    output$backtest_table <- DT::renderDT({
      serie <- serie_ts()
      shiny::req(length(serie$ts_obj) >= 20)
      methode <- input$methode %||% "ensemble"

      bt <- tryCatch(
        backtester(serie$ts_obj, methode, n_folds = 4L, h = 3L),
        error = function(e) NULL
      )
      if (is.null(bt) || nrow(bt) == 0) {
        return(DT::datatable(data.frame(
          Message = "Données insuffisantes pour le backtesting")))
      }

      DT::datatable(
        bt,
        options  = list(dom = "t", pageLength = 5),
        rownames = FALSE
      ) |>
        DT::formatRound(c("MAE", "RMSE", "MAPE"), 1) |>
        DT::formatStyle("MAPE",
          backgroundColor = DT::styleInterval(
            c(10, 20), c("#d4edda", "#fff3cd", "#f8d7da")))
    })

    # ── Tableau CSV ──────────────────────────────────────────────────────
    output$forecast_table <- DT::renderDT({
      p <- prev_result()
      shiny::req(p)
      df_out <- tibble::tibble(
        Date       = p$dates_futures,
        Prévision  = round(p$mean, 0),
        `IC80 bas` = round(p$lower80, 0),
        `IC80 haut`= round(p$upper80, 0),
        `IC95 bas` = round(p$lower95, 0),
        `IC95 haut`= round(p$upper95, 0)
      )
      DT::datatable(df_out, rownames = FALSE,
                    options = list(pageLength = 15, scrollX = TRUE)) |>
        DT::formatRound(2:6, 0)
    })

    output$dl_forecast_csv <- shiny::downloadHandler(
      filename = function()
        glue::glue("previsions_malaria_{Sys.Date()}.csv"),
      content  = function(file) {
        p <- prev_result()
        shiny::req(p)
        readr::write_csv(tibble::tibble(
          date      = p$dates_futures,
          prevision = round(p$mean, 0),
          ic95_bas  = round(p$lower95, 0),
          ic95_haut = round(p$upper95, 0),
          modele    = p$model_name
        ), file)
      }
    )

    # ── SCÉNARIOS D'INTERVENTION ──────────────────────────────────────────
    scenario_result <- shiny::eventReactive(input$btn_scenario, {
      p <- tryCatch(prev_result(), error = function(e) NULL)
      shiny::req(p)

      # Efficacités standards (littérature OMS)
      eff <- list(
        mii  = 0.28,   # 28% réduction transmission (Cochrane)
        irs  = 0.23,   # 23% (WHO position statement)
        act  = 0.19,   # 19% (traitements précoces)
        tpi  = 0.30,   # 30% (chez femmes enceintes, proxy)
        test = 0.12    # 12% (amélioration triage)
      )

      impact <- 1 - prod(c(
        1 - eff$mii  * (input$sc_mii  / 100),
        1 - eff$irs  * (input$sc_irs  / 100),
        1 - eff$act  * (input$sc_act  / 100),
        1 - eff$tpi  * (input$sc_tpi  / 100),
        1 - eff$test * (input$sc_test / 100)
      ))

      delai  <- input$sc_delai %||% 4L
      h      <- length(p$mean)

      # Courbe de montée en puissance progressive
      rampe    <- pmin(1, seq(0, 1, length.out = h) * h / pmax(1, delai))
      scenario <- p$mean * (1 - impact * rampe)

      cas_evites   <- round(sum(pmax(0, p$mean - scenario)))
      deces_evites <- round(cas_evites * 0.015)  # CFR 1.5%

      list(
        baseline     = p$mean,
        scenario     = scenario,
        dates        = p$dates_futures,
        cas_evites   = cas_evites,
        deces_evites = deces_evites,
        impact_pct   = round(impact * 100, 1)
      )
    })

    output$plot_scenarios <- plotly::renderPlotly({
      s <- scenario_result()
      shiny::req(s)

      plotly::plot_ly(x = s$dates) |>
        plotly::add_lines(
          y    = s$baseline,
          line = list(color = "#c0392b", width = 2, dash = "dash"),
          name = "Sans intervention"
        ) |>
        plotly::add_lines(
          y    = s$scenario,
          line = list(color = "#27ae60", width = 2.5),
          name = "Avec interventions"
        ) |>
        plotly::add_ribbons(
          ymin = s$scenario, ymax = s$baseline,
          fillcolor = "rgba(39,174,96,0.15)",
          line = list(color = "transparent"),
          name = "Cas évités", showlegend = TRUE
        ) |>
        plotly::layout(
          xaxis     = list(title = ""),
          yaxis     = list(title = "Cas confirmés prévus",
                           rangemode = "tozero"),
          hovermode = "x unified",
          legend    = list(orientation = "h", y = -0.2)
        )
    })

    output$scenario_kpi <- shiny::renderUI({
      s <- scenario_result()
      shiny::req(s)
      shiny::tagList(
        shiny::div(class = "alert alert-success",
          shiny::icon("shield-halved"),
          shiny::br(),
          shiny::strong(paste0(scales::comma(s$cas_evites),
                               " cas évités")),
          shiny::br(),
          shiny::strong(paste0(scales::comma(s$deces_evites),
                               " décès évités")),
          shiny::br(),
          shiny::em(paste0("Réduction estimée : ", s$impact_pct, "%"))
        )
      )
    })
  })
}
