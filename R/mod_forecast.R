# =============================================================================
# R/mod_forecast.R
# Module Prévisions Épidémiologiques — Niveau Mondial
# ARIMA · ETS · Holt-Winters · Ensemble · Scénarios d'intervention
# Calcul ASYNCHRONE via future + promises (non-bloquant)
# =============================================================================


# =============================================================================
# MOTEUR DE PRÉVISION
# (Fonctions pures — sans dépendances Shiny pour compatibilité workers)
# =============================================================================

#' Prévision ARIMA auto avec détection de saisonnalité
#' @param ts_data ts ou vecteur numérique
#' @param h Horizon de prévision
#' @return list(mean, lower80, upper80, lower95, upper95, model_name, AIC, BIC)
prevoir_arima <- function(ts_data, h = 12) {
  if (!requireNamespace("forecast", quietly = TRUE))
    stop("Package 'forecast' requis pour ARIMA.")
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
  if (!requireNamespace("forecast", quietly = TRUE))
    stop("Package 'forecast' requis pour ETS.")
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
  if (!requireNamespace("forecast", quietly = TRUE))
    stop("Package 'forecast' requis pour Holt-Winters.")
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
  if (n_models == 0) stop("Tous les modèles de l'ensemble ont échoué.")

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

#' Backtesting k-fold temporel — métriques complètes
#'
#' Retourne toutes les métriques ML standard + couverture IC par fold.
#' Fonction pure, compatible workers future.
backtester <- function(ts_data, methode = "arima", n_folds = 4L, h = 4L) {
  if (!requireNamespace("forecast", quietly = TRUE))
    stop("Package 'forecast' requis pour le backtesting.")

  n    <- length(ts_data)
  freq <- stats::frequency(ts_data)
  if (n < h * 2 + n_folds) return(NULL)

  fn_pred <- switch(methode,
    "arima"            = prevoir_arima,
    "ets"              = prevoir_ets,
    "hw"               = prevoir_hw,
    "ensemble"         = prevoir_ensemble,
    "ensemble_pondere" = prevoir_ensemble_pondere,
    "glm_poisson"      = prevoir_glm_poisson,
    "glm_nb"           = prevoir_glm_nb,
    "gam_nb"           = prevoir_gam_nb,
    "tbats"            = prevoir_tbats,
    "nnetar"           = prevoir_nnetar,
    prevoir_ensemble_pondere
  )

  resultats <- lapply(seq_len(n_folds), function(k) {
    test_end  <- n - (k - 1) * h
    train_end <- test_end - h
    if (train_end < 10) return(NULL)

    train <- stats::ts(ts_data[seq_len(train_end)], frequency = freq)
    obs   <- as.numeric(ts_data[seq(train_end + 1, min(test_end, n))])
    pred  <- tryCatch(fn_pred(train, length(obs)), error = function(e) NULL)
    if (is.null(pred)) return(NULL)

    m <- calculer_metriques(
      y_actual = obs,
      y_pred   = pred$mean,
      y_train  = as.numeric(train),
      freq     = freq,
      lower80  = pred$lower80,
      upper80  = pred$upper80,
      lower95  = pred$lower95,
      upper95  = pred$upper95
    )

    # Pivote en une seule ligne (un fold = une ligne)
    vals <- setNames(m$valeur, m$metrique)
    data.frame(
      Fold        = as.character(k),
      ME          = round(vals["ME"],       2),
      MAE         = round(vals["MAE"],      2),
      MdAE        = round(vals["MdAE"],     2),
      RMSE        = round(vals["RMSE"],     2),
      MAPE        = round(vals["MAPE"],     1),
      SMAPE       = round(vals["SMAPE"],    1),
      MPE         = round(vals["MPE"],      2),
      MASE        = round(vals["MASE"],     3),
      DA          = round(vals["DA (%)"],   1),
      Cov80       = round(vals["Couverture IC 80%"], 1),
      Cov95       = round(vals["Couverture IC 95%"], 1),
      stringsAsFactors = FALSE
    )
  })

  bt <- dplyr::bind_rows(Filter(Negate(is.null), resultats))
  if (nrow(bt) == 0) return(NULL)

  # Ajouter une ligne "Moyenne" en bas
  moyennes <- data.frame(
    Fold  = "Moy.",
    t(round(colMeans(bt[, -1], na.rm = TRUE), 2)),
    stringsAsFactors = FALSE
  )
  names(moyennes) <- names(bt)
  rbind(bt, moyennes)
}


# =============================================================================
# UI  (inchangée)
# =============================================================================

#' UI du module Prévisions
#' @param id Namespace
#' @export
mod_forecast_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::fluidRow(
      shiny::column(12,
        bs4Dash::bs4Card(
          status = "primary", solidHeader = FALSE, width = 12,
          collapsible = TRUE,
          shiny::fluidRow(
            shiny::column(2,
              shinyWidgets::pickerInput(
                ns("variable"), "Indicateur",
                choices = c(
                  "Cas confirmés"    = "cas_confirmes",
                  "Cas testés"       = "cas_testes",
                  "Décès"            = "deces",
                  "Hospitalisés"     = "cas_hospitalises"
                ),
                selected = "cas_confirmes"
              )
            ),
            shiny::column(2,
              shinyWidgets::pickerInput(
                ns("granularite"), "Granularité",
                choices  = c("Hebdomadaire" = "week", "Mensuelle" = "month"),
                selected = "month"
              )
            ),
            shiny::column(2,
              shiny::numericInput(ns("horizon"),
                "Horizon (périodes)", 12, min = 2, max = 52, step = 1)
            ),
            shiny::column(2,
              shinyWidgets::pickerInput(
                ns("methode"), "Méthode",
                choices = c(
                  "── Classiques ──"               = "",
                  "Ensemble pondéré (recommandé)"   = "ensemble_pondere",
                  "Ensemble simple"                 = "ensemble",
                  "ARIMA auto"                      = "arima",
                  "ETS"                             = "ets",
                  "Holt-Winters"                    = "hw",
                  "── Expert (comptage) ──"         = "",
                  "GLM Poisson"                     = "glm_poisson",
                  "GLM Négatif Binomial"            = "glm_nb",
                  "GAM Négatif Binomial"            = "gam_nb",
                  "── Avancés ──"                   = "",
                  "TBATS"                           = "tbats",
                  "Réseau de neurones (NNAR)"       = "nnetar"
                ),
                selected = "ensemble_pondere",
                options  = list(`live-search` = TRUE)
              )
            ),
            shiny::column(2,
              shinyWidgets::pickerInput(
                ns("district"), "District",
                choices = c("Total" = ""), multiple = FALSE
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

    # ── Analyse préliminaire de la série (ACF, PACF, décomposition, tests) ──
    shiny::fluidRow(
      shiny::column(12,
        bs4Dash::bs4Card(
          title = shiny::tagList(
            shiny::icon("magnifying-glass-chart"),
            " Analyse Préliminaire de la Série Temporelle"
          ),
          status = "primary", solidHeader = FALSE, width = 12,
          collapsible = TRUE, collapsed = FALSE,
          shiny::p(
            class = "text-muted small mb-2",
            shiny::icon("info-circle"),
            " Ces diagnostics se mettent à jour automatiquement dès que la série change.",
            " Ils guident le choix du modèle et valident ses hypothèses."
          ),
          bs4Dash::bs4TabCard(
            id = "tab_ts_analyse", width = 12, side = "left",
            status = "primary", solidHeader = FALSE,

            # ── Onglet 1 : ACF ─────────────────────────────────────────────
            shiny::tabPanel(
              shiny::tagList(shiny::icon("signal"), " ACF"),
              shiny::p(
                class = "text-muted small",
                "L\u2019ACF (Autocorrélation Function) révèle les corrélations avec les lags.",
                " Des pics significatifs au-delà des IC (rouge) indiquent une structure temporelle exploitable."
              ),
              plotly::plotlyOutput(ns("plot_acf_ts"), height = "280px")
            ),

            # ── Onglet 2 : PACF ────────────────────────────────────────────
            shiny::tabPanel(
              shiny::tagList(shiny::icon("signal"), " PACF"),
              shiny::p(
                class = "text-muted small",
                "La PACF (Partial ACF) isole l\u2019effet direct de chaque lag.",
                " Elle aide à identifier l\u2019ordre AR (p) d\u2019un modèle ARIMA."
              ),
              plotly::plotlyOutput(ns("plot_pacf_ts"), height = "280px")
            ),

            # ── Onglet 3 : Décomposition STL ───────────────────────────────
            shiny::tabPanel(
              shiny::tagList(shiny::icon("layer-group"), " Décomposition STL"),
              shiny::p(
                class = "text-muted small",
                "Décomposition STL robuste : tendance + saisonnalité + résidus.",
                " La composante résiduelle doit être sans structure pour un bon modèle."
              ),
              plotly::plotlyOutput(ns("plot_stl_ts"), height = "400px")
            ),

            # ── Onglet 4 : Saisonnalité ────────────────────────────────────
            shiny::tabPanel(
              shiny::tagList(shiny::icon("calendar-alt"), " Saisonnalité"),
              shiny::p(
                class = "text-muted small",
                "Profil saisonnier superposé par cycle (année). La courbe noire pointillée est la moyenne."
              ),
              plotly::plotlyOutput(ns("plot_seasonal_ts"), height = "320px")
            ),

            # ── Onglet 5 : Tests statistiques ──────────────────────────────
            shiny::tabPanel(
              shiny::tagList(shiny::icon("vial"), " Tests Statistiques"),
              shiny::p(
                class = "text-muted small",
                "Batterie de tests\u202f: stationnarité (ADF, KPSS), autocorrélation (Ljung-Box),",
                " saisonnalité (Friedman), normalité des résidus STL (Shapiro-Wilk)."
              ),
              DT::DTOutput(ns("tests_stat_ts"))
            )
          )
        )
      )
    ),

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
              "CSV", class = "btn-sm btn-outline-success")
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

    # ── Diagnostics des résidus du modèle ajusté ─────────────────────────────
    shiny::fluidRow(
      shiny::column(12,
        bs4Dash::bs4Card(
          title = shiny::tagList(
            shiny::icon("stethoscope"), " Diagnostics des Résidus du Modèle"
          ),
          status = "secondary", solidHeader = FALSE,
          width = 12, collapsible = TRUE, collapsed = FALSE,
          shiny::uiOutput(ns("resid_model_header")),
          shiny::fluidRow(
            shiny::column(6,
              shiny::h6(shiny::icon("clock-rotate-left"),
                        " Résidus dans le temps", class = "text-muted"),
              plotly::plotlyOutput(ns("plot_resid_ts_time"), height = "240px")
            ),
            shiny::column(6,
              shiny::h6(shiny::icon("signal"),
                        " ACF des résidus", class = "text-muted"),
              plotly::plotlyOutput(ns("plot_resid_ts_acf"), height = "240px")
            )
          ),
          shiny::fluidRow(
            shiny::column(6,
              shiny::h6(shiny::icon("chart-bar"),
                        " Distribution des résidus", class = "text-muted"),
              plotly::plotlyOutput(ns("plot_resid_ts_hist"), height = "240px")
            ),
            shiny::column(6,
              shiny::h6(shiny::icon("chart-line"),
                        " Q-Q Plot des résidus", class = "text-muted"),
              plotly::plotlyOutput(ns("plot_resid_ts_qq"), height = "240px")
            )
          )
        )
      )
    ),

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
    ),

    # ── Canal épidémique OMS (surveillance de routine) ──────────────────────
    shiny::fluidRow(
      shiny::column(12,
        bs4Dash::bs4Card(
          title = shiny::tagList(
            shiny::icon("shield-virus"),
            " Canal Épidémique OMS & Détection d'Alertes"
          ),
          status = "danger", solidHeader = TRUE, width = 12,
          collapsible = TRUE, collapsed = FALSE,
          shiny::div(
            class = "callout callout-danger",
            shiny::p(
              shiny::strong("Niveau expert — Surveillance épidémiologique"),
              shiny::br(),
              "Le ", shiny::strong("canal endémique OMS"), " (Bortman 1999) compare ",
              "l'année courante aux quartiles des années précédentes. ",
              "L'", shiny::strong("algorithme de Farrington"), " (ECDC/PHE) utilise un ",
              "GLM quasi-Poisson avec fenêtre historique pour détecter les dépassements ",
              "de seuil : il est nativement conçu pour les ", shiny::em("données de comptage"),
              " (loi de Poisson), ce qui le rend plus précis que les méthodes ",
              "basées sur la loi Normale."
            )
          ),
          shiny::fluidRow(
            shiny::column(4,
              shinyWidgets::pickerInput(
                ns("alerte_methode"), "Méthode de détection",
                choices = c(
                  "Canal OMS (quartiles)"        = "canal_quartile",
                  "Canal OMS (moyenne ± 2SD)"    = "canal_mean_sd",
                  "Farrington Flexible"          = "farrington",
                  "CUSUM"                        = "cusum"
                ),
                selected = "farrington"
              )
            ),
            shiny::column(4,
              shiny::numericInput(
                ns("alerte_alpha"), "Seuil alpha (Farrington)",
                value = 0.01, min = 0.001, max = 0.10, step = 0.005
              )
            ),
            shiny::column(4,
              shiny::br(),
              shiny::actionButton(
                ns("btn_alertes"), "Calculer les alertes",
                icon  = shiny::icon("bell"),
                class = "btn-danger btn-block"
              )
            )
          ),
          plotly::plotlyOutput(ns("plot_canal_epidemique"), height = "420px"),
          shiny::uiOutput(ns("alertes_resume"))
        )
      )
    )
  )
}


# =============================================================================
# SERVER
# =============================================================================

#' Serveur du module Prévisions
#' @param id Namespace
#' @param df Reactive — tibble de cas
#' @param rv_global ReactiveValues global
#' @export
mod_forecast_server <- function(id, df, rv_global) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── État réactif ──────────────────────────────────────────────────────────
    rv <- shiny::reactiveValues(
      forecast_result = NULL,   # résultat de la dernière prévision réussie
      backtest_result = NULL,   # résultat du backtesting (même worker)
      diag_resid      = NULL,   # diagnostics résidus du modèle ajusté (in-sample)
      forecasting     = FALSE,  # TRUE pendant le calcul async
      error_msg       = NULL
    )

    # ── Mise à jour des choix de district ────────────────────────────────────
    shiny::observe(sans_erreur(function() {
      d <- df()
      shiny::req(nrow(d) > 0)
      dists <- c("Total" = "", setNames(
        sort(unique(d$district_nom)),
        sort(unique(d$district_nom))
      ))
      shinyWidgets::updatePickerInput(session, "district",
                                      choices = dists, selected = "")
    }, session, titre = "Mise à jour des districts impossible",
      contexte = "[FORECAST] districts"))

    # ── Série temporelle préparée (réactive, synchrone et rapide) ─────────────
    serie_ts <- shiny::reactive({

      # Calcul à la demande : ne calcule que si l'onglet a été visité
      if (!"forecast" %in% rv_global$visited_tabs) return(tibble::tibble())

      d    <- df()
      shiny::req(nrow(d) > 0)
      var  <- input$variable   %||% "cas_confirmes"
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

      freq <- if (gran == "week") 52L else 12L
      list(
        data   = d_agg,
        ts_obj = stats::ts(d_agg$valeur, frequency = freq),
        freq   = freq,
        gran   = gran
      )
    })

    # ── Statut affiché dans "Performance du modèle" ───────────────────────────
    output$model_info <- shiny::renderUI({
      # En cours
      if (isTRUE(rv$forecasting)) {
        return(shiny::div(
          class = "alert alert-info",
          shiny::icon("spinner fa-spin"),
          " Calcul en cours dans un worker séparé…"
        ))
      }
      # Erreur
      if (!is.null(rv$error_msg)) {
        return(shiny::div(
          class = "alert alert-danger",
          shiny::icon("exclamation-triangle"), " ",
          shiny::strong("Erreur : "), rv$error_msg
        ))
      }
      # Résultat disponible
      p <- rv$forecast_result
      if (is.null(p)) {
        return(shiny::div(
          class = "text-muted small",
          shiny::icon("info-circle"),
          " Cliquez sur « Prévoir » pour lancer le calcul."
        ))
      }

      shiny::tagList(
        shiny::div(class = "alert alert-success",
          shiny::icon("robot"),
          shiny::strong(paste0(" ", p$model_name))
        ),
        if (!is.null(p$models)) {
          w <- p$weights
          shiny::tagList(
            shiny::h6("Composants ensemble :"),
            shiny::tags$ul(
              lapply(names(p$models), function(nm) {
                m <- p$models[[nm]]
                poids_txt <- if (!is.null(w) && nm %in% names(w))
                  paste0(" — poids: ", round(w[[nm]] * 100, 1), "%")
                else ""
                shiny::tags$li(m$model_name, poids_txt,
                  if (!is.na(m$AIC %||% NA)) paste0(" (AIC: ", m$AIC, ")") else "")
              })
            )
          )
        },
        shiny::div(
          class = "text-muted small",
          "Prévision sur ", length(p$mean), " périodes"
        )
      )
    })

    # =========================================================================
    # Prévision ASYNCHRONE
    # =========================================================================
    shiny::observeEvent(input$btn_prevision, sans_erreur(function() {

      # ── Bloquer les clics multiples ────────────────────────────────────────
      shinyjs::disable("btn_prevision")

      # ── 1. Capturer les inputs comme valeurs R ordinaires ──────────────────
      #       OBLIGATOIRE : pas d'accès aux reactives dans un worker
      serie   <- tryCatch(serie_ts(), error = function(e) NULL)
      h       <- as.integer(input$horizon %||% 12L)
      methode <- input$methode  %||% "ensemble"
      variable <- input$variable %||% "cas_confirmes"

      # ── 2. Validation synchrone ────────────────────────────────────────────
      if (is.null(serie) || length(serie$ts_obj) < 12) {
        shinyjs::enable("btn_prevision")
        rv$error_msg <- "Série temporelle trop courte (minimum 12 périodes)."
        notify_warn("Données insuffisantes — au moins 12 périodes requises.")
        return()
      }

      # ── 3. Passer en état "en cours" ───────────────────────────────────────
      rv$error_msg <- NULL
      rv$forecasting <- TRUE

      # ── 4. Worker séparé : forecast + backtest en une seule passe ─────────
      #
      # RÈGLES dans future_promise({...}) :
      #   ✗ Jamais input$, output$, session, rv$, shiny::req()
      #   ✓ Uniquement série, h, methode, variable (valeurs capturées ci-dessus)
      #   ✓ prevoir_*, backtester auto-détectés comme globaux par {future}
      #
      promises::future_promise({

        # Sélection de la fonction de prévision
        fn <- switch(methode,
          "ensemble"          = prevoir_ensemble,
          "ensemble_pondere"  = prevoir_ensemble_pondere,
          "arima"             = prevoir_arima,
          "ets"               = prevoir_ets,
          "hw"                = prevoir_hw,
          "glm_poisson"       = prevoir_glm_poisson,
          "glm_nb"            = prevoir_glm_nb,
          "gam_nb"            = prevoir_gam_nb,
          "tbats"             = prevoir_tbats,
          "nnetar"            = prevoir_nnetar,
          prevoir_ensemble_pondere
        )

        # Calcul de la prévision principale
        prev <- fn(serie$ts_obj, h)

        # Dates futures
        last_date <- max(serie$data$periode)
        unit      <- if (serie$gran == "week") "week" else "month"
        dates_fut <- seq(last_date, by = unit, length.out = h + 1L)[-1L]

        # Backtesting dans le même worker (évite un 2e aller-retour réseau)
        bt <- tryCatch(
          backtester(serie$ts_obj, methode, n_folds = 4L, h = 3L),
          error = function(e) NULL
        )

        # Diagnostics résidus in-sample (on utilise l'ARIMA pour l'ensemble)
        methode_resid <- if (methode == "ensemble") "arima" else methode
        diag_resid <- tryCatch(
          ts_model_residuals(serie$ts_obj, methode_resid),
          error = function(e) NULL
        )

        # Retour : tout comme liste R ordinaire
        list(
          forecast = c(
            prev,
            list(
              dates_historiques = serie$data$periode,
              valeurs_hist      = serie$data$valeur,
              dates_futures     = dates_fut,
              methode           = methode,
              variable          = variable
            )
          ),
          backtest   = bt,
          diag_resid = diag_resid
        )

      }, seed = TRUE,
         packages = c("forecast", "dplyr", "lubridate", "stats",
                       "MASS", "mgcv")
      ) |>

      # ── 5. Résolution : succès ─────────────────────────────────────────────
      promises::then(
        onFulfilled = function(result) {
          rv$forecast_result <- result$forecast
          rv$backtest_result <- result$backtest
          rv$diag_resid      <- result$diag_resid
          rv$forecasting     <- FALSE
          rv$error_msg       <- NULL
          shinyjs::enable("btn_prevision")
          notify_ok(glue::glue(
            "Prévision terminée — {result$forecast$model_name} ",
            "sur {length(result$forecast$mean)} périodes."
          ))
        },

        # ── 6. Résolution : erreur ─────────────────────────────────────────
        onRejected = function(e) {
          rv$error_msg   <- conditionMessage(e)
          rv$forecasting <- FALSE
          shinyjs::enable("btn_prevision")
          notify_error(paste("Prévision échouée :", conditionMessage(e)))
        }
      )
    }, session, titre = "Prévision impossible", contexte = "[FORECAST] prévision"))

    # ── Sous-titre du graphique ───────────────────────────────────────────────
    output$forecast_subtitle <- shiny::renderUI({
      p <- rv$forecast_result
      shiny::req(!is.null(p))
      shiny::div(
        class = "text-muted small mb-1",
        shiny::icon("info-circle"),
        glue::glue(
          " Modèle : {p$model_name} | AIC : {p$AIC %||% 'N/D'} | ",
          "Horizon : {length(p$mean)} périodes"
        )
      )
    })

    # ── Graphique principal ───────────────────────────────────────────────────
    output$plot_forecast <- plotly::renderPlotly({
      p <- rv$forecast_result
      shiny::req(!is.null(p))

      libelle <- switch(p$variable,
        "cas_confirmes"    = "Cas confirmés",
        "cas_testes"       = "Cas testés",
        "deces"            = "Décès",
        "cas_hospitalises" = "Hospitalisés",
        p$variable
      )

      plotly::plot_ly() |>
        # add_ribbons est instable avec cette version de plotly :
        # remplissage des intervalles via add_lines(fill = "toself")
        plotly::add_lines(
          x    = c(p$dates_futures, rev(p$dates_futures)),
          y    = c(p$upper95, rev(p$lower95)),
          fill = "toself",
          fillcolor = "rgba(52,152,219,0.15)",
          line = list(color = "transparent"),
          name = "IC 95%", showlegend = TRUE
        ) |>
        plotly::add_lines(
          x    = c(p$dates_futures, rev(p$dates_futures)),
          y    = c(p$upper80, rev(p$lower80)),
          fill = "toself",
          fillcolor = "rgba(52,152,219,0.30)",
          line = list(color = "transparent"),
          name = "IC 80%", showlegend = TRUE
        ) |>
        plotly::add_lines(
          x    = p$dates_historiques,
          y    = p$valeurs_hist,
          line = list(color = "#2c3e50", width = 2),
          name = "Historique"
        ) |>
        plotly::add_lines(
          x    = p$dates_futures,
          y    = p$mean,
          line = list(color = "#1C9950", width = 2.5, dash = "dot"),
          name = "Prévision",
          hovertemplate = "<b>%{x}</b><br>%{y:,.0f}<extra></extra>"
        ) |>
        # add_vline n'est pas exporté par plotly : ligne via layout.shapes
        plotly::layout(
          xaxis     = list(title = ""),
          yaxis     = list(title = libelle, rangemode = "tozero"),
          hovermode = "x unified",
          legend    = list(orientation = "h", y = -0.2),
          shapes = list(list(
            type  = "line",
            x0    = as.character(min(p$dates_futures)),
            x1    = as.character(min(p$dates_futures)),
            y0    = 0,
            y1    = 1,
            yref  = "paper",
            line  = list(dash = "dash", color = "grey", width = 1)
          )),
          annotations = list(list(
            x         = as.character(min(p$dates_futures)),
            y         = 1,
            yref      = "paper",
            text      = "Aujourd'hui",
            showarrow = FALSE,
            yanchor   = "bottom"
          ))
        )
    })

    # ── Tableau backtesting — toutes métriques ────────────────────────────────
    output$backtest_table <- DT::renderDT({
      bt <- rv$backtest_result
      if (is.null(bt) || nrow(bt) == 0) {
        return(DT::datatable(data.frame(
          Message = "Backtesting non disponible (données insuffisantes)"
        )))
      }

      n_data_rows <- nrow(bt) - 1L   # dernière ligne = moyenne

      DT::datatable(
        bt,
        rownames = FALSE,
        options  = list(
          dom        = "t",
          pageLength = nrow(bt),
          ordering   = FALSE,
          columnDefs = list(
            list(className = "dt-center", targets = "_all"),
            # Ligne "Moy." en gras via rowCallback
            list(targets = 0, width = "40px")
          ),
          rowCallback = DT::JS(
            sprintf(
              "function(row, data, index) {
                if (index === %d) {
                  $(row).css({'font-weight':'bold','background-color':'#f0f4f8'});
                }
              }", n_data_rows
            )
          )
        )
      ) |>
        # Erreurs absolues
        DT::formatRound(c("ME", "MAE", "MdAE", "RMSE"), 2) |>
        # Erreurs relatives
        DT::formatRound(c("MAPE", "SMAPE", "MPE"), 1) |>
        # MASE, DA, couvertures
        DT::formatRound(c("MASE", "DA", "Cov80", "Cov95"), 1) |>
        # MAPE : vert < 10%, jaune 10-20%, rouge > 20%
        DT::formatStyle("MAPE",
          backgroundColor = DT::styleInterval(
            c(10, 20), c("#d4edda", "#fff3cd", "#f8d7da"))) |>
        # MASE : vert < 1 (bat la naïve), rouge >= 1
        DT::formatStyle("MASE",
          backgroundColor = DT::styleInterval(
            c(1), c("#d4edda", "#f8d7da"))) |>
        # DA : vert > 60%, jaune 50-60%, rouge < 50%
        DT::formatStyle("DA",
          backgroundColor = DT::styleInterval(
            c(50, 60), c("#f8d7da", "#fff3cd", "#d4edda"))) |>
        # Couverture 80% : idéal = 80%, tolérance ±10%
        DT::formatStyle("Cov80",
          backgroundColor = DT::styleInterval(
            c(70, 90), c("#fff3cd", "#d4edda", "#fff3cd"))) |>
        # Couverture 95% : idéal = 95%, tolérance ±5%
        DT::formatStyle("Cov95",
          backgroundColor = DT::styleInterval(
            c(90, 100), c("#fff3cd", "#d4edda", "#fff3cd")))
    })

    # ── Tableau CSV ───────────────────────────────────────────────────────────
    output$forecast_table <- DT::renderDT({
      p <- rv$forecast_result
      shiny::req(!is.null(p))
      df_out <- tibble::tibble(
        Date        = p$dates_futures,
        Prevision   = round(p$mean, 0),
        `IC80 bas`  = round(p$lower80, 0),
        `IC80 haut` = round(p$upper80, 0),
        `IC95 bas`  = round(p$lower95, 0),
        `IC95 haut` = round(p$upper95, 0)
      )
      DT::datatable(df_out, rownames = FALSE,
                    options = list(pageLength = 15, scrollX = TRUE)) |>
        DT::formatRound(2:6, 0)
    })

    output$dl_forecast_csv <- shiny::downloadHandler(
      filename = function()
        glue::glue("previsions_malaria_{Sys.Date()}.csv"),
      content = function(file) {
        p <- rv$forecast_result
        shiny::req(!is.null(p))
        readr::write_csv(tibble::tibble(
          date      = p$dates_futures,
          prevision = round(p$mean, 0),
          ic95_bas  = round(p$lower95, 0),
          ic95_haut = round(p$upper95, 0),
          modele    = p$model_name
        ), file)
      }
    )

    # =========================================================================
    # Analyse préliminaire de la série (réactive, synchrone)
    # =========================================================================

    # Calcule tous les diagnostics TS dès que la série change
    ts_diag <- shiny::reactive({
      s <- tryCatch(serie_ts(), error = function(e) NULL)
      shiny::req(!is.null(s), length(s$ts_obj) >= 8)
      ts_d <- s$ts_obj
      list(
        acf_df      = tryCatch(ts_acf_df(ts_d),             error = function(e) NULL),
        pacf_df     = tryCatch(ts_pacf_df(ts_d),            error = function(e) NULL),
        stl_res     = tryCatch(ts_stl_decomp(ts_d),         error = function(e) NULL),
        seasonal_df = tryCatch(ts_seasonal_df(ts_d),        error = function(e) NULL),
        tests_df    = tryCatch(ts_stationarity_tests(ts_d), error = function(e) NULL),
        dates       = s$data$periode,
        freq        = s$freq
      )
    })

    # ── Diagnostics ACF/PACF/STL toujours actifs ────────────────────────────
    # (le bloc outputOptions est posé APRÈS les définitions des sorties)
    # ── ACF ──────────────────────────────────────────────────────────────────
    output$plot_acf_ts <- plotly::renderPlotly({
      d <- ts_diag()
      shiny::req(!is.null(d$acf_df))
      plot_correlogram_plotly(d$acf_df, type = "ACF", col = "#3498db")
    })

    # ── PACF ─────────────────────────────────────────────────────────────────
    output$plot_pacf_ts <- plotly::renderPlotly({
      d <- ts_diag()
      shiny::req(!is.null(d$pacf_df))
      plot_correlogram_plotly(d$pacf_df, type = "PACF", col = "#e67e22")
    })

    # ── Décomposition STL ─────────────────────────────────────────────────────
    output$plot_stl_ts <- plotly::renderPlotly({
      d <- ts_diag()
      if (is.null(d$stl_res)) {
        return(plotly::plot_ly() |>
          plotly::layout(title = "S\u00e9rie trop courte pour la d\u00e9composition STL"))
      }
      dates <- if (!is.null(d$dates) && length(d$dates) == length(d$stl_res$t)) {
        d$dates
      } else NULL
      plot_stl_plotly(d$stl_res, dates = dates)
    })

    # ── Saisonnalité ──────────────────────────────────────────────────────────
    output$plot_seasonal_ts <- plotly::renderPlotly({
      d <- ts_diag()
      if (is.null(d$seasonal_df)) {
        return(plotly::plot_ly() |>
          plotly::layout(title = "Donn\u00e9es insuffisantes pour le profil saisonnier"))
      }
      plot_seasonal_plotly(d$seasonal_df, freq = d$freq)
    })

    # ── Tests statistiques ────────────────────────────────────────────────────
    output$tests_stat_ts <- DT::renderDT({
      d <- ts_diag()
      if (is.null(d$tests_df)) {
        return(DT::datatable(data.frame(
          Message = "Tests non disponibles (donn\u00e9es insuffisantes)"
        )))
      }
      df <- d$tests_df

      DT::datatable(
        df[, c("test", "statistique", "p_valeur", "conclusion", "interpretation")],
        colnames  = c("Test", "Statistique", "p-valeur", "Conclusion", "Interpr\u00e9tation"),
        rownames  = FALSE,
        options   = list(
          dom        = "t",
          pageLength = nrow(df),
          ordering   = FALSE,
          columnDefs = list(
            list(width = "25%", targets = 0),
            list(className = "dt-center", targets = c(1, 2)),
            list(width = "12%", targets = 3),
            list(width = "35%", targets = 4)
          )
        ),
        escape = FALSE
      ) |>
        DT::formatRound("statistique", 3) |>
        DT::formatRound("p_valeur", 4) |>
        DT::formatStyle(
          "p_valeur",
          backgroundColor = DT::styleInterval(
            c(0.01, 0.05),
            c("#f8d7da", "#fff3cd", "#d4edda")
          )
        )
    })

    # ── Diagnostics ACF/PACF/STL toujours actifs ────────────────────────────
    # Ces sorties ne doivent pas être suspendues quand l'onglet est masqué :
    # la commutation d'onglets bs4Dash ne réveille pas toujours les sorties
    # suspendues, ce qui laissait les corrélogrammes vides au retour sur
    # l'onglet. Coût de calcul négligeable (série agrégée mensuelle).
    for ( sortie in c("plot_acf_ts", "plot_pacf_ts", "plot_stl_ts",
                      "plot_seasonal_ts", "tests_stat_ts") ) {
      tryCatch(
        shiny::outputOptions(output, sortie, suspendWhenHidden = FALSE),
        error = function(e) NULL
      )
    }

    # =========================================================================
    # Diagnostics des résidus du modèle ajusté
    # =========================================================================

    output$resid_model_header <- shiny::renderUI({
      shiny::req(!is.null(rv$diag_resid))
      shiny::div(
        class = "alert alert-secondary",
        shiny::icon("robot"), " Mod\u00e8le\u202f: ",
        shiny::strong(rv$diag_resid$model_name),
        # Ljung-Box résidu
        if (!is.null(rv$diag_resid$ljung_box)) {
          lb <- rv$diag_resid$ljung_box
          cls <- if (lb$p.value >= 0.05) "text-success" else "text-danger"
          shiny::span(
            class = cls,
            " \u2014 Ljung-Box r\u00e9sidus\u202f: p\u202f=\u202f",
            round(lb$p.value, 3),
            if (lb$p.value >= 0.05) " \u2705 R\u00e9sidus non autocorr\u00e9l\u00e9s"
            else " \u26a0\ufe0f Autocorr\u00e9lation r\u00e9siduelle d\u00e9tect\u00e9e"
          )
        },
        # Shapiro-Wilk résidu
        if (!is.null(rv$diag_resid$shapiro)) {
          sw  <- rv$diag_resid$shapiro
          # text-warning (#ffc107) échoue WCAG AA (ratio 1.63:1 sur blanc).
          # Remplacement par un ambre foncé (#A76900, ratio 4.50:1) — WCAG AA.
          cls <- if (sw$p.value >= 0.05) "text-success" else "wcag-warning"
          shiny::span(
            class = cls,
            " \u2014 Shapiro\u202f: p\u202f=\u202f",
            round(sw$p.value, 3),
            if (sw$p.value >= 0.05) " \u2705 Normaux" else " \u26a0\ufe0f Non-normaux"
          )
        }
      )
    })

    output$plot_resid_ts_time <- plotly::renderPlotly({
      shiny::req(!is.null(rv$diag_resid))
      plot_resid_time_plotly(rv$diag_resid$residuals_df)
    })

    output$plot_resid_ts_acf <- plotly::renderPlotly({
      shiny::req(!is.null(rv$diag_resid), !is.null(rv$diag_resid$acf_resid))
      plot_correlogram_plotly(rv$diag_resid$acf_resid, type = "ACF", col = "#8e44ad")
    })

    output$plot_resid_ts_hist <- plotly::renderPlotly({
      shiny::req(!is.null(rv$diag_resid))
      plot_resid_hist_plotly(rv$diag_resid$residuals_df$residuals)
    })

    output$plot_resid_ts_qq <- plotly::renderPlotly({
      shiny::req(!is.null(rv$diag_resid))
      plot_qq_plotly(rv$diag_resid$residuals_df$residuals)
    })

    # =========================================================================
    # Scénarios d'intervention
    # (calcul purement arithmétique → synchrone, rapide)
    # =========================================================================
    scenario_result <- shiny::eventReactive(input$btn_scenario, {
      p <- rv$forecast_result
      shiny::req(!is.null(p), !isTRUE(rv$forecasting))

      eff <- list(
        mii  = 0.28, irs  = 0.23, act  = 0.19,
        tpi  = 0.30, test = 0.12
      )
      impact <- 1 - prod(c(
        1 - eff$mii  * (input$sc_mii  / 100),
        1 - eff$irs  * (input$sc_irs  / 100),
        1 - eff$act  * (input$sc_act  / 100),
        1 - eff$tpi  * (input$sc_tpi  / 100),
        1 - eff$test * (input$sc_test / 100)
      ))

      delai    <- input$sc_delai %||% 4L
      h        <- length(p$mean)
      rampe    <- pmin(1, seq(0, 1, length.out = h) * h / pmax(1, delai))
      scenario <- p$mean * (1 - impact * rampe)

      cas_evites   <- round(sum(pmax(0, p$mean - scenario)))
      deces_evites <- round(cas_evites * 0.015)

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
          line = list(color = "#1C9950", width = 2.5),
          name = "Avec interventions"
        ) |>
        plotly::add_ribbons(
          ymin      = s$scenario, ymax = s$baseline,
          fillcolor = "rgba(39,174,96,0.15)",
          line      = list(color = "transparent"),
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
          shiny::icon("shield-halved"), shiny::br(),
          shiny::strong(paste0(scales::comma(s$cas_evites), " cas évités")),
          shiny::br(),
          shiny::strong(paste0(scales::comma(s$deces_evites), " décès évités")),
          shiny::br(),
          shiny::em(paste0("Réduction estimée : ", s$impact_pct, "%"))
        )
      )
    })

    # =========================================================================
    # Canal Épidémique OMS & Farrington & CUSUM
    # =========================================================================

    rv_alertes <- shiny::reactiveValues(result = NULL)

    shiny::observeEvent(input$btn_alertes, sans_erreur(function() {
      serie   <- tryCatch(serie_ts(), error = function(e) NULL)
      shiny::req(!is.null(serie), length(serie$ts_obj) >= 24)

      methode_alerte <- input$alerte_methode %||% "farrington"
      alpha          <- input$alerte_alpha   %||% 0.01

      tryCatch({
        if (methode_alerte %in% c("canal_quartile", "canal_mean_sd")) {
          method <- if (methode_alerte == "canal_quartile") "quartile" else "mean_sd"
          rv_alertes$result <- list(
            type  = "canal",
            data  = canal_epidemique_oms(serie$ts_obj, method = method),
            dates = serie$data$periode,
            freq  = serie$freq
          )
        } else if (methode_alerte == "farrington") {
          rv_alertes$result <- list(
            type  = "farrington",
            data  = detecter_farrington(
              as.numeric(serie$ts_obj), freq = serie$freq, alpha = alpha
            ),
            counts = as.numeric(serie$ts_obj),
            dates  = serie$data$periode
          )
        } else if (methode_alerte == "cusum") {
          rv_alertes$result <- list(
            type   = "cusum",
            data   = detecter_cusum(as.numeric(serie$ts_obj)),
            counts = as.numeric(serie$ts_obj),
            dates  = serie$data$periode
          )
        }
      }, error = function(e) {
        shinyWidgets::sendSweetAlert(
          session, title = "Erreur",
          text = paste("Détection d'alertes :", e$message), type = "error"
        )
      })
    }, session, titre = "Détection d'alertes impossible",
      contexte = "[FORECAST] alertes"))

    output$plot_canal_epidemique <- plotly::renderPlotly({
      r <- rv_alertes$result
      shiny::req(!is.null(r))

      if (r$type == "canal") {
        return(plot_canal_epidemique(r$data))
      }

      if (r$type == "farrington") {
        d <- r$data
        plotly::plot_ly(x = r$dates) |>
          plotly::add_lines(
            y = r$counts,
            line = list(color = "#2c3e50", width = 2),
            name = "Cas observés"
          ) |>
          plotly::add_lines(
            y = d$thresholds,
            line = list(color = "#e74c3c", width = 1.5, dash = "dash"),
            name = paste0("Seuil Farrington (α=", d$alpha, ")")
          ) |>
          plotly::add_lines(
            y = d$expected,
            line = list(color = "#3498db", width = 1, dash = "dot"),
            name = "Espérance (modèle)"
          ) |>
          plotly::add_markers(
            y = ifelse(d$alarms, r$counts, NA),
            marker = list(color = "#e74c3c", size = 10,
                          symbol = "triangle-up",
                          line = list(color = "#c0392b", width = 2)),
            name = "Alerte"
          ) |>
          plotly::layout(
            xaxis = list(title = ""),
            yaxis = list(title = "Cas", rangemode = "tozero"),
            hovermode = "x unified",
            legend = list(orientation = "h", y = -0.2)
          )
      } else if (r$type == "cusum") {
        d <- r$data
        plotly::plot_ly(x = r$dates) |>
          plotly::add_lines(
            y = d$cusum_pos,
            line = list(color = "#e74c3c", width = 2),
            name = "CUSUM+ (hausse)"
          ) |>
          plotly::add_lines(
            y = d$cusum_neg,
            line = list(color = "#3498db", width = 2),
            name = "CUSUM- (baisse)"
          ) |>
          plotly::add_lines(
            y = rep(d$threshold, length(r$dates)),
            line = list(color = "#2c3e50", dash = "dash", width = 1),
            name = paste0("Seuil (H=", round(d$threshold, 1), ")")
          ) |>
          plotly::layout(
            xaxis = list(title = ""),
            yaxis = list(title = "CUSUM"),
            hovermode = "x unified",
            legend = list(orientation = "h", y = -0.2)
          )
      }
    })

    output$alertes_resume <- shiny::renderUI({
      r <- rv_alertes$result
      shiny::req(!is.null(r))

      n_alertes <- if (r$type == "canal") {
        sum(r$data$epidemie, na.rm = TRUE)
      } else {
        r$data$n_alarms
      }

      methode_nom <- switch(r$type,
        canal      = "Canal épidémique OMS",
        farrington = r$data$method,
        cusum      = "CUSUM"
      )

      cls <- if (n_alertes > 0) "alert alert-danger" else "alert alert-success"
      shiny::div(
        class = cls,
        shiny::icon(if (isTRUE(n_alertes > 0)) "exclamation-triangle" else "check-circle"),
        shiny::strong(glue::glue(
          " {methode_nom} : {n_alertes} alerte(s) détectée(s)"
        )),
        if (n_alertes > 0 && r$type == "farrington") {
          shiny::p(
            class = "small mt-1",
            "Les alertes Farrington signalent des périodes où le nombre de cas ",
            "dépasse le seuil quasi-Poisson à α=", r$data$alpha,
            ". Ces périodes nécessitent une investigation épidémiologique."
          )
        }
      )
    })



    # ── suspendWhenHidden = FALSE pour tous les outputs ──
    lapply(c(
      "model_info",
      "forecast_subtitle",
      "plot_forecast",
      "backtest_table",
      "forecast_table",
      "dl_forecast_csv",
      "plot_acf_ts",
      "plot_pacf_ts",
      "plot_stl_ts",
      "plot_seasonal_ts",
      "tests_stat_ts",
      "resid_model_header",
      "plot_resid_ts_time",
      "plot_resid_ts_acf",
      "plot_resid_ts_hist",
      "plot_resid_ts_qq",
      "plot_scenarios",
      "scenario_kpi",
      "plot_canal_epidemique",
      "alertes_resume"
    ), function(id) {
      tryCatch(
        outputOptions(output, id, suspendWhenHidden = FALSE),
        error = function(e) NULL
      )
    })
  })
}
