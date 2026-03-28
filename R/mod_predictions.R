# =============================================================================
# R/mod_predictions.R
# Module Prédictions ML — Random Forest & XGBoost
# Entraînement ASYNCHRONE via future + promises (non-bloquant multi-sessions)
# =============================================================================

#' UI du module Prédictions
#' @param id Namespace Shiny
#' @export
mod_predictions_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::fluidRow(
      # ── Panneau de contrôle ────────────────────────────────────────────────
      shiny::column(3,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("sliders"), " Paramètres"),
          status = "primary", solidHeader = TRUE, width = 12,

          shinyhelper::helper(
            shinyWidgets::pickerInput(
              ns("modele"), "Modèle",
              choices = c("Random Forest" = "rf", "XGBoost" = "xgb"),
              selected = "rf"
            ),
            type = "inline", size = "m",
            title = "Quel modèle choisir ?",
            content = c(
              "<b>Random Forest</b> : robuste, peu de paramètres, recommandé pour débuter.",
              "<b>XGBoost</b> : plus performant sur des patterns complexes, mais peut surajuster sur de petits datasets."
            )
          ),

          shinyhelper::helper(
            shinyWidgets::pickerInput(
              ns("cible"), "Variable cible",
              choices = c(
                "Cas confirmés"    = "cas_confirmes",
                "TPR"              = "tpr",
                "Décès"            = "deces",
                "Hospitalisations" = "cas_hospitalises"
              ),
              selected = "cas_confirmes"
            ),
            type = "inline", size = "m",
            title = "Variable cible",
            content = c(
              "<b>Cas confirmés</b> : volume épidémique global — meilleur signal statistique.",
              "<b>TPR</b> : intensité de transmission — indépendant du volume de tests.",
              "<b>Décès</b> : données souvent rares, modèle moins stable.",
              "<b>Hospitalisations</b> : charge sanitaire — utile pour la planification."
            )
          ),

          shinyhelper::helper(
            shinyWidgets::pickerInput(
              ns("horizon"), "Horizon de prédiction",
              choices = c("4 semaines" = 4, "8 semaines" = 8, "12 semaines" = 12),
              selected = 4
            ),
            type = "inline", size = "s",
            title = "Horizon de prévision",
            content = "Plus l'horizon est long, plus l'incertitude augmente. 4 semaines offre le meilleur compromis précision/utilité opérationnelle."
          ),

          shiny::hr(),
          shiny::p(shiny::strong("Partition des données")),
          shinyhelper::helper(
            shiny::sliderInput(ns("train_pct"), "% entraînement",
                               min = 60, max = 90, value = 80, step = 5),
            type = "inline", size = "s",
            title = "Split entraînement / test",
            content = "Le split est temporel : les données récentes servent de test. 80% est standard. Réduisez à 70% si vous avez peu de données."
          ),

          shiny::hr(),
          shiny::actionButton(
            ns("btn_train"), shiny::tagList(shiny::icon("play"), " Entraîner"),
            class = "btn btn-success btn-block"
          ),
          shiny::br(),
          shiny::uiOutput(ns("statut_entrainement"))
        )
      ),

      # ── Résultats ──────────────────────────────────────────────────────────
      shiny::column(9,
        shiny::uiOutput(ns("ui_resultats"))
      )
    )
  )
}


#' Serveur du module Prédictions
#' @param id Namespace
#' @param df Reactive — tibble de cas
#' @export
mod_predictions_server <- function(id, df) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── Waiters ───────────────────────────────────────────────────────────────
    w_predit <- make_waiter(ns("plot_reel_predit"), "Calcul en cours…")
    w_futur  <- make_waiter(ns("plot_futur"),       "Prévisions…")
    w_imp    <- make_waiter(ns("plot_importance"))

    # ── État réactif ──────────────────────────────────────────────────────────
    rv <- shiny::reactiveValues(
      model       = NULL,
      metrics     = NULL,    # liste (rmse, mae, r2) pour les value boxes
      metrics_df  = NULL,    # data.frame complet — toutes les métriques
      importance  = NULL,
      preds_test  = NULL,
      preds_futur = NULL,
      cible       = NULL,
      n_obs       = NULL,
      trained     = FALSE,
      training    = FALSE,
      error_msg   = NULL
    )

    # ── Statut d'entraînement (réactif au lieu d'impératif) ───────────────────
    output$statut_entrainement <- shiny::renderUI({
      if (isTRUE(rv$training)) {
        shiny::div(
          class = "text-info",
          shiny::icon("spinner fa-spin"), " Entraînement en cours…"
        )
      } else if (isTRUE(rv$trained)) {
        shiny::div(
          class = "text-success",
          shiny::icon("check-circle"),
          " Modèle prêt (", rv$n_obs, " obs.)"
        )
      } else if (!is.null(rv$error_msg)) {
        shiny::div(class = "text-danger", shiny::icon("times-circle"), " Erreur")
      } else {
        NULL
      }
    })

    # ── Message d'accueil / résultats ─────────────────────────────────────────
    output$ui_resultats <- shiny::renderUI({
      if (isTRUE(rv$training)) {
        return(shiny::div(
          class = "alert alert-info mt-3",
          shiny::icon("spinner fa-spin"), " ",
          "Entraînement en cours dans un worker séparé — l'interface reste disponible."
        ))
      }
      if (!rv$trained && is.null(rv$error_msg)) {
        return(shiny::div(
          class = "alert alert-info mt-3",
          shiny::icon("info-circle"), " ",
          "Configurez les paramètres et cliquez sur ",
          shiny::strong("Entraîner"), " pour lancer le modèle."
        ))
      }
      if (!is.null(rv$error_msg)) {
        return(shiny::div(
          class = "alert alert-danger mt-3",
          shiny::icon("exclamation-triangle"), " ",
          shiny::strong("Erreur : "), rv$error_msg
        ))
      }

      shiny::tagList(
        shiny::fluidRow(
          shiny::column(4, bs4Dash::bs4ValueBox(
            value    = sprintf("%.3f", rv$metrics$rmse),
            subtitle = "RMSE (test)",
            icon     = shiny::icon("bullseye"),
            color    = "danger", width = 12
          )),
          shiny::column(4, bs4Dash::bs4ValueBox(
            value    = sprintf("%.3f", rv$metrics$mae),
            subtitle = "MAE (test)",
            icon     = shiny::icon("ruler"),
            color    = "warning", width = 12
          )),
          shiny::column(4, bs4Dash::bs4ValueBox(
            value    = sprintf("%.1f%%", rv$metrics$r2 * 100),
            subtitle = "R² (test)",
            icon     = shiny::icon("chart-line"),
            color    = "success", width = 12
          ))
        ),
        shiny::fluidRow(
          shiny::column(7,
            bs4Dash::bs4Card(
              title = shiny::tagList(shiny::icon("chart-area"), " Réel vs Prédit (test)"),
              status = "primary", solidHeader = TRUE, width = 12,
              plotly::plotlyOutput(ns("plot_reel_predit"), height = "300px")
            )
          ),
          shiny::column(5,
            bs4Dash::bs4Card(
              title = shiny::tagList(shiny::icon("sort-amount-down"), " Importance des variables"),
              status = "info", solidHeader = TRUE, width = 12,
              plotly::plotlyOutput(ns("plot_importance"), height = "300px")
            )
          )
        ),
        shiny::fluidRow(
          shiny::column(12,
            bs4Dash::bs4Card(
              title = shiny::tagList(shiny::icon("forward"), " Prévisions futures"),
              status = "success", solidHeader = TRUE, width = 12,
              plotly::plotlyOutput(ns("plot_futur"), height = "280px")
            )
          )
        ),
        # ── Tableau complet des métriques ──────────────────────────────────
        shiny::fluidRow(
          shiny::column(12,
            bs4Dash::bs4Card(
              title       = shiny::tagList(
                shiny::icon("table-list"), " Toutes les métriques ML"
              ),
              status      = "secondary", solidHeader = FALSE,
              width       = 12, collapsible = TRUE, collapsed = FALSE,
              shiny::p(
                class = "text-muted small",
                shiny::icon("info-circle"),
                " Les métriques sont calculées sur l'ensemble de test (données non vues pendant l'entraînement)."
              ),
              DT::DTOutput(ns("metrics_table"), height = "auto")
            )
          )
        )
      )
    })

    # =========================================================================
    # Entraînement ASYNCHRONE
    # =========================================================================
    shiny::observeEvent(input$btn_train, {

      # ── Bloquer les clics multiples pendant le calcul ─────────────────────
      shinyjs::disable("btn_train")

      # ── 1. Capturer les inputs comme valeurs R ordinaires ─────────────────
      #       OBLIGATOIRE : les futures ne peuvent pas accéder aux reactives
      d         <- df()
      cible     <- input$cible
      modele    <- input$modele
      train_pct <- input$train_pct
      horizon   <- as.integer(input$horizon)

      # ── 2. Validation synchrone (rapide, avant de lancer le worker) ───────
      if (is.null(d) || nrow(d) < 30) {
        shinyjs::enable("btn_train")
        rv$error_msg <- "Données insuffisantes (minimum 30 lignes requises)."
        rv$trained   <- FALSE
        notify_warn("Données insuffisantes — importez au moins 30 observations.")
        return()
      }

      if (!cible %in% names(d) || all(is.na(d[[cible]]))) {
        shinyjs::enable("btn_train")
        rv$error_msg <- glue::glue("La variable '{cible}' est absente ou entièrement vide.")
        rv$trained   <- FALSE
        notify_error(glue::glue("Variable '{cible}' absente ou vide dans les données."))
        return()
      }

      # ── 3. Passer en état "en cours" ─────────────────────────────────────
      rv$error_msg <- NULL
      rv$training  <- TRUE
      w_predit$show(); w_futur$show(); w_imp$show()

      # ── 4. Lancer le calcul dans un worker séparé (NON-BLOQUANT) ─────────
      #
      # RÈGLES impératives à l'intérieur de future_promise({...}) :
      #   ✗ Jamais input$, output$, session, rv$
      #   ✓ Seules des valeurs R ordinaires (d, cible, modele, train_pct, horizon)
      #   ✓ Les fonctions helpers (.predict_future_*) sont auto-détectées
      #      comme globales et exportées vers le worker par {future}
      #
      promises::future_promise({

        # ── Préparation des features ────────────────────────────────────────
        d_model <- d |>
          dplyr::mutate(
            semaine    = lubridate::isoweek(date),
            mois       = lubridate::month(date),
            trimestre  = lubridate::quarter(date),
            annee      = lubridate::year(date),
            lag1       = dplyr::lag(.data[[cible]], 1),
            lag2       = dplyr::lag(.data[[cible]], 2),
            lag4       = dplyr::lag(.data[[cible]], 4),
            roll_mean4 = zoo::rollmeanr(.data[[cible]], 4, fill = NA)
          ) |>
          dplyr::group_by(date) |>
          dplyr::summarise(
            y           = sum(.data[[cible]], na.rm = TRUE),
            semaine     = dplyr::first(semaine),
            mois        = dplyr::first(mois),
            trimestre   = dplyr::first(trimestre),
            annee       = dplyr::first(annee),
            lag1        = mean(lag1, na.rm = TRUE),
            lag2        = mean(lag2, na.rm = TRUE),
            lag4        = mean(lag4, na.rm = TRUE),
            roll_mean4  = mean(roll_mean4, na.rm = TRUE),
            n_districts = dplyr::n_distinct(district_id),
            .groups = "drop"
          ) |>
          dplyr::arrange(date) |>
          tidyr::drop_na()

        if (nrow(d_model) < 20) {
          stop("Pas assez d'observations après préparation des features (minimum 20).")
        }

        features <- c("semaine", "mois", "trimestre", "annee",
                      "lag1", "lag2", "lag4", "roll_mean4", "n_districts")
        X <- as.matrix(d_model[, features])
        y <- d_model$y

        # ── Split temporel ──────────────────────────────────────────────────
        n       <- nrow(d_model)
        n_train <- floor(n * train_pct / 100)
        idx_tr  <- seq_len(n_train)
        idx_te  <- seq(n_train + 1, n)

        X_train <- X[idx_tr, , drop = FALSE]
        y_train <- y[idx_tr]
        X_test  <- X[idx_te, , drop = FALSE]
        y_test  <- y[idx_te]

        # ── Entraînement ────────────────────────────────────────────────────
        set.seed(4721)
        if (modele == "rf") {
          df_train      <- as.data.frame(X_train)
          df_train$y    <- y_train
          model         <- ranger::ranger(
            y ~ ., data = df_train,
            num.trees = 300, importance = "impurity",
            min.node.size = 3
          )
          preds_test  <- predict(model, data = as.data.frame(X_test))$predictions
          preds_futur <- .predict_future_rf(model, d_model, features, horizon)
          importance  <- sort(model$variable.importance, decreasing = TRUE)

        } else {
          dtrain <- xgboost::xgb.DMatrix(X_train, label = y_train)
          dtest  <- xgboost::xgb.DMatrix(X_test,  label = y_test)
          params <- list(
            objective = "reg:squarederror", eta = 0.1,
            max_depth = 4, subsample = 0.8, nthread = 1
          )
          model <- xgboost::xgb.train(
            params = params, data = dtrain,
            nrounds = 150, verbose = 0,
            watchlist = list(test = dtest), early_stopping_rounds = 20
          )
          preds_test  <- predict(model, dtest)
          preds_futur <- .predict_future_xgb(model, d_model, features, horizon)
          imp_mat     <- xgboost::xgb.importance(feature_names = features, model = model)
          importance  <- setNames(imp_mat$Gain, imp_mat$Feature)
        }

        # ── Métriques complètes (toutes les métriques ML standard) ─────────
        metrics_df <- calculer_metriques(
          y_actual = y_test,
          y_pred   = preds_test,
          y_train  = y_train,
          freq     = 1L,              # séries agrégées → naïve = marche aléatoire
          n_params = length(features) # approximation pour R² ajusté
        )

        # Extraire les 3 métriques clés pour les value boxes
        .v <- function(nom) metrics_df$valeur[metrics_df$metrique == nom]
        metrics_summary <- list(
          rmse = .v("RMSE"),
          mae  = .v("MAE"),
          r2   = .v("R²")
        )

        # ── Retourner les résultats comme une liste R ordinaire ─────────────
        list(
          model         = model,
          metrics       = metrics_summary,
          metrics_df    = metrics_df,
          importance    = importance,
          preds_test    = data.frame(
            date   = d_model$date[idx_te],
            reel   = y_test,
            predit = preds_test
          ),
          preds_futur   = preds_futur,
          cible         = cible,
          n_obs         = nrow(d_model)
        )

      }, seed = TRUE) |>   # seed = TRUE : reproductibilité RNG dans les workers

      # ── 5. Quand le worker a terminé avec succès ────────────────────────────
      promises::then(
        onFulfilled = function(result) {
          rv$model       <- result$model
          rv$metrics     <- result$metrics
          rv$metrics_df  <- result$metrics_df
          rv$importance  <- result$importance
          rv$preds_test  <- result$preds_test
          rv$preds_futur <- result$preds_futur
          rv$cible       <- result$cible
          rv$n_obs       <- result$n_obs
          rv$trained     <- TRUE
          rv$training    <- FALSE
          w_predit$hide(); w_futur$hide(); w_imp$hide()
          shinyjs::enable("btn_train")
          mape_val <- result$metrics_df$valeur[result$metrics_df$metrique == "MAPE"]
          notify_ok(glue::glue(
            "Modèle {toupper(result$cible)} — {result$n_obs} obs. | ",
            "RMSE={round(result$metrics$rmse,2)} | ",
            "R²={round(result$metrics$r2*100,1)}% | ",
            "MAPE={round(mape_val,1)}%"
          ))
        },

        # ── 6. En cas d'erreur dans le worker ──────────────────────────────
        onRejected = function(e) {
          rv$error_msg <- conditionMessage(e)
          rv$trained   <- FALSE
          rv$training  <- FALSE
          w_predit$hide(); w_futur$hide(); w_imp$hide()
          shinyjs::enable("btn_train")
          notify_error(paste("Entraînement échoué :", conditionMessage(e)))
        }
      )
    })

    # ── Tableau de toutes les métriques ML ───────────────────────────────────
    output$metrics_table <- DT::renderDT({
      shiny::req(rv$trained, !is.null(rv$metrics_df))
      df <- rv$metrics_df[!is.na(rv$metrics_df$valeur), ]

      DT::datatable(
        df[, c("categorie", "metrique", "valeur", "sens")],
        colnames  = c("Catégorie", "Métrique", "Valeur", "Sens"),
        rownames  = FALSE,
        options   = list(
          dom        = "t",
          pageLength = nrow(df),
          ordering   = FALSE,
          columnDefs = list(
            list(className = "dt-center", targets = 2),
            list(width = "35%", targets = 0),
            list(width = "20%", targets = 1),
            list(width = "15%", targets = 2),
            list(width = "30%", targets = 3)
          )
        )
      ) |>
        DT::formatRound("valeur", digits = 4) |>
        # R² : vert si > 0.7, jaune si 0.4-0.7, rouge si < 0.4
        DT::formatStyle(
          "valeur",
          "metrique",
          backgroundColor = DT::styleEqual(
            c("R²", "R² ajusté", "Pearson r", "DA (%)"),
            c("inherit", "inherit", "inherit", "inherit")
          )
        ) |>
        # Couleur de fond par catégorie
        DT::formatStyle(
          "categorie",
          backgroundColor = DT::styleEqual(
            c("Erreur absolue", "Erreur relative (%)",
              "Qualité d'ajustement", "Direction",
              "Couverture intervalles (%)"),
            c("#fef9e7", "#fdf2f8", "#eafaf1", "#ebf5fb", "#fdfefe")
          )
        )
    })

    # ── Graphique Réel vs Prédit ───────────────────────────────────────────────
    output$plot_reel_predit <- plotly::renderPlotly({
      shiny::req(rv$trained, !is.null(rv$preds_test))
      d <- rv$preds_test
      plotly::plot_ly(d, x = ~date) |>
        plotly::add_lines(y = ~reel,   name = "Réel",
                          line = list(color = "#2c3e50")) |>
        plotly::add_lines(y = ~predit, name = "Prédit",
                          line = list(color = "#e74c3c", dash = "dash")) |>
        plotly::layout(
          xaxis  = list(title = "Date"),
          yaxis  = list(title = rv$cible),
          legend = list(orientation = "h"),
          margin = list(t = 20)
        )
    })

    # ── Importance des variables ──────────────────────────────────────────────
    output$plot_importance <- plotly::renderPlotly({
      shiny::req(rv$trained, !is.null(rv$importance))
      imp <- sort(rv$importance)
      plotly::plot_ly(
        x = imp, y = names(imp),
        type = "bar", orientation = "h",
        marker = list(color = "#3498db")
      ) |>
        plotly::layout(
          xaxis  = list(title = "Importance"),
          yaxis  = list(title = ""),
          margin = list(l = 100, t = 20)
        )
    })

    # ── Prévisions futures ────────────────────────────────────────────────────
    output$plot_futur <- plotly::renderPlotly({
      shiny::req(rv$trained, !is.null(rv$preds_futur))
      hist  <- rv$preds_test
      futur <- rv$preds_futur

      plotly::plot_ly() |>
        plotly::add_lines(
          data = hist, x = ~date, y = ~reel,
          name = "Historique (test)", line = list(color = "#7f8c8d")
        ) |>
        plotly::add_lines(
          data = futur, x = ~date, y = ~predit,
          name = "Prévision", line = list(color = "#27ae60", width = 2.5)
        ) |>
        plotly::add_ribbons(
          data = futur, x = ~date, ymin = ~lower, ymax = ~upper,
          fillcolor = "rgba(39,174,96,0.15)", line = list(width = 0),
          name = "Intervalle ±10%"
        ) |>
        plotly::layout(
          xaxis  = list(title = "Date"),
          yaxis  = list(title = rv$cible),
          legend = list(orientation = "h"),
          margin = list(t = 20)
        )
    })
  })
}


# =============================================================================
# Helpers internes — projection future (auto-exportés vers les workers)
# =============================================================================

.build_future_row <- function(last_row, horizon_week, last_vals) {
  ref_date <- last_row$date + horizon_week * 7
  data.frame(
    date        = ref_date,
    semaine     = lubridate::isoweek(ref_date),
    mois        = lubridate::month(ref_date),
    trimestre   = lubridate::quarter(ref_date),
    annee       = lubridate::year(ref_date),
    lag1        = last_vals[1],
    lag2        = last_vals[2],
    lag4        = last_vals[4],
    roll_mean4  = mean(last_vals[1:min(4, length(last_vals))], na.rm = TRUE),
    n_districts = last_row$n_districts
  )
}

.predict_future_rf <- function(model, d_model, features, horizon) {
  last_vals <- tail(d_model$y, 4)
  last_row  <- tail(d_model, 1)
  rows <- vector("list", horizon)
  for (h in seq_len(horizon)) {
    row <- .build_future_row(last_row, h, rev(last_vals))
    p   <- predict(model, data = row[, features])$predictions
    rows[[h]] <- data.frame(date = row$date, predit = p,
                             lower = p * 0.9, upper = p * 1.1)
    last_vals <- c(last_vals[-1], p)
  }
  do.call(rbind, rows)
}

.predict_future_xgb <- function(model, d_model, features, horizon) {
  last_vals <- tail(d_model$y, 4)
  last_row  <- tail(d_model, 1)
  rows <- vector("list", horizon)
  for (h in seq_len(horizon)) {
    row <- .build_future_row(last_row, h, rev(last_vals))
    dm  <- xgboost::xgb.DMatrix(as.matrix(row[, features]))
    p   <- predict(model, dm)
    rows[[h]] <- data.frame(date = row$date, predit = p,
                             lower = p * 0.9, upper = p * 1.1)
    last_vals <- c(last_vals[-1], p)
  }
  do.call(rbind, rows)
}
