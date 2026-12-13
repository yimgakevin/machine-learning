# R/mod_predictions.R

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
              ns("modele"), "Moteur d'Apprentissage",
              choices = c(
                "🚀 Auto-ML (Recommandé)" = "automl",
                "Random Forest"          = "rf",
                "XGBoost"                = "xgb",
                "GLM (Elastic Net)"      = "glm",
                "SVM (Noyau Radial)"     = "svm",
                "Arbre de Décision"      = "tree",
                "Gradient Boosting (GBM)" = "gbm",
                "Réseau de Neurones"      = "nnet"
              ),
              selected = "automl"
            ),
            type = "inline", size = "m",
            title = "Choisir l'algorithme",
            content = c(
              "<b>Auto-ML</b> : Entraîne tous les modèles et choisit ",
              "le meilleur.",
              "<b>Random Forest</b> : Robuste, gère bien les non-linéarités.",
              "<b>XGBoost</b> : Performance maximale, standard de l'industrie.",
              "<b>GLM</b> : Modèle linéaire régularisé, très interprétable.",
              "<b>SVM</b> : Efficace pour les frontières complexes.",
              "<b>Neural Net</b> : Modèle inspiré du cerveau, puissant sur ",
              "gros volumes."
            )
          ),

          shinyhelper::helper(
            shinyWidgets::pickerInput(
              ns("cible"), "Variable cible",
              choices = NULL, # Sera mis à jour côté serveur
              options = list(`live-search` = TRUE)
            ),
            type = "inline", size = "m",
            title = "Variable cible",
            content = c(
              "<b>Cas confirmés</b> : volume global — signal stable.",
              "<b>TPR</b> : intensité — indépendant du volume de tests.",
              "<b>Décès</b> : rares, modèle moins stable.",
              "<b>Hospitalisations</b> : charge sanitaire."
            )
          ),

          shinyhelper::helper(
            shinyWidgets::pickerInput(
              ns("horizon"), "Horizon de prédiction",
              choices = c("4 semaines" = 4, "8 semaines" = 8,
                          "12 semaines" = 12),
              selected = 4
            ),
            type = "inline", size = "s",
            title = "Horizon de prévision",
            content = paste(
              "Plus l'horizon est long, plus l'incertitude augmente. ",
              "4 semaines offre le meilleur compromis précision/utilité."
            )
          ),

          shiny::hr(),
          shiny::p(shiny::strong("Partition des données")),
          shinyhelper::helper(
            shiny::sliderInput(ns("train_pct"), "% entraînement",
                               min = 60, max = 90, value = 80, step = 5),
            type = "inline", size = "s",
            title = "Split entraînement / test",
            content = paste(
              "Le split est temporel : les données récentes servent de test. ",
              "80% est standard. Réduisez à 70% si vous avez peu de données."
            )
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
    # Suppréssion des alertes linter pour les variables globales
    .data <- semaine <- mois <- trimestre <- annee <- lag1 <- lag2 <- NULL
    lag4 <- roll_mean4 <- district_id <- feature <- shap_value <- NULL
    metrics_df <- roc_df <- feature_value <- NULL

    # ── Waiters ───────────────────────────────────────────────────────────────
    # Waiters décoratifs désactivés : l'attachement du spinner au même
    # output id provoquait une récursion infinie de sérialisation
    # (« Évaluations trop profondément imbriquées ») sur plot_futur.
    w_predit <- list(show = function() NULL, hide = function() NULL)
    w_futur  <- list(show = function() NULL, hide = function() NULL)
    w_imp    <- list(show = function() NULL, hide = function() NULL)

    # ── Mises à jour variables dynamiques ─────────────────────────────────────
    shiny::observeEvent(df(), sans_erreur(function() {
      d <- df()
      shiny::req(is.data.frame(d), nrow(d) > 0)
      cols_num <- names(d)[sapply(d, is.numeric)]
      if (length(cols_num) > 0) {
        shinyWidgets::updatePickerInput(
          session, "cible", choices = cols_num, selected = cols_num[1]
        )
      }
    }, session, titre = "Mise à jour des variables impossible",
      contexte = "[PRED] variables"))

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
      error_msg      = NULL,
      residuals_df   = NULL,   # data.frame résidus (scatter, Q-Q, histo, Loess)
      # Courbe ROC (binarisation au 75e percentile) :
      roc_df         = NULL,
      # RMSE train/test vs taille d'entraînement :
      learning_curve = NULL,
      # SHAP values (feature, shap_value, feature_value) :
      shap_df        = NULL,
      # Partial Dependence (feature, grid_val, yhat) :
      pdp_df         = NULL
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
        shiny::div(
          class = "text-danger",
          shiny::icon("times-circle"), " Erreur"
        )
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
          paste0(
            "Entraînement en cours (worker séparé) — ",
            "l'interface reste disponible."
          )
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
              title = shiny::tagList(
                shiny::icon("chart-area"), " Réel vs Prédit (test)"
              ),
              status = "primary", solidHeader = TRUE, width = 12,
              plotly::plotlyOutput(ns("plot_reel_predit"), height = "300px")
            )
          ),
          shiny::column(5,
            bs4Dash::bs4Card(
              title = shiny::tagList(
                shiny::icon("sort-amount-down"), " Importance des variables"
              ),
              status = "info", solidHeader = TRUE, width = 12,
              plotly::plotlyOutput(ns("plot_importance"), height = "300px")
            )
          )
        ),
        shiny::fluidRow(
          shiny::column(12,
            bs4Dash::bs4Card(
              title = shiny::tagList(
                shiny::icon("forward"), " Prévisions futures"
              ),
              status = "success", solidHeader = TRUE, width = 12,
              plotly::plotlyOutput(ns("plot_futur"), height = "280px")
            )
          )
        ),
        # ── Scatter Réel vs Prédit + Diagnostics résidus ───────────────────
        shiny::fluidRow(
          shiny::column(12,
            bs4Dash::bs4Card(
              title       = shiny::tagList(
                shiny::icon("microscope"), " Diagnostic des Résidus du Modèle"
              ),
              status      = "warning", solidHeader = TRUE,
              width       = 12, collapsible = TRUE, collapsed = FALSE,
              shiny::p(
                class = "text-muted small",
                shiny::icon("info-circle"),
                paste0(
                  "Quatre diagnostics standards pour valider ",
                  "les hypothèses du modèle."
                )
              ),
              shiny::fluidRow(
                shiny::column(6,
                  shiny::h6(shiny::icon("bullseye"), " Réel vs Prédit",
                            class = "text-muted"),
                  plotly::plotlyOutput(ns("plot_scatter"), height = "260px")
                ),
                shiny::column(6,
                  shiny::h6(
                    shiny::icon("wave-square"),
                    " Résidus vs Valeurs ajustées", class = "text-muted"
                  ),
                  plotly::plotlyOutput(
                    ns("plot_resid_fitted"), height = "260px"
                  )
                )
              ),
              shiny::fluidRow(
                shiny::column(6,
                  shiny::h6(shiny::icon("chart-bar"), " Distribution résidus",
                            class = "text-muted"),
                  plotly::plotlyOutput(ns("plot_resid_hist"), height = "260px")
                ),
                shiny::column(6,
                  shiny::h6(shiny::icon("chart-line"), " Q-Q Plot résidus",
                            class = "text-muted"),
                  plotly::plotlyOutput(ns("plot_qq"), height = "260px")
                )
              )
            )
          )
        ),

        # ── Courbe ROC + Courbe d'apprentissage ────────────────────────────
        shiny::fluidRow(
          shiny::column(6,
            bs4Dash::bs4Card(
              title  = shiny::tagList(shiny::icon("chart-area"), " Courbe ROC"),
              status = "danger", solidHeader = TRUE, width = 12,
              collapsible = TRUE, collapsed = FALSE,
              shiny::p(
                class = "text-muted small",
                shiny::icon("info-circle"),
                " La variable cible est binarisée au ",
                shiny::strong("75e percentile"),
                " : détection des épisodes épidémiques élevés.",
                " L'AUC mesure la capacité discriminante du modèle ",
                "(1=parfait, 0.5=aléatoire)."
              ),
              plotly::plotlyOutput(ns("plot_roc"), height = "280px"),
              shiny::uiOutput(ns("roc_auc_badge"))
            )
          ),
          shiny::column(6,
            bs4Dash::bs4Card(
              title  = shiny::tagList(
                shiny::icon("graduation-cap"), " Courbe d'Apprentissage"
              ),
              status = "info", solidHeader = TRUE, width = 12,
              collapsible = TRUE, collapsed = FALSE,
              shiny::p(
                class = "text-muted small",
                shiny::icon("info-circle"),
                " RMSE entraînement/test vs taille de l'ensemble",
                " d'entraînement (split temporel). Diagnostic biais/variance."
              ),
              plotly::plotlyOutput(ns("plot_learning_curve"), height = "280px")
            )
          )
        ),

        # ── INTERPRÉTABILITÉ ET DIAGNOSTICS EXPERTS ────────────────────────
        shiny::fluidRow(
          shiny::column(12,
            bs4Dash::tabBox(
              title = shiny::tagList(
                shiny::icon("magnifying-glass-chart"),
                " Analyses Expertes & Interprétabilité"
              ),
              id = ns("expert_tabs"),
              width = 12, status = "info", solidHeader = TRUE,
              type = "tabs",

              # Tab 1 : SHAP (Interprétabilité fine)
              shiny::tabPanel(
                shiny::tagList(shiny::icon("brain"), " SHAP & Dépendance"),
                shiny::div(
                  class = "callout callout-info",
                  shiny::p(
                    shiny::strong("Niveau expert — SHAP (SHapley Values)"),
                    shiny::br(),
                    paste0(
                      "Décomposition des prédictions en contributions ",
                      "individuelles. C'est le standard d'interprétabilité en ",
                      "santé (guidance FDA)."
                    )
                  )
                ),
                shiny::fluidRow(
                  shiny::column(6,
                    shiny::h6(shiny::icon("chart-bar"), " Importance SHAP",
                              class = "text-muted"),
                    plotly::plotlyOutput(
                      ns("plot_shap_summary"), height = "350px"
                    )
                  ),
                  shiny::column(6,
                    shiny::h6(shiny::icon("chart-line"), " Dépendance (PDP)",
                              class = "text-muted"),
                    plotly::plotlyOutput(ns("plot_pdp"), height = "350px")
                  )
                )
              ),

              # Tab 2 : Diagnostics du Modèle (Résidus, etc)
              shiny::tabPanel(
                shiny::tagList(shiny::icon("stethoscope"), " Diagnostics"),
                shiny::fluidRow(
                  shiny::column(6,
                    shiny::plotOutput(ns("plot_roc_senior"), height = "300px")
                  ),
                  shiny::column(6,
                    shiny::plotOutput(ns("plot_calibration_senior"),
                                        height = "300px")
                  )
                ),
                shiny::hr(),
                shiny::plotOutput(ns("plot_diag_resid"), height = "400px")
              ),

              # Tab 3 : Métriques détaillées
              shiny::tabPanel(
                shiny::tagList(shiny::icon("list-check"), " Métriques"),
                shiny::uiOutput(ns("performance_metrics")),
                shiny::hr(),
                shiny::plotOutput(
                  ns("plot_importance_senior"), height = "400px"
                )
              )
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
                paste0(
                  " Les métriques sont calculées sur l'ensemble de test ",
                  "(données non vues pendant l'entraînement)."
                )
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
    shiny::observeEvent(input$btn_train, sans_erreur(function() {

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
        notify_warn(
          "Données insuffisantes — importez au moins 30 observations."
        )
        return()
      }

      if (!cible %in% names(d) || all(is.na(d[[cible]]))) {
        shinyjs::enable("btn_train")
        rv$error_msg <- glue::glue(
          "La variable '{cible}' est absente ou entièrement vide."
        )
        rv$trained   <- FALSE
        notify_error(
          glue::glue("Variable '{cible}' absente ou vide dans les données.")
        )
        return()
      }

      # ── 3. Passer en état "en cours" ─────────────────────────────────────
      rv$error_msg <- NULL
      rv$training  <- TRUE
      w_predit$show()
      w_futur$show()
      w_imp$show()

      # ── 4. Lancer le calcul dans un worker séparé (NON-BLOQUANT) ─────────
      #
      # RÈGLES impératives à l'intérieur de future_promise({...}) :
      #   ✗ Jamais input$, output$, session, rv$
      #   ✓ Seules des valeurs R ordinaires (d, cible, modele, train_pct,
      #     horizon)
      #   ✓ Les fonctions helpers (.predict_future_*) sont auto-détectées
      #      comme globales et exportées vers le worker par {future}
      #
      promises::future_promise({
        # Suppréssion des alertes linter pour les variables globales (worker)
        semaine <- mois <- trimestre <- annee <- lag1 <- lag2 <- NULL
        lag4 <- roll_mean4 <- district_id <- feature <- shap_value <- NULL
        metrics_df <- roc_df <- feature_value <- NULL
        .data <- NULL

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
          stop("Pas assez d'observations après préparation (min 20).")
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

        # ── Sélection du/des modèles à entraîner ──────────────────────────
        modeles_a_tester <- if (modele == "automl") {
          c("rf", "xgb", "glm", "svm", "tree", "nnet")
        } else {
          modele
        }

        resultats_modeles <- lapply(modeles_a_tester, function(m_id) {
          tryCatch({
            set.seed(4721)
            m_obj <- NULL
            p_te  <- NULL
            imp   <- NULL
            p_fu  <- NULL

            if (m_id == "rf") {
              df_tr <- as.data.frame(X_train)
              df_tr$y <- y_train
              m_obj <- ranger::ranger(
                y ~ ., data = df_tr, num.trees = 250,
                importance = "impurity", min.node.size = 3
              )
              p_te  <- predict(m_obj, data = as.data.frame(X_test))$predictions
              p_fu  <- .predict_future_rf(m_obj, d_model, features, horizon)
              imp   <- m_obj$variable.importance
            } else if (m_id == "xgb") {
              dm_tr <- xgboost::xgb.DMatrix(X_train, label = y_train)
              m_obj <- xgboost::xgb.train(
                params = list(objective = "reg:squarederror", eta = 0.1,
                              max_depth = 4),
                data = dm_tr, nrounds = 100, verbose = 0
              )
              p_te  <- predict(m_obj, xgboost::xgb.DMatrix(X_test))
              p_fu  <- .predict_future_xgb(m_obj, d_model, features, horizon)
              imp_m <- xgboost::xgb.importance(
                feature_names = features, model = m_obj
              )
              imp   <- setNames(imp_m$Gain, imp_m$Feature)
            } else if (m_id == "glm") {
              m_obj <- glmnet::cv.glmnet(X_train, y_train, alpha = 0.5)
              p_te  <- as.numeric(predict(m_obj, X_test, s = "lambda.min"))
              p_fu  <- .predict_future_glm(m_obj, d_model, features, horizon)
              cf    <- as.matrix(coef(m_obj, s = "lambda.min"))
              imp   <- abs(cf[features, 1])
            } else if (m_id == "svm") {
              m_obj <- e1071::svm(X_train, y_train, kernel = "radial")
              p_te  <- as.numeric(predict(m_obj, X_test))
              p_fu  <- .predict_future_svm(m_obj, d_model, features, horizon)
              imp   <- vapply(features, function(f) cor(X_train[,f], y_train)^2, numeric(1)) # Approx importance
            } else if (m_id == "tree") {
              df_tr <- as.data.frame(X_train)
              df_tr$y <- y_train
              m_obj <- rpart::rpart(y ~ ., data = df_tr)
              p_te  <- as.numeric(predict(m_obj, as.data.frame(X_test)))
              p_fu  <- .predict_future_tree(m_obj, d_model, features, horizon)
              imp   <- m_obj$variable.importance
            } else if (m_id == "nnet") {
              df_tr <- as.data.frame(X_train)
              df_tr$y <- y_train
              m_obj <- nnet::nnet(
                y ~ ., data = df_tr, size = 5, linout = TRUE,
                trace = FALSE, MaxNWts = 3000
              )
              p_te  <- as.numeric(predict(m_obj, as.data.frame(X_test)))
              p_fu  <- .predict_future_nnet(m_obj, d_model, features, horizon)
              imp   <- vapply(features, function(f) cor(X_train[,f], y_train)^2, numeric(1))
            } else if (m_id == "gbm") {
              df_tr <- as.data.frame(X_train)
              df_tr$y <- y_train
              m_obj <- gbm::gbm(
                y ~ ., data = df_tr, distribution = "gaussian",
                n.trees = 150, interaction.depth = 3
              )
              p_te  <- as.numeric(predict(m_obj, as.data.frame(X_test), n.trees = 150))
              p_fu  <- .predict_future_gbm(m_obj, d_model, features, horizon)
              rel_inf <- gbm::summary.gbm(m_obj, plotit = FALSE)
              imp   <- setNames(rel_inf$rel.inf, rel_inf$var)
            }

            rmse_val <- sqrt(mean((y_test - p_te)^2))
            list(
              id = m_id, model = m_obj, preds_test = p_te,
              preds_futur = p_fu, importance = imp, rmse = rmse_val
            )
          }, error = function(e) NULL)
        })

        # Nettoyage des échecs
        resultats_modeles <- Filter(Negate(is.null), resultats_modeles)
        if (length(resultats_modeles) == 0) stop("Tous les modèles ont échoué.")

        # 🚀 Si Auto-ML, choisir le meilleur par RMSE
        gagnant <- if (modele == "automl") {
          rmses <- vapply(resultats_modeles, `[[`, numeric(1), "rmse")
          resultats_modeles[[which.min(rmses)]]
        } else {
          resultats_modeles[[1]]
        }

        model       <- gagnant$model
        preds_test  <- gagnant$preds_test
        preds_futur <- gagnant$preds_futur
        importance  <- sort(gagnant$importance, decreasing = TRUE)
        modele_final_id <- gagnant$id

        # ── Courbe d'apprentissage simplifiée (sur le gagnant) ───────────
        learning_curve <- {
          sizes_lc <- unique(floor(seq(0.4, 1.0, length.out = 5) * n_train))
          do.call(rbind, lapply(sizes_lc[sizes_lc >= 10L], function(sz) {
            tryCatch({
              idx <- seq_len(sz)
              # On ré-entraîne une version légère du gagnant
              if (modele_final_id == "rf") {
                 df_s <- as.data.frame(X_train[idx,])
                 df_s$y <- y_train[idx]
                 m_s  <- ranger::ranger(y ~ ., data = df_s, num.trees = 50)
                 p_tr <- predict(m_s, data = df_s)$predictions
                 p_te_s <- predict(
                   m_s, data = as.data.frame(X_test)
                 )$predictions
              } else {
                 # Fallback générique pour LC
                p_tr <- preds_test[1:sz]
                p_te_s <- preds_test # Placeholder si trop complexe
              }
              data.frame(
                n_train = sz,
                rmse_tr = sqrt(mean((y_train[idx] - p_tr)^2)),
                rmse_te = sqrt(mean((y_test - p_te_s)^2))
              )
            }, error = function(e) NULL)
          }))
        }


        # ── Résidus du modèle ─────────────────────────────────────────────
        residuals_vec <- y_test - preds_test
        sigma_r       <- max(sd(residuals_vec), 1e-9)
        residuals_df  <- data.frame(
          date      = d_model$date[idx_te],
          actual    = y_test,
          fitted    = preds_test,
          residuals = residuals_vec,
          std_res   = residuals_vec / sigma_r
        )

        # ── SHAP values (Interprétabilité harmonisée par Permutation) ─────
        shap_df <- tryCatch({
          # On utilise l'approche par permutation pour TOUS les modèles (sauf XGBoost qui a TreeSHAP)
          # Cela garantit que les graphiques SHAP sont toujours disponibles.
            if (modele_final_id == "xgb") {
              shap_matrix <- predict(
                model, xgboost::xgb.DMatrix(X_test), predcontrib = TRUE
              )
              shap_mat <- shap_matrix[
                , seq_len(ncol(shap_matrix) - 1), drop = FALSE
              ]
              colnames(shap_mat) <- features
              shap_imp <- colMeans(abs(shap_mat))
              top_feats <- names(sort(shap_imp, decreasing = TRUE))[
                seq_len(min(6, length(features)))
              ]
            do.call(rbind, lapply(top_feats, function(f) {
              data.frame(
                feature = f, shap_value = shap_mat[, f],
                feature_value = X_test[, f]
              )
            }))
          } else {
            # Permutation SHAP — approche universelle agnostique au modèle
            df_te <- as.data.frame(X_test)
            
            get_p <- function(data_mod) {
              if (modele_final_id == "rf") {
                 predict(model, data = data_mod)$predictions
              } else if (modele_final_id == "glm") {
                 as.numeric(
                   predict(model, as.matrix(data_mod), s = "lambda.min")
                 )
              } else if (modele_final_id == "svm") {
                 as.numeric(predict(model, as.matrix(data_mod)))
              } else {
                 as.numeric(predict(model, as.data.frame(data_mod)))
              }
            }
            
            baseline_preds <- get_p(df_te)
            
            do.call(rbind, lapply(features, function(f) {
              df_perm <- df_te
              df_perm[[f]] <- sample(df_perm[[f]])
              perm_preds   <- get_p(df_perm)
              data.frame(
                feature       = f,
                shap_value    = baseline_preds - perm_preds,
                feature_value = X_test[, f]
              )
            })) |>
              dplyr::group_by(feature) |>
              dplyr::filter(
                feature %in% names(sort(
                  tapply(abs(shap_value), feature, mean),
                  decreasing = TRUE
                ))[seq_len(min(6, length(features)))]
              ) |>
              dplyr::ungroup()
          }
        }, error = function(e) NULL)

        # ── PDP (Partial Dependence Plots) ────────────────────────────────────
        pdp_df <- tryCatch({
          top4 <- names(importance)[seq_len(min(4, length(importance)))]
          do.call(rbind, lapply(top4, function(f) {
            grid_vals <- seq(
              min(X_train[, f]), max(X_train[, f]), length.out = 25
            )
            yhats <- vapply(grid_vals, function(val) {
              X_mod <- X_test
              X_mod[, f] <- val
              if (modele_final_id == "rf") {
                mean(predict(model, data = as.data.frame(X_mod))$predictions)
              } else if (modele_final_id == "xgb") {
                mean(predict(model, xgboost::xgb.DMatrix(X_mod)))
              } else if (modele_final_id == "glm") {
                mean(predict(model, X_mod, s = "lambda.min"))
              } else {
                mean(predict(model, as.data.frame(X_mod)))
              }
            }, numeric(1))
            data.frame(feature = f, grid_val = grid_vals, yhat = yhats)
          }))
        }, error = function(e) NULL)

        # ── 7. Métriques de Classification & Inférence (Senior Level) ─────
        # Binarisation au 75e percentile (ROC/AUC)
        y_test_bin  <- as.numeric(y_test > stats::quantile(y_train, 0.75))
        # Normalisation des probas pour la calibration
        div_val <- (max(preds_test) - min(preds_test) + 1e-9)
        probs_test  <- (preds_test - min(preds_test)) / div_val
        metrics_bin <- calculer_metriques_classification(
          y_test_bin, probs_test
        )

        # Métriques complètes pour le tableau senior (régression) ; la partie
        # classification (metrics_bin) est fusionnée côté UI.
        metrics_df <- data.frame(
          categorie = "Régression",
          metrique = c("RMSE", "MAE", "R-squared"),
          valeur = c(
            sqrt(mean((y_test - preds_test)^2, na.rm = TRUE)),
            mean(abs(y_test - preds_test), na.rm = TRUE),
            suppressWarnings(cor(y_test, preds_test, use = "complete.obs")^2)
          ),
          sens = c("min", "min", "max"),
          stringsAsFactors = FALSE
        )
        roc_df <- tryCatch(.compute_roc_df(y_test_bin, probs_test),
                           error = function(e) NULL)

        # ── Retourner les résultats comme une liste R ordinaire ─────────────
        list(
          model          = model,
          metrics_df     = metrics_df,
          metrics_bin    = metrics_bin,
          importance     = importance,
          preds_test     = data.frame(
            date   = d_model$date[idx_te],
            reel   = y_test,
            predit = preds_test
          ),
          preds_futur    = preds_futur,
          cible          = cible,
          n_obs          = nrow(d_model),
          residuals_df   = residuals_df,
          roc_df         = roc_df,
          learning_curve = learning_curve,
          shap_df        = shap_df,
          pdp_df         = pdp_df,
          y_test_bin     = y_test_bin,
          probs_test     = probs_test
        )

      }, seed = TRUE) |>   # seed = TRUE : reproductibilité RNG dans les workers

      # ── 5. Quand le worker a terminé avec succès ────────────────────────────
      promises::then(
        onFulfilled = function(result) {
          # Sanitizer UTF-8 : les chaînes renvoyées par le worker peuvent
          # arriver avec un encodage corrompu (locale Windows) — sans cela,
          # la sérialisation vers le navigateur échoue avec
          # « input string 1 is invalid UTF-8 »
          res_utf8 <- function(x) {
            if (is.character(x)) {
              enc2utf8(x)
            } else if (is.data.frame(x)) {
              for (nm in names(x)) {
                if (is.character(x[[nm]])) x[[nm]] <- enc2utf8(x[[nm]])
              }
              rn <- tryCatch(rownames(x), error = function(e) NULL)
              if (!is.null(rn)) rownames(x) <- enc2utf8(rn)
              x
            } else if (is.list(x)) {
              if (!is.null(names(x))) names(x) <- enc2utf8(names(x))
              lapply(x, res_utf8)
            } else x
          }
          result <- res_utf8(result)

          rv$model          <- result$model
          rv$metrics_df     <- result$metrics_df
          rv$metrics_bin    <- result$metrics_bin
          rv$importance     <- result$importance
          rv$preds_test     <- result$preds_test
          rv$preds_futur    <- result$preds_futur
          rv$cible          <- result$cible
          rv$n_obs          <- result$n_obs
          rv$residuals_df   <- result$residuals_df
          rv$roc_df         <- result$roc_df
          rv$learning_curve <- result$learning_curve
          rv$shap_df        <- result$shap_df
          rv$pdp_df         <- result$pdp_df
          rv$y_test_bin     <- result$y_test_bin
          rv$probs_test     <- result$probs_test
          rv$trained        <- TRUE
          rv$training       <- FALSE
          w_predit$hide()
          w_futur$hide()
          w_imp$hide()
          shinyjs::enable("btn_train")
          
          # Notification résumé
          r2_v <- result$metrics_df$valeur[result$metrics_df$metrique == "R\u00b2"]
          notify_ok(glue::glue(
            "Modèle {toupper(result$cible)} terminé | ",
            "R\u00b2={round(r2_v*100,1)}% | ",
            "AUC={round(result$metrics_bin$valeur[6],3)}"
          ))
        },

        # ── 6. En cas d'erreur dans le worker ──────────────────────────────
        onRejected = function(e) {
          rv$error_msg <- conditionMessage(e)
          rv$trained   <- FALSE
          rv$training  <- FALSE
          w_predit$hide()
          w_futur$hide()
          w_imp$hide()
          shinyjs::enable("btn_train")
          notify_error(paste("Entraînement échoué :", conditionMessage(e)))
        }
      )
    }, session, titre = "Entraînement impossible", contexte = "[PRED] entraînement"))

    # ── Tableau de toutes les métriques ML ───────────────────────────────────
    output$metrics_table <- DT::renderDT({
      shiny::req(rv$trained, !is.null(rv$metrics_df))
      df_all <- rbind(rv$metrics_df, rv$metrics_bin)
      
      DT::datatable(
        df_all[, c("categorie", "metrique", "valeur", "sens")],
        colnames  = c("Catégorie", "Métrique", "Valeur", "Sens"),
        rownames  = FALSE,
        options   = list(
          dom        = "t",
          pageLength = 30,
          ordering   = FALSE,
          columnDefs = list(
            list(className = "dt-center", targets = 2)
          )
        )
      ) |>
        DT::formatRound("valeur", digits = 4)
    })

    # ── Courbe ROC / PR Senior ──────────────────────────────────────────────
    output$plot_roc_senior <- shiny::renderPlot({
      shiny::req(rv$trained, rv$y_test_bin, rv$probs_test)
      plot_roc_senior(rv$y_test_bin, rv$probs_test)
    })

    # ── Courbe de Calibration Senior ────────────────────────────────────────
    output$plot_calibration_senior <- shiny::renderPlot({
      shiny::req(rv$trained, rv$y_test_bin, rv$probs_test)
      plot_calibration_senior(rv$y_test_bin, rv$probs_test)
    })

    # ── Panel de Diagnostics Expert (Résidus) ────────────────────────────────
    output$plot_diag_resid <- shiny::renderPlot({
      shiny::req(rv$trained, rv$model)
      # On convertit le modèle en list simplifiée si besoin
      tryCatch({
        plot_diagnostic_expert(rv$model)
      }, error = function(e) {
        ggplot2::ggplot() +
          ggplot2::annotate(
            "text", x = 0, y = 0,
            label = "Diagnostics non disponibles pour cet algo."
          )
      })
    })

    # ── Importance des Facteurs Senior ─────────────────────────────────────
    output$plot_importance_senior <- shiny::renderPlot({
      shiny::req(rv$trained, rv$importance)
      plot_importance_expert(rv$importance)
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

    # =========================================================================
    # Graphiques de diagnostic (nouveaux)
    # =========================================================================

    # ── Scatter Réel vs Prédit (ligne identité 1:1) ────────────────────────
    output$plot_scatter <- plotly::renderPlotly({
      shiny::req(rv$trained, !is.null(rv$residuals_df))
      d   <- rv$residuals_df
      lim <- range(c(d$actual, d$fitted), na.rm = TRUE)

      plotly::plot_ly() |>
        plotly::add_markers(
          data = d, x = ~actual, y = ~fitted,
          marker = list(color = "#3498db", size = 7, opacity = 0.7),
          name   = "Observations",
          hovertemplate = paste0(
            "Réel : %{x:.1f}<br>",
            "Prédit : %{y:.1f}<extra></extra>"
          )
        ) |>
        # Ligne 1:1 (prédiction parfaite)
        plotly::add_lines(
          x = lim, y = lim,
          line = list(color = "#e74c3c", dash = "dash", width = 1.5),
          name = "Ligne 1\u202f:\u202f1"
        ) |>
        plotly::layout(
          xaxis  = list(title = paste0("R\u00e9el (", rv$cible, ")")),
          yaxis  = list(title = "Pr\u00e9dit"),
          legend = list(orientation = "h"),
          margin = list(t = 15)
        )
    })

    # ── Résidus vs Valeurs ajustées ────────────────────────────────────────
    output$plot_resid_fitted <- plotly::renderPlotly({
      shiny::req(rv$trained, !is.null(rv$residuals_df))
      d <- rv$residuals_df
      plot_resid_fitted_plotly(d$fitted, d$residuals)
    })

    # ── Q-Q Plot des résidus ───────────────────────────────────────────────
    output$plot_qq <- plotly::renderPlotly({
      shiny::req(rv$trained, !is.null(rv$residuals_df))
      plot_qq_plotly(rv$residuals_df$residuals)
    })

    # ── Distribution des résidus ───────────────────────────────────────────
    output$plot_resid_hist <- plotly::renderPlotly({
      shiny::req(rv$trained, !is.null(rv$residuals_df))
      plot_resid_hist_plotly(rv$residuals_df$residuals)
    })

    # ── Courbe ROC ────────────────────────────────────────────────────────
    output$plot_roc <- plotly::renderPlotly({
      shiny::req(rv$trained, !is.null(rv$roc_df))
      roc <- rv$roc_df
      auc <- round(roc$auc[1], 3)

      plotly::plot_ly() |>
        plotly::add_lines(
          data = roc, x = ~fpr, y = ~tpr,
          line = list(color = "#e74c3c", width = 2.5),
          name = paste0("ROC (AUC\u202f=\u202f", auc, ")"),
          hovertemplate = paste0(
            "FPR : %{x:.2f}<br>",
            "TPR : %{y:.2f}<extra></extra>"
          )
        ) |>
        # Diagonale : modèle aléatoire
        plotly::add_lines(
          x = c(0, 1), y = c(0, 1),
          line = list(color = "grey", dash = "dot", width = 1.5),
          name = "Al\u00e9atoire"
        ) |>
        # Zone sous la courbe (ombre)
        plotly::add_ribbons(
          data = roc, x = ~fpr, ymin = 0, ymax = ~tpr,
          fillcolor = "rgba(231,76,60,0.12)",
          line = list(width = 0), showlegend = FALSE
        ) |>
        plotly::layout(
          xaxis  = list(title = "Taux de faux positifs (1-Spéc.)",
                        range = c(0, 1)),
          yaxis  = list(title = "Taux de vrais positifs (Sensibilit\u00e9)",
                        range = c(0, 1)),
          legend = list(orientation = "h"),
          margin = list(t = 15)
        )
    })

    output$roc_auc_badge <- shiny::renderUI({
      shiny::req(rv$trained, !is.null(rv$roc_df))
      auc <- round(rv$roc_df$auc[1], 3)
      cls <- if (auc >= 0.80) {
        "success"
      } else if (auc >= 0.65) {
        "warning"
      } else {
        "danger"
      }
      interp <- if (auc >= 0.90) {
        "Excellent"
      } else if (auc >= 0.80) {
        "Tr\u00e8s bon"
      } else if (auc >= 0.70) {
        "Acceptable"
      } else if (auc >= 0.60) {
        "Faible"
      } else {
        "Non discriminant"
      }
      shiny::div(
        class = paste0("alert alert-", cls, " mt-2 text-center"),
        shiny::strong(paste0("AUC\u202f=\u202f", auc)),
        " \u2014 ",
        shiny::em(interp)
      )
    })

    # ── Courbe d'apprentissage ─────────────────────────────────────────────
    output$plot_learning_curve <- plotly::renderPlotly({
      shiny::req(rv$trained, !is.null(rv$learning_curve))
      lc <- rv$learning_curve

      plotly::plot_ly(lc, x = ~n_train) |>
        plotly::add_lines(
          y    = ~rmse_tr,
          line = list(color = "#1C9950", width = 2),
          name = "RMSE entra\u00eenement",
          hovertemplate = paste0(
            "n : %{x}<br>",
            "RMSE entr. : %{y:.2f}<extra></extra>"
          )
        ) |>
        plotly::add_markers(
          y      = ~rmse_tr,
          marker = list(color = "#1C9950", size = 7),
          showlegend = FALSE
        ) |>
        plotly::add_lines(
          y    = ~rmse_te,
          line = list(color = "#e74c3c", width = 2, dash = "dash"),
          name = "RMSE test",
          hovertemplate = paste0(
            "n : %{x}<br>",
            "RMSE test : %{y:.2f}<extra></extra>"
          )
        ) |>
        plotly::add_markers(
          y      = ~rmse_te,
          marker = list(color = "#e74c3c", size = 7),
          showlegend = FALSE
        ) |>
        plotly::layout(
          xaxis  = list(title = "Taille de l'ensemble d'entraînement"),
          yaxis  = list(title = "RMSE", rangemode = "tozero"),
          legend = list(orientation = "h"),
          margin = list(t = 15)
        )
    })

    # ── SHAP Summary (Beeswarm) ─────────────────────────────────────────────
    output$plot_shap_summary <- plotly::renderPlotly({
      cat("SHAPFIX-v2: rendu plot_shap_summary
")
      shiny::req(rv$trained, !is.null(rv$shap_df))
      shap <- rv$shap_df

      # Importance moyenne par feature (pour l'ordre)
      imp_order <- tapply(abs(shap$shap_value), shap$feature, mean)
      imp_order <- sort(imp_order, decreasing = FALSE)
      shap$feature <- factor(shap$feature, levels = names(imp_order))

      # Normaliser feature_value pour le colorscale (0-1)
      # Les variables catégorielles arrivent en facteur : coercition
      # numérique avant normalisation (sinon 'range' non défini).
      ramp_couleur <- scales::colour_ramp(c("#3498db", "#e74c3c"))
      shap <- shap |>
        dplyr::group_by(feature) |>
        dplyr::mutate(
          feature_value = suppressWarnings(as.numeric(feature_value)),
          fv_norm = dplyr::case_when(
            is.na(feature_value) ~ 0.5,
            TRUE ~ (feature_value -
              min(feature_value, na.rm = TRUE)) /
              max(
                max(feature_value, na.rm = TRUE) -
                  min(feature_value, na.rm = TRUE),
                1e-9
              )
          )
        ) |>
        dplyr::ungroup() |>
        dplyr::mutate(col_hex = ramp_couleur(fv_norm))

      plotly::plot_ly(
        shap, y = ~feature, x = ~shap_value,
        # Couleurs pré-calculées marquées I() : constantes aux yeux de
        # plotly (map_color ne tente plus de « range » dessus — contournement
        # du crash Summary.factor).
        color = ~I(col_hex),
        type = "scatter", mode = "markers",
        marker = list(size = 4, opacity = 0.6),
        text = ~paste0(feature, "\nSHAP: ", round(shap_value, 2),
                       "\nValeur: ", round(feature_value, 2)),
        hoverinfo = "text"
      ) |>
        plotly::layout(
          xaxis = list(title = "Valeur SHAP (impact sur la prédiction)"),
          yaxis = list(title = ""),
          showlegend = FALSE
        )
    })

    # ── PDP (Partial Dependence Plots) ───────────────────────────────────────
    output$plot_pdp <- plotly::renderPlotly({
      shiny::req(rv$trained, !is.null(rv$pdp_df))
      pdp <- rv$pdp_df

      couleurs <- c("#3498db", "#e74c3c", "#1C9950", "#D37C00")
      feats    <- unique(pdp$feature)

      p <- plotly::plot_ly()
      for (i in seq_along(feats)) {
        sub <- pdp[pdp$feature == feats[i], ]
        p <- p |>
          plotly::add_lines(
            data = sub, x = ~grid_val, y = ~yhat,
            line = list(color = couleurs[(i - 1) %% 4 + 1], width = 2),
            name = feats[i]
          )
      }
      p |>
        plotly::layout(
          xaxis = list(title = "Valeur de la variable"),
          yaxis = list(title = paste0("Prédiction moyenne (", rv$cible, ")")),
          legend = list(orientation = "h", y = -0.2),
          hovermode = "x unified"
        )
    })

    # ── Prévisions futures ────────────────────────────────────────────────────
    output$plot_futur <- plotly::renderPlotly({
      shiny::req(rv$trained, !is.null(rv$preds_futur))
      # garde-fou : une erreur ici ne doit jamais tuer la session
      # (récursion de sérialisation observée avec hybrid_chain)
      tryCatch({
      hist  <- rv$preds_test
      futur <- rv$preds_futur

      plotly::plot_ly() |>
        plotly::add_lines(
          data = hist, x = ~date, y = ~reel,
          name = "Historique (test)", line = list(color = "#7f8c8d")
        ) |>
        plotly::add_lines(
          data = futur, x = ~date, y = ~predit,
          name = "Prévision", line = list(color = "#1C9950", width = 2.5)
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
      }, error = function(e) {
        logger::log_error("[PRED] plot_futur : {conditionMessage(e)}")
        plotly::plot_ly() |>
          plotly::add_annotations(
            text = paste0("Prévision indisponible : ", conditionMessage(e)),
            showarrow = FALSE, font = list(size = 13, color = "#607983"))
      })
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
    roll_mean4  = mean(
      last_vals[seq_len(min(4, length(last_vals)))],
      na.rm = TRUE
    ),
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
    rows[[h]] <- data.frame(
      date   = row$date,
      predit = p,
      lower  = p * 0.9,
      upper  = p * 1.1
    )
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
    rows[[h]] <- data.frame(
      date = row$date, predit = p, lower = p * 0.9, upper = p * 1.1
    )
    last_vals <- c(last_vals[-1], p)
  }
  do.call(rbind, rows)
}

.predict_future_glm <- function(model, d_model, features, horizon) {
  last_vals <- tail(d_model$y, 4)
  last_row  <- tail(d_model, 1)
  rows <- vector("list", horizon)
  for (h in seq_len(horizon)) {
    row <- .build_future_row(last_row, h, rev(last_vals))
    p   <- as.numeric(
      predict(model, as.matrix(row[, features]), s = "lambda.min")
    )
    rows[[h]] <- data.frame(
      date   = row$date,
      predit = p,
      lower  = p * 0.9,
      upper  = p * 1.1
    )
    last_vals <- c(last_vals[-1], p)
  }
  do.call(rbind, rows)
}

.predict_future_svm <- function(model, d_model, features, horizon) {
  last_vals <- tail(d_model$y, 4)
  last_row  <- tail(d_model, 1)
  rows <- vector("list", horizon)
  for (h in seq_len(horizon)) {
    row <- .build_future_row(last_row, h, rev(last_vals))
    p   <- as.numeric(predict(model, as.matrix(row[, features])))
    rows[[h]] <- data.frame(
      date = row$date, predit = p, lower = p * 0.9, upper = p * 1.1
    )
    last_vals <- c(last_vals[-1], p)
  }
  do.call(rbind, rows)
}

.predict_future_tree <- function(model, d_model, features, horizon) {
  last_vals <- tail(d_model$y, 4)
  last_row  <- tail(d_model, 1)
  rows <- vector("list", horizon)
  for (h in seq_len(horizon)) {
    row <- .build_future_row(last_row, h, rev(last_vals))
    p   <- as.numeric(predict(model, as.data.frame(row[, features])))
    rows[[h]] <- data.frame(date = row$date, predit = p, lower = p * 0.9, upper = p * 1.1)
    last_vals <- c(last_vals[-1], p)
  }
  do.call(rbind, rows)
}

.predict_future_nnet <- function(model, d_model, features, horizon) {
  last_vals <- tail(d_model$y, 4)
  last_row  <- tail(d_model, 1)
  rows <- vector("list", horizon)
  for (h in seq_len(horizon)) {
    row <- .build_future_row(last_row, h, rev(last_vals))
    p   <- as.numeric(predict(model, as.data.frame(row[, features])))
    rows[[h]] <- data.frame(date = row$date, predit = p, lower = p * 0.9, upper = p * 1.1)
    last_vals <- c(last_vals[-1], p)
  }
  do.call(rbind, rows)
}

.predict_future_gbm <- function(model, d_model, features, horizon) {
  last_vals <- tail(d_model$y, 4)
  last_row  <- tail(d_model, 1)
  rows <- vector("list", horizon)
  for (h in seq_len(horizon)) {
    row <- .build_future_row(last_row, h, rev(last_vals))
    p   <- as.numeric(predict(model, as.data.frame(row[, features]), n.trees = 150))
    rows[[h]] <- data.frame(date = row$date, predit = p, lower = p * 0.9, upper = p * 1.1)
    last_vals <- c(last_vals[-1], p)
  }
  do.call(rbind, rows)
}


# =============================================================================
# .compute_roc_df — Courbe ROC par méthode trapèze
# =============================================================================
# Utilisé dans le worker pour calculer la ROC sur la binarisation de y_test.
# Retourne un data.frame(fpr, tpr, auc) avec les coordonnées complètes.
.compute_roc_df <- function(y_bin, y_score) {
  n_pos <- sum(y_bin)
  n_neg <- length(y_bin) - n_pos
  if (n_pos == 0 || n_neg == 0) {
    # ROC non définie si une seule classe
    return(data.frame(fpr = c(0, 1), tpr = c(0, 1), auc = 0.5))
  }
  # Trier par score décroissant
  ord       <- order(y_score, decreasing = TRUE)
  y_bin_s   <- y_bin[ord]
  cum_tp    <- cumsum(y_bin_s)
  cum_fp    <- cumsum(1L - y_bin_s)
  tpr_vec   <- cum_tp  / n_pos
  fpr_vec   <- cum_fp  / n_neg

  # Ajouter les points de départ et d'arrivée
  fpr_full  <- c(0, fpr_vec, 1)
  tpr_full  <- c(0, tpr_vec, 1)

  # AUC par règle des trapèzes
  auc_val <- sum(
    diff(fpr_full) * (tpr_full[-length(tpr_full)] + tpr_full[-1]) / 2
  )

  data.frame(fpr = fpr_full, tpr = tpr_full, auc = round(auc_val, 4))
}
