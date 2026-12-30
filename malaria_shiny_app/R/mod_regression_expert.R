# R/mod_regression_expert.R
# Module de Régression Statistiques Inférentielles (Inférence vs Prédiction)
# LM, Logistic, Poisson, Negative Binomial, Multicolinéarité, Diagnostics
# =============================================================================

#' UI du module Régression Expert
#' @param id Namespace Shiny
#' @export
mod_regression_expert_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::fluidRow(
      # ── Panneau de contrôle ────────────────────────────────────────────────
      shiny::column(3,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("list-check"), " Configuration"),
          status = "primary", solidHeader = TRUE, width = 12,

          shinyWidgets::pickerInput(
            ns("var_y"), "Variable Dépendante (Y)",
            choices = NULL, options = list(`live-search` = TRUE)
          ),
          
          shinyWidgets::pickerInput(
            ns("var_x"), "Variables Indépendantes (X)",
            choices = NULL, multiple = TRUE,
            options = list(`live-search` = TRUE, `actions-box` = TRUE)
          ),

          shinyWidgets::pickerInput(
            ns("type_modele"), "Type de Modèle",
            choices = c(
              "Régression Linéaire (Continue)" = "gaussian",
              "Régression Logistique (Binaire)" = "binomial",
              "Régression de Poisson (Compte)" = "poisson",
              "Régression Binomiale Négative" = "negbin",
              "Régression Elastic Net (Ridge/Lasso)" = "glmnet"
            ),
            selected = "gaussian"
          ),

          shiny::conditionalPanel(
            condition = sprintf(
              "input['%s'] == 'gaussian' || input['%s'] == 'binomial'",
              ns("type_modele"), ns("type_modele")
            ),
            shiny::checkboxInput(
              ns("auto_step"), "Sélection pas à pas (Stepwise AIC)",
              value = FALSE
            )
          ),

          shiny::hr(),
          shiny::actionButton(
            ns("btn_calc"), "Lancer l'Analyse",
            icon = shiny::icon("play"),
            class = "btn-success btn-block"
          )
        ),
        
        # ── Panneau Info / Suggestions ───────────────────────────────────────
        shiny::uiOutput(ns("expert_status"))
      ),

      # ── Résultats ──────────────────────────────────────────────────────────
      shiny::column(9,
        bs4Dash::bs4TabCard(
          title = shiny::tagList(
            shiny::icon("square-poll-vertical"), " Résultats Inférentiels"
          ),
          id = ns("tab_reg"), status = "info", solidHeader = TRUE, width = 12,
          side = "right",

          shiny::tabPanel(
            "Analyse Inférentielle",
            shiny::icon("table"),
            shiny::h5("Tableau de Régression (gtsummary)"),
            gt::gt_output(ns("tab_results")),
            shiny::hr(),
            shiny::h5("Graphique des Coefficients (Senior)"),
            shiny::plotOutput(ns("plot_coefs"), height = "500px")
          ),

          shiny::tabPanel(
            "Discrimination & Calibration",
            shiny::icon("bullseye"),
            shiny::fluidRow(
              shiny::column(6, shiny::plotOutput(ns("plot_reg_roc"))),
              shiny::column(6, shiny::plotOutput(ns("plot_reg_calib")))
            )
          ),

          shiny::tabPanel(
            "Diagnostics (Postulats)",
            shiny::icon("stethoscope"),
            shiny::plotOutput(ns("plot_performance"), height = "800px")
          ),

          shiny::tabPanel(
            "Métriques Globales",
            shiny::icon("gauge-high"),
            shiny::tableOutput(ns("table_metrics"))
          )
        )
      )
    )
  )
}

#' Serveur du module Régression Expert
#' @param id Namespace
#' @param df Reactive — tibble
#' @export
mod_regression_expert_server <- function(id, df) {
  shiny::moduleServer(id, function(input, output, session) {

    rv <- shiny::reactiveValues(
      model_final = NULL,
      status_msg  = NULL,
      trained     = FALSE
    )

    # ── Mises à jour variables ────────────────────────────────────────────────
    shiny::observeEvent(df(), sans_erreur(function() {
      d <- df()
      shiny::req(is.data.frame(d), nrow(d) > 0)
      cols <- names(d)
      cols_num <- cols[sapply(d, is.numeric)]
      
      shinyWidgets::updatePickerInput(session, "var_y", choices = cols,
                                      selected = cols_num[1])
      shinyWidgets::updatePickerInput(
        session, "var_x", choices = cols,
        selected = intersect(cols_num, setdiff(cols_num, cols_num[1]))
      )
    }, session, titre = "Mise à jour des variables impossible",
      contexte = "[REG] variables"))

    # ── Moteur de calcul (async worker) ─────────────────────────────────────
    reg_running <- shiny::reactiveVal(FALSE)
    shiny::observeEvent(input$btn_calc, sans_erreur(function() {
      if (isTRUE(reg_running())) return()
      d <- df()
      y <- input$var_y
      x_list <- input$var_x
      m_type <- input$type_modele
      auto_step <- isTRUE(input$auto_step)

      shiny::req(y, length(x_list) > 0)

      # Nettoyage données (retrait NA pour les colonnes concernées)
      d_clean <- d[, c(y, x_list)] |> tidyr::drop_na()
      formula_str <- paste(y, "~", paste(x_list, collapse = " + "))

      rv$status_msg <- NULL
      reg_running(TRUE)
      future_promise_isole({
        tryCatch({
          if (m_type == "binomial") {
            yv <- d_clean[[y]]
            y_ok <- (is.numeric(yv) && all(yv %in% c(0, 1)) &&
                       length(unique(yv)) == 2) ||
              (is.factor(yv) && nlevels(droplevels(yv)) == 2)
            if (!y_ok) {
              stop(paste(
                "Pour une r\u00e9gression logistique, Y doit \u00eatre binaire (0/1",
                "ou facteur \u00e0 2 niveaux) avec deux classes pr\u00e9sentes",
                "apr\u00e8s retrait des NA."
              ))
            }
          }
          fit <- if (m_type == "negbin") {
            MASS::glm.nb(as.formula(formula_str), data = d_clean)
          } else if (m_type == "glmnet") {
            X_mat <- as.matrix(d_clean[, x_list])
            y_vec <- d_clean[[y]]
            glmnet::cv.glmnet(X_mat, y_vec, alpha = 0.5)
          } else {
            stats::glm(as.formula(formula_str), data = d_clean, family = m_type)
          }
          if (auto_step && m_type %in% c("gaussian", "binomial")) {
            fit <- stats::step(fit, trace = FALSE)
          }
          list(fit = fit)
        }, error = function(e) list(erreur = conditionMessage(e)))
      }, seed = TRUE) |>
        promises::then(
          onFulfilled = promises_sans_risque(function(res) {
            reg_running(FALSE)
            if (!is.null(res$erreur)) {
              rv$status_msg <- paste("Erreur modèle :", res$erreur)
              rv$model_final <- NULL
              rv$trained <- FALSE
              return()
            }
            rv$model_final <- res$fit
            rv$trained <- TRUE
            rv$status_msg <- NULL
          }),
          onRejected = promises_sans_risque(function(e) {
            reg_running(FALSE)
            logger::log_error("[REG] worker modèle : {conditionMessage(e)}")
            rv$status_msg <- paste("Erreur modèle :", conditionMessage(e))
            rv$model_final <- NULL
            rv$trained <- FALSE
          })
        )
    }, session, titre = "Calcul du modèle impossible", contexte = "[REG] modèle (async)"))

    # ── Rendu Table gtsummary ─────────────────────────────────────────────────
    output$tab_results <- gt::render_gt({
      shiny::validate(shiny::need(rv$model_final,
        "Lancez l'analyse (bouton « Lancer l'Analyse ») pour afficher le tableau de régression."))
      m <- rv$model_final
      
      if (inherits(m, "cv.glmnet")) {
        cf <- as.matrix(stats::coef(m, s = "lambda.min"))
        df_coef <- data.frame(
          Variable = rownames(cf),
          Coefficient = as.numeric(cf[, 1L]),
          stringsAsFactors = FALSE
        )
        df_coef <- df_coef[
          df_coef$Coefficient != 0 | df_coef$Variable == "(Intercept)",
          , drop = FALSE
        ]
        gt::gt(df_coef) |>
          gt::fmt_number(columns = "Coefficient", decimals = 4) |>
          gt::cols_label(
            Variable = "Variable",
            Coefficient = "Coefficient (lambda.min)"
          )
      } else {
        exp_flag <- input$type_modele %in% c("binomial", "poisson", "negbin")
        label_exp <- if (input$type_modele == "binomial") {
          "Odds Ratio"
        } else if (input$type_modele == "gaussian") {
          "Béta"
        } else {
          "Ratio de taux"
        }

        tbl <- gtsummary::tbl_regression(
          m, exponentiate = exp_flag, add_estimate_to_reference_rows = TRUE
        )
        # add_global_p (car::Anova) échoue sur un modèle à coefficients aliasés :
        # on conserve alors le tableau sans p-value globale.
        tbl <- tryCatch(gtsummary::add_global_p(tbl), error = function(e) tbl)
        tbl |>
          gtsummary::add_glance_table(include = c("nobs", "AIC", "logLik")) |>
          gtsummary::modify_header(
            label = "**Variable**",
            estimate = paste0("**", label_exp, "**")
          ) |>
          gtsummary::bold_labels() |>
          gtsummary::as_gt()
      }
    })

    # ── Graphique des Coefficients (Senior) ──────────────────────────────────
    output$plot_coefs <- shiny::renderPlot({
      shiny::validate(shiny::need(rv$model_final,
        "Lancez l'analyse (bouton « Lancer l'Analyse ») pour afficher les coefficients du modèle."))
      if (input$type_modele == "glmnet") {
        plot(rv$model_final) # Plot de convergence pour glmnet
      } else {
        res_tbl <- gtsummary::tbl_regression(
          rv$model_final,
          exponentiate = (input$type_modele != "gaussian")
        )
        plot(res_tbl) +
          ggplot2::theme_minimal() +
          ggplot2::labs(title = "Impact des facteurs (Coefficients/OR)")
      }
    })

    # ── ROC & Calibration (Si Logistique) ────────────────────────────────────
    output$plot_reg_roc <- shiny::renderPlot({
      shiny::validate(
        shiny::need(rv$model_final,
          "Lancez l'analyse (bouton « Lancer l'Analyse ») pour afficher la courbe ROC."),
        shiny::need(input$type_modele == "binomial",
          "La courbe ROC est disponible uniquement pour une régression logistique (Binaire)."))
      m <- rv$model_final
      plot_roc_senior(m$y, stats::fitted(m))
    })

    output$plot_reg_calib <- shiny::renderPlot({
      shiny::validate(
        shiny::need(rv$model_final,
          "Lancez l'analyse (bouton « Lancer l'Analyse ») pour afficher la calibration."),
        shiny::need(input$type_modele == "binomial",
          "La calibration est disponible uniquement pour une régression logistique (Binaire)."))
      m <- rv$model_final
      plot_calibration_senior(m$y, stats::fitted(m))
    })

    # ── Rendu Diagnostics (Indispensable pour Expert) ─────────────────────────
    output$plot_performance <- shiny::renderPlot({
      shiny::validate(
        shiny::need(rv$model_final,
          "Lancez l'analyse (bouton « Lancer l'Analyse ») pour afficher les diagnostics du modèle."),
        shiny::need(input$type_modele != "glmnet",
          "Les diagnostics postulats ne s'appliquent pas au modèle Elastic Net."))
      plot_diagnostic_expert(rv$model_final)
    })

    # ── Table Métriques ───────────────────────────────────────────────────────
    output$table_metrics <- shiny::renderTable({
      shiny::validate(shiny::need(rv$model_final,
        "Lancez l'analyse (bouton « Lancer l'Analyse ») pour afficher les métriques globales."))
      if (inherits(rv$model_final, "cv.glmnet")) {
        cv <- rv$model_final
        cf <- as.matrix(stats::coef(cv, s = "lambda.min"))
        dev_idx <- which.min(abs(cv$lambda - cv$lambda.min))
        data.frame(
          Metrique = c(
            "Lambda (min)", "Lambda (1-SE)",
            "Coefficients non nuls", "Déviance expliquée"
          ),
          Valeur = c(
            as.character(signif(cv$lambda.min, 4)),
            as.character(signif(cv$lambda.1se, 4)),
            as.character(sum(as.numeric(cf) != 0)),
            as.character(round(cv$glmnet.fit$dev.ratio[dev_idx], 4))
          )
        )
      } else {
        res <- performance::model_performance(rv$model_final)
        data.frame(
          Metrique = names(res),
          Valeur = as.character(round(unlist(res), 4))
        )
      }
    })

    # ── Système Expert de Suggestions ─────────────────────────────────────────
    output$expert_status <- shiny::renderUI({
      if (!is.null(rv$status_msg)) {
        return(shiny::div(class = "alert alert-danger", rv$status_msg))
      }
      if (!rv$trained) return(NULL)

      if (identical(input$type_modele, "glmnet")) {
        return(shiny::div(
          class = "card card-info",
          style = "width:100%; margin-bottom:10px;",
          shiny::div(class = "card-header",
            shiny::strong(shiny::icon("circle-info"), " Diagnostic Expert")),
          shiny::div(class = "card-body",
            "Modèle Elastic Net : les diagnostics de postulats ",
            "(VIF, surdispersion, normalité) ne s'appliquent pas.")
        ))
      }

      # 0. Coefficients aliasés (colinéarité parfaite)
      alias_msg <- NULL
      coef_na <- tryCatch({
        cf <- stats::coef(rv$model_final)
        nm <- names(cf)
        if (is.null(nm)) character(0) else nm[is.na(cf)]
      }, error = function(e) character(0))
      if (length(coef_na) > 0) {
        alias_msg <- shiny::div(
          class = "alert alert-warning",
          shiny::strong("Colinéarité parfaite détectée !"),
          shiny::br(), "Coefficients non estimables (aliasés) : ",
          paste(coef_na, collapse = ", "),
          ". Retirez ou combinez ces variables."
        )
      }

      # 1. Vérification Multicolinéarité (VIF)
      vif_msg <- NULL
      if (length(input$var_x) > 1) {
        vif_vals <- tryCatch(
          performance::check_collinearity(rv$model_final),
          error = function(e) NULL
        )
        if (!is.null(vif_vals)) {
          vif_high <- vif_vals[vif_vals$VIF > 5, ]
          if (nrow(vif_high) > 0) {
            vif_msg <- shiny::div(
              class = "alert alert-warning",
              shiny::strong("Attention : Multicolinéarité détectée !"),
              shiny::br(), "Les variables : ",
              paste(vif_high$Term, collapse = ", "),
              " sont corrélées (VIF > 5). Cela peut fausser les p-values."
            )
          }
        }
      }

      # 2. Vérification surdispersion (pour Poisson)
      disp_msg <- NULL
      if (input$type_modele == "poisson") {
        disp_test <- performance::check_overdispersion(rv$model_final)
        if (disp_test$p_value < 0.05) {
          disp_msg <- shiny::div(
            class = "alert alert-danger",
            shiny::strong("Surdispersion détectée !"),
            shiny::br(),
            "Le modèle de Poisson n'est pas adapté.",
            " Suggéré : Passez au modèle Binomial Négatif."
          )
        }
      }
      
      # 3. Vérification Normalité (Pour Linéaire)
      norm_msg <- NULL
      if (input$type_modele == "gaussian") {
        norm_test <- performance::check_normality(rv$model_final)
        if (norm_test[1] < 0.05) {
          norm_msg <- shiny::div(
            class = "alert alert-warning",
            shiny::strong("Non-normalité des résidus"),
            shiny::br(), "Suggéré : Essayez une transformation Log de votre variable cible (Y)."
          )
        }
      }

      # NOTE : bs4Card dans un renderUI se sérialise en JSON brut
      # (bug bs4Dash connu) — carte HTML pure à la place
      shiny::div(
        class = "card card-warning",
        style = "width:100%; margin-bottom:10px;",
        shiny::div(class = "card-header",
          shiny::strong(shiny::icon("stethoscope"), " Diagnostic Expert")),
        shiny::div(class = "card-body",
          alias_msg, vif_msg, disp_msg, norm_msg,
          if (is.null(alias_msg) && is.null(vif_msg) && is.null(disp_msg) && is.null(norm_msg)) {
            shiny::div(
              class = "text-success",
              shiny::icon("check"),
              " Aucune anomalie majeure de postulat détectée."
            )
          }
        )
      )
    })

  })
}
