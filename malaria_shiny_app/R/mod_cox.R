# =============================================================================
# R/mod_cox.R
# Module Modèle de Cox (Régression à risques proportionnels)
# Malaria AI Decision System
# =============================================================================

#' UI du module Cox
#' @param id Namespace Shiny
#' @export
mod_cox_ui <- function(id) {
  ns <- shiny::NS(id)
  
  shiny::tagList(
    shiny::fluidRow(
      shiny::column(3,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("sliders"), " Variables"),
          status = "primary", solidHeader = TRUE, width = 12,
          
          shinyWidgets::pickerInput(
            ns("var_covar"),
            "Covariables",
            choices = NULL, # Peuplé dynamiquement
            multiple = TRUE,
            options = list(`live-search` = TRUE)
          ),
          
          shiny::hr(),
          
          shinyWidgets::materialSwitch(
            ns("include_strata"),
            "Stratification",
            value = FALSE,
            status = "primary"
          ),
          
          shiny::conditionalPanel(
            condition = sprintf("input['%s'] == true", ns("include_strata")),
            shinyWidgets::pickerInput(
              ns("var_strata"),
              "Variable de stratification",
              choices = NULL, # Peuplé dynamiquement
              options = list(`live-search` = TRUE)
            )
          ),
          
          shiny::hr(),
          
          shiny::actionButton(
            ns("btn_ajuster"),
            "Ajuster le modèle",
            icon = shiny::icon("play"),
            class = "btn-primary btn-block"
          )
        )
      ),
      
      shiny::column(9,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("chart-bar"), " Hazard Ratios"),
          status = "info", solidHeader = TRUE, width = 12,
          plotly::plotlyOutput(ns("plot_hr"), height = "400px")
        )
      )
    ),
    
    shiny::fluidRow(
      shiny::column(6,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("table"), " Résultats du modèle"),
          status = "success", solidHeader = TRUE, width = 12,
          shiny::verbatimTextOutput(ns("resultats_cox"))
        )
      ),
      
      shiny::column(6,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("check-circle"), " Diagnostics"),
          status = "warning", solidHeader = TRUE, width = 12,
          shiny::verbatimTextOutput(ns("diagnostics_cox"))
        )
      )
    )
  )
}

#' Serveur du module Cox
#' @param id Namespace
#' @param df Reactive — tibble de cas
#' @export
mod_cox_server <- function(id, df, df_individuel = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    w <- make_waiter(ns("plot_hr"), "Ajustement du modèle de Cox…")

    # ── Peuplement dynamique ────────────────────────────────────────────────
    shiny::observe(sans_erreur(function() {
      d <- if (!is.null(df_individuel)) df_individuel() else df()
      shiny::req(is.data.frame(d), nrow(d) > 0)
      cols_num <- names(d)[sapply(d, is.numeric)]
      cols_cat <- names(d)[sapply(d, function(x) is.character(x) || is.factor(x))]
      
      shinyWidgets::updatePickerInput(
        session, "var_covar",
        choices = c(cols_num, cols_cat),
        selected = head(cols_num, 2)
      )
      
      shinyWidgets::updatePickerInput(
        session, "var_strata",
        choices = cols_cat,
        selected = if(length(cols_cat) > 0) cols_cat[1] else character(0)
      )
    }, session, titre = "Mise à jour des variables impossible",
      contexte = "[COX] variables"))

    # ── Ajustement du modèle (async worker) ────────────────────────────────
    cox_res <- shiny::reactiveVal(NULL)
    cox_running <- shiny::reactiveVal(FALSE)
    cox_result <- shiny::reactive({
      res <- cox_res()
      shiny::validate(shiny::need(!is.null(res),
        if (isTRUE(cox_running())) "Ajustement Cox en cours…"
        else "Sélectionnez les covariables puis 'Ajuster le modèle'."))
      res
    })

    shiny::observeEvent(input$btn_ajuster, sans_erreur(function() {
      if (isTRUE(cox_running())) return()
      w$show()
      on.exit(w$hide(), add = TRUE)

      # Préférer les données individuelles si disponibles
      d_indiv <- if (!is.null(df_individuel)) df_individuel() else tibble::tibble()
      d <- df()

      if ((is.null(d_indiv) || nrow(d_indiv) == 0) &&
          (is.null(d) || nrow(d) == 0)) {
        notify_warn("Aucune donnée disponible pour le modèle de Cox.")
        return()
      }

      if (!is.null(d_indiv) && nrow(d_indiv) > 0 &&
          "delai_suivi_jours" %in% names(d_indiv) &&
          "evolution_clinique" %in% names(d_indiv)) {
        # ── Données individuelles : Cox par individu ──────────────────────
        df_cox <- d_indiv |>
          dplyr::filter(!is.na(delai_suivi_jours), delai_suivi_jours > 0) |>
          dplyr::mutate(
            duree  = as.numeric(delai_suivi_jours),
            statut = as.integer(grepl("D[eé]c[eè]s", evolution_clinique, ignore.case = TRUE))
          ) |>
          tidyr::drop_na(duree)

      } else {
        # ── Données agrégées : Cox par district (logique originale) ────────
        df_cox <- d |>
          dplyr::arrange(district_id, date) |>
          dplyr::group_by(district_id) |>
          dplyr::summarise(
            district_nom         = dplyr::first(district_nom),
            region_nom           = dplyr::first(region_nom),
            sexe                 = dplyr::first(sexe),
            age_groupe           = dplyr::first(age_groupe),
            tpr                  = mean(tpr, na.rm = TRUE),
            incidence_pour_1000  = mean(incidence_pour_1000, na.rm = TRUE),
            date_debut           = min(date, na.rm = TRUE),
            date_deces           = {
              idx <- which(deces > 0)
              if (length(idx) > 0) date[min(idx)] else as.Date(NA)
            },
            date_fin             = max(date, na.rm = TRUE),
            .groups      = "drop"
          ) |>
          dplyr::mutate(
            statut = as.integer(!is.na(date_deces)),
            duree  = as.numeric(
              dplyr::if_else(!is.na(date_deces), date_deces, date_fin) - date_debut
            ) + 1L
          ) |>
          dplyr::filter(duree > 0) |>
          tidyr::drop_na(tpr, incidence_pour_1000)
      }

      if (nrow(df_cox) < 5) {
        notify_warn("Données insuffisantes pour le modèle de Cox (min 5 sujets/districts).")
        return()
      }

      covar <- input$var_covar %||% character(0)
      if (!length(covar)) {
        notify_warn("Sélectionnez au moins une covariable.")
        return()
      }
      covar_ok <- covar[covar %in% names(df_cox)]
      if (!length(covar_ok)) {
        notify_warn("Aucune covariable sélectionnée n'est disponible dans les données préparées.")
        return()
      }

      formula_str <- paste("survival::Surv(duree, statut) ~",
                           paste(covar_ok, collapse = " + "))
      if (isTRUE(input$include_strata) && !is.null(input$var_strata) &&
          input$var_strata %in% names(df_cox)) {
        formula_str <- paste(formula_str, "+ survival::strata(", input$var_strata, ")")
      }
      formula <- as.formula(formula_str)

      cox_running(TRUE)
      cox_res_val <- NULL
      promises::future_promise({
        tryCatch({
          fit <- survival::coxph(formula, data = df_cox)
          list(fit = fit, summary = summary(fit), data = df_cox)
        }, error = function(e) list(erreur = conditionMessage(e)))
      }, seed = TRUE) |>
        promises::then(
          onFulfilled = promises_sans_risque(function(res) {
            cox_running(FALSE)
            if (!is.null(res$erreur)) {
              shiny::showNotification(
                paste("Erreur Cox :", res$erreur), type = "error", duration = 8)
              return()
            }
            cox_res(res)
          }),
          onRejected = promises_sans_risque(function(e) {
            cox_running(FALSE)
            logger::log_error("[COX] worker : {conditionMessage(e)}")
            shiny::showNotification(
              paste("Erreur Cox :", conditionMessage(e)), type = "error", duration = 8)
          })
        )
    }, session, titre = "Modèle de Cox impossible", contexte = "[COX] ajustement (async)"))

    # Plot des Hazard Ratios
    output$plot_hr <- plotly::renderPlotly({
      res <- cox_result()
      shiny::req(!is.null(res))
      s <- res$summary
      
      # Extraire les HR et IC
      coefs <- s$coefficients
      confint <- s$conf.int
      
      df_hr <- data.frame(
        Variable = rownames(coefs),
        HR = coefs[, "exp(coef)"],
        IC_bas = confint[, "lower .95"],
        IC_haut = confint[, "upper .95"],
        p_value = coefs[, "Pr(>|z|)"]
      )
      
      plotly::plot_ly(
        df_hr,
        x = ~HR,
        y = ~reorder(Variable, HR),
        error_x = list(
          type = "data",
          array = ~IC_haut - HR,
          arrayminus = ~HR - IC_bas,
          color = "#7f8c8d"
        ),
        marker = list(
          color = ~ifelse(p_value < 0.05, "#c0392b", "#95a5a6"),
          size = 10
        ),
        type = "scatter",
        mode = "markers"
      ) |> plotly::layout(
        xaxis = list(
          title = "Hazard Ratio",
          type = "log",
          range = c(log(0.1), log(10))
        ),
        yaxis = list(title = ""),
        shapes = list(
          list(
            type = "line",
            x0 = 1, x1 = 1,
            y0 = 0, y1 = 1,
            yref = "paper",
            line = list(color = "#2c3e50", dash = "dash")
          )
        )
      )
    })
    
    # Résultats du modèle
    output$resultats_cox <- shiny::renderPrint({
      res <- cox_result()
      shiny::req(!is.null(res))
      print(res$summary)
    })

    # Diagnostics
    output$diagnostics_cox <- shiny::renderPrint({
      res <- cox_result()
      shiny::req(!is.null(res))
      fit <- res$fit
      
      cat("=== Test des risques proportionnels ===\n\n")
      zph <- survival::cox.zph(fit)
      print(zph)
      
      cat("\n=== AIC du modèle ===\n")
      cat("AIC:", AIC(fit), "\n")
      
      cat("\n=== Concordance (C-index) ===\n")
      cat("C-index:", fit$concordance["concordance"], "\n")
    })
  })
}
