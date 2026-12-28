# =============================================================================
# R/mod_survie.R
# Module Analyse de Survie (Kaplan-Meier)
# Malaria AI Decision System
# =============================================================================

#' UI du module Survie
#' @param id Namespace Shiny
#' @export
mod_survie_ui <- function(id) {
  ns <- shiny::NS(id)
  
  shiny::tagList(
    shiny::fluidRow(
      shiny::column(3,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("sliders"), " Paramètres"),
          status = "primary", solidHeader = TRUE, width = 12,
          
          shinyWidgets::pickerInput(
            ns("var_strata"),
            "Variable de stratification",
            choices = NULL, # Peuplé dynamiquement
            options = list(`live-search` = TRUE)
          ),
          
          shiny::sliderInput(
            ns("duree_max"),
            "Durée maximale (jours)",
            min = 7, max = 90, value = 30
          ),
          
          shiny::hr(),
          
          shiny::actionButton(
            ns("btn_analyser"),
            "Analyser",
            icon = shiny::icon("play"),
            class = "btn-primary btn-block"
          )
        )
      ),
      
      shiny::column(9,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("chart-area"), " Courbe de survie Kaplan-Meier"),
          status = "info", solidHeader = TRUE, width = 12,
          plotly::plotlyOutput(ns("plot_km"), height = "450px")
        )
      )
    ),
    
    shiny::fluidRow(
      shiny::column(6,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("table"), " Table de survie"),
          status = "success", solidHeader = TRUE, width = 12,
          DT::DTOutput(ns("table_survie"))
        )
      ),
      
      shiny::column(6,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("calculator"), " Statistiques"),
          status = "warning", solidHeader = TRUE, width = 12,
          shiny::verbatimTextOutput(ns("stats_survie"))
        )
      )
    )
  )
}

#' Serveur du module Survie
#' @param id Namespace
#' @param df Reactive — tibble de cas
#' @export
mod_survie_server <- function(id, df, df_individuel = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    w <- make_waiter(ns("plot_km"), "Analyse Kaplan-Meier…")

    # ── Peuplement dynamique ────────────────────────────────────────────────
    shiny::observe(sans_erreur(function() {
      d <- if (!is.null(df_individuel)) df_individuel() else df()
      shiny::req(is.data.frame(d), nrow(d) > 0)
      cols_cat <- names(d)[sapply(d, function(x) is.character(x) || is.factor(x))]
      choices <- c("Aucune" = "none", cols_cat)
      
      shinyWidgets::updatePickerInput(
        session, "var_strata",
        choices = choices,
        selected = intersect(c("sexe", "Sexe", "gender", "none"), names(choices))[1]
      )
    }, session, titre = "Mise à jour des variables impossible",
      contexte = "[SURVIE] variables"))

    # ── Analyse de survie (async worker) ────────────────────────────────────
    survie_res <- shiny::reactiveVal(NULL)
    survie_running <- shiny::reactiveVal(FALSE)
    survie_result <- shiny::reactive({
      res <- survie_res()
      shiny::validate(shiny::need(!is.null(res),
        if (isTRUE(survie_running())) "Calcul Kaplan-Meier en cours…"
        else "Cliquez sur 'Analyser' pour lancer Kaplan-Meier."))
      res
    })

    shiny::observeEvent(input$btn_analyser, sans_erreur(function() {
      if (isTRUE(survie_running())) return()
      w$show()
      on.exit(w$hide(), add = TRUE)

      # Préférer les données individuelles si disponibles
      d_indiv <- if (!is.null(df_individuel)) df_individuel() else tibble::tibble()
      d <- df()

      if ((is.null(d_indiv) || nrow(d_indiv) == 0) &&
          (is.null(d) || nrow(d) == 0)) {
        notify_warn("Aucune donnée disponible pour l'analyse de survie.")
        return()
      }

      # ── Données individuelles : survie par individu ──────────────────────
      if (!is.null(d_indiv) && nrow(d_indiv) > 0 &&
          "delai_suivi_jours" %in% names(d_indiv) &&
          "evolution_clinique" %in% names(d_indiv)) {

        dec_ind <- dash_deces(d_indiv$evolution_clinique)
        df_surv <- d_indiv |>
          dplyr::mutate(.dec = dec_ind) |>
          dplyr::filter(!is.na(delai_suivi_jours), delai_suivi_jours > 0,
                        !is.na(.dec)) |>
          dplyr::mutate(
            duree  = as.numeric(delai_suivi_jours),
            statut = as.integer(.dec),
            sexe   = if ("sexe" %in% names(d_indiv)) sexe else NA_character_,
            age_groupe = if ("age_groupe" %in% names(d_indiv)) age_groupe else NA_character_,
            region_nom = if ("region_nom" %in% names(d_indiv)) region_nom else NA_character_,
            district_nom = if ("district_nom" %in% names(d_indiv)) district_nom else NA_character_
          ) |>
          dplyr::filter(duree <= input$duree_max)

      } else {
        # ── Données agrégées : survie par district (logique originale) ──────
        if (is.null(d) || nrow(d) == 0 ||
            !all(c("district_id", "date", "deces") %in% names(d))) {
          notify_warn(paste(
            "Données insuffisantes pour l'analyse de survie :",
            "colonnes district_id, date et deces requises."))
          return()
        }

        d2 <- d
        d2$date <- suppressWarnings(as.Date(d2$date))
        d2$deces <- suppressWarnings(as.numeric(d2$deces))
        d2 <- d2[!is.na(d2$date), , drop = FALSE]
        if (nrow(d2) == 0) {
          notify_warn("Aucune date valide pour l'analyse de survie.")
          return()
        }
        if (!"district_nom" %in% names(d2))
          d2$district_nom <- as.character(d2$district_id)
        if (!"region_nom" %in% names(d2)) d2$region_nom <- NA_character_
        if (!"sexe" %in% names(d2)) d2$sexe <- NA_character_
        if (!"age_groupe" %in% names(d2)) d2$age_groupe <- NA_character_

        df_surv <- d2 |>
          dplyr::arrange(district_id, date) |>
          dplyr::group_by(district_id) |>
          dplyr::summarise(
            district_nom = dplyr::first(district_nom),
            region_nom   = dplyr::first(region_nom),
            sexe         = dplyr::first(sexe),
            age_groupe   = dplyr::first(age_groupe),
            date_debut   = min(date),
            date_deces   = {
              idx <- which(!is.na(deces) & deces > 0)
              if (length(idx) > 0) date[min(idx)] else as.Date(NA)
            },
            deces_connu  = any(!is.na(deces)),
            date_fin     = max(date),
            .groups      = "drop"
          ) |>
          dplyr::mutate(
            statut = dplyr::if_else(deces_connu,
                                    as.integer(!is.na(date_deces)),
                                    NA_integer_),
            duree  = as.numeric(
              dplyr::if_else(!is.na(date_deces), date_deces, date_fin) - date_debut
            ) + 1L
          ) |>
          dplyr::filter(!is.na(statut), duree > 0, duree <= input$duree_max)
      }

      if (nrow(df_surv) < 3) {
        notify_warn("Données insuffisantes pour l'analyse de survie (min 3 sujets/districts).")
        return()
      }

      var_strata <- input$var_strata %||% "none"
      survie_running(TRUE)
      survie_res(NULL)
      future_promise_isole({
        tryCatch({
          surv_obj <- survival::Surv(df_surv$duree, df_surv$statut)
          if (var_strata != "none" && var_strata %in% names(df_surv)) {
            formula <- as.formula(paste("surv_obj ~", var_strata))
            fit <- survival::survfit(formula, data = df_surv)
            logrank <- survival::survdiff(formula, data = df_surv)
          } else {
            fit <- survival::survfit(surv_obj ~ 1)
            logrank <- NULL
          }
          list(fit = fit, logrank = logrank, data = df_surv,
               var_strata = var_strata)
        }, error = function(e) list(erreur = conditionMessage(e)))
      }, seed = TRUE) |>
        promises::then(
          onFulfilled = promises_sans_risque(function(res) {
            survie_running(FALSE)
            if (!is.null(res$erreur)) {
              notify_error(paste("Erreur survie :", res$erreur))
              return()
            }
            survie_res(res)
          }),
          onRejected = promises_sans_risque(function(e) {
            survie_running(FALSE)
            logger::log_error("[SURVIE] worker : {conditionMessage(e)}")
            notify_error(paste("Erreur survie :", conditionMessage(e)))
          })
        )
    }, session, titre = "Analyse de survie impossible", contexte = "[SURVIE] KM (async)"))

    # Plot Kaplan-Meier
    output$plot_km <- plotly::renderPlotly({
      res <- survie_result()
      shiny::validate(shiny::need(!is.null(res), "Cliquez sur 'Analyser' pour lancer Kaplan-Meier."))
      fit <- res$fit
      
      # Convertir en dataframe pour plotly
      strata_labels <- if (!is.null(fit$strata)) {
        rep(names(fit$strata), fit$strata)
      } else {
        rep("Global", length(fit$time))
      }

      df_plot <- data.frame(
        time   = fit$time,
        surv   = fit$surv,
        lower  = fit$lower,
        upper  = fit$upper,
        strata = strata_labels
      )
      
      p <- plotly::plot_ly()
      
      for (s in unique(df_plot$strata)) {
        ds <- df_plot |> dplyr::filter(strata == s)
        
        p <- p |> plotly::add_lines(
          data = ds,
          x = ~time,
          y = ~surv,
          name = s,
          line = list(shape = "hv", width = 2)
        ) |>
        plotly::add_ribbons(
          data = ds,
          x = ~time,
          ymin = ~lower,
          ymax = ~upper,
          fillcolor = "rgba(0,0,0,0.1)",
          line = list(color = "transparent"),
          showlegend = FALSE,
          name = paste(s, "(IC 95%)")
        )
      }
      
      p |> plotly::layout(
        xaxis = list(title = "Temps (jours)"),
        yaxis = list(title = "Probabilité de survie", range = c(0, 1)),
        hovermode = "x unified"
      )
    })
    
    # Table de survie
    output$table_survie <- DT::renderDT({
      res <- survie_result()
      shiny::validate(shiny::need(!is.null(res), "Lancez l'analyse d'abord."))
      fit <- res$fit
      
      df_table <- data.frame(
        Temps = fit$time,
        Survie = round(fit$surv, 3),
        `IC 95% bas` = round(fit$lower, 3),
        `IC 95% haut` = round(fit$upper, 3),
        Risque = round(1 - fit$surv, 3),
        `N à risque` = fit$n.risk
      )
      
      DT::datatable(df_table, options = list(pageLength = 15))
    })
    
    # Statistiques
    output$stats_survie <- shiny::renderPrint({
      res <- survie_result()
      shiny::validate(shiny::need(!is.null(res), "Lancez l'analyse d'abord."))
      
      cat("=== Kaplan-Meier Summary ===\n\n")
      print(summary(res$fit))
      
      if (!is.null(res$logrank)) {
        cat("\n=== Log-Rank Test ===\n\n")
        print(res$logrank)
      }
    })
  })
}
