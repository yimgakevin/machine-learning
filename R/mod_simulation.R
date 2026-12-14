# =============================================================================
# R/mod_simulation.R
# Module Simulation What-If
# Modèle illustratif calibré sur les données importées quand disponibles
# (population par district, tests mensuels, TPR initial observé).
# Malaria AI Decision System
# =============================================================================

#' UI du module Simulation
#' @param id Namespace Shiny
#' @export
mod_simulation_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::fluidRow(
      shiny::column(12,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("sliders"), " Simulation What-If"),
          status = "primary", solidHeader = TRUE, width = 12,

          shiny::p(
            "Simulez l'impact d'interventions sur la transmission du paludisme.",
            class = "text-muted"
          )
        )
      )
    ),

    shiny::fluidRow(
      shiny::column(4,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("gears"), " Paramètres de simulation"),
          status = "info", solidHeader = TRUE, width = 12,

          shiny::h5("Interventions"),

          shiny::sliderInput(
            ns("couverture_moustiquaires"),
            "Couverture moustiquaires (%)",
            min = 0, max = 100, value = 50
          ),

          shiny::sliderInput(
            ns("aspersion_intradomiciliaire"),
            "Aspersion intradomiciliaire (%)",
            min = 0, max = 100, value = 30
          ),

          shiny::sliderInput(
            ns("traitement_rapide"),
            "Accès au traitement rapide (%)",
            min = 0, max = 100, value = 70
          ),

          shiny::hr(),

          shiny::h5("Paramètres épidémiologiques"),

          shiny::sliderInput(
            ns("tpr_initial"),
            "TPR initial (%)",
            min = 0, max = 100, value = 25
          ),

          shiny::sliderInput(
            ns("duree_simulation"),
            "Durée simulation (mois)",
            min = 3, max = 24, value = 12
          ),

          shiny::hr(),

          shiny::actionButton(
            ns("btn_simuler"),
            "Lancer la simulation",
            icon = shiny::icon("play"),
            class = "btn-success btn-block"
          ),
          shiny::br(),
          shiny::p(class = "text-muted small",
            "Efficacités supposées : moustiquaires 30 %, aspersion 25 %, ",
            "traitement rapide 20 % (combinées multiplicativement) ; ",
            "population et tests mensuels calibrés sur les données importées ",
            "quand disponibles."),
          shiny::uiOutput(ns("hypotheses_simu"))
        )
      ),

      shiny::column(8,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("chart-line"), " Résultats de la simulation"),
          status = "success", solidHeader = TRUE, width = 12,
          plotly::plotlyOutput(ns("plot_simulation"), height = "450px")
        )
      )
    ),

    shiny::fluidRow(
      shiny::column(4,
        bs4Dash::bs4InfoBox(
          title = "TPR final estimé",
          value = shiny::textOutput(ns("tpr_final")),
          icon = shiny::icon("percent"),
          color = "danger",
          width = 12
        )
      ),

      shiny::column(4,
        bs4Dash::bs4InfoBox(
          title = "Cas évités",
          value = shiny::textOutput(ns("cas_evites")),
          icon = shiny::icon("shield-alt"),
          color = "success",
          width = 12
        )
      ),

      shiny::column(4,
        bs4Dash::bs4InfoBox(
          title = "Réduction",
          value = shiny::textOutput(ns("reduction")),
          icon = shiny::icon("chart-line"),
          color = "info",
          width = 12
        )
      )
    ),

    shiny::fluidRow(
      shiny::column(12,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("table"), " Scénarios comparatifs"),
          status = "secondary", solidHeader = FALSE, width = 12,
          collapsible = TRUE,
          DT::DTOutput(ns("table_scenarios"))
        )
      )
    )
  )
}

#' Serveur du module Simulation
#' @param id Namespace
#' @param df Reactive — tibble de cas (calibration population/tests/TPR)
#' @export
mod_simulation_server <- function(id, df) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Efficacités supposées des interventions (documentées dans l'UI)
    eff_moust <- 0.30
    eff_aspersion <- 0.25
    eff_traitement <- 0.20
    impact_de <- function(couv_, asp_, trait_) {
      1 - (1 - eff_moust * couv_) * (1 - eff_aspersion * asp_) *
          (1 - eff_traitement * trait_)
    }

    # TPR initial du curseur recalé sur le TPR observé des données importées
    shiny::observe({
      d <- tryCatch(df(), error = function(e) NULL)
      if (is.null(d) || nrow(d) == 0 || !"tpr" %in% names(d)) return()
      m <- mean(d$tpr, na.rm = TRUE)
      if (is.finite(m)) {
        shiny::updateSliderInput(session, "tpr_initial",
          value = round(min(100, max(0, m * 100))))
      }
    })

    # Résultat de la simulation
    sim_result <- shiny::eventReactive(input$btn_simuler, {
      lire <- function(id_, def) {
        v <- input[[id_]] %||% def
        if (length(v) != 1 || is.na(v)) def else as.numeric(v)
      }
      borner100 <- function(x) min(100, max(0, x)) / 100
      couv_moust <- borner100(lire("couverture_moustiquaires", 50))
      aspersion  <- borner100(lire("aspersion_intradomiciliaire", 30))
      traitement <- borner100(lire("traitement_rapide", 70))
      tpr_init   <- borner100(lire("tpr_initial", 25))
      duree <- max(1L, as.integer(lire("duree_simulation", 12)))

      # Calibration sur les données importées (repli explicite sinon)
      population <- 10000
      tests_mensuels <- NA_real_
      calib <- "valeurs par défaut du simulateur (population 10 000, 10 % testés/mois)"
      d <- tryCatch(df(), error = function(e) NULL)
      if (!is.null(d) && nrow(d) > 0) {
        if (all(c("district_id", "population_totale") %in% names(d))) {
          popd <- d |>
            dplyr::group_by(district_id) |>
            dplyr::summarise(p = dplyr::first(population_totale),
                             .groups = "drop") |>
            dplyr::pull(p)
          popd <- popd[is.finite(popd) & popd > 0]
          if (length(popd) > 0) {
            population <- sum(popd)
            calib <- "population calibrée sur les districts importés"
          }
        }
        if (all(c("cas_testes", "date") %in% names(d))) {
          span_jours <- as.numeric(
            max(d$date, na.rm = TRUE) - min(d$date, na.rm = TRUE))
          total_tests <- sum(d$cas_testes, na.rm = TRUE)
          if (is.finite(span_jours) && span_jours > 0 && total_tests > 0) {
            tests_mensuels <- total_tests / max(1, span_jours / 30.44)
            calib <- paste0(calib, " ; tests mensuels observés dans les données")
          }
        }
      }
      if (!is.finite(tests_mensuels)) tests_mensuels <- population * 0.10

      impact_total <- impact_de(couv_moust, aspersion, traitement)

      mois <- seq_len(duree)
      tpr_scenario <- tpr_init * (1 - impact_total * (1 - exp(-0.3 * mois)))
      tpr_baseline <- rep(tpr_init, duree)

      cas_evites <- sum(tests_mensuels * (tpr_baseline - tpr_scenario))
      reduction <- if (tpr_init > 0)
        (tpr_init - utils::tail(tpr_scenario, 1)) / tpr_init * 100 else 0

      list(
        mois = mois,
        tpr_baseline = tpr_baseline * 100,
        tpr_scenario = tpr_scenario * 100,
        tpr_final = utils::tail(tpr_scenario, 1) * 100,
        cas_evites = round(cas_evites),
        reduction = reduction,
        impact_total = impact_total,
        params = list(couv = couv_moust, asp = aspersion,
                      trait = traitement, tpr_init = tpr_init,
                      duree = duree),
        population = population,
        tests_mensuels = tests_mensuels,
        calib = calib
      )
    })

    res_reactif <- function() {
      res <- tryCatch(sim_result(), shiny.silent.error = function(e) NULL)
      shiny::validate(shiny::need(!is.null(res),
        "Cliquez sur 'Lancer la simulation' pour afficher les résultats."))
      res
    }

    # Plot de simulation
    output$plot_simulation <- plotly::renderPlotly({
      res <- res_reactif()
      df_plot <- data.frame(
        mois = res$mois,
        Baseline = res$tpr_baseline,
        Scenario = res$tpr_scenario
      )
      plotly::plot_ly() |>
        plotly::add_lines(
          data = df_plot, x = ~mois, y = ~Baseline,
          name = "Sans intervention",
          line = list(color = "#c0392b", dash = "dash")) |>
        plotly::add_lines(
          data = df_plot, x = ~mois, y = ~Scenario,
          name = "Avec interventions",
          line = list(color = "#1C9950")) |>
        plotly::layout(
          xaxis = list(title = "Mois"),
          yaxis = list(title = "TPR (%)",
                       range = c(0, max(res$tpr_baseline, 1) * 1.1)),
          hovermode = "x unified",
          legend = list(orientation = "h", y = -0.2))
    })

    # KPIs
    output$tpr_final <- shiny::renderText({
      res <- res_reactif()
      paste0(round(res$tpr_final, 1), "%")
    })

    output$cas_evites <- shiny::renderText({
      res <- res_reactif()
      scales::comma(res$cas_evites)
    })

    output$reduction <- shiny::renderText({
      res <- res_reactif()
      paste0(round(res$reduction, 1), "%")
    })

    # Hypothèses effectivement retenues pour le run
    output$hypotheses_simu <- shiny::renderUI({
      res <- res_reactif()
      shiny::tags$small(class = "text-muted",
        shiny::strong("Hypothèses du run : "),
        paste0("population ", scales::comma(res$population),
               " ; tests/mois ", scales::comma(round(res$tests_mensuels)),
               " ; source : ", res$calib, "."))
    })

    # Tableau des scénarios — calculé depuis le même modèle et les mêmes paramètres
    output$table_scenarios <- DT::renderDT({
      res <- res_reactif()
      p <- res$params
      tpr_final_scen <- function(impact_) {
        p$tpr_init * (1 - impact_ * (1 - exp(-0.3 * p$duree))) * 100
      }
      reduction_scen <- function(impact_) {
        if (p$tpr_init <= 0) return(0)
        (1 - tpr_final_scen(impact_) / (p$tpr_init * 100)) * 100
      }
      lignes <- list(
        list(nom = "Status quo", couv = 0, asp = 0, trait = 0, impact = 0),
        list(nom = "Moustiquaires 80 % (reste inchangé)",
             couv = 0.8, asp = p$asp, trait = p$trait),
        list(nom = "Aspersion 80 % (reste inchangé)",
             couv = p$couv, asp = 0.8, trait = p$trait),
        list(nom = "Scénario réglé (curseurs)",
             couv = p$couv, asp = p$asp, trait = p$trait)
      )
      scenarios <- do.call(rbind, lapply(lignes, function(l) {
        imp <- l$impact %||% impact_de(l$couv, l$asp, l$trait)
        data.frame(
          `Scénario` = l$nom,
          `Couverture MI` = paste0(round(l$couv * 100), "%"),
          `Aspersion` = paste0(round(l$asp * 100), "%"),
          `Traitement rapide` = paste0(round(l$trait * 100), "%"),
          `TPR final estimé` = paste0(round(tpr_final_scen(imp), 1), "%"),
          `Réduction` = paste0(round(reduction_scen(imp), 1), "%"),
          check.names = FALSE, stringsAsFactors = FALSE)
      }))
      DT::datatable(scenarios, options = list(dom = "t", paging = FALSE),
                    rownames = FALSE)
    })
  })
}
