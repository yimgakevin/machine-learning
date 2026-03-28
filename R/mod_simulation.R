# =============================================================================
# R/mod_simulation.R
# Module Simulation What-If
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
          )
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
#' @param df Reactive — tibble de cas
#' @param con Reactive — connexion DB
#' @export
mod_simulation_server <- function(id, df, con) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # Résultat de la simulation
    sim_result <- shiny::eventReactive(input$btn_simuler, {
      # Paramètres
      couv_moust <- input$couverture_moustiquaires / 100
      aspersion <- input$aspersion_intradomiciliaire / 100
      traitement <- input$traitement_rapide / 100
      tpr_init <- input$tpr_initial / 100
      duree <- input$duree_simulation
      
      # Modèle simplifié de transmission
      # Efficacité des interventions
      eff_moust <- 0.30  # 30% de réduction avec moustiquaires
      eff_aspersion <- 0.25  # 25% de réduction avec aspersion
      eff_traitement <- 0.20  # 20% de réduction avec traitement rapide
      
      # Impact combiné (modèle multiplicatif)
      impact_total <- 1 - (1 - eff_moust * couv_moust) * 
                          (1 - eff_aspersion * aspersion) * 
                          (1 - eff_traitement * traitement)
      
      # Simulation temporelle
      mois <- 1:duree
      tpr_scenario <- tpr_init * (1 - impact_total * (1 - exp(-0.3 * mois)))
      tpr_baseline <- rep(tpr_init, duree)
      
      # Cas évités (hypothèse: population de 10000, 10% testés)
      population <- 10000
      taux_test <- 0.10
      cas_baseline <- population * taux_test * tpr_baseline
      cas_scenario <- population * taux_test * tpr_scenario
      cas_evites <- sum(cas_baseline - cas_scenario)
      
      list(
        mois = mois,
        tpr_baseline = tpr_baseline * 100,
        tpr_scenario = tpr_scenario * 100,
        tpr_final = tail(tpr_scenario, 1) * 100,
        cas_evites = round(cas_evites),
        reduction = (tpr_init - tail(tpr_scenario, 1)) / tpr_init * 100,
        impact_total = impact_total
      )
    })
    
    # Plot de simulation
    output$plot_simulation <- plotly::renderPlotly({
      res <- sim_result()
      
      df_plot <- data.frame(
        mois = res$mois,
        Baseline = res$tpr_baseline,
        Scenario = res$tpr_scenario
      )
      
      plotly::plot_ly() |>
        plotly::add_lines(
          data = df_plot,
          x = ~mois,
          y = ~Baseline,
          name = "Sans intervention",
          line = list(color = "#c0392b", dash = "dash")
        ) |>
        plotly::add_lines(
          data = df_plot,
          x = ~mois,
          y = ~Scenario,
          name = "Avec interventions",
          line = list(color = "#27ae60")
        ) |>
        plotly::layout(
          xaxis = list(title = "Mois"),
          yaxis = list(title = "TPR (%)", range = c(0, max(res$tpr_baseline) * 1.1)),
          hovermode = "x unified",
          legend = list(orientation = "h", y = -0.2)
        )
    })
    
    # KPIs
    output$tpr_final <- shiny::renderText({
      res <- sim_result()
      paste0(round(res$tpr_final, 1), "%")
    })
    
    output$cas_evites <- shiny::renderText({
      res <- sim_result()
      scales::comma(res$cas_evites)
    })
    
    output$reduction <- shiny::renderText({
      res <- sim_result()
      paste0(round(res$reduction, 1), "%")
    })
    
    # Tableau des scénarios
    output$table_scenarios <- DT::renderDT({
      scenarios <- data.frame(
        Scenario = c(
          "Status quo",
          "Moustiquaires 80%",
          "Aspersion 80%",
          "Combiné (tous)"
        ),
        `Couverture MI` = c("50%", "80%", "50%", "80%"),
        `Aspersion` = c("30%", "30%", "80%", "80%"),
        `TPR final estimé` = c("25%", "20%", "22%", "12%"),
        `Réduction` = c("0%", "20%", "12%", "52%"),
        check.names = FALSE
      )
      
      DT::datatable(scenarios, options = list(dom = 't', paging = FALSE))
    })
  })
}
