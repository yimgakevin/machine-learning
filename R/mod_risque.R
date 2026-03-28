# =============================================================================
# R/mod_risque.R
# Module Score de Risque
# Malaria AI Decision System
# =============================================================================

#' UI du module Risque
#' @param id Namespace Shiny
#' @export
mod_risque_ui <- function(id) {
  ns <- shiny::NS(id)
  
  shiny::tagList(
    shiny::fluidRow(
      shiny::column(12,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("exclamation-triangle"), " Score de Risque Épidémiologique"),
          status = "danger", solidHeader = TRUE, width = 12,
          
          shiny::p(
            "Ce module calcule un score de risque composite basé sur plusieurs indicateurs épidémiologiques.",
            class = "text-muted"
          )
        )
      )
    ),
    
    shiny::fluidRow(
      shiny::column(4,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("sliders"), " Paramètres du score"),
          status = "primary", solidHeader = TRUE, width = 12,
          
          shinyhelper::helper(
            shiny::sliderInput(ns("poids_tpr"), "Poids du TPR",
                               min = 0, max = 100, value = 35),
            type = "inline", size = "s",
            title = "TPR — Taux de Positivité",
            content = "Indicateur OMS prioritaire. Normalisé sur 50% (seuil critique). Recommandé : 30-40% du score total."
          ),

          shinyhelper::helper(
            shiny::sliderInput(ns("poids_croissance"), "Poids de la croissance des cas",
                               min = 0, max = 100, value = 25),
            type = "inline", size = "s",
            title = "Croissance des cas",
            content = "Taux de croissance par rapport à la période précédente. Normalisé sur 100%. Capture les épidémies émergentes."
          ),

          shinyhelper::helper(
            shiny::sliderInput(ns("poids_mortalite"), "Poids de la mortalité",
                               min = 0, max = 100, value = 20),
            type = "inline", size = "s",
            title = "Mortalité — CFR",
            content = "Case Fatality Rate, normalisé sur 5% (seuil critique OMS). Un CFR > 5% indique une prise en charge insuffisante."
          ),

          shinyhelper::helper(
            shiny::sliderInput(ns("poids_incidence"), "Poids de l'incidence",
                               min = 0, max = 100, value = 20),
            type = "inline", size = "s",
            title = "Incidence pour 1000",
            content = "Incidence normalisée sur 10 cas pour 1000 habitants. Les poids sont auto-normalisés — leur somme n'a pas besoin d'être 100."
          ),
          
          shiny::hr(),
          
          shiny::actionButton(
            ns("btn_calculer"),
            "Calculer les scores",
            icon = shiny::icon("calculator"),
            class = "btn-danger btn-block"
          )
        )
      ),
      
      shiny::column(8,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("map"), " Carte des risques"),
          status = "warning", solidHeader = TRUE, width = 12,
          height = "450px",
          
          leaflet::leafletOutput(ns("carte_risque"), height = "380px")
        )
      )
    ),
    
    shiny::fluidRow(
      shiny::column(6,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("chart-bar"), " Distribution des scores"),
          status = "info", solidHeader = TRUE, width = 12,
          plotly::plotlyOutput(ns("plot_distribution"), height = "300px")
        )
      ),
      
      shiny::column(6,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("list-ol"), " Districts à haut risque"),
          status = "danger", solidHeader = TRUE, width = 12,
          DT::DTOutput(ns("table_risque"))
        )
      )
    )
  )
}

#' Serveur du module Risque
#' @param id Namespace
#' @param df Reactive — tibble de cas
#' @export
mod_risque_server <- function(id, df) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    w <- make_waiter(ns("carte_risque"), "Calcul des scores…")

    # Calcul des scores
    df_scores <- shiny::eventReactive(input$btn_calculer, {
      w$show()
      on.exit(w$hide(), add = TRUE)
      d <- df()
      if (is.null(d) || nrow(d) == 0) {
        notify_warn("Aucune donnée disponible — importez des données d'abord.")
        return(tibble::tibble())
      }

      # Normaliser les poids
      total_poids <- input$poids_tpr + input$poids_croissance + 
                     input$poids_mortalite + input$poids_incidence
      
      w_tpr <- input$poids_tpr / total_poids
      w_croissance <- input$poids_croissance / total_poids
      w_mortalite <- input$poids_mortalite / total_poids
      w_incidence <- input$poids_incidence / total_poids
      
      # Calcul par district
      d |>
        dplyr::arrange(district_id, date) |>
        dplyr::group_by(district_id) |>
        dplyr::mutate(
          # Lag 1 période (pas 7 — évite NA systématiques)
          croissance_cas = dplyr::if_else(
            dplyr::lag(cas_confirmes, 1) > 0,
            (cas_confirmes - dplyr::lag(cas_confirmes, 1)) /
              dplyr::lag(cas_confirmes, 1) * 100,
            NA_real_
          )
        ) |>
        dplyr::summarise(
          district_nom    = dplyr::first(district_nom),
          region_nom      = dplyr::first(region_nom),
          latitude        = dplyr::first(latitude),
          longitude       = dplyr::first(longitude),
          population      = dplyr::first(population_totale),
          
          # Indicateurs
          tpr_moyen       = mean(tpr, na.rm = TRUE),
          croissance_moy  = mean(croissance_cas, na.rm = TRUE),
          total_deces     = sum(deces, na.rm = TRUE),
          total_cas       = sum(cas_confirmes, na.rm = TRUE),
          pop             = dplyr::first(population_totale),
          
          .groups = "drop"
        ) |>
        dplyr::mutate(
          # Garde contre Inf / NaN (division par 0)
          cfr       = dplyr::if_else(total_cas > 0, total_deces / total_cas, 0),
          incidence = dplyr::if_else(!is.na(pop) & pop > 0,
                                     total_cas / pop * 1000, NA_real_),
          
          # Normaliser chaque indicateur (0-1)
          tpr_norm        = pmin(dplyr::coalesce(tpr_moyen,       0) / 0.5,   1),
          croissance_norm = pmin(pmax(dplyr::coalesce(croissance_moy, 0), 0) / 100, 1),
          mortalite_norm  = pmin(dplyr::coalesce(cfr,              0) / 0.05, 1),
          incidence_norm  = pmin(dplyr::coalesce(incidence,        0) / 10,   1),
          
          # Score composite
          score_risque = w_tpr * tpr_norm + 
                         w_croissance * croissance_norm +
                         w_mortalite * mortalite_norm +
                         w_incidence * incidence_norm,
          
          # Niveau de risque
          niveau_risque = dplyr::case_when(
            score_risque >= 0.7 ~ "Critique",
            score_risque >= 0.5 ~ "Élevé",
            score_risque >= 0.3 ~ "Modéré",
            TRUE ~ "Faible"
          )
        ) |>
        dplyr::arrange(dplyr::desc(score_risque))
    })
    
    # Carte des risques
    output$carte_risque <- leaflet::renderLeaflet({
      d <- df_scores()
      validate_data(d, "Cliquez sur 'Calculer les scores' pour afficher la carte.",
                    min_n = 1L)
      
      pal <- leaflet::colorNumeric(
        palette = c("#1C9950", "#f1c40f", "#e67e22", "#c0392b"),
        domain = c(0, 1)
      )
      
      leaflet::leaflet(d) |>
        leaflet::addProviderTiles(leaflet::providers$CartoDB.Positron) |>
        leaflet::addCircleMarkers(
          lng = ~longitude,
          lat = ~latitude,
          radius = ~8 + score_risque * 15,
          color = ~pal(score_risque),
          fillColor = ~pal(score_risque),
          fillOpacity = 0.8,
          popup = ~glue::glue(
            "<b>{district_nom}</b><br>",
            "Score: {round(score_risque * 100, 1)}%<br>",
            "Niveau: {niveau_risque}<br>",
            "TPR: {round(tpr_moyen * 100, 1)}%"
          )
        ) |>
        leaflet::addLegend(
          position = "bottomright",
          pal = pal,
          values = ~score_risque,
          title = "Score de risque",
          labFormat = leaflet::labelFormat(suffix = "%", transform = function(x) round(x * 100, 0))
        )
    })
    
    # Distribution des scores
    output$plot_distribution <- plotly::renderPlotly({
      d <- df_scores()
      validate_data(d, "Aucun score calculé.")
      
      plotly::plot_ly(
        d,
        x = ~score_risque * 100,
        type = "histogram",
        nbinsx = 20,
        marker = list(color = "#e74c3c")
      ) |> plotly::layout(
        xaxis = list(title = "Score de risque (%)"),
        yaxis = list(title = "Nombre de districts")
      )
    })
    
    # Tableau des districts à risque
    output$table_risque <- DT::renderDT({
      d <- df_scores()
      validate_data(d, "Aucun score calculé.")
      
      d |>
        dplyr::select(
          District = district_nom,
          Région = region_nom,
          `Score (%)` = score_risque,
          Niveau = niveau_risque,
          TPR = tpr_moyen
        ) |>
        dplyr::mutate(
          `Score (%)` = round(`Score (%)` * 100, 1),
          TPR = round(TPR * 100, 1)
        ) |>
        head(20) |>
        DT::datatable(
          options = list(pageLength = 10),
          rownames = FALSE
        ) |>
        DT::formatStyle(
          "Niveau",
          backgroundColor = DT::styleEqual(
            c("Faible", "Modéré", "Élevé", "Critique"),
            c("#1C9950", "#f1c40f", "#e67e22", "#c0392b")
          ),
          color = "white"
        )
    })
  })
}
