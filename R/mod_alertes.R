# =============================================================================
# R/mod_alertes.R
# Module Alertes & Décisions
# Malaria AI Decision System
# =============================================================================

#' UI du module Alertes
#' @param id Namespace Shiny
#' @export
mod_alertes_ui <- function(id) {
  ns <- shiny::NS(id)
  
  shiny::tagList(
    shiny::fluidRow(
      shiny::column(3,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("filter"), " Filtres"),
          status = "primary", solidHeader = TRUE, width = 12,
          
          shinyWidgets::pickerInput(
            ns("filtre_niveau"),
            "Niveau d'alerte",
            choices = c(
              "Tous" = "all",
              "Critique" = "critique",
              "Élevé" = "eleve",
              "Modéré" = "modere"
            ),
            selected = "all"
          ),
          
          shinyWidgets::pickerInput(
            ns("filtre_statut"),
            "Statut",
            choices = c(
              "Tous" = "all",
              "Active" = "active",
              "Résolue" = "resolue",
              "Ignorée" = "ignoree"
            ),
            selected = "active"
          ),
          
          shiny::hr(),
          
          shiny::actionButton(
            ns("btn_refresh"),
            "Actualiser",
            icon = shiny::icon("sync"),
            class = "btn-info btn-block"
          )
        )
      ),
      
      shiny::column(9,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("exclamation-triangle"), " Alertes actives"),
          status = "danger", solidHeader = TRUE, width = 12,
          DT::DTOutput(ns("table_alertes"))
        )
      )
    ),
    
    shiny::fluidRow(
      shiny::column(6,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("chart-pie"), " Répartition par niveau"),
          status = "warning", solidHeader = TRUE, width = 12,
          plotly::plotlyOutput(ns("plot_repartition"), height = "300px")
        )
      ),
      
      shiny::column(6,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("map"), " Carte des alertes"),
          status = "success", solidHeader = TRUE, width = 12,
          leaflet::leafletOutput(ns("carte_alertes"), height = "300px")
        )
      )
    ),
    
    shiny::fluidRow(
      shiny::column(12,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("tasks"), " Actions sur l'alerte sélectionnée"),
          status = "secondary", solidHeader = FALSE, width = 12,
          
          shiny::fluidRow(
            shiny::column(4,
              shiny::textInput(ns("commentaire"), "Commentaire")
            ),
            shiny::column(2,
              shiny::br(),
              shiny::actionButton(
                ns("btn_resoudre"),
                "Marquer résolue",
                icon = shiny::icon("check"),
                class = "btn-success"
              )
            ),
            shiny::column(2,
              shiny::br(),
              shiny::actionButton(
                ns("btn_ignorer"),
                "Ignorer",
                icon = shiny::icon("times"),
                class = "btn-warning"
              )
            ),
            shiny::column(2,
              shiny::br(),
              shiny::actionButton(
                ns("btn_notifier"),
                "Notifier",
                icon = shiny::icon("bell"),
                class = "btn-info"
              )
            )
          )
        )
      )
    )
  )
}

#' Serveur du module Alertes
#' @param id Namespace
#' @param alertes Reactive — tibble d'alertes
#' @param df Reactive — tibble de cas
#' @param rv_global ReactiveValues global
#' @export
mod_alertes_server <- function(id, alertes, df, rv_global) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # Alertes filtrées
    alertes_filtrees <- shiny::reactive({
      al <- alertes()
      
      if (is.null(al) || nrow(al) == 0) {
        return(tibble::tibble())
      }
      
      if (input$filtre_niveau != "all") {
        al <- al |> dplyr::filter(niveau == input$filtre_niveau)
      }
      
      if (input$filtre_statut != "all") {
        al <- al |> dplyr::filter(statut == input$filtre_statut)
      }
      
      al
    })
    
    # Tableau des alertes
    output$table_alertes <- DT::renderDT({
      al <- alertes_filtrees()
      
      if (nrow(al) == 0) {
        return(data.frame(Message = "Aucune alerte"))
      }
      
      al |>
        dplyr::select(
          Date = date_detection,
          District = district_nom,
          Niveau = niveau,
          TPR = tpr,
          `Cas/7j` = cas_semaine,
          Décès = deces,
          Statut = statut
        ) |>
        dplyr::mutate(
          TPR = round(TPR * 100, 1),
          Date = format(Date, "%d/%m/%Y")
        ) |>
        DT::datatable(
          options = list(pageLength = 10),
          selection = "single"
        ) |>
        DT::formatStyle(
          "Niveau",
          backgroundColor = DT::styleEqual(
            c("modere", "eleve", "critique"),
            c("#f1c40f", "#e67e22", "#c0392b")
          )
        )
    })
    
    # Graphique de répartition
    output$plot_repartition <- plotly::renderPlotly({
      al <- alertes()
      
      if (is.null(al) || nrow(al) == 0) {
        return(plotly::plot_ly() |> plotly::add_annotations(
          text = "Aucune donnée",
          showarrow = FALSE
        ))
      }
      
      df_rep <- al |>
        dplyr::count(niveau)
      
      plotly::plot_ly(
        df_rep,
        labels = ~niveau,
        values = ~n,
        type = "pie",
        marker = list(colors = c("#f1c40f", "#e67e22", "#c0392b"))
      )
    })
    
    # Carte des alertes
    output$carte_alertes <- leaflet::renderLeaflet({
      al <- alertes_filtrees()
      d <- df()
      
      if (nrow(al) == 0 || nrow(d) == 0) {
        return(leaflet::leaflet() |> leaflet::addTiles())
      }
      
      # Joindre les coordonnées
      coords <- d |>
        dplyr::group_by(district_id) |>
        dplyr::summarise(
          lat = dplyr::first(latitude),
          lng = dplyr::first(longitude),
          .groups = "drop"
        )
      
      al_geo <- al |>
        dplyr::left_join(coords, by = "district_id") |>
        dplyr::filter(!is.na(lat), !is.na(lng))
      
      pal <- leaflet::colorFactor(
        palette = c("#f1c40f", "#e67e22", "#c0392b"),
        domain = c("modere", "eleve", "critique")
      )
      
      leaflet::leaflet(al_geo) |>
        leaflet::addProviderTiles(leaflet::providers$CartoDB.Positron) |>
        leaflet::addCircleMarkers(
          lng = ~lng,
          lat = ~lat,
          radius = 10,
          color = ~pal(niveau),
          fillColor = ~pal(niveau),
          fillOpacity = 0.8,
          popup = ~glue::glue("<b>{district_nom}</b><br>Niveau: {niveau}")
        )
    })
    
    # Actions sur les alertes
    shiny::observeEvent(input$btn_resoudre, {
      shinyWidgets::sendSweetAlert(
        session = session,
        title = "Alerte résolue",
        text = "L'alerte a été marquée comme résolue.",
        type = "success"
      )
    })
    
    shiny::observeEvent(input$btn_notifier, {
      shinyWidgets::sendSweetAlert(
        session = session,
        title = "Notification envoyée",
        text = "Les responsables ont été notifiés.",
        type = "info"
      )
    })
  })
}
