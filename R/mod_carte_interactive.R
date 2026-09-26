# Module Carte Interactive (Leaflet)
# Malaria AI Decision System
# =============================================================================

#' UI du module Carte Interactive
#' @param id Namespace Shiny
#' @export
mod_carte_interactive_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::fluidRow(
      shiny::column(3,
        bs4Dash::bs4Card(
          title = "Contrôles", status = "primary", width = 12,
          shiny::selectInput(
            ns("var_map"), "Variable à afficher",
            choices = c(
              "Cas confirmés" = "cas_confirmes",
              "Incidence / 1000" = "incidence",
              "TPR (%)" = "tpr",
              "Décès" = "deces"
            )
          ),
          shiny::selectInput(
            ns("base_map"), "Fond de carte",
            choices = c("Rues", "Satellite", "Terrain", "Minimaliste")
          ),
          shiny::hr(),
          shinyWidgets::materialSwitch(
            ns("show_clusters"), "Regrouper les points",
            value = TRUE, status = "success"
          ),
          shinyWidgets::materialSwitch(
            ns("show_heatmap"), "Carte de chaleur",
            value = FALSE, status = "danger"
          )
        ),
        bs4Dash::bs4Card(
          title = "Légende & Infos", status = "info", width = 12,
          shiny::uiOutput(ns("map_info"))
        )
      ),
      shiny::column(9,
        bs4Dash::bs4Card(
          title = "Distribution Géographique Interactive",
          status = "primary", solidHeader = TRUE, width = 12,
          leaflet::leafletOutput(ns("map"), height = "700px")
        )
      )
    )
  )
}

# =============================================================================
# SERVEUR
# =============================================================================

#' Serveur du module Carte Interactive
#' @param id Namespace
#' @param df Reactive — tibble de cas
#' @param con Connexion DuckDB
#' @export
mod_carte_interactive_server <- function(id, df, con) {
  shiny::moduleServer(id, function(input, output, session) {

    # ── Données avec coordonnées ─────────────────────────────────────────────
    data_geo <- shiny::reactive({
      d <- df()
      if (nrow(d) == 0) return(NULL)

      # Les coordonnées sont déjà jointes dans requeter_cas()
      d |>
        dplyr::filter(!is.na(latitude),
                      !is.na(longitude))
    })

    # ── Rendu de la carte ───────────────────────────────────────────────────
    output$map <- leaflet::renderLeaflet({
      leaflet::leaflet() |>
        leaflet::addProviderTiles(leaflet::providers$CartoDB.Positron) |>
        leaflet::setView(lng = 11.5, lat = 3.8, zoom = 6)
    })

    # ── Mise à jour réactive des marqueurs ──────────────────────────────────
    shiny::observe({
      geo <- data_geo()
      shiny::req(geo, input$var_map)

      val_vec <- geo[[input$var_map]]
      pal <- leaflet::colorNumeric(
        palette = "YlOrRd",
        domain  = val_vec
      )

      force(pal) # Pour le linter

      leaflet::leafletProxy("map", data = geo) |>
        leaflet::clearMarkers() |>
        leaflet::clearShapes() |>
        leaflet::addCircleMarkers(
          lng = ~longitude, lat = ~latitude,
          radius = ~scales::rescale(val_vec, to = c(5, 20)),
          color  = ~pal(val_vec),
          fillOpacity = 0.7,
          popup = ~glue::glue(
            "<b>{district_nom}</b><br>{input$var_map} : {val_vec}"
          ),
          clusterOptions = if (input$show_clusters) {
            leaflet::markerClusterOptions()
          } else {
            NULL
          }
        )
    })
  })
}
