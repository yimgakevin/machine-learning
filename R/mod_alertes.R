# Module Alertes & Surveillance
# Malaria AI Decision System — DSAMID Data Science & Analysis
# =============================================================================
if (getRversion() >= "2.15.1") {
  utils::globalVariables(
    c("niveau", "statut", "date_detection", "district_nom", "tpr",
      "cas_semaine", "deces", "TPR", "Date", "district_id",
      "latitude", "longitude", "lat", "lng", "n")
  )
}

#' UI du module Alertes
#' @param id Namespace Shiny
#' @export
mod_alertes_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::fluidRow(
      shiny::column(12,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("bell"), " Surveillance Active"),
          status = "danger", solidHeader = TRUE, width = 12,

          shiny::fluidRow(
            shiny::column(3,
              shinyWidgets::pickerInput(
                ns("filtre_niveau"), "Niveau d'alerte",
                choices = c(
                  "Toutes" = "all",
                  "Critique" = "critique",
                  "Élevé" = "eleve",
                  "Modéré" = "modere"
                ),
                selected = "all"
              )
            ),
            shiny::column(3,
              shinyWidgets::pickerInput(
                ns("filtre_statut"), "Statut",
                choices = c(
                  "Tous" = "all",
                  "Nouveau" = "nouveau",
                  "En cours" = "encours",
                  "Clos" = "clos"
                ),
                selected = "all"
              )
            )
          ),

          shiny::hr(),

          shiny::fluidRow(
            shiny::column(7,
              shiny::p(shiny::strong("Liste des alertes détectées")),
              DT::DTOutput(ns("table_alertes"))
            ),
            shiny::column(5,
              shiny::p(shiny::strong("Répartition par niveau")),
              plotly::plotlyOutput(ns("plot_repartition"), height = "300px"),
              shiny::hr(),
              shiny::p(shiny::strong("Localisation")),
              leaflet::leafletOutput(ns("carte_alertes"), height = "350px")
            )
          )
        )
      )
    )
  )
}

# =============================================================================
# SERVEUR
# =============================================================================

#' Serveur du module Alertes
#' @param id Namespace
#' @param alertes Reactive — tibble d'alertes
#' @param df Reactive — tibble de cas
#' @param rv_global ReactiveValues global
#' @export
mod_alertes_server <- function(id, alertes, df, rv_global) {
  shiny::moduleServer(id, function(input, output, session) {
    # Supréssion des alertes linter pour les variables globales (dplyr/ggplot)
    niveau <- statut <- date_detection <- district_nom <- tpr <- NULL
    cas_semaine <- deces <- TPR <- Date <- district_id <- NULL
    latitude <- longitude <- lat <- lng <- n <- NULL

    # Alertes filtrées
    alertes_filtrees <- shiny::reactive({
      al <- alertes()
      if (is.null(al) || nrow(al) == 0) return(tibble::tibble())

      if (input$filtre_niveau != "all") {
        al <- al |>
          dplyr::filter(niveau == input$filtre_niveau)
      }
      if (input$filtre_statut != "all") {
        al <- al |>
          dplyr::filter(statut == input$filtre_statut)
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
          Date     = date_detection,
          District = district_nom,
          Niveau   = niveau,
          TPR      = tpr,
          `Cas/7j` = cas_semaine,
          Deces    = deces,
          Statut   = statut
        ) |>
        dplyr::mutate(
          TPR  = round(TPR * 100, 1),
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
        return(
          plotly::plot_ly() |>
            plotly::add_annotations(text = "Aucune donnée", showarrow = FALSE)
        )
      }

      df_rep <- al |> dplyr::count(niveau)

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
      d  <- df()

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

      # Palette déclarée localement
      pal_al <- leaflet::colorFactor(
        palette = c("#f1c40f", "#e67e22", "#c0392b"),
        domain = c("modere", "eleve", "critique")
      )

      force(pal_al) # Pour supprimer l'avertissement 'assigned but not used'

      leaflet::leaflet(al_geo) |>
        leaflet::addProviderTiles(leaflet::providers$CartoDB.Positron) |>
        leaflet::addCircleMarkers(
          lng = ~lng, lat = ~lat, radius = 10,
          color = ~pal_al(niveau),
          fillColor = ~pal_al(niveau),
          fillOpacity = 0.8,
          popup = ~glue::glue("<b>{district_nom}</b><br>Niveau: {niveau}")
        )
    })
  })
}
