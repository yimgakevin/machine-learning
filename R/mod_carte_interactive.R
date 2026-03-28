# =============================================================================
# R/mod_carte_interactive.R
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
          title = shiny::tagList(shiny::icon("sliders"), " Contrôles"),
          status = "primary", solidHeader = TRUE, width = 12,
          
          shinyWidgets::pickerInput(
            ns("var_carte"),
            "Variable à cartographier",
            choices = c(
              "TPR" = "tpr",
              "Incidence / 1000" = "incidence_pour_1000",
              "Cas confirmés" = "cas_confirmes",
              "Décès" = "deces"
            ),
            selected = "tpr"
          ),
          
          shinyWidgets::pickerInput(
            ns("type_carte"),
            "Type de visualisation",
            choices = c(
              "Cercles proportionnels" = "circles",
              "Heatmap" = "heatmap",
              "Clusters" = "clusters"
            ),
            selected = "circles"
          ),
          
          shiny::hr(),
          
          shinyWidgets::materialSwitch(
            ns("show_labels"),
            "Afficher les étiquettes",
            value = TRUE,
            status = "primary"
          ),
          
          shinyWidgets::materialSwitch(
            ns("show_legend"),
            "Afficher la légende",
            value = TRUE,
            status = "primary"
          ),
          
          shiny::hr(),
          
          shiny::actionButton(
            ns("btn_refresh"),
            "Actualiser la carte",
            icon = shiny::icon("sync"),
            class = "btn-info btn-block"
          ),
          
          shiny::br(),
          
          shinyWidgets::downloadBttn(
            ns("dl_carte"),
            "Exporter la carte",
            style = "minimal",
            size = "sm",
            color = "primary"
          )
        )
      ),
      
      shiny::column(9,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("map"), " Carte épidémiologique"),
          status = "danger", solidHeader = TRUE, width = 12,
          height = "650px",
          
          leaflet::leafletOutput(ns("carte"), height = "580px")
        )
      )
    ),
    
    shiny::fluidRow(
      shiny::column(12,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("table"), " Données par district"),
          status = "secondary", solidHeader = FALSE, width = 12,
          collapsible = TRUE, collapsed = TRUE,
          DT::DTOutput(ns("table_districts"))
        )
      )
    )
  )
}

#' Serveur du module Carte Interactive
#' @param id Namespace
#' @param df Reactive — tibble de cas
#' @param con Reactive — connexion DB
#' @export
mod_carte_interactive_server <- function(id, df, con) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # Données agrégées par district
    df_districts <- shiny::reactive({
      d <- df()
      shiny::req(nrow(d) > 0)
      
      d |>
        dplyr::group_by(district_id, district_nom, region_nom, latitude, longitude) |>
        dplyr::summarise(
          cas_confirmes = sum(cas_confirmes, na.rm = TRUE),
          cas_testes = sum(cas_testes, na.rm = TRUE),
          deces = sum(deces, na.rm = TRUE),
          guerisons = sum(guerisons, na.rm = TRUE),
          tpr = mean(tpr, na.rm = TRUE),
          incidence_pour_1000 = mean(incidence_pour_1000, na.rm = TRUE),
          population_totale = dplyr::first(population_totale),
          .groups = "drop"
        ) |>
        dplyr::filter(!is.na(latitude), !is.na(longitude))
    })
    
    # Carte de base
    output$carte <- leaflet::renderLeaflet({
      leaflet::leaflet() |>
        leaflet::addProviderTiles(
          leaflet::providers$CartoDB.Positron,
          group = "Carte de base"
        ) |>
        leaflet::addProviderTiles(
          leaflet::providers$Esri.WorldImagery,
          group = "Satellite"
        ) |>
        leaflet::addLayersControl(
          baseGroups = c("Carte de base", "Satellite"),
          options = leaflet::layersControlOptions(collapsed = TRUE)
        ) |>
        leaflet::addScaleBar(position = "bottomleft") |>
        leaflet::addMeasure(
          position = "topleft",
          primaryLengthUnit = "kilometers"
        )
    })
    
    # Mise à jour de la carte
    shiny::observeEvent(list(df_districts(), input$var_carte, input$type_carte, input$btn_refresh), {
      d <- df_districts()
      var  <- input$var_carte  %||% "tpr"
      type <- input$type_carte %||% "circles"

      shiny::req(nrow(d) > 0, length(var) == 1, var %in% names(d))

      # Filtrer les lignes sans coordonnées ou sans valeur pour la variable
      d <- d |>
        dplyr::filter(
          !is.na(latitude), !is.na(longitude),
          !is.na(.data[[var]])
        )
      shiny::req(nrow(d) > 0)

      # Palette de couleurs
      valeurs <- d[[var]]

      if (var == "tpr") {
        pal <- leaflet::colorNumeric(
          palette = c("#27ae60", "#f1c40f", "#e74c3c"),
          domain  = c(0, 1)
        )
      } else {
        # colorQuantile nécessite au moins 2 valeurs distinctes
        n_distinct <- length(unique(valeurs))
        if (n_distinct >= 5) {
          pal <- leaflet::colorQuantile("YlOrRd", domain = valeurs, n = 5)
        } else {
          pal <- leaflet::colorNumeric("YlOrRd", domain = valeurs)
        }
      }

      # Plage sécurisée pour rescale (évite from = c(x, x) ou c(Inf, -Inf))
      val_min  <- min(valeurs, na.rm = TRUE)
      val_max  <- max(valeurs, na.rm = TRUE)
      if (!is.finite(val_min) || !is.finite(val_max) || val_min == val_max) {
        val_min <- val_min - 1
        val_max <- val_max + 1
      }
      
      # Popup HTML
      popup_html <- function(row) {
        paste0(
          "<div style='font-family:sans-serif; font-size:13px; min-width:200px;'>",
          "<h5 style='margin:0 0 8px 0; color:#2c3e50;'>", row$district_nom, "</h5>",
          "<p style='margin:2px 0;'><strong>Région:</strong> ", row$region_nom, "</p>",
          "<p style='margin:2px 0;'><strong>Population:</strong> ", scales::comma(row$population_totale), "</p>",
          "<hr style='margin:8px 0;'>",
          "<p style='margin:2px 0;'><strong>TPR:</strong> ", round(row$tpr * 100, 1), "%</p>",
          "<p style='margin:2px 0;'><strong>Cas:</strong> ", scales::comma(row$cas_confirmes), "</p>",
          "<p style='margin:2px 0;'><strong>Décès:</strong> ", scales::comma(row$deces), "</p>",
          "<p style='margin:2px 0;'><strong>Incidence:</strong> ", round(row$incidence_pour_1000, 2), "/1000</p>",
          "</div>"
        )
      }
      
      # Pré-calculer les vecteurs (évite les formules complexes ~.data)
      lat_vec    <- as.numeric(d$latitude)
      lng_vec    <- as.numeric(d$longitude)
      val_vec    <- as.numeric(d[[var]])
      color_vec  <- pal(val_vec)
      radius_vec <- scales::rescale(val_vec, to = c(6, 25), from = c(val_min, val_max))
      radius_vec[!is.finite(radius_vec)] <- 10   # fallback si NaN/Inf
      popup_vec  <- vapply(seq_len(nrow(d)), function(i) popup_html(d[i, ]), character(1))
      label_vec  <- if (isTRUE(input$show_labels)) d$district_nom else NULL

      # Nettoyer les couches précédentes
      proxy <- leaflet::leafletProxy("carte")
      proxy |> leaflet::clearMarkers()
      tryCatch(proxy |> leaflet.extras::clearHeatmap(),  error = function(e) NULL)
      tryCatch(proxy |> leaflet::clearMarkerClusters(),  error = function(e) NULL)
      map <- proxy

      if (type == "circles") {
        # Cercles proportionnels
        map <- map |>
          leaflet::addCircleMarkers(
            lng         = lng_vec,
            lat         = lat_vec,
            radius      = radius_vec,
            color       = color_vec,
            fillColor   = color_vec,
            fillOpacity = 0.8,
            weight      = 1.5,
            popup       = popup_vec,
            label       = label_vec
          )
      } else if (type == "heatmap") {
        # Heatmap
        map <- map |>
          leaflet.extras::addHeatmap(
            lng       = lng_vec,
            lat       = lat_vec,
            intensity = val_vec,
            blur      = 20,
            radius    = 25,
            max       = val_max
          )
      } else if (type == "clusters") {
        # Clusters
        map <- map |>
          leaflet::addCircleMarkers(
            lng         = lng_vec,
            lat         = lat_vec,
            radius      = 8,
            color       = color_vec,
            fillColor   = color_vec,
            fillOpacity = 0.8,
            popup       = popup_vec,
            clusterOptions = leaflet::markerClusterOptions()
          )
      }
      
      # Ajouter la légende
      if (input$show_legend) {
        map <- map |>
          leaflet::addLegend(
            position = "bottomright",
            pal = pal,
            values = val_vec,
            title = names(which(c(
              tpr = "TPR", incidence_pour_1000 = "Incidence",
              cas_confirmes = "Cas", deces = "Décès",
              score_risque = "Risque IA"
            ) == var)),
            labFormat = if (var == "tpr") 
              leaflet::labelFormat(suffix = "%", transform = function(x) round(x * 100, 1))
            else
              leaflet::labelFormat()
          )
      }
      
      # Ajuster la vue
      map |>
        leaflet::fitBounds(
          lng1 = min(d$longitude, na.rm = TRUE) - 0.5,
          lat1 = min(d$latitude, na.rm = TRUE) - 0.5,
          lng2 = max(d$longitude, na.rm = TRUE) + 0.5,
          lat2 = max(d$latitude, na.rm = TRUE) + 0.5
        )
    })
    
    # Tableau des districts
    output$table_districts <- DT::renderDT({
      d <- df_districts()
      shiny::req(nrow(d) > 0)
      
      d |>
        dplyr::select(
          District = district_nom,
          Région = region_nom,
          Population = population_totale,
          `Cas confirmés` = cas_confirmes,
          TPR = tpr,
          Décès = deces,
          Incidence = incidence_pour_1000
        ) |>
        dplyr::mutate(
          TPR = round(TPR * 100, 2),
          Incidence = round(Incidence, 2)
        ) |>
        DT::datatable(
          options = list(pageLength = 15, scrollX = TRUE),
          rownames = FALSE
        )
    })
    
    # Export de la carte (HTML)
    output$dl_carte <- shiny::downloadHandler(
      filename = function() glue::glue("carte_malaria_{Sys.Date()}.html"),
      content = function(file) {
        # Sauvegarder la carte en HTML
        map <- leaflet::leafletProxy("carte")
        htmlwidgets::saveWidget(map, file, selfcontained = TRUE)
      }
    )
  })
}
