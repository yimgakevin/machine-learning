# Module Carte Interactive (Leaflet) — niveau expert
# Points clusterisés + choroplèthe pays (GADM) + symboles proportionnels
# + animation temporelle (slider de période).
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
          shinyWidgets::pickerInput(
            ns("mode_rendu"), "Mode de rendu",
            choices = c(
              "Points (districts)"     = "points",
              "Choroplèthe (pays)"     = "choroplethe",
              "Symboles proportionnels" = "proportionnel"
            ),
            selected = "choroplethe"
          ),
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
          shiny::sliderInput(ns("periode"), "Période (animation temporelle)",
                             min = 1, max = 12, value = c(1, 12), step = 1,
                             ticks = FALSE),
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

    fonds <- c("Rues" = leaflet::providers$OpenStreetMap,
               "Satellite" = leaflet::providers$Esri.WorldImagery,
               "Terrain" = leaflet::providers$OpenTopoMap,
               "Minimaliste" = leaflet::providers$CartoDB.DarkMatter)

    # ── Données avec coordonnées ─────────────────────────────────────────────
    data_geo <- shiny::reactive({
      d <- df()
      if (nrow(d) == 0) return(NULL)
      d |>
        dplyr::filter(!is.na(latitude), !is.na(longitude))
    })

    # ── Périodes disponibles (animation temporelle) ──────────────────────────
    periodes_dispo <- shiny::reactive({
      geo <- data_geo()
      shiny::req(geo)
      p <- sort(unique(format(as.Date(geo$date), "%Y-%m")))
      p
    })

    shiny::observe({
      p <- periodes_dispo()
      if (length(p) < 1) return()
      shiny::updateSliderInput(session, "periode",
                               min = 1, max = length(p),
                               value = c(1, length(p)))
    })

    geo_filtre <- shiny::reactive({
      geo <- data_geo()
      shiny::req(geo)
      p <- periodes_dispo()
      idx <- input$periode
      if (is.null(idx) || length(p) == 0) return(geo)
      sel <- p[max(1, idx[1]):min(length(p), idx[2])]
      geo[format(as.Date(geo$date), "%Y-%m") %in% sel, , drop = FALSE]
    })

    # ── Polygones pays + agrégats ────────────────────────────────────────────
    sf_pays <- shiny::reactive({
      agg <- agreger_par_pays(geo_filtre())
      if (is.null(agg)) return(NULL)
      poly <- charger_polygones_gadm(1)
      if (is.null(poly)) return(NULL)
      joindre_pays_polygones(agg, poly)
    })

    # ── Rendu de la carte ────────────────────────────────────────────────────
    output$map <- leaflet::renderLeaflet({
      leaflet::leaflet() |>
        leaflet::addProviderTiles(fonds[[input$base_map %||% "Rues"]]) |>
        leaflet::setView(lng = 20, lat = 5, zoom = 3)
    })

    # Changement de fond de carte
    shiny::observeEvent(input$base_map, {
      leaflet::leafletProxy("map") |>
        leaflet::clearTiles() |>
        leaflet::addProviderTiles(fonds[[input$base_map]])
    })

    # ── Mise à jour réactive selon le mode ───────────────────────────────────
    shiny::observe({
      mode <- input$mode_rendu %||% "choroplethe"
      var  <- input$var_map %||% "cas_confirmes"

      leaflet::leafletProxy("map") |>
        leaflet::clearMarkers() |>
        leaflet::clearShapes() |>
        leaflet::clearControls()

      if (mode == "choroplethe") {
        sf <- sf_pays()
        shiny::req(sf)
        domaine <- sf[[var]]
        if (var == "tpr") domaine <- sf$tpr_moyen
        pal <- leaflet::colorNumeric("YlOrRd", domaine, na.color = "#dddddd")

        leaflet::leafletProxy("map", data = sf) |>
          leaflet::addPolygons(
            fillColor = ~pal(domaine),
            fillOpacity = 0.75, weight = 0.7, color = "#4a646e",
            highlight = leaflet::highlightOptions(weight = 2.5,
                                                  fillOpacity = 0.95),
            popup = ~glue::glue(
              "<b>{COUNTRY}</b><br>Cas confirmés : ",
              "{scales::comma(cas_confirmes)}<br>Décès : ",
              "{scales::comma(deces)}<br>TPR : {round(100*tpr_moyen, 1)}%"
            )
          ) |>
          leaflet::addLegend("bottomright", pal = pal, values = domaine,
                             title = var)

      } else if (mode == "proportionnel") {
        sf <- sf_pays()
        shiny::req(sf)
        # Centroïdes par pays (somme des polygones par GID_0)
        cent <- sf::st_centroid(
          sf::st_make_valid(sf::st_union(sf[, "GID_0"], by_feature = TRUE))
        )
        cent$cas_confirmes <- tapply(sf$cas_confirmes, sf$GID_0, sum)[cent$GID_0]
        cent$COUNTRY <- tapply(as.character(sf$COUNTRY), sf$GID_0,
                               function(x) x[1])[cent$GID_0]
        r <- sqrt(scales::rescale(cent$cas_confirmes, to = c(8, 42)))
        leaflet::leafletProxy("map", data = cent) |>
          leaflet::addCircleMarkers(
            lng = sf::st_coordinates(cent)[, "X"],
            lat = sf::st_coordinates(cent)[, "Y"],
            radius = r, color = "#087f74", fillColor = "#0b9d8e",
            fillOpacity = 0.55, weight = 1.5,
            popup = ~glue::glue("<b>{COUNTRY}</b><br>Cas confirmés : ",
                                "{scales::comma(cas_confirmes)}")
          )

      } else {
        geo <- geo_filtre()
        shiny::req(geo, input$var_map)
        val_vec <- geo[[input$var_map]]
        pal <- leaflet::colorNumeric(palette = "YlOrRd", domain = val_vec)
        leaflet::leafletProxy("map", data = geo) |>
          leaflet::addCircleMarkers(
            lng = ~longitude, lat = ~latitude,
            radius = ~scales::rescale(val_vec, to = c(5, 20)),
            color  = ~pal(val_vec), fillOpacity = 0.7,
            popup = ~glue::glue("<b>{district_nom}</b><br>{input$var_map} : {val_vec}"),
            clusterOptions = if (input$show_clusters) {
              leaflet::markerClusterOptions()
            } else NULL
          ) |>
          leaflet::addLegend("bottomright", pal = pal, values = val_vec,
                             title = input$var_map)
      }
    })
  })
}
