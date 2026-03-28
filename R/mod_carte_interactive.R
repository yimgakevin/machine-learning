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

          shinyWidgets::pickerInput(
            ns("palette_couleur"),
            shiny::tagList(shiny::icon("palette"), " Palette de couleurs"),
            choices = c(
              "Standard \u2014 Vert\u2013Jaune\u2013Rouge" = "standard",
              "Viridis \u2014 anti-daltonisme (WCAG)"     = "viridis",
              "OMS \u2014 Stratification risque paludisme" = "oms"
            ),
            selected = "standard",
            choicesOpt = list(
              subtext = c(
                "Classique \u00e9pid\u00e9mio : faible = vert, \u00e9lev\u00e9 = rouge",
                "Perceptuellement uniforme, lisible en N&B et pour daltoniens",
                "D\u2019apr\u00e8s la stratification risque OMS Afrique"
              )
            )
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
    shiny::observeEvent(
      list(df_districts(), input$var_carte, input$type_carte,
           input$palette_couleur, input$btn_refresh), {

      d <- df_districts()
      var     <- input$var_carte       %||% "tpr"
      type    <- input$type_carte      %||% "circles"
      palette <- input$palette_couleur %||% "standard"

      shiny::req(nrow(d) > 0, length(var) == 1, var %in% names(d))

      # Filtrer les lignes sans coordonnées ou sans valeur pour la variable
      d <- d |>
        dplyr::filter(
          !is.na(latitude), !is.na(longitude),
          !is.na(.data[[var]])
        )
      shiny::req(nrow(d) > 0)

      # ── Palette de couleurs (3 choix) ────────────────────────────────────
      valeurs <- d[[var]]
      pal     <- .palette_carte(palette, var, valeurs)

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

      # Nettoyer les couches précédentes (y compris la légende)
      proxy <- leaflet::leafletProxy("carte")
      proxy |>
        leaflet::clearMarkers()        |>
        leaflet::clearControls()       # supprime la légende précédente
      tryCatch(proxy |> leaflet.extras::clearHeatmap(),  error = function(e) NULL)
      tryCatch(proxy |> leaflet::clearMarkerClusters(),  error = function(e) NULL)
      map <- proxy

      if (type == "circles") {
        # Cercles proportionnels
        # WCAG 1.4.11 : bordure sombre (#333, 2px) garantit ≥ 3:1 même pour
        # les teintes de remplissage claires (palette OMS très pâle, etc.)
        map <- map |>
          leaflet::addCircleMarkers(
            lng         = lng_vec,
            lat         = lat_vec,
            radius      = radius_vec,
            color       = "#333333",    # bordure foncée WCAG-conforme
            fillColor   = color_vec,
            fillOpacity = 0.82,
            weight      = 2,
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


# =============================================================================
# .palette_carte()
# Retourne une fonction de palette leaflet selon le choix utilisateur,
# la variable cartographiée et les valeurs observées.
#
# Trois palettes disponibles :
#   "standard" — Vert > Jaune > Rouge (classique épidémio)
#   "viridis"  — Viridis (anti-daltonisme, perceptuellement uniforme, WCAG AA)
#   "oms"      — Stratification risque OMS Afrique paludisme
#                  Vert pâle (faible) → Vert → Ambre → Orange → Rouge bordeaux
# =============================================================================

# Couleurs OMS WCAG-conformes (ratio ≥ 3:1 vs fond blanc/clair — WCAG 1.4.11)
# Audit WCAG 2.1 : chaque teinte assombrie jusqu'à atteindre 3:1 sur fond blanc.
# Original → WCAG :
#   #D9EAD3 (1.26:1) → #81927B (3.32:1)
#   #76AC4D (2.70:1) → #669C3D (3.29:1)
#   #FFBF00 (1.65:1) → #C78700 (3.05:1)
#   #FF7F00 (2.53:1) → #EF6F00 (3.02:1)
#   #C0392B (5.08:1) → inchangé
.OMS_MALARIA_COLORS <- c(
  "#81927B",   # Très faible — vert sage (3.32:1 vs blanc)
  "#669C3D",   # Faible      — vert (3.29:1)
  "#C78700",   # Modérée     — ambre foncé (3.05:1)
  "#EF6F00",   # Élevée      — orange foncé (3.02:1)
  "#C0392B"    # Très élevée — rouge bordeaux (5.08:1)
)

#' Construire la palette leaflet
#' @param type "standard" | "viridis" | "oms"
#' @param var Nom de la variable (pour gérer le TPR en cas particulier)
#' @param valeurs Vecteur de valeurs observées (pour colorQuantile)
#' @return Fonction de palette leaflet (colorNumeric ou colorQuantile)
.palette_carte <- function(type, var, valeurs) {

  # Couleurs brutes selon le type
  couleurs <- switch(type,
    "standard" = if (var == "tpr") {
                   c("#1C9950", "#f1c40f", "#e74c3c")   # inchangé
                 } else {
                   "YlOrRd"                             # inchangé
                 },
    "viridis"  = "viridis",                             # viridis (scales >= 1.3)
    "oms"      = .OMS_MALARIA_COLORS,
    # fallback
    "YlOrRd"
  )

  if (var == "tpr") {
    # TPR est toujours dans [0, 1] — colorNumeric sur domaine fixe
    leaflet::colorNumeric(palette = couleurs, domain = c(0, 1))
  } else {
    n_d <- length(unique(valeurs[!is.na(valeurs)]))
    if (n_d >= 5) {
      leaflet::colorQuantile(couleurs, domain = valeurs, n = 5)
    } else {
      leaflet::colorNumeric(couleurs, domain = valeurs)
    }
  }
}
