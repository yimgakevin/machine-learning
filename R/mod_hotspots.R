# =============================================================================
# R/mod_hotspots.R
# Module Hotspots & Clustering Spatial
# Malaria AI Decision System
# =============================================================================

#' UI du module Hotspots
#' @param id Namespace Shiny
#' @export
mod_hotspots_ui <- function(id) {
  ns <- shiny::NS(id)
  
  shiny::tagList(
    shiny::fluidRow(
      shiny::column(3,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("sliders"), " Paramètres"),
          status = "primary", solidHeader = TRUE, width = 12,
          
          shinyWidgets::pickerInput(
            ns("methode_cluster"),
            "Méthode de clustering",
            choices = c(
              "DBSCAN (densité)" = "dbscan",
              "K-means" = "kmeans",
              "Scan spatial de Kulldorff" = "kulldorff",
              "Moran Local (LISA)" = "moran"
            ),
            selected = "dbscan"
          ),
          
          shiny::sliderInput(
            ns("distance_seuil"),
            "Distance de regroupement (km)",
            min = 5, max = 100, value = 20
          ),
          
          shiny::sliderInput(
            ns("min_points"),
            "Points minimum par cluster",
            min = 2, max = 20, value = 5
          ),
          
          shiny::hr(),
          
          shinyWidgets::pickerInput(
            ns("var_analyse"),
            "Variable d'analyse",
            choices = c(
              "Cas confirmés" = "cas_confirmes",
              "TPR" = "tpr",
              "Décès" = "deces"
            ),
            selected = "cas_confirmes"
          ),
          
          shiny::hr(),
          
          shiny::actionButton(
            ns("btn_detect"),
            "Détecter les hotspots",
            icon = shiny::icon("location-crosshairs"),
            class = "btn-danger btn-block"
          )
        )
      ),
      
      shiny::column(9,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("fire"), " Carte des hotspots"),
          status = "danger", solidHeader = TRUE, width = 12,
          height = "550px",
          
          leaflet::leafletOutput(ns("carte_hotspots"), height = "480px")
        )
      )
    ),
    
    shiny::fluidRow(
      shiny::column(6,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("chart-pie"), " Répartition des clusters"),
          status = "info", solidHeader = TRUE, width = 12,
          plotly::plotlyOutput(ns("plot_repartition"), height = "350px")
        )
      ),
      
      shiny::column(6,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("list"), " Clusters identifiés"),
          status = "warning", solidHeader = TRUE, width = 12,
          DT::DTOutput(ns("table_clusters"))
        )
      )
    ),
    
    shiny::fluidRow(
      shiny::column(12,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("file-lines"), " Interprétation"),
          status = "success", solidHeader = FALSE, width = 12,
          shiny::uiOutput(ns("interpretation"))
        )
      )
    )
  )
}

#' Serveur du module Hotspots
#' @param id Namespace
#' @param df Reactive — tibble de cas
#' @param con Reactive — connexion DB
#' @export
mod_hotspots_server <- function(id, df, con) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # Résultats du clustering — calcul async dans un worker (future_promise)
    # DBSCAN / Moran sur les districts tournent hors du thread principal.
    clusters_result <- shiny::reactiveVal(NULL)
    hs_running <- shiny::reactiveVal(FALSE)

    shiny::observeEvent(input$btn_detect, sans_erreur(function() {
      if (isTRUE(hs_running())) return()
      d <- df()
      shiny::req(nrow(d) > 0)

      min_pts <- input$min_points
      methode <- input$methode_cluster
      dist_seuil <- input$distance_seuil
      var_an <- input$var_analyse

      # Agréger par district (léger — reste dans le thread principal)
      df_districts <- d |>
        dplyr::group_by(district_id, district_nom, latitude, longitude) |>
        dplyr::summarise(
          cas_confirmes = sum(cas_confirmes, na.rm = TRUE),
          tpr = mean(tpr, na.rm = TRUE),
          deces = sum(deces, na.rm = TRUE),
          .groups = "drop"
        ) |>
        dplyr::filter(!is.na(latitude), !is.na(longitude))

      shiny::req(nrow(df_districts) >= min_pts)

      hs_running(TRUE)
      clusters_result(NULL)

      promises::future_promise({
        tryCatch({
          switch(methode,
            "dbscan" = run_dbscan(df_districts, dist_seuil, min_pts, var_an),
            "kmeans" = run_kmeans(df_districts, 4, var_an),
            "moran" = run_moran(df_districts, var_an),
            list(erreur = "Méthode non implémentée")
          )
        }, error = function(e) {
          list(erreur = conditionMessage(e))
        })
      }, seed = TRUE) |>
        promises::then(
          onFulfilled = promises_sans_risque(function(res) {
            hs_running(FALSE)
            res <- res_utf8(res)
            res$data <- df_districts
            clusters_result(res)
          }),
          onRejected = promises_sans_risque(function(e) {
            hs_running(FALSE)
            logger::log_error("[HOTSPOTS] worker : {conditionMessage(e)}")
          })
        )
    }, session, titre = "Détection des hotspots impossible",
      contexte = "[HOTSPOTS] clustering"))
    
    # Carte des hotspots
    output$carte_hotspots <- leaflet::renderLeaflet({
      res <- clusters_result()
      shiny::req(!is.null(res$data))
      
      d <- res$data
      
      # Couleurs par cluster
      if (!is.null(res$clusters)) {
        d$cluster <- res$clusters
        pal <- leaflet::colorFactor(
          palette = c("#95a5a6", "#e74c3c", "#e67e22", "#f1c40f", "#1C9950", "#2980b9"),
          domain = unique(d$cluster)
        )
      } else {
        d$cluster <- 0
        pal <- leaflet::colorNumeric(
          palette = "YlOrRd",
          domain = d[[input$var_analyse]]
        )
      }
      
      leaflet::leaflet(d) |>
        leaflet::addProviderTiles(leaflet::providers$CartoDB.Positron) |>
        leaflet::addCircleMarkers(
          lng = ~longitude,
          lat = ~latitude,
          radius = ~scales::rescale(.data[[input$var_analyse]], to = c(5, 20)),
          color = ~pal(cluster),
          fillColor = ~pal(cluster),
          fillOpacity = 0.8,
          popup = ~glue::glue("<b>{district_nom}</b><br>Cluster: {cluster}")
        ) |>
        leaflet::addLegend(
          position = "bottomright",
          pal = pal,
          values = ~cluster,
          title = "Cluster"
        )
    })
    
    # Graphique de répartition
    output$plot_repartition <- plotly::renderPlotly({
      res <- clusters_result()
      shiny::req(!is.null(res$clusters))
      
      df_clusters <- data.frame(
        Cluster = as.factor(res$clusters)
      ) |>
        dplyr::count(Cluster)
      
      plotly::plot_ly(
        df_clusters,
        labels = ~Cluster,
        values = ~n,
        type = "pie",
        marker = list(colors = c("#95a5a6", "#e74c3c", "#e67e22", "#f1c40f", "#1C9950"))
      ) |> plotly::layout(
        title = "Répartition des districts par cluster"
      )
    })
    
    # Tableau des clusters
    output$table_clusters <- DT::renderDT({
      res <- clusters_result()
      shiny::req(!is.null(res$data), !is.null(res$clusters))
      
      d <- res$data
      d$cluster <- res$clusters
      
      d |>
        dplyr::group_by(Cluster = cluster) |>
        dplyr::summarise(
          `N districts` = dplyr::n(),
          `Cas totaux` = sum(cas_confirmes, na.rm = TRUE),
          `TPR moyen` = round(mean(tpr, na.rm = TRUE) * 100, 2),
          `Décès` = sum(deces, na.rm = TRUE),
          .groups = "drop"
        ) |>
        DT::datatable(options = list(pageLength = 10))
    })
    
    # Interprétation
    output$interpretation <- shiny::renderUI({
      res <- clusters_result()
      shiny::req(!is.null(res$clusters))
      
      n_clusters <- length(unique(res$clusters[res$clusters > 0]))
      n_hotspots <- sum(res$clusters > 0)
      
      bs4Dash::bs4Callout(
        title = "Résultats de l'analyse de clustering",
        status = "info",
        shiny::tagList(
          shiny::p(
            shiny::strong("Méthode : "), input$methode_cluster
          ),
          shiny::p(
            shiny::strong("Clusters détectés : "), n_clusters
          ),
          shiny::p(
            shiny::strong("Districts en hotspot : "), n_hotspots,
            " (", round(n_hotspots / length(res$clusters) * 100, 1), "% du total)"
          ),
          shiny::p(
            "Les districts en rouge représentent les zones prioritaires d'intervention."
          )
        )
      )
    })
  })
}

# Fonctions de clustering

run_dbscan <- function(df, eps_km, min_pts, var) {
  # Conversion km en degrés approximatifs (à l'équateur)
  eps_deg <- eps_km / 111
  
  # Coordonnées
  coords <- df |> dplyr::select(longitude, latitude)
  
  # DBSCAN
  db <- dbscan::dbscan(coords, eps = eps_deg, minPts = min_pts)
  
  list(
    clusters = db$cluster,
    n_clusters = max(db$cluster),
    noise = sum(db$cluster == 0)
  )
}

run_kmeans <- function(df, k, var) {
  coords <- df |> dplyr::select(longitude, latitude)
  
  km <- kmeans(coords, centers = k)
  
  list(
    clusters = km$cluster,
    centers = km$centers,
    n_clusters = k
  )
}

run_moran <- function(df, var) {
  # Nécessite spdep
  coords <- as.matrix(df |> dplyr::select(longitude, latitude))
  
  # Matrice de poids spatiaux
  nb <- spdep::knearneigh(coords, k = 4)
  nb <- spdep::knn2nb(nb)
  listw <- spdep::nb2listw(nb, style = "W")
  
  # Moran local
  local_moran <- spdep::localmoran(df[[var]], listw)
  
  # Moran global (I) : autocorrélation spatiale de l'ensemble
  moran_global <- tryCatch(spdep::moran.test(df[[var]], listw),
                           error = function(e) NULL)

  # Classification LISA
  clusters <- rep(0, nrow(df))
  clusters[local_moran[, 1] > 0 & local_moran[, 5] < 0.05] <- 1  # Hotspot
  clusters[local_moran[, 1] < 0 & local_moran[, 5] < 0.05] <- 2  # Coldspot

  list(
    clusters = clusters,
    moran = local_moran,
    moran_global = if (!is.null(moran_global)) list(
      I = as.numeric(moran_global$estimate[1]),
      E = as.numeric(moran_global$estimate[2]),
      z = as.numeric(moran_global$statistic),
      p = moran_global$p.value
    ) else NULL
  )
}
