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

      alerte <- function(msg) {
        shinyWidgets::sendSweetAlert(session, title = "Hotspots — prérequis manquants",
          text = msg, type = "warning")
      }
      if (!is.data.frame(d) || nrow(d) == 0) return(alerte("Aucune donnée chargée."))

      cols_base <- c("district_id", "district_nom", "latitude", "longitude")
      manq <- setdiff(cols_base, names(d))
      if (length(manq)) {
        return(alerte(paste0("Colonnes requises manquantes : ",
                             paste(manq, collapse = ", "), ".")))
      }
      var_an <- input$var_analyse %||% "cas_confirmes"
      if (!var_an %in% names(d)) {
        return(alerte(paste0("Variable d'analyse absente des données : ", var_an, ".")))
      }
      min_pts <- input$min_points %||% 5
      methode <- input$methode_cluster %||% "dbscan"
      dist_seuil <- input$distance_seuil %||% 20

      # Coordonnées numériques exploitables uniquement
      d$latitude  <- suppressWarnings(as.numeric(d$latitude))
      d$longitude <- suppressWarnings(as.numeric(d$longitude))
      d <- d[!is.na(d$latitude) & !is.na(d$longitude), , drop = FALSE]
      if (nrow(d) == 0) {
        return(alerte("Aucune coordinate latitude/longitude exploitable."))
      }

      # Valeurs numériques par ligne (NA conservé si colonne absente/vide)
      d$.cas <- if ("cas_confirmes" %in% names(d))
        suppressWarnings(as.numeric(d$cas_confirmes)) else rep(NA_real_, nrow(d))
      d$.tpr <- if ("tpr" %in% names(d))
        suppressWarnings(as.numeric(d$tpr)) else rep(NA_real_, nrow(d))
      d$.dec <- if ("deces" %in% names(d))
        suppressWarnings(as.numeric(d$deces)) else rep(NA_real_, nrow(d))

      # Agréger par district (léger — reste dans le thread principal)
      df_districts <- d |>
        dplyr::group_by(district_id, district_nom, latitude, longitude) |>
        dplyr::summarise(
          cas_confirmes = if (all(is.na(.cas))) NA_real_ else sum(.cas, na.rm = TRUE),
          tpr           = if (all(is.na(.tpr))) NA_real_ else mean(.tpr, na.rm = TRUE),
          deces         = if (all(is.na(.dec))) NA_real_ else sum(.dec, na.rm = TRUE),
          .groups = "drop"
        ) |>
        dplyr::filter(!is.na(latitude), !is.na(longitude))

      if (!var_an %in% names(df_districts) || all(is.na(df_districts[[var_an]]))) {
        return(alerte(paste0("La variable d'analyse « ", var_an,
                             " » n'est pas renseignée dans les données.")))
      }
      if (nrow(df_districts) < min_pts) {
        return(alerte(paste0(
          "Pas assez de districts géolocalisés (", nrow(df_districts),
          ") pour un minimum de ", min_pts, " points par cluster.")))
      }
      if (identical(methode, "moran") && any(is.na(df_districts[[var_an]]))) {
        return(alerte(paste0(
          "Le Moran local exige une valeur renseignée pour chaque district (",
          var_an, ").")))
      }

      hs_running(TRUE)
      clusters_result(NULL)

      future_promise_isole({
        tryCatch({
          switch(methode,
            "dbscan" = run_dbscan(df_districts, dist_seuil, min_pts, var_an),
            "kmeans" = run_kmeans(df_districts, min(4L, nrow(df_districts)), var_an),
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
            shinyWidgets::sendSweetAlert(session, title = "Hotspots — calcul impossible",
              text = conditionMessage(e), type = "error")
          })
        )
    }, session, titre = "Détection des hotspots impossible",
      contexte = "[HOTSPOTS] clustering"))
    
    # Carte des hotspots
    output$carte_hotspots <- leaflet::renderLeaflet({
      res <- clusters_result()
      if (is.null(res)) {
        return(shiny::validate(shiny::need(FALSE,
          "Cliquez sur « Détecter les hotspots » pour lancer l'analyse.")))
      }
      shiny::validate(shiny::need(
        is.null(res$erreur),
        paste("Analyse de clustering impossible :", res$erreur %||% "erreur inconnue")
      ))
      shiny::validate(shiny::need(
        !is.null(res$data) && !is.null(res$clusters) && length(res$clusters) == nrow(res$data),
        "Aucun cluster calculé pour ces données."
      ))

      d <- res$data
      d$cluster <- as.integer(res$clusters)
      var_an <- input$var_analyse %||% "cas_confirmes"
      shiny::validate(shiny::need(
        var_an %in% names(d),
        paste0("Variable d'analyse absente des résultats : ", var_an, ".")
      ))
      d$.var_plot <- suppressWarnings(as.numeric(d[[var_an]]))
      d$.var_label <- ifelse(is.na(d$.var_plot), "N/D", format(round(d$.var_plot, 2)))

      # Couleurs par cluster (aucun cluster 0 inventé : 0 = bruit DBSCAN/Moran)
      palettes <- c("#e74c3c", "#e67e22", "#f1c40f", "#1C9950", "#2980b9", "#8e44ad")
      niveaux <- sort(unique(d$cluster))
      if (0L %in% niveaux) {
        pal <- leaflet::colorFactor(
          palette = c("#95a5a6", palettes),
          domain = niveaux
        )
      } else {
        pal <- leaflet::colorFactor(palette = palettes, domain = niveaux)
      }

      leaflet::leaflet(d) |>
        leaflet::addProviderTiles(leaflet::providers$CartoDB.Positron) |>
        leaflet::addCircleMarkers(
          lng = ~longitude,
          lat = ~latitude,
          radius = ~ifelse(is.na(.var_plot), 5,
                           scales::rescale(.var_plot, to = c(5, 20))),
          color = ~pal(cluster),
          fillColor = ~pal(cluster),
          fillOpacity = 0.8,
          popup = ~glue::glue(paste0(
            "<b>{echapper_html(district_nom)}</b><br>",
            "Cluster : {echapper_html(cluster)}<br>",
            var_an, " : {echapper_html(.var_label)}"))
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
      if (is.null(res)) {
        return(shiny::validate(shiny::need(FALSE,
          "Cliquez sur « Détecter les hotspots » pour lancer l'analyse.")))
      }
      shiny::validate(shiny::need(
        is.null(res$erreur),
        paste("Analyse de clustering impossible :", res$erreur %||% "erreur inconnue")
      ))
      shiny::validate(shiny::need(!is.null(res$clusters), "Aucun cluster calculé."))

      df_clusters <- data.frame(
        Cluster = as.factor(res$clusters)
      ) |>
        dplyr::count(Cluster)
      
      plotly::plot_ly(
        df_clusters,
        labels = ~Cluster,
        values = ~n,
        type = "pie",
        marker = list(colors = c("#95a5a6", "#e74c3c", "#e67e22", "#f1c40f", "#1C9950", "#2980b9"))
      ) |> plotly::layout(
        title = "Répartition des districts par cluster"
      )
    })
    
    # Tableau des clusters
    output$table_clusters <- DT::renderDT({
      res <- clusters_result()
      shiny::validate(shiny::need(!is.null(res), "Aucune analyse de clustering lancée."))
      shiny::validate(shiny::need(
        is.null(res$erreur),
        paste("Analyse de clustering impossible :", res$erreur %||% "erreur inconnue")
      ))
      shiny::validate(shiny::need(
        !is.null(res$data) && !is.null(res$clusters),
        "Aucun cluster calculé pour ces données."
      ))

      d <- res$data
      d$cluster <- as.integer(res$clusters)

      d |>
        dplyr::group_by(Cluster = cluster) |>
        dplyr::summarise(
          `N districts` = dplyr::n(),
          `Cas totaux` = if (all(is.na(cas_confirmes))) NA_real_ else
            sum(cas_confirmes, na.rm = TRUE),
          `TPR moyen` = if (all(is.na(tpr))) NA_real_ else
            round(mean(tpr, na.rm = TRUE) * 100, 2),
          `Décès` = if (all(is.na(deces))) NA_real_ else
            sum(deces, na.rm = TRUE),
          .groups = "drop"
        ) |>
        DT::datatable(options = list(pageLength = 10))
    })
    
    # Interprétation
    output$interpretation <- shiny::renderUI({
      res <- clusters_result()
      if (is.null(res)) {
        return(shiny::div(class = "alert alert-info",
          shiny::icon("info-circle"),
          " Configurez les paramètres puis cliquez sur « Détecter les hotspots »."))
      }
      if (!is.null(res$erreur)) {
        return(shiny::div(class = "alert alert-warning",
          shiny::icon("triangle-exclamation"), " Analyse impossible : ", res$erreur))
      }
      if (is.null(res$clusters)) {
        return(shiny::div(class = "alert alert-info", "Aucun cluster calculé."))
      }
      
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
  # Impossible de créer plus de clusters que de districts
  k_eff <- max(1L, min(as.integer(k), nrow(coords)))
  km <- stats::kmeans(coords, centers = k_eff)
  
  list(
    clusters = km$cluster,
    centers = km$centers,
    n_clusters = length(unique(km$cluster))
  )
}

run_moran <- function(df, var) {
  # Nécessite spdep
  coords <- as.matrix(df |> dplyr::select(longitude, latitude))
  n <- nrow(coords)
  if (n < 3) stop("Au moins 3 districts sont nécessaires pour le Moran local.")
  if (any(is.na(df[[var]]))) {
    stop(paste0("La variable ", var, " contient des valeurs manquantes : Moran local impossible."))
  }
  
  # Matrice de poids spatiaux (k borné au nombre de voisins disponibles)
  nb <- spdep::knearneigh(coords, k = min(4L, n - 1L))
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
