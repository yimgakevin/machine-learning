# Module Carte Interactive (Leaflet) — niveau expert
# Choroplèthe districts (GADM L2, jointure spatiale) + choroplèthe pays
# + symboles proportionnels + points clusterisés + carte de chaleur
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
              "Choroplèthe (districts)" = "choroplethe_districts",
              "Choroplèthe (pays)"      = "choroplethe",
              "Points (observations)"   = "points",
              "Symboles proportionnels" = "proportionnel"
            ),
            selected = "choroplethe_districts"
          ),
          shiny::selectInput(
            ns("var_map"), "Indicateur à afficher",
            choices = c(
              "Cas confirmés" = "pos",
              "Consultations" = "consult",
              "TPR (%)" = "tpr",
              "Décès" = "deces"
            ),
            selected = "pos"
          ),
          shiny::selectInput(
            ns("base_map"), "Fond de carte",
            choices = c("Clair", "Rues", "Satellite", "Terrain", "Sombre")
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
            ns("show_heatmap"), "Carte de chaleur", value = FALSE, status = "danger"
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
mod_carte_interactive_server <- function(id, df, con, rv_global = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    # Calcul à la demande : les jointures GADM (lourdes) ne démarrent que
    # lorsque l'utilisateur visite l'onglet cartographie — sans quoi elles
    # accaparent les workers future dès le login et retardent tout le reste.
    onglet_actif <- function() {
      is.null(rv_global) ||
        "carte_interactive" %in% (rv_global$visited_tabs %||% c())
    }

    # CartoDB exige désormais une clé API — fonds libres uniquement
    fonds <- c(
      "Clair" = leaflet::providers$OpenStreetMap,
      "Rues" = leaflet::providers$OpenStreetMap,
      "Satellite" = leaflet::providers$Esri.WorldImagery,
      "Terrain" = leaflet::providers$OpenTopoMap,
      "Sombre" = leaflet::providers$Esri.WorldGrayCanvas
    )

    # ── Données avec coordonnées ─────────────────────────────────────────────
    data_geo <- shiny::reactive({
      d <- df()
      if (!is.data.frame(d) || nrow(d) == 0) return(NULL)
      if (!all(c("latitude", "longitude") %in% names(d))) return(NULL)
      d |>
        dplyr::filter(!is.na(latitude), !is.na(longitude))
    })

    # ── Périodes disponibles (animation temporelle) ──────────────────────────
    periodes_dispo <- shiny::reactive({
      geo <- data_geo()
      shiny::req(geo)
      sort(unique(format(as.Date(geo$date), "%Y-%m")))
    })

    shiny::observe(sans_erreur(function() {
      p <- periodes_dispo()
      if (length(p) < 1) return()
      # GUARD anti-boucle : ne mettre à jour que si les bornes changent
      # (un updateSliderInput inconditionnel invalide input$periode, dont
      # dépend geo_filtre → boucle d'invalidation infinie)
      cur <- input$periode
      want <- c(1L, length(p))
      if (is.null(cur) || length(cur) != 2 || cur[1] != want[1] ||
          cur[2] != want[2]) {
        shiny::updateSliderInput(session, "periode",
                                 min = 1, max = length(p),
                                 value = want)
      }
    }, contexte = "[CARTE] période"))

    geo_filtre <- shiny::reactive({
      geo <- data_geo()
      shiny::req(geo)
      p <- periodes_dispo()
      idx <- input$periode
      if (is.null(idx) || length(p) == 0) return(geo)
      sel <- p[max(1, idx[1]):min(length(p), idx[2])]
      geo[format(as.Date(geo$date), "%Y-%m") %in% sel, , drop = FALSE]
    })

    # ── Polygones districts (GADM L2) — CACHE NON-RÉACTIF — ASYNC WORKER ────
    # Le calcul de jointure spatiale est lourd (~15 s sur le cache GADM
    # complet). Il tourne dans un worker future_promise : le thread principal
    # reste libre (websocket vivant), contrairement à later::later qui
    # bloquait tout le serveur pendant des minutes au login.
    sf_districts_cache <- shiny::reactiveVal(NULL)
    districts_computed_for <- shiny::reactiveVal(0L)
    carto_retries <- shiny::reactiveVal(0L)
    carto_geo_running <- shiny::reactiveVal(FALSE)

    .carto_env <- new.env(parent = emptyenv())
    .carto_env$cle <- NULL

    shiny::observe(sans_erreur(function() {
      if (!onglet_actif()) return()
      geo <- tryCatch(data_geo(), error = function(e) NULL)
      if (is.null(geo) || nrow(geo) == 0) return()
      cle <- paste(nrow(geo), format(Sys.time(), "%Y%m%d"))
      if (identical(.carto_env$cle, cle) || isTRUE(carto_geo_running())) return()
      if (!is.null(sf_districts_cache())) return()  # déjà calculé

      .carto_env$cle <- cle
      carto_geo_running(TRUE)
      geo_snapshot <- geo
      promises::future_promise({
        poly <- tryCatch(charger_polygones_gadm(2), error = function(e) NULL)
        if (is.null(poly)) return(NULL)
        tryCatch(agreger_districts_polygones(geo_snapshot, poly),
                 error = function(e) {
                   logger::log_error("[CARTO] agreter districts : {conditionMessage(e)}")
                   NULL
                 })
      }, seed = TRUE) |>
        promises::then(
          onFulfilled = promises_sans_risque(function(res) {
            carto_geo_running(FALSE)
            if (!is.null(res) && nrow(res) > 0) {
              sf_districts_cache(res)
              districts_computed_for(nrow(geo_snapshot))
              logger::log_info("[CARTO] cache districts: {nrow(res)} polygones (worker)")
            }
          }),
          onRejected = promises_sans_risque(function(e) {
            carto_geo_running(FALSE)
            logger::log_error("[CARTO] worker districts : {conditionMessage(e)}")
          })
        )
    }, contexte = "[CARTE] districts"))

    # ── Polygones pays (GADM L1) — calcul léger, réactif simple ────────────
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
        leaflet::addProviderTiles(fonds[["Clair"]]) |>
        leaflet::setView(lng = 14, lat = 6, zoom = 5)
    })

    # Changement de fond de carte
    shiny::observeEvent(input$base_map, sans_erreur(function() {
      leaflet::leafletProxy("map") |>
        leaflet::clearTiles() |>
        leaflet::addProviderTiles(fonds[[input$base_map]])
    }, session, titre = "Changement de fond impossible", contexte = "[CARTE] fond"))

    # ── Mise à jour réactive selon le mode ───────────────────────────────────
    # Pendant la phase d'initialisation de session (jointures spatiales des
    # autres modules), les réactifs lourds sont souvent CANCELLED avant
    # d'aboutir : mécanisme de retry borné via invalidateLater.
    carto_retries <- shiny::reactiveVal(0L)
    # dessin nécessaire : TRUE après chaque re-render de df() (login, import),
    # FALSE après un dessin réussi — empêche le redraw perpétuel qui, avec
    # future::sequential, annulait les calculs lourds des autres modules
    redraw_needed <- shiny::reactiveVal(TRUE)
    shiny::observe(sans_erreur(function() {
      df()
      redraw_needed(TRUE)
    }, contexte = "[CARTE] redraw"))

    shiny::observe(sans_erreur(function() {
      # dépendance à df() : après login, main_app_ui et les bindings leaflet
      # sont reconstruits — sans cette dépendance l'observer ne re-jouerait
      # pas et les polygones ne seraient jamais dessinés sur le nouveau widget
      dd_rebind <- tryCatch(nrow(df()), error = function(e) 0L)
      # redraw périodique léger (le cache sf est déjà calculé) : garantit le
      # dessin après la tempête d'invalidations du login qui annule les runs
      mode <- input$mode_rendu %||% "choroplethe_districts"
      var <- input$var_map %||% "pos"
      var_label <- switch(var, pos = "Cas confirmés", consult = "Consultations",
                          tpr = "TPR (%)", deces = "Décès")

      # Pré-contrôle sans toucher à la carte : si rien à dessiner, on sort
      # sans effacer (pas de clignotement) ; retry borné si le cache districts
      # n'est pas encore prêt.
      if (mode %in% c("choroplethe_districts", "choroplethe")) {
        sf <- if (mode == "choroplethe_districts") {
          sf_districts_cache()
        } else {
          tryCatch(sf_pays(), error = function(e) NULL)
        }
        if (is.null(sf) || nrow(sf) == 0) {
          if (carto_retries() < 12) {
            carto_retries(carto_retries() + 1L)
            shiny::invalidateLater(5000, session)
          }
          return()
        }
        carto_retries(0L)
        if (!redraw_needed()) {
          shiny::invalidateLater(30000, session)
          return()
        }
        redraw_needed(FALSE)
      } else {
        if (!redraw_needed()) {
          shiny::invalidateLater(30000, session)
          return()
        }
        redraw_needed(FALSE)
      }

      # Nettoyage seulement juste avant un (re)dessin effectif
      leaflet::leafletProxy("map") |>
        leaflet::clearMarkers() |>
        leaflet::clearShapes() |>
        leaflet::clearControls() |>
        leaflet::clearGroup(group = "heatmap")
      logger::log_info("[CARTO] dessin: mode={mode}")

      if (mode %in% c("choroplethe_districts", "choroplethe")) {
        if (mode == "choroplethe_districts") {
          domaine <- switch(var, pos = sf$Positifs, consult = sf$Consultations,
                            tpr = sf$Tpr, deces = sf$Deces)
          nom_zone <- "NAME_2"
          popup <- paste0(
            "<b>", sf[[nom_zone]], "</b><br>",
            "Consultations : ", scales::comma(sf$Consultations), "<br>",
            "Cas confirmés : ", scales::comma(sf$Positifs), "<br>",
            "TPR : ", ifelse(is.na(sf$Tpr), "—", paste0(sf$Tpr, "%")), "<br>",
            "Décès : ", scales::comma(sf$Deces)
          )
        } else {
          domaine <- switch(var, pos = sf$cas_confirmes, consult = sf$consultations,
                            tpr = 100 * sf$tpr_moyen, deces = sf$deces)
          nom_zone <- "COUNTRY"
          popup <- glue::glue(
            "<b>{sf$COUNTRY}</b><br>Cas confirmés : ",
            "{scales::comma(sf$cas_confirmes)}<br>Décès : ",
            "{scales::comma(sf$deces)}<br>TPR : {round(100*sf$tpr_moyen, 1)}%"
          )
        }
        domaine <- as.numeric(domaine)
        if (all(is.na(domaine))) return()

        pal <- leaflet::colorNumeric("YlOrRd", domain = domaine, na.color = "#dddddd")

        logger::log_info("[CARTO] addPolygons: {nrow(sf)} polygones, domaine ok={!all(is.na(domaine))}")
        leaflet::leafletProxy("map", data = sf) |>
          leaflet::addPolygons(
            fillColor = ~pal(domaine),
            fillOpacity = 0.75, weight = 0.7, color = "#4a646e",
            highlight = leaflet::highlightOptions(weight = 2.5,
                                                  fillOpacity = 0.95),
            popup = popup
          ) |>
          leaflet::addLegend("bottomright", pal = pal, values = domaine,
                             title = var_label)

        # info latérale
        output$map_info <- shiny::renderUI({
          shiny::tagList(
            shiny::p(shiny::strong("Mode : "),
              if (mode == "choroplethe_districts") "Choroplèthe districts" else "Choroplèthe pays"),
            shiny::p(shiny::strong("Zones couvertes : "), sum(sf$Consultations > 0)),
            shiny::p(shiny::strong("Observations cartographiées : "),
                     scales::comma(sum(sf$Consultations))),
            shiny::p(shiny::strong("Cas confirmés : "), scales::comma(sum(sf$Positifs, na.rm = TRUE))),
            shiny::p(class = "text-muted small",
              "Jointure spatiale point-dans-polygone (GADM). Les zones sans observation sont grisées.")
          )
        })

      } else if (mode == "proportionnel") {
        sf <- sf_districts_cache()
        shiny::req(sf)
        vals <- switch(var, pos = sf$Positifs, consult = sf$Consultations,
                       tpr = sf$Tpr, deces = sf$Deces)
        vals <- as.numeric(vals)
        if (all(is.na(vals))) return()
        rmax <- max(vals, na.rm = TRUE)
        r <- if (rmax > 0) sqrt(scales::rescale(vals, to = c(8, 42))) else rep(8, nrow(sf))
        cent <- suppressWarnings(
          sf::st_coordinates(sf::st_centroid(sf::st_make_valid(sf["geometry"]))))
        cent <- data.frame(X = cent[, "X"], Y = cent[, "Y"])
        leaflet::leafletProxy("map") |>
          leaflet::addCircleMarkers(
            lng = cent$X, lat = cent$Y,
            radius = r, color = "#087f74", fillColor = "#0b9d8e",
            fillOpacity = 0.55, weight = 1.5,
            popup = paste0(
              "<b>", sf$NAME_2, "</b><br>",
              var_label, " : ", ifelse(is.na(vals), "—", scales::comma(vals))
            )
          ) |>
          leaflet::addLegend("bottomright", pal = leaflet::colorNumeric("Greens",
            domain = vals), values = vals, title = var_label)

        redraw_needed(FALSE)
        output$map_info <- shiny::renderUI({
          shiny::tagList(
            shiny::p(shiny::strong("Mode : "), "Symboles proportionnels (districts)"),
            shiny::p(shiny::strong("Surface ∝ "), var_label),
            shiny::p(class = "text-muted small",
              "Le rayon des cercles est proportionnel à l'indicateur sélectionné.")
          )
        })

      } else {
        # ── Points + clusters + heatmap ────────────────────────────────────────
        geo <- geo_filtre()
        shiny::req(geo)
        pos <- if ("cas_positif" %in% names(geo)) as.numeric(geo$cas_positif %in% 1) else
          as.numeric(dash_positif(geo[[dash_col(geo, c("test_TDR", "tdr"))]]) |
                       dash_positif(geo[[dash_col(geo, c("goutte_epaisse"))]]))
        geo$pos_num <- pos

        pal <- leaflet::colorNumeric("YlOrRd", domain = c(0, 1), na.color = "#dddddd")

        proxy <- leaflet::leafletProxy("map", data = geo) |>
          leaflet::addCircleMarkers(
            lng = ~longitude, lat = ~latitude,
            radius = 6, color = ~pal(pos_num),
            fillColor = ~pal(pos_num), fillOpacity = 0.75,
            popup = paste0(
              "<b>", geo$district_nom %||% "", "</b><br>",
              "Date : ", as.character(geo$date), "<br>",
              "TDR : ", geo$test_TDR %||% "—", "<br>",
              "Âge : ", geo$age %||% "—"
            ),
            clusterOptions = if (input$show_clusters) {
              leaflet::markerClusterOptions()
            } else NULL
          )

        if (input$show_heatmap) {
          proxy <- proxy |>
            leaflet.extras::addHeatmap(
              lng = geo$longitude, lat = geo$latitude,
              intensity = geo$pos_num + 0.2,
              blur = 20, max = 0.6, radius = 22,
              group = "heatmap"
            )
        }
        proxy |>
          leaflet::addLegend("bottomright", pal = pal,
                             values = c(0, 1),
                             title = "Test (0 = négatif, 1 = positif)",
                             labFormat = leaflet::labelFormat())
        redraw_needed(FALSE)

        output$map_info <- shiny::renderUI({
          shiny::tagList(
            shiny::p(shiny::strong("Mode : "), "Points (observations)"),
            shiny::p(shiny::strong("Points affichés : "), scales::comma(nrow(geo))),
            shiny::p(shiny::strong("Positifs : "), scales::comma(sum(pos, na.rm = TRUE))),
            shiny::p(class = "text-muted small",
              if (input$show_heatmap) "Carte de chaleur activée (intensité = cas positifs).",
              if (input$show_clusters) "Points clusterisés pour la lisibilité.")
          )
        })
      }
    }, contexte = "[CARTE] dessin"))
  })
}
