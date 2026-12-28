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
      future_promise_isole({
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
    # Toute modification d'un contrôle (mode, indicateur, période, clusters,
    # heatmap) ou des données redessine la carte. Si le cache districts n'est
    # pas prêt (worker en cours), on réessaie toutes les 2 s (12 max) sans
    # effacer la carte ; la résolution du cache déclenche aussi un redraw.
    shiny::observe(sans_erreur(function() {
      # dépendance à df() : après login, main_app_ui et les bindings leaflet
      # sont reconstruits — sans cette dépendance l'observer ne re-jouerait
      # pas et les polygones ne seraient jamais dessinés sur le nouveau widget
      dd_rebind <- tryCatch(nrow(df()), error = function(e) 0L)
      mode <- input$mode_rendu %||% "choroplethe_districts"
      var <- input$var_map %||% "pos"
      show_clusters <- isTRUE(input$show_clusters)
      show_heatmap <- isTRUE(input$show_heatmap)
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
            shiny::invalidateLater(2000, session)
          }
          return()
        }
        carto_retries(0L)
      }

      # Nettoyage seulement juste avant un (re)dessin effectif.
      # clearMarkerClusters() est indispensable : les points regroupés sont
      # stockés par Leaflet dans la catégorie « cluster » et clearMarkers()
      # ne les retire pas (icônes de clusters fantômes après changement de mode).
      leaflet::leafletProxy("map") |>
        leaflet::clearMarkers() |>
        leaflet::clearMarkerClusters() |>
        leaflet::clearShapes() |>
        leaflet::clearControls() |>
        leaflet::clearGroup(group = "heatmap")
      logger::log_info("[CARTO] dessin: mode={mode}")

      if (mode %in% c("choroplethe_districts", "choroplethe")) {
        fmt_n <- function(x) ifelse(is.na(x), "—", scales::comma(x))
        fmt_p <- function(x) ifelse(is.na(x), "—", paste0(round(x, 1), "%"))
        if (mode == "choroplethe_districts") {
          domaine <- switch(var, pos = sf$Positifs, consult = sf$Consultations,
                            tpr = sf$Tpr, deces = sf$Deces)
          nom_zone <- "NAME_2"
          popup <- paste0(
            "<b>", echapper_html(sf[[nom_zone]]), "</b><br>",
            "Consultations : ", echapper_html(fmt_n(sf$Consultations)), "<br>",
            "Cas confirmés : ", echapper_html(fmt_n(sf$Positifs)), "<br>",
            "TPR : ", echapper_html(fmt_p(sf$Tpr)), "<br>",
            "Décès : ", echapper_html(fmt_n(sf$Deces))
          )
        } else {
          domaine <- switch(var, pos = sf$cas_confirmes, consult = sf$consultations,
                            tpr = 100 * sf$tpr_moyen, deces = sf$deces)
          nom_zone <- "COUNTRY"
          popup <- paste0(
            "<b>", echapper_html(sf$COUNTRY), "</b><br>",
            "Cas confirmés : ", echapper_html(fmt_n(sf$cas_confirmes)), "<br>",
            "Décès : ", echapper_html(fmt_n(sf$deces)), "<br>",
            "TPR : ", echapper_html(fmt_p(100 * sf$tpr_moyen))
          )
        }
        # Zones sans aucune observation (0 consultation) : grisées (NA) pour
        # ne pas les confondre avec une vraie valeur nulle.
        zeros <- if (mode == "choroplethe_districts") {
          is.na(sf$Consultations) | sf$Consultations == 0
        } else {
          is.na(sf$consultations) | sf$consultations == 0
        }
        domaine[zeros] <- NA_real_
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
          leaflet::addLegend("bottomright", pal = pal,
                             values = domaine[!is.na(domaine)],
                             title = var_label)

        # info latérale (noms de colonnes différents selon le niveau)
        somme_ou_nd <- function(x) {
          if (is.null(x)) return("—")
          x <- suppressWarnings(as.numeric(x))
          if (length(x) == 0 || all(is.na(x))) "—" else
            scales::comma(sum(x, na.rm = TRUE))
        }
        nb_zones <- if (mode == "choroplethe_districts")
          sum(sf$Consultations > 0, na.rm = TRUE) else
          sum(!is.na(sf$consultations) & sf$consultations > 0)
        nb_consult <- if (mode == "choroplethe_districts")
          somme_ou_nd(sf$Consultations) else somme_ou_nd(sf$consultations)
        nb_pos <- if (mode == "choroplethe_districts")
          somme_ou_nd(sf$Positifs) else somme_ou_nd(sf$cas_confirmes)
        output$map_info <- shiny::renderUI({
          shiny::tagList(
            shiny::p(shiny::strong("Mode : "),
              if (mode == "choroplethe_districts") "Choroplèthe districts" else "Choroplèthe pays"),
            shiny::p(shiny::strong("Zones couvertes : "), scales::comma(nb_zones)),
            shiny::p(shiny::strong("Observations cartographiées : "), nb_consult),
            shiny::p(shiny::strong("Cas confirmés : "), nb_pos),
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
        # Seules les zones réellement observées portent un symbole.
        ok <- is.finite(vals) & !is.na(sf$Consultations) & sf$Consultations > 0
        if (!any(ok)) return()
        vals_ok <- vals[ok]
        rmax <- max(vals_ok, na.rm = TRUE)
        # Rayon 8..42 px, aire ∝ valeur (√) ; 8 px pour les valeurs nulles.
        r <- if (is.finite(rmax) && rmax > 0) {
          8 + 34 * sqrt(pmax(vals_ok, 0, na.rm = TRUE) / rmax)
        } else rep(8, length(vals_ok))
        cent_all <- suppressWarnings(
          sf::st_coordinates(sf::st_centroid(sf::st_make_valid(sf["geometry"]))))
        cent <- data.frame(X = cent_all[, "X"], Y = cent_all[, "Y"])[ok, , drop = FALSE]
        ok2 <- is.finite(cent$X) & is.finite(cent$Y)
        if (!any(ok2)) return()
        noms_ok <- sf$NAME_2[ok][ok2]
        vals_ok <- vals_ok[ok2]
        r <- r[ok2]
        cent <- cent[ok2, , drop = FALSE]
        popup_prop <- paste0(
          "<b>", echapper_html(noms_ok), "</b><br>",
          echapper_html(var_label), " : ",
          ifelse(is.na(vals_ok), "-", echapper_html(scales::comma(vals_ok)))
        )
        # Légende de taille (SVG) : le remplissage est constant, une échelle
        # de couleurs serait trompeuse.
        fmt_ref <- function(v) {
          if (identical(var, "tpr"))
            paste0(format(round(v, 1), nsmall = 1, decimal.mark = ","), " %")
          else scales::comma(round(v))
        }
        refs <- if (is.finite(rmax) && rmax > 0) unique(c(rmax, rmax / 2)) else numeric(0)
        lignes_ref <- vapply(refs, function(v) {
          rad <- max(3, round((8 + 34 * sqrt(v / rmax)) * 0.45, 1))
          d <- ceiling(2 * rad) + 2
          paste0(
            '<div style="display:flex;align-items:center;gap:8px;margin:3px 0;">',
            '<span style="width:38px;display:inline-flex;justify-content:center;">',
            '<svg width="', d, '" height="', d, '" viewBox="0 0 ', d, ' ', d, '">',
            '<circle cx="', d / 2, '" cy="', d / 2, '" r="', rad,
            '" fill="#0b9d8e" fill-opacity="0.55" stroke="#087f74" stroke-width="1"/>',
            '</svg></span><span>', echapper_html(fmt_ref(v)), '</span></div>'
          )
        }, character(1))
        leg_html <- paste0(
          '<div style="background:#fff;padding:8px 10px;border-radius:6px;',
          'box-shadow:0 1px 5px rgba(0,0,0,.25);font:12px/1.3 sans-serif;color:#222;">',
          '<div style="font-weight:600;margin-bottom:4px;">', echapper_html(var_label), '</div>',
          paste(lignes_ref, collapse = ""),
          '</div>'
        )
        leaflet::leafletProxy("map") |>
          leaflet::addCircleMarkers(
            lng = cent$X, lat = cent$Y,
            radius = r, color = "#087f74", fillColor = "#0b9d8e",
            fillOpacity = 0.55, weight = 1.5,
            popup = popup_prop
          ) |>
          leaflet::addControl(html = htmltools::HTML(leg_html),
                              position = "bottomright")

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
        pos <- as.numeric(dash_est_positif(geo))
        geo$pos_num <- pos

        pal <- leaflet::colorNumeric("YlOrRd", domain = c(0, 1), na.color = "#dddddd")

        proxy <- leaflet::leafletProxy("map", data = geo) |>
          leaflet::addCircleMarkers(
            lng = ~longitude, lat = ~latitude,
            radius = 6, color = ~pal(pos_num),
            fillColor = ~pal(pos_num), fillOpacity = 0.75,
            popup = {
              val_ou_tiret <- function(x) {
                if (is.null(x)) return(rep("—", nrow(geo)))
                ifelse(is.na(x), "—", as.character(x))
              }
              paste0(
                "<b>", echapper_html(val_ou_tiret(geo$district_nom)), "</b><br>",
                "Date : ", echapper_html(val_ou_tiret(geo$date)), "<br>",
                "TDR : ", echapper_html(val_ou_tiret(geo$test_TDR)), "<br>",
                "Âge : ", echapper_html(val_ou_tiret(geo$age))
              )
            },
            clusterOptions = if (show_clusters) {
              leaflet::markerClusterOptions()
            } else NULL
          )

        if (show_heatmap) {
          hm <- geo[!is.na(geo$pos_num), , drop = FALSE]
          if (nrow(hm) > 0) {
            proxy <- proxy |>
              leaflet.extras::addHeatmap(
                lng = hm$longitude, lat = hm$latitude,
                intensity = hm$pos_num + 0.2,
                blur = 20, max = 0.6, radius = 22,
                group = "heatmap"
              )
          }
        }
        proxy |>
          leaflet::addLegend("bottomright", pal = pal,
                             values = c(0, 1),
                             title = "Test (0 = négatif, 1 = positif)",
                             labFormat = leaflet::labelFormat())

        output$map_info <- shiny::renderUI({
          shiny::tagList(
            shiny::p(shiny::strong("Mode : "), "Points (observations)"),
            shiny::p(shiny::strong("Points affichés : "), scales::comma(nrow(geo))),
            shiny::p(shiny::strong("Positifs : "),
              if (all(is.na(pos))) "—" else scales::comma(sum(pos, na.rm = TRUE))),
            shiny::p(class = "text-muted small",
              if (show_heatmap) "Carte de chaleur activée (intensité = cas positifs).",
              if (show_clusters) "Points clusterisés pour la lisibilité.")
          )
        })
      }
    }, contexte = "[CARTE] dessin"))
  })
}
