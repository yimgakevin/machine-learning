# =============================================================================
# R/map_decisionnel.R
# SOUS-MODULE « DECISIONNEL » — moteur géospatial interactif mondial
#
# Drilling World → Country → Admin1 → Admin2 → Admin3 (breadcrumb),
# registre de KPI, classification configurable, dimension temporelle avec
# animation, comparaison de périodes, overlay des résultats INLA,
# synthèse spatiale automatique, exports (CSV / GeoJSON).
#
# Intègre les composants existants : kpi_registry.R, map_gadm.R,
# carte INLA (rv_global$inla_results), données cas_paludisme.
# =============================================================================

# =============================================================================
# Helpers NA-safe : colonne absente ou entièrement vide → NA (jamais 0)
# =============================================================================
.map_num <- function(d, col) {
  if (is.null(d) || !col %in% names(d)) return(rep(NA_real_, if (is.null(d)) 0L else nrow(d)))
  suppressWarnings(as.numeric(d[[col]]))
}
.map_somme <- function(x) {
  if (is.null(x) || length(x) == 0 || all(is.na(x))) return(NA_real_)
  sum(x, na.rm = TRUE)
}

#' UI du sous-module Decisionnel
#' @param id Namespace Shiny
#' @export
mod_map_decisionnel_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::fluidRow(
      # ── Panneau de contrôles ──
      shiny::column(3,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("globe"), " Geographie"),
          status = "primary", solidHeader = TRUE, width = 12,
          shinyWidgets::pickerInput(ns("geo_pays"), "Country (Admin 0)",
            choices = NULL, options = list(`live-search` = TRUE, size = 10)),
          shinyWidgets::pickerInput(ns("geo_niveau"), "Admin level",
            choices = c("Admin 1" = "admin1", "Admin 2" = "admin2",
                        "Admin 3" = "admin3"),
            selected = "admin1"),
          shiny::uiOutput(ns("breadcrumb"))
        ),
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("chart-column"), " Indicator"),
          status = "success", solidHeader = TRUE, width = 12,
          shinyWidgets::pickerInput(ns("kpi"), "KPI", choices = NULL),
          shinyWidgets::pickerInput(ns("classification"), "Classification",
            choices = c(
              "Seuils épidémiologiques" = "epi",
              "Quantiles"               = "quantile",
              "Intervalles égaux"       = "equal",
              "Jenks (ruptures)"        = "jenks",
              "Écart-type"              = "sd"),
            selected = "quantile"),
          shiny::sliderInput(ns("n_classes"), "Nombre de classes",
                             min = 3, max = 8, value = 5, step = 1)
        ),
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("clock"), " Time"),
          status = "info", solidHeader = TRUE, width = 12,
          shinyWidgets::pickerInput(ns("resolution"), "Résolution",
            choices = c("Année" = "year", "Trimestre" = "quarter",
                        "Mois" = "month", "Semaine" = "week"),
            selected = "year"),
          shiny::uiOutput(ns("periode_ui")),
          shiny::fluidRow(
            shiny::column(4, shiny::actionButton(ns("btn_prev"), "",
              icon = shiny::icon("backward-step"), class = "btn-outline-info btn-block")),
            shiny::column(4, shiny::actionButton(ns("btn_play"), "",
              icon = shiny::icon("play"), class = "btn-info btn-block")),
            shiny::column(4, shiny::actionButton(ns("btn_next"), "",
              icon = shiny::icon("forward-step"), class = "btn-outline-info btn-block"))
          ),
          shiny::hr(),
          shinyWidgets::pickerInput(ns("periode_b"), "Comparaison (période B)",
            choices = NULL, options = list(`live-search` = TRUE)),
          shiny::actionButton(ns("btn_compare"),
            shiny::tagList(shiny::icon("right-left"), " Comparer A vs B"),
            class = "btn-outline-primary btn-sm btn-block")
        ),
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("brain"), " Model (INLA)"),
          status = "secondary", solidHeader = TRUE, width = 12,
          shinyWidgets::pickerInput(ns("source_modele"), "Source des valeurs",
            choices = c("Observé (données)" = "observe",
                        "RR posterior (INLA)" = "inla_rr",
                        "P(RR > 1) (INLA)" = "inla_prob",
                        "Incertitude posterior (INLA)" = "inla_sd"),
            selected = "observe"),
          shiny::uiOutput(ns("inla_dispo_note"))
        )
      ),

      # ── Carte + synthèses ──
      shiny::column(9,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("map"), shiny::uiOutput(ns("titre_carte"), inline = TRUE)),
          status = "primary", solidHeader = TRUE, width = 12,
          leaflet::leafletOutput(ns("carte"), height = "620px"),
          shiny::hr(),
          shiny::fluidRow(
            shiny::column(3, shiny::downloadButton(ns("dl_csv"),
              shiny::tagList(shiny::icon("file-csv"), " CSV"), class = "btn-sm")),
            shiny::column(3, shiny::downloadButton(ns("dl_geojson"),
              shiny::tagList(shiny::icon("file-code"), " GeoJSON"), class = "btn-sm")),
            shiny::column(3, shiny::downloadButton(ns("dl_png"),
              shiny::tagList(shiny::icon("file-image"), " PNG"), class = "btn-sm")),
            shiny::column(3, shiny::downloadButton(ns("dl_pdf"),
              shiny::tagList(shiny::icon("file-pdf"), " PDF"), class = "btn-sm"))
          )
        ),
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("chart-simple"), " Synthèse spatiale automatique"),
          status = "success", solidHeader = TRUE, width = 12,
          shiny::uiOutput(ns("synthese"))
        ),
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("right-left"), " Analyse comparative"),
          status = "warning", solidHeader = TRUE, width = 12, collapsible = TRUE,
          DT::DTOutput(ns("table_comparaison"))
        )
      )
    )
  )
}

# =============================================================================
# SERVEUR
# =============================================================================

#' Serveur du sous-module Decisionnel
#'
#' @param id Namespace
#' @param df Reactive — données agrégées (requeter_cas) harmonisées
#' @param rv_global ReactiveValues globaux (lang, inla_results...)
#' @export
mod_map_decisionnel_server <- function(id, df, rv_global) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    lang_r <- shiny::reactive(rv_global$lang %||% "fr")

    # ── Pays disponibles (GADM ∩ données) ───────────────────────────────────
    pays_gadm <- shiny::reactive({
      shiny::req(nrow(df()) > 0)
      p <- gadm_pays()
      if (nrow(p) == 0) return(p)
      p
    })

    shiny::observe(sans_erreur(function() {
      p <- pays_gadm()
      shiny::req(nrow(p) > 0)
      choix <- stats::setNames(p$pays, paste0(p$pays, " (", p$gid0, ")"))
      shinyWidgets::updatePickerInput(session, "geo_pays", choices = choix,
                                      selected = choix[1])
    }, contexte = "[MAP-DEC] pays"))

    # ── Niveaux disponibles pour le pays sélectionné ─────────────────────────
    shiny::observeEvent(input$geo_pays, sans_erreur(function() {
      gid0 <- pays_gadm()$gid0[match(input$geo_pays, pays_gadm()$pays)]
      shiny::req(gid0)
      nivs <- gadm_niveaux_pays(gid0)
      lab <- c("admin1" = "Admin 1", "admin2" = "Admin 2", "admin3" = "Admin 3")
      shinyWidgets::updatePickerInput(session, "geo_niveau",
        choices = stats::setNames(lab[nivs], unname(lab[nivs])),
        selected = nivs[1])
    }, session, titre = "Changement de pays impossible", contexte = "[MAP-DEC] pays"))

    # ── Résolution temporelle + périodes ────────────────────────────────────
    periodes <- shiny::reactive({
      d <- df()
      shiny::req(is.data.frame(d), nrow(d) > 0, "date" %in% names(d))
      dt <- as.Date(d$date)
      dt <- dt[!is.na(dt)]
      shiny::req(length(dt) > 0)
      res <- input$resolution %||% "year"
      sort(unique(lubridate::floor_date(dt, unit = res)))
    })

    shiny::observe(sans_erreur(function() {
      p <- periodes()
      shiny::req(length(p) > 0)
      lab <- format(p, "%Y-%m")
      if (identical(input$resolution, "year")) lab <- format(p, "%Y")
      shinyWidgets::updatePickerInput(session, "periode_b",
                                      choices = stats::setNames(lab, lab),
                                      selected = lab[length(lab) - 1])
      output$periode_ui <- shiny::renderUI({
        shiny::selectInput(ns("periode_a"), "Période (A)",
                           choices = stats::setNames(lab, lab),
                           selected = lab[length(lab)])
      })
    }, contexte = "[MAP-DEC] périodes"))

    periode_courante <- shiny::reactive({
      p <- periodes()
      shiny::req(length(p) > 0)
      lab <- format(p, "%Y-%m")
      if (identical(input$resolution, "year")) lab <- format(p, "%Y")
      idx <- match(input$periode_a, lab)
      p[if (is.na(idx)) length(p) else idx]
    })

    # ── Animation (play / pause / prev / next) ──────────────────────────────
    anime <- shiny::reactiveVal(FALSE)
    shiny::observeEvent(input$btn_play, sans_erreur(function() {
      anime(!anime())
      shiny::updateActionButton(session, "btn_play",
        icon = shiny::icon(if (anime()) "pause" else "play"))
    }, contexte = "[MAP-DEC] play"))
    shiny::observeEvent(input$btn_next, sans_erreur(function() animer_pas(1),
      contexte = "[MAP-DEC] pas suivant"))
    shiny::observeEvent(input$btn_prev, sans_erreur(function() animer_pas(-1),
      contexte = "[MAP-DEC] pas précédent"))
    animer_pas <- function(sens) {
      p <- periodes()
      shiny::req(length(p) > 1)
      lab <- format(p, "%Y-%m")
      if (identical(input$resolution, "year")) lab <- format(p, "%Y")
      idx <- match(input$periode_a, lab)
      idx <- pmin(length(p), pmax(1, (idx %||% 1) + sens))
      shiny::updateSelectInput(session, "periode_a", selected = lab[idx])
    }
    shiny::observe(sans_erreur(function() {
      shiny::req(anime())
      isolate(animer_pas(1))
      shiny::invalidateLater(1200, session)
    }, contexte = "[MAP-DEC] animation"))

    # ── Agrégation par unité administrative ─────────────────────────────────
    # cache : (pays, niveau) → mapping district → unité
    cache_join <- new.env(parent = emptyenv())

    districts_courants <- shiny::reactive({
      d <- df()
      shiny::req(is.data.frame(d), nrow(d) > 0)
      if (!all(c("latitude", "longitude", "district_id") %in% names(d))) return(NULL)
      lat <- suppressWarnings(as.numeric(d$latitude))
      lon <- suppressWarnings(as.numeric(d$longitude))
      ok <- !is.na(lat) & !is.na(lon)
      if (!any(ok)) return(NULL)
      u <- d[ok, , drop = FALSE]
      u$.lat <- lat[ok]
      u$.lon <- lon[ok]
      u$.O <- .map_num(u, "cas_confirmes")
      u$.T <- .map_num(u, "cas_testes")
      u$.D <- .map_num(u, "deces")
      u$.P <- .map_num(u, "population_totale")
      has_nom <- "district_nom" %in% names(u)
      has_reg <- "region_nom" %in% names(u)
      # 1 ligne par district (centroïde + sommes NA-safe : NA si colonne vide)
      agg <- u |>
        dplyr::group_by(district_id) |>
        dplyr::summarise(
          district_nom = if (has_nom) as.character(dplyr::first(district_nom)) else
            as.character(dplyr::first(district_id)),
          region_nom   = if (has_reg) as.character(dplyr::first(region_nom)) else NA_character_,
          latitude     = mean(.lat),
          longitude    = mean(.lon),
          O            = .map_somme(.O),
          T            = .map_somme(.T),
          D            = .map_somme(.D),
          P            = .map_somme(.P),
          .groups = "drop")
      agg
    })

    mapping_unites <- shiny::reactive({
      # Calcul à la demande : les jointures spatiales sont lourdes (~60s)
      # et ne s'exécutent que si l'utilisateur navigue vers Decisionnel
      if (!"map_decisionnel" %in% (rv_global$visited_tabs %||% c())) return(NULL)
      gid0 <- pays_gadm()$gid0[match(input$geo_pays, pays_gadm()$pays)]
      niv  <- input$geo_niveau %||% "admin1"
      shiny::req(gid0, districts_courants())
      cle <- paste(gid0, niv)
      if (is.null(cache_join[[cle]])) {
        poly <- gadm_polygones(gid0, niv, simplifier = 0.01)
        if (is.null(poly)) return(NULL)
        col <- gadm_colonnes_niveau(niv)$id
        cache_join[[cle]] <- attribuer_districts_polygones(
          districts_courants(), poly, col)
      }
      cache_join[[cle]]
    })

    # ── Agrégat par unité pour la période ───────────────────────────────────
    agregat_unites <- shiny::reactive({
      m <- mapping_unites()
      shiny::req(m, nrow(m) > 0)
      d <- df()
      d2 <- merge(d, m[, c("district_id", "unite", "nom")],
                  by = "district_id", all.x = TRUE)
      d2 <- d2[!is.na(d2$unite), , drop = FALSE]
      shiny::req(nrow(d2) > 0)

      # période (si la colonne date est absente ou vide : toutes les lignes)
      periode <- NULL
      if ("date" %in% names(d2)) {
        dt <- suppressWarnings(as.Date(d2$date))
        res <- input$resolution %||% "year"
        d2$periode <- ifelse(is.na(dt), NA_character_,
          if (identical(res, "year")) format(dt, "%Y") else
            format(lubridate::floor_date(dt, unit = res), "%Y-%m"))
        if (any(!is.na(d2$periode))) {
          periode <- input$periode_a %||% tail(sort(unique(d2$periode[!is.na(d2$periode)])), 1)
        }
      }
      dd <- if (!is.null(periode)) {
        d2[!is.na(d2$periode) & d2$periode == periode, , drop = FALSE]
      } else d2
      if (nrow(dd) == 0) dd <- d2  # repli : toutes périodes

      dd$.O <- .map_num(dd, "cas_confirmes")
      dd$.T <- .map_num(dd, "cas_testes")
      dd$.D <- .map_num(dd, "deces")
      dd$.P <- .map_num(dd, "population_totale")
      dd |>
        dplyr::group_by(unite, nom) |>
        dplyr::summarise(
          cas_confirmes      = .map_somme(.O),
          cas_testes         = .map_somme(.T),
          deces              = .map_somme(.D),
          population_totale  = .map_somme(.P),
          .groups = "drop")
    })

    valeurs_courantes <- shiny::reactive({
      a <- agregat_unites()
      shiny::req(a)
      kpi <- input$kpi
      if (identical(input$source_modele, "inla_rr") ||
          identical(input$source_modele, "inla_prob") ||
          identical(input$source_modele, "inla_sd")) {
        # ── Valeurs issues d'INLA (au niveau district, agrégées en moyenne) ──
        r <- rv_global$inla_results
        if (is.null(r$agg)) return(NULL)
        m <- mapping_unites()
        if (is.null(m)) return(NULL)
        ia <- r$agg
        col_v <- switch(input$source_modele,
          "inla_rr"  = "RR",
          "inla_prob" = "prob_exces",
          "sd_rr")
        if (!col_v %in% names(ia)) return(NULL)
        j <- merge(m, ia[, c("district_nom", col_v)],
                   by.x = "nom", by.y = "district_nom", all.x = TRUE)
        unites <- j |>
          dplyr::group_by(unite, nom) |>
          dplyr::summarise(
            valeur = {
              x <- suppressWarnings(as.numeric(.data[[col_v]]))
              if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
            },
            .groups = "drop")
        unites$valeur
      } else {
        v <- calculer_kpi(a, kpi)
        v
      }
    })

    # ── KPI disponibles selon les données ───────────────────────────────────
    shiny::observe(sans_erreur(function() {
      d <- df()
      shiny::req(nrow(d) > 0)
      disp <- kpis_disponibles(names(d))
      # Ne proposer que les KPI dont toutes les colonnes requises sont renseignées
      if (length(disp) > 0) {
        ok_kpi <- vapply(disp, function(kid) {
          k <- kpi_meta(kid)
          req <- k$requis %||% character(0)
          length(req) > 0 && all(vapply(req, function(cn) {
            v <- d[[cn]]
            if (is.null(v)) return(FALSE)
            if (is.character(v)) any(!is.na(v) & nzchar(trimws(v))) else any(!is.na(v))
          }, logical(1)))
        }, logical(1))
        disp <- disp[ok_kpi]
      }
      if (length(disp) == 0) {
        shinyWidgets::updatePickerInput(session, "kpi", choices = character(0),
                                        selected = character(0))
        return()
      }
      shinyWidgets::updatePickerInput(session, "kpi", choices = disp,
                                      selected = disp[1])
    }, contexte = "[MAP-DEC] KPIs"))

    # ── Construction de la carte ────────────────────────────────────────────
    sortie_carte <- shiny::reactive({
      gid0 <- pays_gadm()$gid0[match(input$geo_pays, pays_gadm()$pays)]
      niv  <- input$geo_niveau %||% "admin1"
      poly <- gadm_polygones(gid0, niv, simplifier = 0.01)
      shiny::req(poly)
      a <- agregat_unites()
      shiny::req(a)
      vals <- valeurs_courantes()
      col_id <- gadm_colonnes_niveau(niv)$id

      # valeur par unité
      if (is.null(vals)) {
        poly$valeur <- NA_real_
      } else {
        tbl <- data.frame(unite = a$unite, valeur = vals)
        correspond <- match(poly[[col_id]], tbl$unite)
        poly$valeur <- tbl$valeur[correspond]
      }
      poly
    })

    palette_courante <- shiny::reactive({
      k <- kpi_meta(input$kpi)
      pal <- k$palette %||% c("#f7f7f7", "#f4a582", "#b2182b")
      if (identical(k$direction, "higher_is_better")) rev(pal) else pal
    })

    classification_valeurs <- shiny::reactive({
      v <- sortie_carte()$valeur
      v <- v[!is.na(v)]
      shiny::req(length(v) > 1)
      style <- switch(input$classification %||% "quantile",
        "epi" = NULL, "quantile" = "quantile", "equal" = "equal",
        "jenks" = "fisher", "sd" = "sd")
      k <- kpi_meta(input$kpi)
      if (identical(input$classification, "epi") && !is.null(k$seuils)) {
        return(list(brks = k$seuils$breaks, labels = k$seuils$labels,
                    methode = "epi"))
      }
      brks <- tryCatch({
        ncl <- input$n_classes %||% 5
        ci <- classInt::classIntervals(v, n = ncl, style = style %||% "quantile")
        ci$brks
      }, error = function(e) NULL)
      if (is.null(brks)) return(NULL)
      list(brks = brks,
           labels = sprintf("%s – %s",
             formatC(head(brks, -1), format = "f", digits = 1),
             formatC(tail(brks, -1), format = "f", digits = 1)),
           methode = style %||% "quantile")
    })

    # ── Leaflet (base une fois, mises à jour via proxy) ─────────────────────
    output$carte <- leaflet::renderLeaflet({
      leaflet::leaflet() |>
        leaflet::addProviderTiles(leaflet::providers$OpenStreetMap) |>
        leaflet::setView(lng = 20, lat = 4, zoom = 3)
    })

    shiny::observe(sans_erreur(function() {
      sfz <- shiny::req(sortie_carte())
      cls <- shiny::req(classification_valeurs())
      pal <- palette_courante()

      # catégories : valeurs → classe
      vz <- sfz$valeur
      coul <- rep(NA_character_, length(vz))
      okv <- !is.na(vz)
      if (!is.null(cls$brks)) {
        grp <- cut(vz[okv], breaks = cls$brks, include.lowest = TRUE,
                   labels = FALSE)
        grp[is.na(grp)] <- length(cls$labels)
        ramp <- scales::colour_ramp(pal)
        coul[okv] <- if (identical(cls$methode, "epi")) {
          ramp((grp - 1) / pmax(length(cls$labels) - 1, 1))
        } else {
          ramp((grp - 1) / pmax(length(cls$labels) - 1, 1))
        }
      }

      leg_labels <- if (!is.null(cls)) cls$labels else NULL
      leg_couls <- if (!is.null(cls) && length(cls$labels) > 0) {
        ramp2 <- scales::colour_ramp(pal)
        ramp2(seq(0, 1, length.out = length(cls$labels)))
      } else NULL

      leaflet::leafletProxy("carte", data = sfz) |>
        leaflet::clearShapes() |>
        leaflet::clearControls() |>
        leaflet::addPolygons(
          fillColor = coul,
          fillOpacity = 0.75, weight = 0.8, color = "#4a646e",
          highlight = leaflet::highlightOptions(weight = 2.5,
                                                fillOpacity = 0.95),
          popup = popup_unite(sfz, a = agregat_unites(),
                              periode = input$periode_a,
                              lang = lang_r()),
          layerId = sfz[[gadm_colonnes_niveau(input$geo_niveau %||% "admin1")$id]]
        )

      # légende
      if (!is.null(leg_labels) && length(leg_labels) > 0) {
        html <- paste0(
          "<div style='font-size:12px;font-weight:700;margin-bottom:4px;'>",
          echapper_html(kpi_nom(input$kpi, lang_r())),
          " <span style='font-weight:400;color:#607983;'>(",
          echapper_html(kpi_meta(input$kpi)$unite), ")</span></div>",
          paste0("<div style='display:flex;align-items:center;gap:6px;margin:2px 0;'>",
                 "<span style='display:inline-block;width:14px;height:14px;background:",
                 echapper_html(leg_couls), ";border:1px solid #999;'></span>",
                 echapper_html(leg_labels), "</div>",
                 collapse = ""),
          "<div style='display:flex;align-items:center;gap:6px;margin-top:4px;'>",
          "<span style='display:inline-block;width:14px;height:14px;background:#cfcfcf;",
          "border:1px solid #999;'></span>",
          if (identical(lang_r(), "en")) "No data" else "Pas de données",
          "</div>")
        leaflet::leafletProxy("carte") |>
          leaflet::addControl(html = html, position = "bottomright",
                              className = "map-legend-decisionnel")
      }
    }, contexte = "[MAP-DEC] carte"))

    # ── Drill-down : clic sur un polygone → descendre d'un niveau ───────────
    shiny::observeEvent(input$carte_shape_click, sans_erreur(function() {
      clic <- input$carte_shape_click
      shiny::req(clic$id)
      niv <- input$geo_niveau %||% "admin1"
      suivant <- switch(niv, admin1 = "admin2", admin2 = "admin3", NULL)
      if (is.null(suivant)) return()
      gid0 <- pays_gadm()$gid0[match(input$geo_pays, pays_gadm()$pays)]
      if (!suivant %in% gadm_niveaux_pays(gid0)) {
        shiny::showNotification(
          shiny::HTML(if (identical(lang_r(), "en"))
            "This country has no finer GADM level." else
            "Ce pays n'a pas de niveau GADM plus fin."),
          type = "warning")
        return()
      }
      shinyWidgets::updatePickerInput(session, "geo_niveau", selected = suivant)
      # zoom sur l'unité cliquée
      poly <- gadm_polygones(gid0, suivant, simplifier = 0.01)
      if (!is.null(poly)) {
        bb <- sf::st_bbox(poly)
        leaflet::leafletProxy("carte") |>
          leaflet::fitBounds(bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]])
      }
    }, session, titre = "Navigation dans la carte impossible",
      contexte = "[MAP-DEC] drill-down"))

    # ── Fil d'Ariane ────────────────────────────────────────────────────────
    output$breadcrumb <- shiny::renderUI({
      pays <- input$geo_pays %||% "World"
      niv <- input$geo_niveau %||% "admin1"
      niv_lab <- switch(niv, admin1 = "Admin 1", admin2 = "Admin 2",
                        admin3 = "Admin 3", "World")
      shiny::tagList(
        shiny::tags$div(style = "font-size:12.5px;font-weight:700;",
          shiny::icon("location-dot"), " World › ", pays, " › ", niv_lab)
      )
    })

    # ── Titre de carte ──────────────────────────────────────────────────────
    output$titre_carte <- shiny::renderUI({
      kpi_nom(input$kpi, lang_r()) %||% ""
    })

    # ── Popup détaillé par unité ────────────────────────────────────────────
    popup_unite <- function(sfz, a, periode, lang) {
      # construit le HTML des popups aligné sur les lignes de sfz
      htmls <- rep("", nrow(sfz))
      if (is.null(a) || nrow(a) == 0) return(htmls)
      key <- sfz[[gadm_colonnes_niveau(input$geo_niveau %||% "admin1")$id]]
      for (i in seq_len(nrow(sfz))) {
        u <- key[i]
        ligne <- a[a$unite == u, ]
        if (nrow(ligne) == 0) {
          htmls[i] <- if (identical(lang, "en"))
            "<b>Data unavailable</b>" else "<b>Données indisponibles</b>"
          next
        }
        v <- calculer_kpi(ligne, input$kpi)
        fmt <- kpi_meta(input$kpi)$format %||% function(x) round(x, 2)
        cas_txt <- if (is.na(ligne$cas_confirmes[1])) "—" else
          scales::comma(ligne$cas_confirmes[1])
        htmls[i] <- paste0(
          "<b>", echapper_html(sfz$COUNTRY[i]), " — ",
          echapper_html(ligne$nom[1]), "</b><br>",
          echapper_html(kpi_nom(input$kpi, lang) %||% ""), " : ",
          if (is.na(v)) "<i>Données indisponibles</i>" else echapper_html(fmt(v)),
          "<br>Cas : ", cas_txt,
          "<br>Population : ",
          if (!is.na(ligne$population_totale[1]))
            scales::comma(ligne$population_totale[1]) else "—",
          if (!is.na(ligne$cas_testes[1]))
            paste0("<br>Tests : ", scales::comma(ligne$cas_testes[1])),
          if (!is.na(ligne$deces[1]))
            paste0("<br>Décès : ", scales::comma(ligne$deces[1])),
          "<br>Période : ", echapper_html(periode %||% "—"))
      }
      htmls
    }

    # ── Synthèse spatiale automatique ───────────────────────────────────────
    output$synthese <- shiny::renderUI({
      d <- df()
      if (!is.data.frame(d) || nrow(d) == 0) {
        return(shiny::p("Aucune donnée disponible pour la carte décisionnelle."))
      }
      manque <- character(0)
      if (!all(c("latitude", "longitude") %in% names(d)))
        manque <- c(manque, "coordonnées latitude/longitude")
      if (!"district_id" %in% names(d))
        manque <- c(manque, "identifiant de district (district_id)")
      if (length(manque) > 0) {
        return(shiny::div(class = "alert alert-warning",
          shiny::icon("triangle-exclamation"),
          " Carte non calculable : ", paste(manque, collapse = ", "),
          " absent(e)s des données."))
      }
      sfz <- tryCatch(sortie_carte(), shiny.silent.error = function(e) NULL)
      if (is.null(sfz)) {
        return(shiny::p("Carte non calculable : aucun polygone géographique ou aucune période exploitable."))
      }
      if (!nrow(sfz) || all(is.na(sfz$valeur))) {
        return(shiny::p("Pas de données pour cette période."))
      }
      v <- sfz$valeur[!is.na(sfz$valeur)]
      if (length(v) == 0) {
        return(shiny::p(if (identical(lang_r(), "en")) "No data for this period."
                        else "Pas de données pour cette période."))
      }
      k <- kpi_meta(input$kpi)
      fmt <- k$format %||% function(x) round(x, 2)
      sens <- if (identical(k$direction, "higher_is_better"))
        c("élevée", "faible") else c("faible", "élevée")
      shiny::tags$ul(
        shiny::tags$li(shiny::strong("Maximum : "), fmt(max(v))),
        shiny::tags$li(shiny::strong("Minimum : "), fmt(min(v))),
        shiny::tags$li(shiny::strong("Moyenne : "), fmt(mean(v))),
        shiny::tags$li(shiny::strong("Médiane : "), fmt(stats::median(v))),
        shiny::tags$li(shiny::strong("Unités affectées : "),
                       scales::comma(length(v))),
        shiny::tags$li(shiny::strong("Zones sans données : "),
                       sum(is.na(sfz$valeur))),
        .noWS = "after"
      )
    })

    # ── Comparaison temporelle A vs B ───────────────────────────────────────
    comparaison <- shiny::reactive({
      shiny::req(input$btn_compare > 0)
      m <- mapping_unites()
      shiny::req(m, nrow(m) > 0)
      d <- df()
      d2 <- merge(d, m[, c("district_id", "unite", "nom")], by = "district_id",
                  all.x = TRUE)
      d2 <- d2[!is.na(d2$unite), , drop = FALSE]
      if (!"date" %in% names(d2)) return(NULL)
      dt <- suppressWarnings(as.Date(d2$date))
      res <- input$resolution %||% "year"
      d2$periode <- ifelse(is.na(dt), NA_character_,
        if (identical(res, "year")) format(dt, "%Y") else
          format(lubridate::floor_date(dt, unit = res), "%Y-%m"))
      pa <- input$periode_a
      pb <- input$periode_b
      kpi_id <- input$kpi
      d2$.O <- .map_num(d2, "cas_confirmes")
      d2$.T <- .map_num(d2, "cas_testes")
      d2$.D <- .map_num(d2, "deces")
      d2$.P <- .map_num(d2, "population_totale")
      calc <- function(per) {
        if (is.null(per) || is.na(per)) return(NULL)
        dd <- d2[!is.na(d2$periode) & d2$periode == per, , drop = FALSE]
        if (nrow(dd) == 0) return(NULL)
        u <- dd |>
          dplyr::group_by(unite, nom) |>
          dplyr::summarise(
            cas_confirmes = .map_somme(.O),
            cas_testes = .map_somme(.T),
            deces = .map_somme(.D),
            population_totale = .map_somme(.P),
            .groups = "drop")
        calc_kpi_ret <- calculer_kpi(u, kpi_id)
        data.frame(unite = u$unite, nom = u$nom, valeur = calc_kpi_ret)
      }
      A <- calc(pa); B <- calc(pb)
      if (is.null(A) || is.null(B)) return(NULL)
      m <- merge(A, B, by = c("unite", "nom"), suffixes = c("_A", "_B"))
      m$delta <- m$valeur_B - m$valeur_A
      m$pct <- ifelse(m$valeur_A != 0 & !is.na(m$valeur_A),
                      round(100 * (m$valeur_B - m$valeur_A) / m$valeur_A, 1), NA)
      m
    })

    output$table_comparaison <- DT::renderDT({
      r <- shiny::req(comparaison())
      k <- kpi_meta(input$kpi)
      fmt <- k$format %||% function(x) round(x, 2)
      dt <- DT::datatable(r[, c("nom", "valeur_A", "valeur_B", "delta", "pct")],
        colnames = c("Unité", paste0("A (", input$periode_a, ")"),
                     paste0("B (", input$periode_b, ")"), "Écart", "%"),
        rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE))
      DT::formatRound(dt, c("valeur_A", "valeur_B", "delta"), 2)
    })

    # ── Note de disponibilité INLA (à côté du sélecteur de source) ─────────
    output$inla_dispo_note <- shiny::renderUI({
      if (requireNamespace("INLA", quietly = TRUE)) {
        shiny::div(class = "text-success small mt-1",
                   shiny::icon("check-circle"),
                   " INLA disponible : les sources « RR posterior » sont calculables.")
      } else {
        shiny::div(class = "text-danger small mt-1",
                   shiny::icon("triangle-exclamation"),
                   " INLA non installé : sources INLA indisponibles (données observées uniquement).")
      }
    })

    # ── Carte statique (PNG / PDF haute résolution) ─────────────────────────
    carte_statique_gg <- shiny::reactive({
      sfz <- shiny::req(sortie_carte())
      k <- kpi_meta(input$kpi)
      fmt <- k$format %||% function(x) round(x, 2)
      cls <- classification_valeurs()
      # couleur par unité à partir de la classification
      v <- sfz$valeur
      col <- rep("#cfcfcf", length(v))
      if (!is.null(cls$brks)) {
        grp <- cut(v, breaks = cls$brks, include.lowest = TRUE, labels = FALSE)
        ramp <- scales::colour_ramp(palette_courante())
        okv <- !is.na(v)
        coul <- ramp((grp[okv] - 1) / pmax(length(cls$labels) - 1, 1))
        col[okv] <- coul
      }
      sfz$classe <- if (is.null(cls$labels)) {
        factor(rep("No data", length(v)), levels = "No data")
      } else {
        grp_lbl <- cut(v, breaks = cls$brks, include.lowest = TRUE,
                       labels = FALSE)
        factor(ifelse(is.na(grp_lbl), "No data",
                      cls$labels[pmin(grp_lbl, length(cls$labels))]),
               levels = c(cls$labels, "No data"))
      }
      ggplot2::ggplot(sfz) +
        ggplot2::geom_sf(ggplot2::aes(fill = .data[["classe"]]),
                         color = "#4a646e", linewidth = 0.2) +
        ggplot2::geom_sf(data = sfz[is.na(sfz$valeur), ],
                         fill = "#cfcfcf", color = "#4a646e", linewidth = 0.2) +
        ggplot2::scale_fill_manual(values = stats::setNames(
          if (!is.null(cls$labels)) c(ramp2_labels(cls), "#cfcfcf"),
          c(cls$labels %||% character(0), "No data")),
          name = kpi_nom(input$kpi, lang_r()),
          breaks = c(cls$labels %||% character(0), "No data"),
          labels = c(cls$labels %||% character(0), "No data"),
          na.translate = FALSE, drop = FALSE) +
        ggplot2::labs(
          title = paste(kpi_nom(input$kpi, lang_r()),
                        "—", input$geo_pays, "—", input$periode_a),
          fill = NULL,
          caption = paste("Malaria AI Decision System — données:",
                          input$periode_a, "| niveau:", input$geo_niveau)
        ) +
        ggplot2::theme_minimal(base_size = 12) +
        ggplot2::theme(
          plot.title = ggplot2::element_text(face = "bold"),
          legend.position = "bottom",
          panel.grid = ggplot2::element_line(color = "#e8eff1")
        )
    })

    ramp2_labels <- function(cls) {
      pal <- palette_courante()
      n <- length(cls$labels)
      scales::colour_ramp(pal)(seq(0, 1, length.out = n))
    }

    output$dl_png <- shiny::downloadHandler(
      filename = function() sprintf("carte_%s_%s.png",
        input$kpi, format(Sys.Date(), "%Y%m%d")),
      content = function(file) {
        ggplot2::ggsave(file, plot = carte_statique_gg(),
                        width = 11, height = 8, dpi = 300)
      })

    output$dl_pdf <- shiny::downloadHandler(
      filename = function() sprintf("carte_%s_%s.pdf",
        input$kpi, format(Sys.Date(), "%Y%m%d")),
      content = function(file) {
        ggplot2::ggsave(file, plot = carte_statique_gg(),
                        width = 11, height = 8, device = cairo_pdf)
      })

    # ── Exports ─────────────────────────────────────────────────────────────
    output$dl_csv <- shiny::downloadHandler(
      filename = function() sprintf("decisionnel_%s_%s.csv",
        input$kpi, format(Sys.Date(), "%Y%m%d")),
      content = function(file) {
        a <- agregat_unites()
        a$kpi <- valeurs_courantes()
        write.csv(a, file, row.names = FALSE)
      })

    output$dl_geojson <- shiny::downloadHandler(
      filename = function() sprintf("carte_decisionnel_%s.geojson",
                                    format(Sys.Date(), "%Y%m%d")),
      content = function(file) {
        sfz <- shiny::req(sortie_carte())
        sfz$periode <- input$periode_a
        sfz$kpi_nom <- kpi_nom(input$kpi, lang_r())
        sf::st_write(sfz, file, driver = "GeoJSON", quiet = TRUE)
      })
  })
}
