# =============================================================================
# R/mod_alertes.R
# Module Alertes & Surveillance — les niveaux/statuts sont normalisés
# (accents, casse, synonymes DB) avant filtrage : les valeurs UI
# (modere/eleve/critique, nouveau/encours/clos) correspondent aux données.
# Malaria AI Decision System — DSAMID Data Science & Analysis
# =============================================================================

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
#' @param df Reactive — tibble de cas (coordonnées des districts)
#' @export
mod_alertes_server <- function(id, alertes, df) {
  shiny::moduleServer(id, function(input, output, session) {

    # ── Normalisation des niveaux/statuts (accents, casse, synonymes) ───────
    sans_accents <- function(x) {
      v <- tolower(trimws(as.character(x %||% "")))
      iconv(v, from = "UTF-8", to = "ASCII//TRANSLIT")
    }
    normaliser_niveau <- function(x) {
      v <- sans_accents(x)
      dplyr::case_when(
        v %in% c("modere", "moderate", "moyen") ~ "modere",
        v %in% c("eleve", "high", "haut", "important") ~ "eleve",
        v %in% c("critique", "critical") ~ "critique",
        TRUE ~ v)
    }
    normaliser_statut <- function(x) {
      v <- sans_accents(x)
      dplyr::case_when(
        v %in% c("nouveau", "new", "non_lu") ~ "nouveau",
        v %in% c("encours", "en_cours", "active", "actif") ~ "encours",
        v %in% c("clos", "close", "ferme", "resolue", "ignoree") ~ "clos",
        TRUE ~ v)
    }
    label_niveau <- function(x) dplyr::case_when(
      is.na(x) | !nzchar(as.character(x)) ~ "Non renseigné",
      x == "modere" ~ "Modéré", x == "eleve" ~ "Élevé",
      x == "critique" ~ "Critique", TRUE ~ as.character(x))
    label_statut <- function(x) dplyr::case_when(
      is.na(x) | !nzchar(as.character(x)) ~ "Non renseigné",
      x == "nouveau" ~ "Nouveau", x == "encours" ~ "En cours",
      x == "clos" ~ "Clos", TRUE ~ as.character(x))

    # Alertes filtrées (filtres tolérants : picker pas encore livré = "all")
    alertes_filtrees <- shiny::reactive({
      al <- tryCatch(alertes(), error = function(e) NULL)
      if (is.null(al) || nrow(al) == 0) return(tibble::tibble())
      al$niveau_norm <- if ("niveau" %in% names(al))
        normaliser_niveau(al$niveau) else NA_character_
      al$statut_norm <- if ("statut" %in% names(al))
        normaliser_statut(al$statut) else NA_character_
      f_niv <- input$filtre_niveau %||% "all"
      f_stat <- input$filtre_statut %||% "all"
      if (!identical(f_niv, "all"))
        al <- al[!is.na(al$niveau_norm) & al$niveau_norm == f_niv, , drop = FALSE]
      if (!identical(f_stat, "all"))
        al <- al[!is.na(al$statut_norm) & al$statut_norm == f_stat, , drop = FALSE]
      al
    })

    # Tableau des alertes
    output$table_alertes <- DT::renderDT({
      al <- alertes_filtrees()
      if (nrow(al) == 0) {
        return(DT::datatable(
          data.frame(Message = "Aucune alerte pour ces filtres"),
          options = list(dom = "t", paging = FALSE), rownames = FALSE))
      }
      cols_presents <- intersect(
        c("date_detection", "district_nom", "tpr", "cas_semaine", "deces"),
        names(al))
      out <- al[, c(cols_presents, "niveau_norm", "statut_norm"), drop = FALSE]
      noms_fr <- c(date_detection = "Date", district_nom = "District",
                   tpr = "TPR", cas_semaine = "Cas/7j", deces = "Décès",
                   niveau_norm = "Niveau", statut_norm = "Statut")
      names(out) <- noms_fr[names(out)]
      out$Niveau <- label_niveau(out$Niveau)
      out$Statut <- label_statut(out$Statut)
      if ("TPR" %in% names(out)) {
        # TPR stocké en proportion (0-1) ou déjà en % selon la source
        out$TPR <- ifelse(
          is.na(out$TPR), "N/D",
          as.character(round(ifelse(abs(out$TPR) <= 1,
                                    out$TPR * 100, out$TPR), 1)))
      }
      if ("Date" %in% names(out)) {
        dd <- as.Date(out$Date)
        out$Date <- ifelse(is.na(dd), "N/D", format(dd, "%d/%m/%Y"))
      }
      DT::datatable(out, options = list(pageLength = 10),
                    selection = "single", rownames = FALSE) |>
        DT::formatStyle(
          "Niveau",
          backgroundColor = DT::styleEqual(
            c("Modéré", "Élevé", "Critique"),
            c("#f1c40f", "#e67e22", "#c0392b")),
          color = DT::styleEqual(
            c("Modéré", "Élevé", "Critique"),
            c("#212529", "white", "white")))
    })

    # Sélection d'une ligne -> zoom de la carte sur le district
    shiny::observeEvent(input$table_alertes_rows_selected,
      sans_erreur(function() {
        idx <- input$table_alertes_rows_selected
        al <- alertes_filtrees()
        shiny::req(length(idx) == 1, idx >= 1, idx <= nrow(al),
                   "district_id" %in% names(al))
        dist_id <- al$district_id[idx]
        d <- df()
        shiny::req(all(c("district_id", "latitude", "longitude") %in% names(d)))
        pt <- d[d$district_id == dist_id, ]
        shiny::req(nrow(pt) > 0, is.finite(pt$latitude[1]),
                   is.finite(pt$longitude[1]))
        leaflet::leafletProxy("carte_alertes") |>
          leaflet::flyTo(lng = pt$longitude[1], lat = pt$latitude[1], zoom = 10)
      }, session, titre = "Zoom carte impossible",
        contexte = "[ALERTES] sélection tableau"))

    # Graphique de répartition (sur les alertes filtrées, couleurs alignées)
    output$plot_repartition <- plotly::renderPlotly({
      al <- alertes_filtrees()
      if (is.null(al) || nrow(al) == 0 || !"niveau_norm" %in% names(al)) {
        return(plotly::plot_ly() |>
          plotly::add_annotations(text = "Aucune donnée", showarrow = FALSE))
      }
      ordre <- c("modere", "eleve", "critique")
      pal_map <- c(modere = "#f1c40f", eleve = "#e67e22", critique = "#c0392b")
      df_rep <- al[al$niveau_norm %in% ordre, ]
      if (nrow(df_rep) == 0) {
        return(plotly::plot_ly() |>
          plotly::add_annotations(text = "Aucun niveau reconnu",
                                  showarrow = FALSE))
      }
      df_rep <- tidyr::tibble(
        niveau_norm = factor(df_rep$niveau_norm, levels = ordre)) |>
        dplyr::count(niveau_norm) |>
        dplyr::mutate(label = label_niveau(as.character(niveau_norm)))
      plotly::plot_ly(
        df_rep,
        labels = ~label,
        values = ~n,
        type = "pie",
        marker = list(colors = unname(pal_map[as.character(df_rep$niveau_norm)]))
      )
    })

    # Carte des alertes
    output$carte_alertes <- leaflet::renderLeaflet({
      al <- alertes_filtrees()
      shiny::validate(shiny::need(!is.null(al) && nrow(al) > 0,
        "Aucune alerte pour ces filtres."))
      d <- tryCatch(df(), error = function(e) NULL)
      shiny::validate(shiny::need(
        !is.null(d) && nrow(d) > 0 &&
          all(c("district_id", "latitude", "longitude") %in% names(d)) &&
          "district_id" %in% names(al),
        "Coordonnées des districts indisponibles dans les données importées — carte inapplicable."))

      coords <- d |>
        dplyr::group_by(district_id) |>
        dplyr::summarise(
          lat = dplyr::first(latitude),
          lng = dplyr::first(longitude),
          .groups = "drop")

      al_geo <- al |>
        dplyr::left_join(coords, by = "district_id") |>
        dplyr::filter(!is.na(lat), !is.na(lng)) |>
        dplyr::mutate(
          district_nom = dplyr::coalesce(as.character(district_nom),
                                         "District inconnu"),
          niveau_label = label_niveau(niveau_norm))
      shiny::validate(shiny::need(nrow(al_geo) > 0,
        "Aucune alerte géolocalisable (coordonnées manquantes)."))

      pal_al <- leaflet::colorFactor(
        palette = c("#f1c40f", "#e67e22", "#c0392b"),
        domain = c("modere", "eleve", "critique"))

      leaflet::leaflet(al_geo) |>
        leaflet::addProviderTiles(leaflet::providers$CartoDB.Positron) |>
        leaflet::addCircleMarkers(
          lng = ~lng, lat = ~lat, radius = 10,
          color = ~pal_al(niveau_norm),
          fillColor = ~pal_al(niveau_norm),
          fillOpacity = 0.8,
          popup = ~glue::glue(
            "<b>{echapper_html(district_nom)}</b><br>Niveau: {echapper_html(niveau_label)}"))
    })
  })
}
