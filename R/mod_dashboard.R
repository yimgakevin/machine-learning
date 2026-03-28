# =============================================================================
# R/mod_dashboard.R
# Module Dashboard Principal — bs4Dash
# Malaria AI Decision System
# =============================================================================
# Contenu :
#   - KPIs dynamiques (incidence, TPR, mortalité, prévalence)
#   - Carte leaflet interactive choroplèthe
#   - Carte statique ggplot (export PDF)
#   - Séries temporelles plotly
#   - Panneau alertes temps réel
#   - Storytelling automatique (narration épidémiologique)
# =============================================================================


# =============================================================================
# UI
# =============================================================================

#' UI du module Dashboard
#' @param id Namespace Shiny
#' @export
mod_dashboard_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(

    # ── Ligne 1 : KPIs ────────────────────────────────────────────────────
    shiny::fluidRow(

      bs4Dash::bs4ValueBoxOutput(ns("kpi_incidence"),    width = 3),
      bs4Dash::bs4ValueBoxOutput(ns("kpi_tpr"),          width = 3),
      bs4Dash::bs4ValueBoxOutput(ns("kpi_mortalite"),    width = 3),
      bs4Dash::bs4ValueBoxOutput(ns("kpi_cas_actifs"),   width = 3)
    ),

    # ── Ligne 2 : KPIs secondaires ────────────────────────────────────────
    shiny::fluidRow(

      bs4Dash::bs4ValueBoxOutput(ns("kpi_guerison"),     width = 3),
      bs4Dash::bs4ValueBoxOutput(ns("kpi_hospitalises"), width = 3),
      bs4Dash::bs4ValueBoxOutput(ns("kpi_districts_alerte"), width = 3),
      bs4Dash::bs4ValueBoxOutput(ns("kpi_couverture"),   width = 3)
    ),

    # ── Ligne 3 : Narration automatique ──────────────────────────────────
    shiny::fluidRow(
      shiny::column(12,
        bs4Dash::bs4Card(
          id          = ns("card_narration"),
          title       = shiny::tagList(
            shiny::icon("pen"), " Analyse automatique de la situation"
          ),
          status      = "primary",
          solidHeader = FALSE,
          width       = 12,
          collapsible = TRUE,
          shiny::uiOutput(ns("narration_epidemio"))
        )
      )
    ),

    # ── Ligne 4 : Carte leaflet + Alertes ────────────────────────────────
    shiny::fluidRow(

      # Carte interactive (principal)
      shiny::column(8,
        bs4Dash::bs4Card(
          id          = ns("card_carte"),
          title       = shiny::tagList(
            shiny::icon("map"), " Carte épidémiologique interactive"
          ),
          status      = "danger",
          solidHeader = TRUE,
          width       = 12,
          height      = "520px",
          collapsible = TRUE,

          # Sélecteur de variable à cartographier
          shiny::div(
            class = "d-flex justify-content-between align-items-center mb-2",
            shinyWidgets::radioGroupButtons(
              inputId   = ns("carte_variable"),
              label     = NULL,
              choices   = c(
                "TPR (%)"         = "tpr",
                "Incidence/1000"  = "incidence_pour_1000",
                "Cas confirmés"   = "cas_confirmes",
                "Décès"           = "deces"
              ),
              selected  = "tpr",
              size      = "sm",
              status    = "outline-danger"
            ),
            shinyWidgets::materialSwitch(
              inputId = ns("carte_clusters"),
              label   = "Clusters",
              value   = FALSE,
              status  = "danger",
              inline  = TRUE
            )
          ),

          leaflet::leafletOutput(ns("carte_leaflet"), height = "430px")
        )
      ),

      # Panneau alertes temps réel
      shiny::column(4,
        bs4Dash::bs4Card(
          id          = ns("card_alertes"),
          title       = shiny::tagList(
            shiny::icon("exclamation-triangle"), " Alertes actives"
          ),
          status      = "warning",
          solidHeader = TRUE,
          width       = 12,
          height      = "520px",
          collapsible = TRUE,

          shiny::div(
            style = "overflow-y: auto; max-height: 440px;",
            shiny::uiOutput(ns("alertes_panel"))
          )
        )
      )
    ),

    # ── Ligne 5 : Séries temporelles plotly ──────────────────────────────
    shiny::fluidRow(
      shiny::column(12,
        bs4Dash::bs4Card(
          id          = ns("card_serie_temp"),
          title       = shiny::tagList(
            shiny::icon("chart-area"), " Évolution temporelle — Cas & TPR"
          ),
          status      = "info",
          solidHeader = TRUE,
          width       = 12,
          collapsible = TRUE,

          shiny::div(
            class = "d-flex justify-content-between align-items-center mb-2",
            shinyWidgets::checkboxGroupButtons(
              inputId   = ns("serie_variables"),
              label     = NULL,
              choices   = c(
                "Cas confirmés"   = "cas_confirmes",
                "Cas testés"      = "cas_testes",
                "Décès"           = "deces",
                "TPR"             = "tpr",
                "Guérisons"       = "guerisons"
              ),
              selected  = c("cas_confirmes", "tpr"),
              status    = "outline-info",
              size      = "sm"
            ),
            shinyWidgets::downloadBttn(
              outputId = ns("dl_serie"),
              label    = "Export",
              style    = "minimal",
              size     = "sm",
              color    = "primary"
            )
          ),

          plotly::plotlyOutput(ns("plot_serie_temporelle"), height = "380px")
        )
      )
    ),

    # ── Ligne 6 : Carte statique ggplot + Distribution TPR ────────────────
    shiny::fluidRow(

      shiny::column(6,
        bs4Dash::bs4Card(
          id          = ns("card_carte_statique"),
          title       = shiny::tagList(
            shiny::icon("map"), " Carte statique (export PDF)"
          ),
          status      = "success",
          solidHeader = TRUE,
          width       = 12,
          collapsible = TRUE,

          shiny::div(
            class = "d-flex justify-content-between align-items-center mb-2",
            shinyWidgets::pickerInput(
              inputId  = ns("carte_stat_variable"),
              label    = NULL,
              choices  = c(
                "TPR moyen (%)"      = "tpr",
                "Incidence / 1000"   = "incidence_pour_1000",
                "Total cas"          = "cas_confirmes",
                "Total décès"        = "deces"
              ),
              selected = "tpr",
              width    = "180px"
            ),
            shiny::downloadButton(
              ns("dl_carte_statique"),
              label = "PDF / PNG",
              class = "btn-sm btn-outline-success"
            )
          ),

          shiny::plotOutput(ns("plot_carte_statique"), height = "340px")
        )
      ),

      shiny::column(6,
        bs4Dash::bs4Card(
          id          = ns("card_distrib_tpr"),
          title       = shiny::tagList(
            shiny::icon("chart-bar"), " Distribution TPR par district"
          ),
          status      = "success",
          solidHeader = TRUE,
          width       = 12,
          collapsible = TRUE,

          plotly::plotlyOutput(ns("plot_distrib_tpr"), height = "380px")
        )
      )
    ),

    # ── Ligne 7 : Tableau récapitulatif ──────────────────────────────────
    shiny::fluidRow(
      shiny::column(12,
        bs4Dash::bs4Card(
          id          = ns("card_tableau"),
          title       = shiny::tagList(
            shiny::icon("table"), " Tableau de bord — résumé par district"
          ),
          status      = "secondary",
          solidHeader = FALSE,
          width       = 12,
          collapsible = TRUE,
          collapsed   = FALSE,

          DT::DTOutput(ns("tableau_resume"))
        )
      )
    )
  )
}


# =============================================================================
# SERVER
# =============================================================================

#' Serveur du module Dashboard
#' @param id Namespace Shiny
#' @param df Reactive — tibble de cas filtré
#' @param alertes Reactive — tibble des alertes actives
#' @param rv_global ReactiveValues global
#' @export
mod_dashboard_server <- function(id, df, alertes, rv_global) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── KPIs ────────────────────────────────────────────────────────────

    kpis <- shiny::reactive({
      d <- df()
      if (is.null(d) || nrow(d) == 0) return(kpis_vides())

      d |>
        dplyr::summarise(
          total_cas          = sum(cas_confirmes,    na.rm = TRUE),
          total_testes       = sum(cas_testes,       na.rm = TRUE),
          total_deces        = sum(deces,            na.rm = TRUE),
          total_guerisons    = sum(guerisons,        na.rm = TRUE),
          total_hospitalises = sum(cas_hospitalises, na.rm = TRUE),
          tpr_moyen          = mean(tpr,             na.rm = TRUE),
          pop_couverte       = sum(population_totale, na.rm = TRUE) |>
                               dplyr::first(),
          n_districts        = dplyr::n_distinct(district_id),
          incidence_moy      = mean(incidence_pour_1000, na.rm = TRUE)
        )
    })

    output$kpi_incidence <- bs4Dash::renderbs4ValueBox({
      k <- kpis()
      bs4Dash::bs4ValueBox(
        value    = shiny::tagList(
          round(k$incidence_moy, 1),
          shiny::tags$small("/1000 hab", style = "font-size:13px")
        ),
        subtitle = "Incidence moyenne",
        icon     = shiny::icon("users"),
        color    = "primary",
        gradient = TRUE,
        footer   = shiny::tagList(
          shiny::icon("map-marker-alt"),
          glue::glue(" {k$n_districts} districts couverts")
        )
      )
    })

    output$kpi_tpr <- bs4Dash::renderbs4ValueBox({
      k   <- kpis()
      tpr <- round(k$tpr_moyen * 100, 1)
      bs4Dash::bs4ValueBox(
        value    = shiny::tagList(
          tpr, shiny::tags$small("%", style = "font-size:13px")
        ),
        subtitle = "Taux de positivité (TPR)",
        icon     = shiny::icon("vial"),
        color    = dplyr::case_when(
          tpr > 30 ~ "danger",
          tpr > 15 ~ "warning",
          TRUE     ~ "success"
        ),
        gradient = TRUE,
        footer   = shiny::tagList(
          shiny::icon("info-circle"),
          " Seuil OMS : 5%"
        )
      )
    })

    output$kpi_mortalite <- bs4Dash::renderbs4ValueBox({
      k  <- kpis()
      cfr <- if (k$total_cas > 0)
               round(k$total_deces / k$total_cas * 100, 2)
             else 0
      bs4Dash::bs4ValueBox(
        value    = shiny::tagList(
          cfr, shiny::tags$small("%", style = "font-size:13px")
        ),
        subtitle = "Létalité (CFR)",
        icon     = shiny::icon("skull-crossbones"),
        color    = if (cfr > 1) "danger" else "warning",
        gradient = TRUE,
        footer   = shiny::tagList(
          shiny::icon("procedures"),
          glue::glue(" {scales::comma(k$total_deces)} décès totaux")
        )
      )
    })

    output$kpi_cas_actifs <- bs4Dash::renderbs4ValueBox({
      k <- kpis()
      bs4Dash::bs4ValueBox(
        value    = scales::comma(k$total_cas),
        subtitle = "Cas confirmés",
        icon     = shiny::icon("disease"),
        color    = "danger",
        gradient = TRUE,
        footer   = shiny::tagList(
          shiny::icon("flask"),
          glue::glue(" {scales::comma(k$total_testes)} tests réalisés")
        )
      )
    })

    output$kpi_guerison <- bs4Dash::renderbs4ValueBox({
      k    <- kpis()
      taux <- if (k$total_cas > 0)
                round(k$total_guerisons / k$total_cas * 100, 1)
              else 0
      bs4Dash::bs4ValueBox(
        value    = shiny::tagList(
          taux, shiny::tags$small("%", style = "font-size:13px")
        ),
        subtitle = "Taux de guérison",
        icon     = shiny::icon("heartbeat"),
        color    = "success",
        gradient = TRUE,
        footer   = shiny::tagList(
          shiny::icon("check"),
          glue::glue(" {scales::comma(k$total_guerisons)} guérisons")
        )
      )
    })

    output$kpi_hospitalises <- bs4Dash::renderbs4ValueBox({
      k <- kpis()
      bs4Dash::bs4ValueBox(
        value    = scales::comma(k$total_hospitalises),
        subtitle = "Hospitalisations",
        icon     = shiny::icon("hospital"),
        color    = "warning",
        gradient = TRUE,
        footer   = shiny::tagList(
          shiny::icon("bed"),
          " Cas hospitalisés totaux"
        )
      )
    })

    output$kpi_districts_alerte <- bs4Dash::renderbs4ValueBox({
      n <- if (!is.null(alertes()) && nrow(alertes()) > 0) nrow(alertes()) else 0
      bs4Dash::bs4ValueBox(
        value    = n,
        subtitle = "Districts en alerte",
        icon     = shiny::icon("exclamation-triangle"),
        color    = if (n > 5) "danger" else if (n > 0) "warning" else "success",
        gradient = TRUE,
        footer   = shiny::tagList(
          shiny::icon("bell"),
          if (n > 0) glue::glue(" {n} zones nécessitent une intervention")
          else       " Aucune alerte active"
        )
      )
    })

    output$kpi_couverture <- bs4Dash::renderbs4ValueBox({
      k   <- kpis()
      pop <- k$pop_couverte %||% 0
      bs4Dash::bs4ValueBox(
        value    = if (pop > 0) scales::comma(pop, scale = 1e-6,
                                               suffix = "M", accuracy = 0.1)
                   else "N/A",
        subtitle = "Population couverte",
        icon     = shiny::icon("globe-africa"),
        color    = "info",
        gradient = TRUE,
        footer   = shiny::tagList(
          shiny::icon("map"),
          glue::glue(" {k$n_districts} districts")
        )
      )
    })

    # ── NARRATION AUTOMATIQUE ───────────────────────────────────────────

    output$narration_epidemio <- shiny::renderUI({
      d <- df()
      k <- kpis()
      if (is.null(d) || nrow(d) == 0) {
        return(shiny::p("Aucune donnée disponible pour la période sélectionnée.",
                        class = "text-muted"))
      }

      tpr_pct   <- round(k$tpr_moyen * 100, 1)
      situation <- dplyr::case_when(
        tpr_pct > 30 ~ list(
          niveau  = "critique",
          classe  = "callout callout-danger",
          icone   = "exclamation-circle",
          message = glue::glue(
            "SITUATION CRITIQUE : Le taux de positivité moyen atteint {tpr_pct}%, ",
            "soit {round(tpr_pct/5, 1)}× le seuil OMS de 5%. Une réponse d'urgence ",
            "est recommandée pour les {nrow(alertes())} districts en alerte."
          )
        ),
        tpr_pct > 15 ~ list(
          niveau  = "élevé",
          classe  = "callout callout-warning",
          icone   = "exclamation-triangle",
          message = glue::glue(
            "NIVEAU ÉLEVÉ : Le TPR moyen de {tpr_pct}% dépasse le seuil OMS. ",
            "{scales::comma(k$total_cas)} cas confirmés pour {scales::comma(k$total_testes)} tests. ",
            "Renforcement de la surveillance recommandé."
          )
        ),
        TRUE ~ list(
          niveau  = "contrôlé",
          classe  = "callout callout-success",
          icone   = "check-circle",
          message = glue::glue(
            "SITUATION SOUS CONTRÔLE : TPR moyen de {tpr_pct}%. ",
            "{scales::comma(k$total_cas)} cas confirmés, {scales::comma(k$total_deces)} décès. ",
            "Maintien des mesures préventives recommandé."
          )
        )
      )

      # Tendance récente (7 derniers jours vs 7 jours précédents)
      tendance <- calculer_tendance_recente(d)

      shiny::div(
        shiny::div(
          class = situation$classe,
          shiny::tagList(
            shiny::icon(situation$icone), " ",
            shiny::strong(situation$message)
          )
        ),
        shiny::br(),
        shiny::div(
          class = "row",
          shiny::div(class = "col-md-4",
            shiny::p(
              shiny::strong("Tendance (7j) : "),
              shiny::span(
                tendance$label,
                style = paste0("color:", tendance$couleur, "; font-weight:500;")
              )
            )
          ),
          shiny::div(class = "col-md-4",
            shiny::p(
              shiny::strong("Période analysée : "),
              glue::glue("{rv_global$date_debut} → {rv_global$date_fin}")
            )
          ),
          shiny::div(class = "col-md-4",
            shiny::p(
              shiny::strong("Dernière mise à jour : "),
              format(rv_global$last_refresh %||% Sys.time(), "%d/%m/%Y %H:%M")
            )
          )
        )
      )
    })

    # ── CARTE LEAFLET ──────────────────────────────────────────────────

    df_carte <- shiny::reactive({
      d <- df()
      shiny::req(nrow(d) > 0)
      variable <- input$carte_variable %||% "tpr"

      d |>
        dplyr::group_by(district_id, district_nom, latitude, longitude) |>
        dplyr::summarise(
          tpr               = mean(tpr, na.rm = TRUE),
          incidence_pour_1000 = mean(incidence_pour_1000, na.rm = TRUE),
          cas_confirmes     = sum(cas_confirmes, na.rm = TRUE),
          deces             = sum(deces,         na.rm = TRUE),
          population_totale = dplyr::first(population_totale),
          .groups           = "drop"
        ) |>
        dplyr::filter(!is.na(latitude), !is.na(longitude))
    })

    output$carte_leaflet <- leaflet::renderLeaflet({
      d <- df_carte()
      variable <- input$carte_variable %||% "tpr"

      if (nrow(d) == 0) {
        return(
          leaflet::leaflet() |>
            leaflet::addTiles() |>
            leaflet::addControl(
              shiny::tags$div(
                style = "background:white; padding:10px; border-radius:5px;",
                "Aucune donnée géographique disponible"
              ),
              position = "topright"
            )
        )
      }

      # Palette de couleurs selon la variable
      valeurs <- d[[variable]]
      valeurs_valides <- valeurs[!is.na(valeurs)]

      pal_fun <- if (variable == "tpr") {
        leaflet::colorNumeric(
          palette = c("#1C9950", "#D37C00", "#e74c3c"),
          domain  = c(0, 1),
          na.color = "#cccccc"
        )
      } else {
        leaflet::colorQuantile(
          palette = "YlOrRd",
          domain  = valeurs_valides,
          n       = 5,
          na.color = "#cccccc"
        )
      }

      label_variable <- switch(variable,
        "tpr"               = "TPR",
        "incidence_pour_1000" = "Incidence/1000",
        "cas_confirmes"     = "Cas confirmés",
        "deces"             = "Décès"
      )

      # Popup HTML riche
      popup_html <- glue::glue_data(d, "
        <div style='font-family:sans-serif; font-size:13px; min-width:180px;'>
          <strong style='font-size:14px; color:#2c3e50;'>{district_nom}</strong><hr/>
          <table style='width:100%;'>
            <tr><td><b>TPR</b></td><td align='right'>
              <span style='color:{ifelse(tpr>0.15,'#e74c3c','#1C9950');}'>
                {round(tpr*100,1)}%
              </span>
            </td></tr>
            <tr><td><b>Cas confirmés</b></td>
                <td align='right'>{scales::comma(cas_confirmes)}</td></tr>
            <tr><td><b>Décès</b></td>
                <td align='right'>{scales::comma(deces)}</td></tr>
            <tr><td><b>Population</b></td>
                <td align='right'>{scales::comma(population_totale %||% 0)}</td></tr>
            <tr><td><b>Incidence/1000</b></td>
                <td align='right'>{round(incidence_pour_1000 %||% 0, 2)}</td></tr>
          </table>
        </div>
      ")

      m <- leaflet::leaflet(d) |>
        leaflet::addProviderTiles(
          leaflet::providers$CartoDB.Positron,
          options = leaflet::tileOptions(minZoom = 4, maxZoom = 15)
        ) |>
        leaflet::addCircleMarkers(
          lng         = ~longitude,
          lat         = ~latitude,
          radius      = ~scales::rescale(
            valeurs %||% 0, to = c(6, 22),
            from = range(valeurs_valides, na.rm = TRUE)
          ),
          color       = ~pal_fun(d[[variable]]),
          fillColor   = ~pal_fun(d[[variable]]),
          fillOpacity = 0.8,
          weight      = 1.5,
          opacity     = 1,
          popup       = popup_html,
          label       = ~district_nom,
          labelOptions = leaflet::labelOptions(
            style = list("font-size" = "12px")
          )
        ) |>
        leaflet::addLegend(
          position = "bottomright",
          pal      = pal_fun,
          values   = valeurs_valides,
          title    = label_variable,
          labFormat = if (variable == "tpr")
            leaflet::labelFormat(suffix = "%", transform = function(x) round(x * 100, 1))
          else
            leaflet::labelFormat()
        ) |>
        leaflet::addScaleBar(position = "bottomleft") |>
        leaflet::addMeasure(
          position            = "topleft",
          primaryLengthUnit   = "kilometers",
          primaryAreaUnit     = "sqkilometers"
        )

      # Clusters si activé
      if (isTRUE(input$carte_clusters)) {
        m <- m |>
          leaflet.extras::addHeatmap(
            lng       = ~longitude,
            lat       = ~latitude,
            intensity = ~d[[variable]],
            blur      = 20,
            radius    = 15
          )
      }

      m |> leaflet::fitBounds(
        lng1 = min(d$longitude, na.rm = TRUE) - 0.5,
        lat1 = min(d$latitude,  na.rm = TRUE) - 0.5,
        lng2 = max(d$longitude, na.rm = TRUE) + 0.5,
        lat2 = max(d$latitude,  na.rm = TRUE) + 0.5
      )
    })

    # ── CARTE STATIQUE ggplot ──────────────────────────────────────────

    plot_carte_statique_obj <- shiny::reactive({
      d   <- df_carte()
      var <- input$carte_stat_variable %||% "tpr"
      shiny::req(nrow(d) > 0)

      label_var <- switch(var,
        "tpr"               = "TPR moyen",
        "incidence_pour_1000" = "Incidence / 1000 hab.",
        "cas_confirmes"     = "Cas confirmés",
        "deces"             = "Décès"
      )

      # Construire la carte ggplot avec sf si shapefile dispo
      # Sinon : carte à points (toujours fonctionnelle)
      ggplot2::ggplot(d, ggplot2::aes(
        x    = longitude,
        y    = latitude,
        fill = .data[[var]],
        size = .data[[var]]
      )) +
        ggplot2::geom_point(shape = 21, alpha = 0.8, color = "white", stroke = 0.5) +
        ggplot2::scale_fill_gradientn(
          colours = c("#2ecc71", "#D37C00", "#c0392b"),
          name    = label_var,
          labels  = if (var == "tpr")
            scales::percent_format(accuracy = 0.1)
          else
            scales::comma
        ) +
        ggplot2::scale_size_continuous(range = c(3, 14), guide = "none") +
        ggplot2::coord_quickmap() +
        ggplot2::labs(
          title    = glue::glue("Distribution du {label_var} par district"),
          subtitle = glue::glue(
            "Période : {rv_global$date_debut} → {rv_global$date_fin}"
          ),
          caption  = "Source : Malaria AI Decision System",
          x = "Longitude", y = "Latitude"
        ) +
        ggplot2::theme_minimal(base_size = 12) +
        ggplot2::theme(
          plot.title      = ggplot2::element_text(
            face  = "bold", size  = 13, color = "#2c3e50"
          ),
          plot.subtitle   = ggplot2::element_text(
            size  = 10, color = "#7f8c8d"
          ),
          legend.position = "right",
          panel.grid.minor = ggplot2::element_blank()
        )
    })

    output$plot_carte_statique <- shiny::renderPlot({
      plot_carte_statique_obj()
    }, res = 96)

    output$dl_carte_statique <- shiny::downloadHandler(
      filename = function() {
        glue::glue("carte_malaria_{Sys.Date()}.pdf")
      },
      content = function(file) {
        ggplot2::ggsave(
          file,
          plot   = plot_carte_statique_obj(),
          device = "pdf",
          width  = 12, height = 8
        )
      }
    )

    # ── SÉRIES TEMPORELLES plotly ──────────────────────────────────────

    output$plot_serie_temporelle <- plotly::renderPlotly({
      d       <- df()
      vars    <- input$serie_variables %||% c("cas_confirmes", "tpr")
      shiny::req(nrow(d) > 0, length(vars) > 0)

      # Agrégation selon granularité
      gran <- rv_global$granularite %||% "month"

      df_agg <- d |>
        dplyr::mutate(
          periode = dplyr::case_when(
            gran == "day"   ~ as.character(date),
            gran == "week"  ~ as.character(lubridate::floor_date(date, "week")),
            gran == "month" ~ format(date, "%Y-%m"),
            gran == "year"  ~ format(date, "%Y"),
            TRUE            ~ format(date, "%Y-%m")
          )
        ) |>
        dplyr::group_by(periode) |>
        dplyr::summarise(
          cas_confirmes = sum(cas_confirmes,    na.rm = TRUE),
          cas_testes    = sum(cas_testes,       na.rm = TRUE),
          deces         = sum(deces,            na.rm = TRUE),
          guerisons     = sum(guerisons,        na.rm = TRUE),
          tpr           = mean(tpr,             na.rm = TRUE),
          .groups       = "drop"
        ) |>
        dplyr::arrange(periode)

      couleurs <- c(
        cas_confirmes = "#c0392b",
        cas_testes    = "#2980b9",
        deces         = "#2c3e50",
        guerisons     = "#1C9950",
        tpr           = "#e67e22"
      )

      libelles <- c(
        cas_confirmes = "Cas confirmés",
        cas_testes    = "Cas testés",
        deces         = "Décès",
        guerisons     = "Guérisons",
        tpr           = "TPR (%)"
      )

      p <- plotly::plot_ly()

      for (var in vars) {
        y_vals   <- df_agg[[var]]
        y_format <- if (var == "tpr") round(y_vals * 100, 2) else y_vals
        y_axis   <- if (var == "tpr") "y2" else "y"

        p <- p |>
          plotly::add_trace(
            x          = df_agg$periode,
            y          = y_format,
            type       = if (var == "tpr") "scatter" else "bar",
            mode       = if (var == "tpr") "lines+markers" else NULL,
            name       = libelles[[var]],
            yaxis      = y_axis,
            marker     = list(color = couleurs[[var]], opacity = 0.8),
            line       = list(color = couleurs[[var]], width = 2.5),
            hovertemplate = paste0(
              "<b>", libelles[[var]], "</b><br>",
              "Période : %{x}<br>",
              if (var == "tpr") "TPR : %{y:.1f}%" else "Valeur : %{y:,}<br>",
              "<extra></extra>"
            )
          )
      }

      p |>
        plotly::layout(
          barmode = "overlay",
          xaxis   = list(
            title       = "",
            showgrid    = FALSE,
            tickfont    = list(size = 11)
          ),
          yaxis   = list(
            title       = "Nombre de cas",
            showgrid    = TRUE,
            gridcolor   = "#ecf0f1",
            tickformat  = ","
          ),
          yaxis2  = list(
            title       = "TPR (%)",
            overlaying  = "y",
            side        = "right",
            showgrid    = FALSE,
            ticksuffix  = "%",
            range       = c(0, 100)
          ),
          legend  = list(
            orientation = "h",
            x = 0, y = -0.15
          ),
          hovermode  = "x unified",
          plot_bgcolor  = "rgba(0,0,0,0)",
          paper_bgcolor = "rgba(0,0,0,0)",
          font           = list(family = "sans-serif", size = 11),
          margin         = list(l = 50, r = 50, t = 20, b = 60)
        ) |>
        plotly::config(
          displayModeBar = TRUE,
          modeBarButtonsToRemove = c("pan2d", "lasso2d", "select2d"),
          toImageButtonOptions = list(
            format   = "png",
            filename = glue::glue("serie_temporelle_{Sys.Date()}"),
            width    = 1200, height = 500
          )
        )
    })

    output$dl_serie <- shiny::downloadHandler(
      filename = function() glue::glue("serie_temporelle_{Sys.Date()}.csv"),
      content  = function(file) readr::write_csv(df(), file)
    )

    # ── DISTRIBUTION TPR ──────────────────────────────────────────────

    output$plot_distrib_tpr <- plotly::renderPlotly({
      d <- df()
      shiny::req(nrow(d) > 0)

      df_dist <- d |>
        dplyr::group_by(district_nom = district_nom %||% district_id) |>
        dplyr::summarise(
          tpr_moyen = mean(tpr, na.rm = TRUE) * 100,
          .groups   = "drop"
        ) |>
        dplyr::arrange(dplyr::desc(tpr_moyen)) |>
        dplyr::slice_head(n = 25)

      plotly::plot_ly(
        df_dist,
        x    = ~tpr_moyen,
        y    = ~reorder(district_nom, tpr_moyen),
        type = "bar",
        orientation = "h",
        marker = list(
          color = ~dplyr::case_when(
            tpr_moyen > 30 ~ "#c0392b",
            tpr_moyen > 15 ~ "#e67e22",
            TRUE           ~ "#1C9950"
          ),
          line = list(color = "white", width = 0.5)
        ),
        hovertemplate = "<b>%{y}</b><br>TPR : %{x:.1f}%<extra></extra>"
      ) |>
        plotly::layout(
          xaxis = list(
            title       = "TPR moyen (%)",
            ticksuffix  = "%",
            showgrid    = TRUE,
            gridcolor   = "#ecf0f1"
          ),
          yaxis = list(
            title    = "",
            tickfont = list(size = 10)
          ),
          shapes = list(
            list(type = "line", x0 = 5, x1 = 5,
                 y0 = 0, y1 = 1, yref = "paper",
                 line = list(color = "#1C9950", dash = "dash", width = 1.5)),
            list(type = "line", x0 = 15, x1 = 15,
                 y0 = 0, y1 = 1, yref = "paper",
                 line = list(color = "#e67e22", dash = "dash", width = 1.5))
          ),
          annotations = list(
            list(x = 5.5,  y = 1, yref = "paper",
                 text = "Seuil OMS", showarrow = FALSE,
                 font = list(color = "#1C9950", size = 10)),
            list(x = 15.5, y = 0.9, yref = "paper",
                 text = "Alerte", showarrow = FALSE,
                 font = list(color = "#e67e22", size = 10))
          ),
          plot_bgcolor  = "rgba(0,0,0,0)",
          paper_bgcolor = "rgba(0,0,0,0)",
          margin        = list(l = 140, r = 20, t = 20, b = 40)
        ) |>
        plotly::config(displayModeBar = FALSE)
    })

    # ── ALERTES PANEL ─────────────────────────────────────────────────

    output$alertes_panel <- shiny::renderUI({
      al <- alertes()

      if (is.null(al) || nrow(al) == 0) {
        return(
          shiny::div(
            class = "text-center text-success p-4",
            shiny::icon("check-circle", style = "font-size:32px"),
            shiny::br(), shiny::br(),
            shiny::strong("Aucune alerte active"),
            shiny::br(),
            shiny::p("Tous les districts sont dans les seuils normaux.",
                     class = "text-muted small")
          )
        )
      }

      purrr::map(seq_len(nrow(al)), function(i) {
        a      <- al[i, ]
        couleur <- switch(a$niveau,
          "critique" = "danger",
          "élevé"    = "warning",
          "modéré"   = "info"
        )

        bs4Dash::bs4Card(
          title  = shiny::tagList(
            shiny::icon("map-marker-alt"),
            shiny::strong(a$district_nom %||% a$district_id)
          ),
          status = couleur,
          width  = 12,
          style  = "margin-bottom: 8px;",

          shiny::div(
            class = "row",
            shiny::div(class = "col-6",
              shiny::p(
                shiny::strong("TPR : "),
                shiny::span(
                  glue::glue("{round(a$tpr * 100, 1)}%"),
                  class = paste0("badge badge-", couleur)
                )
              )
            ),
            shiny::div(class = "col-6",
              shiny::p(
                shiny::strong("Cas/7j : "),
                scales::comma(a$cas_semaine %||% 0)
              )
            )
          ),
          shiny::p(
            class = "small text-muted mb-0",
            shiny::icon("skull-crossbones"),
            glue::glue(" {a$deces} décès — Niveau : "),
            shiny::span(
              toupper(a$niveau),
              class = paste0("badge badge-", couleur)
            )
          )
        )
      })
    })

    # ── TABLEAU RÉCAPITULATIF ──────────────────────────────────────────

    output$tableau_resume <- DT::renderDT({
      d <- df()
      shiny::req(nrow(d) > 0)

      df_tab <- d |>
        dplyr::group_by(
          District   = district_nom %||% district_id,
          `ID`       = district_id
        ) |>
        dplyr::summarise(
          `Cas confirmés`      = sum(cas_confirmes,    na.rm = TRUE),
          `Cas testés`         = sum(cas_testes,       na.rm = TRUE),
          `TPR (%)`            = round(mean(tpr, na.rm = TRUE) * 100, 1),
          `Décès`              = sum(deces,            na.rm = TRUE),
          `Guérisons`          = sum(guerisons,        na.rm = TRUE),
          `Hospitalisés`       = sum(cas_hospitalises, na.rm = TRUE),
          `Incidence/1000`     = round(mean(incidence_pour_1000, na.rm = TRUE), 2),
          .groups = "drop"
        ) |>
        dplyr::mutate(
          `Létalité (%)` = round(`Décès` / `Cas confirmés` * 100, 2)
        )

      DT::datatable(
        df_tab,
        options = list(
          pageLength = 15,
          scrollX    = TRUE,
          order      = list(list(2, "desc"))
        ),
        rownames = FALSE
      ) |>
        DT::formatStyle(
          columns = "TPR (%)",
          backgroundColor = DT::styleInterval(
            c(5, 15, 30),
            c("#1C9950", "#f1c40f", "#e67e22", "#c0392b")
          )
        )
    })
  })
}
