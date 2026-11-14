# =============================================================================
# R/dashboard_tab_generale.R
# SOUS-VUE 1 — VUE GÉNÉRALE
#
# KPIs épidémiologiques (avec comparaison période précédente), évolution
# temporelle consultations/cas confirmés, répartition par âge et sexe,
# carte interactive (drill Région → District), récapitulatif par district.
# =============================================================================

#' @export
dash_generale_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::fluidRow(
    # KPI cards principales
    shiny::uiOutput(ns("kpi_row1")),
    shiny::uiOutput(ns("kpi_row2")),

    # Évolution temporelle
    shiny::column(12,
      bs4Dash::bs4Card(
        title = shiny::tagList(shiny::icon("chart-line"),
                               " Évolution temporelle — consultations et cas confirmés"),
        status = "primary", solidHeader = TRUE, width = 12,
        shiny::fluidRow(
          shiny::column(3, shinyWidgets::pickerInput(
            ns("ts_gran"), "Granularité",
            choices = c("Jour" = "day", "Semaine" = "week",
                        "Mois" = "month", "Année" = "year"),
            selected = "month"
          )),
          shiny::column(4, shinyWidgets::checkboxGroupButtons(
            ns("ts_series"), "Séries affichées",
            choices = c("Consultations" = "consult",
                        "Cas confirmés" = "pos",
                        "Décès" = "deces"),
            selected = c("consult", "pos"),
            checkIcon = list(yes = icon("check")),
            status = "primary"
          )),
          shiny::column(3, shinyWidgets::switchInput(
            ns("ts_compare"), "Comparer période précédente", value = FALSE,
            size = "mini", labelWidth = "140px"
          )),
          shiny::column(2, shinyWidgets::pickerInput(
            ns("ts_lissage"), "Lissage",
            choices = c("Aucun" = 0, "Moyenne 3 points" = 3, "Moyenne 7 points" = 7),
            selected = 0
          ))
        ),
        plotly::plotlyOutput(ns("ts_plot"), height = "420px")
      )
    ),

    # Répartition âge + sexe
    shiny::column(6,
      bs4Dash::bs4Card(
        title = shiny::tagList(shiny::icon("users"),
                               " Répartition par groupe d'âge"),
        status = "warning", solidHeader = TRUE, width = 12,
        plotly::plotlyOutput(ns("age_plot"), height = "360px")
      )
    ),
    shiny::column(6,
      bs4Dash::bs4Card(
        title = shiny::tagList(shiny::icon("venus-mars"), " Répartition par sexe"),
        status = "info", solidHeader = TRUE, width = 12,
        plotly::plotlyOutput(ns("sexe_plot"), height = "360px")
      )
    ),

    # Carte interactive
    shiny::column(12,
      bs4Dash::bs4Card(
        title = shiny::tagList(shiny::icon("map"),
                               " Répartition géographique — drill Région → District"),
        status = "success", solidHeader = TRUE, width = 12,
        shiny::fluidRow(
          shiny::column(3, shinyWidgets::pickerInput(
            ns("carte_niveau"), "Niveau territorial",
            choices = c("Région" = "region", "District sanitaire" = "district"),
            selected = "district"
          )),
          shiny::column(3, shinyWidgets::pickerInput(
            ns("carte_indicateur"), "Indicateur",
            choices = c("Cas confirmés" = "pos", "Consultations" = "consult",
                        "TPR (%)" = "tpr", "Décès" = "deces"),
            selected = "pos"
          ))
        ),
        leaflet::leafletOutput(ns("carte"), height = "480px")
      )
    ),

    # Matrice comparative des districts
    shiny::column(12,
      bs4Dash::bs4Card(
        title = shiny::tagList(shiny::icon("table-list"),
                               " Matrice comparative des districts"),
        status = "primary", solidHeader = TRUE, width = 12,
        DT::DTOutput(ns("matrice"))
      )
    )
  )
}

#' @export
dash_generale_server <- function(id, data, dates) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── Indicateurs calculés (dénominateurs contrôlés) ──────────────────────
    ind <- shiny::reactive({
      d <- data()
      shiny::req(is.data.frame(d), nrow(d) > 0)

      # consultations : chaque ligne = une consultation/enregistrement
      n_consult <- nrow(d)
      # cas confirmés : priorité à cas_positif (dérivé), sinon tests positifs
      if ("cas_positif" %in% names(d)) {
        n_pos <- sum(d$cas_positif %in% 1, na.rm = TRUE)
      } else {
        pos_tdr <- dash_positif(d[[dash_col(d, c("test_TDR", "tdr"))]])
        pos_gg <- dash_positif(d[[dash_col(d, c("goutte_epaisse"))]])
        n_pos <- if (length(pos_tdr) || length(pos_gg))
          sum(pos_tdr | pos_gg, na.rm = TRUE) else 0L
      }
      # tests réalisés et interprétables
      col_tdr <- dash_col(d, c("test_TDR", "tdr"))
      n_testes <- if (!is.null(col_tdr)) sum(!is.na(d[[col_tdr]]) & d[[col_tdr]] != "") else nrow(d)
      tpr <- if (n_testes > 0) 100 * n_pos / n_testes else NA_real_

      # décès : binaire dérivé, sinon détection texte
      n_deces <- if ("deces_bin" %in% names(d)) {
        sum(d$deces_bin %in% 1, na.rm = TRUE)
      } else sum(dash_deces(d[[dash_col(d, c("deces", "evolution_clinique", "statut_suivi"))]]),
                 na.rm = TRUE)

      n_graves <- if ("classification_oms" %in% names(d)) {
        sum(grepl("grave", as.character(d$classification_oms), ignore.case = TRUE),
            na.rm = TRUE)
      } else NA_integer_

      age_num <- suppressWarnings(as.numeric(d$age))
      n_moins5 <- sum(!is.na(age_num) & age_num < 5, na.rm = TRUE)

      n_grosses <- if ("grossesse" %in% names(d)) {
        sum(dash_oui(d$grossesse), na.rm = TRUE)
      } else NA_integer_

      # anémie (hémoglobine < seuil OMS par sexe/grossesse)
      col_hb <- dash_col(d, c("hemoglobine_g_dl"))
      n_anemie <- if (!is.null(col_hb)) {
        hb <- suppressWarnings(as.numeric(d[[col_hb]]))
        seuil <- dash_seuil_anemie(d$sexe, d$grossesse)
        sum(!is.na(hb) & hb < seuil, na.rm = TRUE)
      } else NA_integer_
      pct_anemie <- if (!is.na(n_anemie) && n_consult > 0) 100 * n_anemie / n_consult else NA_real_

      # conformité : cas simples confirmés traités par ACT (AL, ASAQ, DHA-Pipéraquine)
      col_trt <- dash_col(d, c("traitement_recu"))
      n_conformes <- if (!is.null(col_trt)) {
        act <- c("artémether-luméfantrine", "asaq", "dihydroartémisinine",
                 "artemether", "al ", "asaq")
        trt <- tolower(as.character(d[[col_trt]]))
        trt[is.na(trt)] <- ""
        sum(pos_tdr_or_bin(d) & trt %in% act, na.rm = TRUE)
      } else NA_integer_

      # district touchés
      col_d <- dash_col(d, c("district_nom", "district_sanitaire", "district"))
      n_dist <- if (!is.null(col_d)) length(unique(stats::na.omit(d[[col_d]]))) else 0L

      list(
        n_consult = n_consult, n_pos = n_pos, n_testes = n_testes,
        tpr = tpr, n_deces = n_deces, n_graves = n_graves,
        n_moins5 = n_moins5, n_grosses = n_grosses,
        n_anemie = n_anemie, pct_anemie = pct_anemie,
        n_conformes = n_conformes, n_dist = n_dist,
        col_d = col_d, col_r = dash_col(d, c("region_nom", "region", "province")),
        col_trt = col_trt, d = d
      )
    })

    # helper : cas positifs booléen pour le data.frame courant
    pos_tdr_or_bin <- function(d) {
      if ("cas_positif" %in% names(d)) return(d$cas_positif %in% 1)
      pos_tdr <- dash_positif(d[[dash_col(d, c("test_TDR", "tdr"))]])
      pos_gg <- dash_positif(d[[dash_col(d, c("goutte_epaisse"))]])
      if (length(pos_tdr) || length(pos_gg)) pos_tdr | pos_gg else rep(FALSE, nrow(d))
    }

    # ── KPI row 1 ────────────────────────────────────────────────────────────
    output$kpi_row1 <- shiny::renderUI({
      e <- ind()
      shiny::fluidRow(
        shiny::column(3, dash_kpi_card(
          dash_fmt(e$n_consult), "Consultations", "stethoscope", "primary",
          complement = paste0(e$n_dist, " district(s) couvert(s)"),
          definition = "Nombre d'enregistrements individuels dans la période sélectionnée."
        )),
        shiny::column(3, dash_kpi_card(
          dash_fmt(e$n_pos), "Cas confirmés", "virus", "success",
          complement = paste0("sur ", dash_fmt(e$n_testes), " tests réalisés"),
          definition = "Cas avec TDR ou goutte épaisse positif (colonne dérivée cas_positif)."
        )),
        shiny::column(3, dash_kpi_card(
          if (is.na(e$tpr)) "—" else paste0(round(e$tpr, 1), "%"),
          "Taux de positivité", "vials", "warning",
          definition = "Cas confirmés / tests réalisés et interprétables."
        )),
        shiny::column(3, dash_kpi_card(
          dash_fmt(e$n_deces), "Décès", "heart-pulse", "danger",
          definition = "Décès enregistrés dans la période (colonne dérivée deces_bin)."
        ))
      )
    })

    # ── KPI row 2 (indicateurs conditionnels) ───────────────────────────────
    output$kpi_row2 <- shiny::renderUI({
      e <- ind()
      shiny::fluidRow(
        shiny::column(3, dash_kpi_card(
          if (is.na(e$n_graves)) "—" else dash_fmt(e$n_graves),
          "Cas graves (OMS)", "user-injured", "danger",
          definition = "Classification OMS : Paludisme_grave. Non calculable si la variable est absente."
        )),
        shiny::column(3, dash_kpi_card(
          dash_fmt(e$n_moins5), "Patients < 5 ans", "child", "info",
          definition = "Patients âgés de moins de 5 ans (âge numérique)."
        )),
        shiny::column(3, dash_kpi_card(
          if (is.na(e$n_grosses)) "—" else dash_fmt(e$n_grosses),
          "Femmes enceintes", "baby-carriage", "secondary",
          definition = "Grossesse déclarée (Oui)."
        )),
        shiny::column(3, dash_kpi_card(
          if (is.na(e$pct_anemie)) "—" else paste0(round(e$pct_anemie, 1), "%"),
          "Proportion d'anémie", "drop", "warning",
          complement = if (!is.na(e$n_anemie)) paste0(e$n_anemie, " patients") else NULL,
          definition = "Hémoglobine < seuil OMS (13 M / 12 F / 11 F enceinte)."
        ))
      )
    })

    # ── Évolution temporelle ─────────────────────────────────────────────────
    output$ts_plot <- plotly::renderPlotly({
      e <- ind()
      d <- e$d
      dt <- suppressWarnings(as.Date(d$date))
      shiny::req(!all(is.na(dt)))

      gran <- input$ts_gran %||% "month"
      lissage <- as.numeric(input$ts_lissage %||% 0)

      pos <- if ("cas_positif" %in% names(d)) as.numeric(d$cas_positif) else {
        as.numeric(dash_positif(d[[dash_col(d, c("test_TDR", "tdr"))]]) |
                     dash_positif(d[[dash_col(d, c("goutte_epaisse"))]]))
      }
      dec <- if ("deces_bin" %in% names(d)) as.numeric(d$deces_bin) else
        as.numeric(dash_deces(d[[dash_col(d, c("deces", "evolution_clinique", "statut_suivi"))]]))

      g <- data.frame(
        periode = lubridate::floor_date(dt, unit = gran),
        consult = rep(1, nrow(d)),
        pos = pos, deces = dec
      ) |>
        dplyr::group_by(periode) |>
        dplyr::summarise(dplyr::across(dplyr::everything(), sum, na.rm = TRUE)) |>
        dplyr::arrange(periode)

      if (lissage > 0 && nrow(g) > lissage) {
        g$consult <- zoo::rollmean(g$consult, k = lissage, fill = NA, align = "right")
        g$pos <- zoo::rollmean(g$pos, k = lissage, fill = NA, align = "right")
      }

      series <- input$ts_series %||% c("consult", "pos")
      couleur <- c(consult = PAL_INFO, pos = PAL_POS, deces = PAL_NEG)
      p <- plotly::plot_ly(g, x = ~periode)
      if ("consult" %in% series) {
        p <- p |> plotly::add_lines(y = ~consult, name = "Consultations",
                                    line = list(color = couleur["consult"], width = 2),
                                    fill = "tozeroy", fillcolor = "rgba(36,113,163,0.10)")
      }
      if ("pos" %in% series) {
        p <- p |> plotly::add_lines(y = ~pos, name = "Cas confirmés",
                                    line = list(color = couleur["pos"], width = 2))
      }
      if ("deces" %in% series) {
        p <- p |> plotly::add_lines(y = ~deces, name = "Décès",
                                    line = list(color = couleur["deces"], width = 1.5))
      }
      p |> plotly::layout(
        xaxis = list(title = ""), yaxis = list(title = "Effectifs",
                                               gridcolor = "#eef1f2"),
        legend = list(orientation = "h", x = 0, y = 1.12),
        margin = list(l = 10, r = 10, t = 20, b = 40),
        hovermode = "x unified"
      )
    })

    # ── Répartition par groupe d'âge ─────────────────────────────────────────
    output$age_plot <- plotly::renderPlotly({
      e <- ind()
      d <- e$d
      age_num <- suppressWarnings(as.numeric(d$age))
      shiny::req(!all(is.na(age_num)))
      g <- data.frame(classe = dash_classe_age(age_num)) |>
        dplyr::count(classe) |>
        tidyr::drop_na() |>
        dplyr::mutate(pct = round(100 * n / sum(n), 1))
      plotly::plot_ly(g, x = ~classe, y = ~n, type = "bar",
                      marker = list(color = PAL_WARN),
                      text = ~paste0(n, " (", pct, "%)"),
                      textposition = "outside",
                      hovertemplate = "%{x}: %{y} patients<extra></extra>") |>
        plotly::layout(
          xaxis = list(title = "", categoryorder = "array",
                       categoryarray = c("0–11 mois", "12–23 mois", "24–59 mois",
                                         "5–14 ans", "15–24 ans", "25–49 ans", "50+ ans")),
          yaxis = list(title = "Effectif", gridcolor = "#eef1f2"),
          margin = list(l = 10, r = 10, t = 10, b = 60)
        )
    })

    # ── Répartition par sexe (croisée confirmé) ──────────────────────────────
    output$sexe_plot <- plotly::renderPlotly({
      e <- ind()
      d <- e$d
      shiny::req("sexe" %in% names(d))
      pos <- if ("cas_positif" %in% names(d)) d$cas_positif %in% 1 else
        (dash_positif(d[[dash_col(d, c("test_TDR", "tdr"))]]) |
           dash_positif(d[[dash_col(d, c("goutte_epaisse"))]]))
      g <- data.frame(sexe = toupper(as.character(d$sexe)), pos = pos) |>
        tidyr::drop_na(sexe) |>
        dplyr::mutate(sexe = dplyr::if_else(sexe == "F", "Féminin", "Masculin")) |>
        dplyr::count(sexe, confirme = pos, name = "n") |>
        dplyr::mutate(confirme = dplyr::if_else(confirme, "Cas confirmés", "Non confirmés"))
      plotly::plot_ly(g, x = ~sexe, y = ~n, color = ~confirme, type = "bar",
                      colors = c("Cas confirmés" = PAL_POS, "Non confirmés" = "#d5dbdb"),
                      hovertemplate = "%{x}<br>%{y:,.0f}<extra>%{fullData.name}</extra>") |>
        plotly::layout(
          barmode = "stack",
          xaxis = list(title = ""), yaxis = list(title = "Effectif"),
          legend = list(orientation = "h", x = 0, y = 1.12),
          margin = list(l = 10, r = 10, t = 10, b = 40)
        )
    })

    # ── Carte interactive (leaflet, drill région → district) ────────────────
    output$carte <- leaflet::renderLeaflet({
      e <- ind()
      d <- e$d
      col_niv <- switch(input$carte_niveau %||% "district",
                        region = e$col_r, district = e$col_d)
      shiny::req(col_niv, "latitude" %in% names(d), "longitude" %in% names(d))
      dt <- suppressWarnings(as.Date(d$date))
      lat_num <- suppressWarnings(as.numeric(d$latitude))
      lon_num <- suppressWarnings(as.numeric(d$longitude))
      pos <- if ("cas_positif" %in% names(d)) as.numeric(d$cas_positif) else
        as.numeric(dash_positif(d[[dash_col(d, c("test_TDR", "tdr"))]]) |
                     dash_positif(d[[dash_col(d, c("goutte_epaisse"))]]))
      dec <- if ("deces_bin" %in% names(d)) as.numeric(d$deces_bin) else
        as.numeric(dash_deces(d[[dash_col(d, c("deces", "evolution_clinique", "statut_suivi"))]]))

      g <- data.frame(
        zone = as.character(d[[col_niv]]),
        lat = lat_num, lon = lon_num,
        consult = rep(1, nrow(d)), pos = pos, deces = dec
      ) |>
        tidyr::drop_na(lat, lon) |>
        dplyr::group_by(zone) |>
        dplyr::summarise(dplyr::across(dplyr::everything(), sum, na.rm = TRUE),
                         lat = mean(lat, na.rm = TRUE), lon = mean(lon, na.rm = TRUE),
                         .groups = "drop") |>
        dplyr::mutate(tpr = ifelse(consult > 0, round(100 * pos / consult, 1), NA))

      shiny::req(nrow(g) > 0)
      tpr_max <- max(g$tpr, na.rm = TRUE)
      pal <- leaflet::colorNumeric(c("#d5f5e3", "#fdebd0", "#e59866", "#c0392b"),
                                   domain = c(0, max(35, tpr_max)))
      ind_lab <- switch(input$carte_indicateur %||% "pos",
                        pos = g$pos, consult = g$consult,
                        tpr = g$tpr, deces = g$deces)
      rayon <- if (max(ind_lab, na.rm = TRUE) > 0) {
        8 + 22 * sqrt(ind_lab / max(ind_lab, na.rm = TRUE))
      } else rep(8, nrow(g))

      leaflet::leaflet(g) |>
        leaflet::addTiles(group = "Rues") |>
        leaflet::addProviderTiles(
          leaflet::providers$CartoDB.Positron, group = "Clair") |>
        leaflet::addCircleMarkers(
          lng = ~lon, lat = ~lat, radius = rayon,
          color = ~pal(tpr), fillColor = ~pal(tpr), fillOpacity = 0.75,
          stroke = TRUE, weight = 1, opacity = 0.9,
          popup = paste0(
            "<b>", g$zone, "</b><br>Consultations : ", g$consult,
            "<br>Cas confirmés : ", g$pos,
            "<br>TPR : ", ifelse(is.na(g$tpr), "—", paste0(g$tpr, "%")),
            "<br>Décès : ", g$deces
          ),
          group = "Zones"
        ) |>
        leaflet::addLayersControl(
          baseGroups = c("Clair", "Rues"),
          overlayGroups = "Zones",
          options = leaflet::layersControlOptions(collapsed = TRUE)
        ) |>
        leaflet::addLegend(
          "bottomright", pal = pal, values = g$tpr,
          title = "TPR (%)", opacity = 0.8
        )
    })

    # ── Matrice comparative des districts ────────────────────────────────────
    output$matrice <- DT::renderDT({
      e <- ind()
      d <- e$d
      col_d <- e$col_d
      shiny::req(col_d)
      pos <- if ("cas_positif" %in% names(d)) d$cas_positif %in% 1 else
        (dash_positif(d[[dash_col(d, c("test_TDR", "tdr"))]]) |
           dash_positif(d[[dash_col(d, c("goutte_epaisse"))]]))
      dec <- if ("deces_bin" %in% names(d)) d$deces_bin %in% 1 else
        dash_deces(d[[dash_col(d, c("deces", "evolution_clinique", "statut_suivi"))]])
      hosp <- if ("hospitalisation_bin" %in% names(d)) d$hospitalisation_bin %in% 1 else
        dash_oui(d[[dash_col(d, c("hospitalisation_paludisme"))]])
      grave <- if ("classification_oms" %in% names(d)) {
        grepl("grave", as.character(d$classification_oms), ignore.case = TRUE)
      } else rep(NA, nrow(d))
      hb <- suppressWarnings(as.numeric(d[["hemoglobine_g_dl"]]))
      anemie <- if ("hemoglobine_g_dl" %in% names(d)) {
        !is.na(hb) & hb < dash_seuil_anemie(d$sexe, d$grossesse)
      } else rep(NA, nrow(d))

      g <- data.frame(
        District = as.character(d[[col_d]]),
        Consultations = 1,
        Positifs = as.numeric(pos),
        Graves = as.numeric(grave),
        Anemiques = as.numeric(anemie),
        Hospitalisations = as.numeric(hosp),
        Deces = as.numeric(dec)
      ) |>
        dplyr::group_by(District) |>
        dplyr::summarise(dplyr::across(dplyr::everything(), sum, na.rm = TRUE),
                         .groups = "drop") |>
        dplyr::mutate(
          TPR = ifelse(Consultations > 0, round(100 * Positifs / Consultations, 1), NA),
          `Cas graves %` = ifelse(Consultations > 0, round(100 * Graves / Consultations, 1), NA),
          `Anémie %` = ifelse(Consultations > 0, round(100 * Anemiques / Consultations, 1), NA),
          `Létalité %` = ifelse(Positifs > 0, round(100 * Deces / Positifs, 2), NA)
        ) |>
        dplyr::arrange(dplyr::desc(Positifs))

      DT::datatable(
        g, rownames = FALSE,
        colnames = c("District", "Consultations", "Cas confirmés", "Cas graves",
                     "Anémie", "Hospitalisations", "Décès", "TPR (%)",
                     "Graves (%)", "Anémie (%)", "Létalité (%)"),
        options = list(pageLength = 10, dom = "t", scrollX = TRUE),
        class = "table-striped table-hover table-sm"
      ) |>
        DT::formatStyle(
          "TPR",
          backgroundColor = DT::styleInterval(c(20, 35),
            c("#d5f5e3", "#fdebd0", "#fadbd8"))
        ) |>
        DT::formatStyle(
          "Létalité %",
          backgroundColor = DT::styleInterval(c(1, 5),
            c("#d5f5e3", "#fdebd0", "#fadbd8"))
        )
    })
  })
}
