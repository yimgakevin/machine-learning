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
      n_lignes <- nrow(d)

      # consultations : chaque ligne = une consultation/enregistrement
      n_consult <- n_lignes

      # tests : lignes avec au moins un résultat TDR / goutte épaisse renseigné
      col_tdr <- dash_col(d, c("test_TDR", "tdr"))
      col_ge  <- dash_col(d, c("goutte_epaisse"))
      tests_v <- if (!is.null(col_tdr) || !is.null(col_ge)) {
        t1 <- if (!is.null(col_tdr)) {
          x <- as.character(d[[col_tdr]])
          !is.na(x) & nzchar(trimws(x))
        } else rep(FALSE, n_lignes)
        t2 <- if (!is.null(col_ge)) {
          x <- as.character(d[[col_ge]])
          !is.na(x) & nzchar(trimws(x))
        } else rep(FALSE, n_lignes)
        t1 | t2
      } else rep(FALSE, n_lignes)
      test_dispo <- !is.null(col_tdr) || !is.null(col_ge)

      # cas confirmés : cas_positif si présent, sinon union TDR / goutte épaisse.
      # NA si aucune colonne exploitable ou aucune valeur renseignée.
      pos_v <- dash_est_positif(d)
      n_pos <- dash_somme(pos_v)

      # tests réalisés : NA si aucune colonne de test ou aucune valeur renseignée
      n_testes <- if (test_dispo && any(tests_v)) as.integer(sum(tests_v)) else NA_integer_
      tpr <- if (!is.na(n_testes) && n_testes > 0 && !is.na(n_pos)) {
        100 * n_pos / n_testes
      } else NA_real_

      # décès : binaire dérivé, sinon détection texte (NA si absent/vide)
      dec_src <- dash_col(d, c("deces", "evolution_clinique", "statut_suivi"))
      dec_v <- if ("deces_bin" %in% names(d)) {
        v <- suppressWarnings(as.numeric(d$deces_bin))
        if (all(is.na(v))) rep(NA, n_lignes) else ifelse(is.na(v), NA, v == 1)
      } else {
        v <- dash_deces(d[[dec_src]])
        if (length(v) == 0) rep(NA, n_lignes) else v
      }
      n_deces <- dash_somme(dec_v)

      n_graves <- if ("classification_oms" %in% names(d)) {
        x <- as.character(d$classification_oms)
        ok <- !is.na(x) & nzchar(trimws(x))
        if (!any(ok)) NA_integer_ else
          as.integer(sum(ok & grepl("grave", x, ignore.case = TRUE)))
      } else NA_integer_

      age_num <- if ("age" %in% names(d)) suppressWarnings(as.numeric(d$age)) else rep(NA_real_, n_lignes)
      n_moins5 <- if (any(!is.na(age_num)))
        as.integer(sum(age_num < 5, na.rm = TRUE)) else NA_integer_

      n_grosses <- if ("grossesse" %in% names(d)) {
        dash_somme(dash_oui(d$grossesse))
      } else NA_integer_

      # anémie (hémoglobine < seuil OMS par sexe/grossesse)
      col_hb <- dash_col(d, c("hemoglobine_g_dl"))
      n_anemie <- if (!is.null(col_hb)) {
        hb <- suppressWarnings(as.numeric(d[[col_hb]]))
        if (!any(!is.na(hb))) NA_integer_ else {
          seuil <- dash_seuil_anemie(d$sexe, d$grossesse, n = n_lignes)
          as.integer(sum(!is.na(hb) & hb < seuil, na.rm = TRUE))
        }
      } else NA_integer_
      pct_anemie <- if (!is.na(n_anemie) && n_consult > 0) 100 * n_anemie / n_consult else NA_real_

      # conformité : cas positifs avec un traitement antipaludique enregistré
      # (toute molécule relevée dans les données — aucun traitement codé en dur)
      col_trt <- dash_col(d, c("traitement_recu", "traitement", "traitement_antipaludique"))
      n_conformes <- if (!is.null(col_trt)) {
        trt <- tolower(as.character(d[[col_trt]]))
        traite <- !is.na(trt) & nzchar(trimws(trt)) &
          !trt %in% c("aucun", "non", "na", "n/a", "-")
        dash_somme(pos_v & traite)
      } else NA_integer_

      # districts touchés
      col_d <- dash_col(d, c("district_nom", "district_sanitaire", "district"))
      n_dist <- if (!is.null(col_d)) {
        vals <- as.character(d[[col_d]])
        vals <- vals[!is.na(vals) & nzchar(trimws(vals))]
        if (length(vals) > 0) length(unique(vals)) else NA_integer_
      } else NA_integer_

      list(
        n_consult = n_consult, n_pos = n_pos, n_testes = n_testes,
        tpr = tpr, n_deces = n_deces, n_graves = n_graves,
        n_moins5 = n_moins5, n_grosses = n_grosses,
        n_anemie = n_anemie, pct_anemie = pct_anemie,
        n_conformes = n_conformes, n_dist = n_dist,
        col_d = col_d, col_r = dash_col(d, c("region_nom", "region", "province")),
        col_trt = col_trt, d = d,
        pos_v = pos_v, tests_v = tests_v, test_dispo = test_dispo, dec_v = dec_v
      )
    })

    # helper : cas positifs booléen pour le data.frame courant (source unique)
    pos_tdr_or_bin <- function(d) dash_est_positif(d)

    # ── KPI row 1 ────────────────────────────────────────────────────────────
    output$kpi_row1 <- shiny::renderUI({
      e <- ind()
      shiny::fluidRow(
        shiny::column(3, dash_kpi_card(
          dash_fmt(e$n_consult), "Consultations", "stethoscope", "primary",
          complement = if (is.na(e$n_dist)) "Districts non renseignés" else
            paste0(e$n_dist, " district(s) couvert(s)"),
          definition = "Nombre d'enregistrements individuels dans la période sélectionnée."
        )),
        shiny::column(3, dash_kpi_card(
          dash_fmt(e$n_pos), "Cas confirmés", "virus", "success",
          complement = if (is.na(e$n_testes)) "Tests réalisés non renseignés" else
            paste0("sur ", dash_fmt(e$n_testes), " tests réalisés"),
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
          "Proportion d'anémie", "droplet", "warning",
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
      shiny::validate(shiny::need(
        !all(is.na(dt)),
        "Dates non renseignées dans les données : évolution temporelle non calculable."
      ))

      gran <- input$ts_gran %||% "month"
      lissage <- as.numeric(input$ts_lissage %||% 0)

      pos <- as.numeric(e$pos_v)
      dec <- as.numeric(e$dec_v)

      g <- data.frame(
        periode = lubridate::floor_date(dt, unit = gran),
        consult = rep(1, nrow(d)),
        pos = pos, deces = dec
      ) |>
        dplyr::filter(!is.na(periode)) |>
        dplyr::group_by(periode) |>
        dplyr::summarise(dplyr::across(
          dplyr::everything(),
          ~ if (all(is.na(.x))) NA_real_ else sum(.x, na.rm = TRUE)
        )) |>
        dplyr::arrange(periode)
      shiny::validate(shiny::need(nrow(g) > 0, "Aucune date exploitable."))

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
      age_num <- if ("age" %in% names(d)) suppressWarnings(as.numeric(d$age)) else rep(NA_real_, nrow(d))
      shiny::validate(shiny::need(
        any(!is.na(age_num)),
        "Âge non renseigné dans les données : répartition par groupe d'âge non calculable."
      ))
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
      shiny::validate(shiny::need(
        "sexe" %in% names(d),
        "Colonne sexe absente des données : croisement sexe × diagnostic non calculable."
      ))
      pos <- e$pos_v
      shiny::validate(shiny::need(
        any(!is.na(pos)),
        "Statut diagnostique (TDR / goutte épaisse) non renseigné : croisement sexe × diagnostic non calculable."
      ))
      g <- data.frame(sexe = toupper(as.character(d$sexe)), pos = pos) |>
        dplyr::filter(!is.na(sexe), nzchar(trimws(sexe)), !is.na(pos)) |>
        dplyr::mutate(sexe = dplyr::if_else(sexe == "F", "Féminin", "Masculin")) |>
        dplyr::count(sexe, confirme = pos, name = "n") |>
        dplyr::mutate(confirme = dplyr::if_else(confirme, "Cas confirmés", "Testés négatifs"))
      shiny::validate(shiny::need(nrow(g) > 0, "Aucune observation exploitable."))
      plotly::plot_ly(g, x = ~sexe, y = ~n, color = ~confirme, type = "bar",
                      colors = c("Cas confirmés" = PAL_POS, "Testés négatifs" = "#d5dbdb"),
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
      shiny::validate(shiny::need(
        !is.null(col_niv),
        "Colonne géographique absente (ni district ni région) : carte non calculable."
      ))
      shiny::validate(shiny::need(
        all(c("latitude", "longitude") %in% names(d)),
        "Coordonnées latitude/longitude absentes : carte non calculable."
      ))
      lat_num <- suppressWarnings(as.numeric(d$latitude))
      lon_num <- suppressWarnings(as.numeric(d$longitude))
      pos <- as.numeric(e$pos_v)
      dec <- as.numeric(e$dec_v)
      tests <- as.numeric(e$tests_v)

      g <- data.frame(
        zone = as.character(d[[col_niv]]),
        lat = lat_num, lon = lon_num,
        consult = rep(1, nrow(d)), pos = pos, deces = dec, testes = tests
      ) |>
        dplyr::filter(!is.na(lat), !is.na(lon), !is.na(zone), nzchar(zone)) |>
        dplyr::group_by(zone) |>
        dplyr::summarise(
          dplyr::across(
            dplyr::everything(),
            ~ if (all(is.na(.x))) NA_real_ else sum(.x, na.rm = TRUE)
          ),
          lat = mean(lat, na.rm = TRUE), lon = mean(lon, na.rm = TRUE),
          .groups = "drop"
        ) |>
        dplyr::mutate(tpr = ifelse(
          !is.na(testes) & testes > 0,
          round(100 * pos / testes, 1), NA_real_
        ))

      shiny::validate(shiny::need(nrow(g) > 0, "Aucune zone géolocalisée exploitable."))
      tpr_max <- if (any(!is.na(g$tpr))) max(g$tpr, na.rm = TRUE) else NA_real_
      pal <- leaflet::colorNumeric(c("#d5f5e3", "#fdebd0", "#e59866", "#c0392b"),
                                   domain = c(0, max(35, tpr_max, na.rm = TRUE)))
      ind_lab <- switch(input$carte_indicateur %||% "pos",
                        pos = g$pos, consult = g$consult,
                        tpr = g$tpr, deces = g$deces)
      ind_max <- if (any(!is.na(ind_lab))) max(ind_lab, na.rm = TRUE) else NA_real_
      rayon <- if (is.finite(ind_max) && ind_max > 0) {
        8 + 22 * sqrt(ind_lab / ind_max)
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
            "<b>", echapper_html(g$zone), "</b><br>Consultations : ",
            echapper_html(g$consult),
            "<br>Cas confirmés : ",
            ifelse(is.na(g$pos), "—", echapper_html(g$pos)),
            "<br>Tests réalisés : ",
            ifelse(is.na(g$testes), "—", echapper_html(g$testes)),
            "<br>TPR : ",
            ifelse(is.na(g$tpr), "—", paste0(echapper_html(g$tpr), "%")),
            "<br>Décès : ",
            ifelse(is.na(g$deces), "—", echapper_html(g$deces))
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
      shiny::validate(shiny::need(
        !is.null(col_d),
        "Aucune colonne de district : matrice comparative non calculable."
      ))
      n <- nrow(d)
      pos <- e$pos_v
      dec <- e$dec_v
      hosp <- if ("hospitalisation_bin" %in% names(d)) {
        v <- suppressWarnings(as.numeric(d$hospitalisation_bin))
        ifelse(is.na(v), NA, v == 1)
      } else {
        v <- dash_oui(d[[dash_col(d, c("hospitalisation_paludisme"))]])
        if (length(v) == 0) rep(NA, n) else v
      }
      grave <- if ("classification_oms" %in% names(d)) {
        x <- as.character(d$classification_oms)
        ifelse(is.na(x) | !nzchar(trimws(x)), NA,
               grepl("grave", x, ignore.case = TRUE))
      } else rep(NA, n)
      anemie <- if ("hemoglobine_g_dl" %in% names(d)) {
        hb <- suppressWarnings(as.numeric(d$hemoglobine_g_dl))
        seuil <- dash_seuil_anemie(d$sexe, d$grossesse, n = n)
        ifelse(is.na(hb), NA, hb < seuil)
      } else rep(NA, n)

      # une ligne par consultation ; TPR = positifs / tests réellement réalisés
      g <- data.frame(
        District = as.character(d[[col_d]]),
        Consultations = 1,
        Tests = as.numeric(e$tests_v),
        Positifs = as.numeric(pos),
        Graves = as.numeric(grave),
        Anemiques = as.numeric(anemie),
        Hospitalisations = as.numeric(hosp),
        Deces = as.numeric(dec)
      ) |>
        dplyr::filter(!is.na(District), nzchar(District)) |>
        dplyr::group_by(District) |>
        dplyr::summarise(dplyr::across(
          dplyr::everything(),
          ~ if (all(is.na(.x))) NA_real_ else sum(.x, na.rm = TRUE)
        ), .groups = "drop") |>
        dplyr::mutate(
          TPR = ifelse(!is.na(Tests) & Tests > 0,
                       round(100 * Positifs / Tests, 1), NA_real_),
          `Cas graves %` = ifelse(Consultations > 0, round(100 * Graves / Consultations, 1), NA),
          `Anémie %` = ifelse(Consultations > 0, round(100 * Anemiques / Consultations, 1), NA),
          `Létalité %` = ifelse(!is.na(Positifs) & Positifs > 0,
                                round(100 * Deces / Positifs, 2), NA_real_)
        ) |>
        dplyr::arrange(dplyr::desc(Positifs))
      shiny::validate(shiny::need(nrow(g) > 0, "Aucun district renseigné."))

      DT::datatable(
        g, rownames = FALSE,
        colnames = c("District", "Consultations", "Tests réalisés", "Cas confirmés",
                     "Cas graves", "Anémie", "Hospitalisations", "Décès",
                     "TPR (%)", "Graves (%)", "Anémie (%)", "Létalité (%)"),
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
