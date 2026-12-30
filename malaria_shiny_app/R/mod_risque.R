# =============================================================================
# R/mod_risque.R
# Module Score de Risque
# Malaria AI Decision System
# =============================================================================

#' UI du module Risque
#' @param id Namespace Shiny
#' @export
mod_risque_ui <- function(id) {
  ns <- shiny::NS(id)
  
  shiny::tagList(
    shiny::fluidRow(
      shiny::column(12,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("exclamation-triangle"), " Score de Risque Épidémiologique"),
          status = "danger", solidHeader = TRUE, width = 12,
          
          shiny::p(
            "Ce module calcule un score de risque composite basé sur plusieurs indicateurs épidémiologiques.",
            class = "text-muted"
          )
        )
      )
    ),
    
    shiny::fluidRow(
      shiny::column(4,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("sliders"), " Paramètres du score"),
          status = "primary", solidHeader = TRUE, width = 12,
          
          shinyhelper::helper(
            shiny::sliderInput(ns("poids_tpr"), "Poids du TPR",
                               min = 0, max = 100, value = 35),
            type = "inline", size = "s",
            title = "TPR — Taux de Positivité",
            content = "Indicateur OMS prioritaire. Normalisé sur 50% (seuil critique). Recommandé : 30-40% du score total."
          ),

          shinyhelper::helper(
            shiny::sliderInput(ns("poids_croissance"), "Poids de la croissance des cas",
                               min = 0, max = 100, value = 25),
            type = "inline", size = "s",
            title = "Croissance des cas",
            content = "Taux de croissance par rapport à la période précédente. Normalisé sur 100%. Capture les épidémies émergentes."
          ),

          shinyhelper::helper(
            shiny::sliderInput(ns("poids_mortalite"), "Poids de la mortalité",
                               min = 0, max = 100, value = 20),
            type = "inline", size = "s",
            title = "Mortalité — CFR",
            content = "Case Fatality Rate, normalisé sur 5% (seuil critique OMS). Un CFR > 5% indique une prise en charge insuffisante."
          ),

          shinyhelper::helper(
            shiny::sliderInput(ns("poids_incidence"), "Poids de l'incidence",
                               min = 0, max = 100, value = 20),
            type = "inline", size = "s",
            title = "Incidence pour 1000",
            content = "Incidence normalisée sur 10 cas pour 1000 habitants. Les poids sont auto-normalisés — leur somme n'a pas besoin d'être 100."
          ),
          
          shiny::hr(),
          
          shiny::actionButton(
            ns("btn_calculer"),
            "Calculer les scores",
            icon = shiny::icon("calculator"),
            class = "btn-danger btn-block"
          )
        )
      ),
      
      shiny::column(8,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("map"), " Carte des risques"),
          status = "warning", solidHeader = TRUE, width = 12,
          height = "450px",
          
          leaflet::leafletOutput(ns("carte_risque"), height = "380px")
        )
      )
    ),
    
    shiny::fluidRow(
      shiny::column(6,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("chart-bar"), " Distribution des scores"),
          status = "info", solidHeader = TRUE, width = 12,
          plotly::plotlyOutput(ns("plot_distribution"), height = "300px")
        )
      ),
      
      shiny::column(6,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("list-ol"), " Districts à haut risque"),
          status = "danger", solidHeader = TRUE, width = 12,
          DT::DTOutput(ns("table_risque"))
        )
      )
    )
  )
}

#' Serveur du module Risque
#' @param id Namespace
#' @param df Reactive — tibble de cas
#' @export
mod_risque_server <- function(id, df) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    w <- make_waiter(ns("carte_risque"), "Calcul des scores…")

    # Calcul des scores
    df_scores <- shiny::eventReactive(input$btn_calculer, {
      w$show()
      on.exit(w$hide(), add = TRUE)
      d <- df()
      if (is.null(d) || nrow(d) == 0) {
        notify_warn("Aucune donnée disponible — importez des données d'abord.")
        return(tibble::tibble())
      }

      # Colonnes indispensables au calcul du score
      cols_core <- c("district_id", "cas_confirmes", "deces", "tpr", "date")
      manquantes <- setdiff(cols_core, names(d))
      if (length(manquantes)) {
        notify_warn(paste0(
          "Colonnes requises manquantes pour le score de risque : ",
          paste(manquantes, collapse = ", "), "."))
        return(tibble::tibble())
      }
      # Colonnes optionnelles : créées en NA si absentes — le score reste
      # calculable (carte/incidence dégradées), jamais d'erreur dure.
      if (!"district_nom" %in% names(d))
        d$district_nom <- as.character(d$district_id)
      if (!"region_nom" %in% names(d)) d$region_nom <- NA_character_
      if (!"latitude" %in% names(d)) d$latitude <- NA_real_
      if (!"longitude" %in% names(d)) d$longitude <- NA_real_
      if (!"population_totale" %in% names(d)) d$population_totale <- NA_real_

      # Colonnes numériques : coercition sûre (les colonnes texte deviennent NA)
      for (cc in intersect(c("cas_confirmes", "deces", "tpr",
                             "population_totale", "latitude", "longitude"),
                           names(d))) {
        d[[cc]] <- suppressWarnings(as.numeric(d[[cc]]))
      }

      # Poids des curseurs (valeurs par défaut si entrée pas encore livrée)
      lire_poids <- function(id_, def) {
        v <- input[[id_]] %||% def
        if (length(v) != 1 || is.na(v)) v <- def
        max(0, as.numeric(v))
      }
      p_tpr         <- lire_poids("poids_tpr", 35)
      p_croissance  <- lire_poids("poids_croissance", 25)
      p_mortalite   <- lire_poids("poids_mortalite", 20)
      p_incidence   <- lire_poids("poids_incidence", 20)
      total_poids <- p_tpr + p_croissance + p_mortalite + p_incidence
      if (!is.finite(total_poids) || total_poids <= 0) {
        notify_warn(paste(
          "Au moins un poids doit être strictement positif —",
          "réglez les curseurs puis recalculez."))
        return(tibble::tibble())
      }
      w_tpr        <- p_tpr / total_poids
      w_croissance <- p_croissance / total_poids
      w_mortalite  <- p_mortalite / total_poids
      w_incidence  <- p_incidence / total_poids

      tryCatch(
        # Calcul par district
        d |>
          dplyr::arrange(district_id, date) |>
          dplyr::group_by(district_id) |>
          dplyr::mutate(
            # Lag 1 période (pas 7 — évite NA systématiques)
            croissance_cas = dplyr::if_else(
              dplyr::lag(cas_confirmes, 1) > 0,
              (cas_confirmes - dplyr::lag(cas_confirmes, 1)) /
                dplyr::lag(cas_confirmes, 1) * 100,
              NA_real_
            )
          ) |>
          dplyr::summarise(
            district_nom = dplyr::first(district_nom),
            region_nom   = dplyr::first(region_nom),
            latitude     = dplyr::first(latitude),
            longitude    = dplyr::first(longitude),
            population   = dplyr::first(population_totale),

            # Indicateurs (NA explicite si colonne vide/absente — jamais 0)
            tpr_moyen = {
              x <- suppressWarnings(as.numeric(tpr))
              if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
            },
            croissance_moy = {
              x <- suppressWarnings(as.numeric(croissance_cas))
              if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
            },
            total_deces = {
              x <- suppressWarnings(as.numeric(deces))
              if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
            },
            total_cas   = {
              x <- suppressWarnings(as.numeric(cas_confirmes))
              if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
            },

            .groups = "drop"
          ) |>
          dplyr::mutate(
            # NA si donnée manquante (pas de 0 inventé)
            cfr       = dplyr::if_else(
              !is.na(total_cas) & total_cas > 0 & !is.na(total_deces),
              total_deces / total_cas, NA_real_),
            incidence = dplyr::if_else(
              !is.na(population) & population > 0 & !is.na(total_cas),
              total_cas / population * 1000, NA_real_),

            # Normaliser chaque indicateur (0-1) — NA conservé
            tpr_norm        = dplyr::if_else(is.na(tpr_moyen), NA_real_,
                                             pmin(tpr_moyen / 0.5, 1)),
            croissance_norm = dplyr::if_else(is.na(croissance_moy), NA_real_,
                                             pmin(pmax(croissance_moy, 0) / 100, 1)),
            mortalite_norm  = dplyr::if_else(is.na(cfr), NA_real_,
                                             pmin(cfr / 0.05, 1)),
            incidence_norm  = dplyr::if_else(is.na(incidence), NA_real_,
                                             pmin(incidence / 10, 1)),

            # Score composite : moyenne pondérée sur les dimensions
            # disponibles uniquement (aucune dimension manquante = 0)
            poids_dispo = w_tpr * (!is.na(tpr_norm)) +
                          w_croissance * (!is.na(croissance_norm)) +
                          w_mortalite * (!is.na(mortalite_norm)) +
                          w_incidence * (!is.na(incidence_norm)),
            score_risque = dplyr::if_else(
              poids_dispo > 0,
              (dplyr::coalesce(w_tpr * tpr_norm, 0) +
               dplyr::coalesce(w_croissance * croissance_norm, 0) +
               dplyr::coalesce(w_mortalite * mortalite_norm, 0) +
               dplyr::coalesce(w_incidence * incidence_norm, 0)) / poids_dispo,
              NA_real_
            ),

            # Niveau de risque
            niveau_risque = dplyr::case_when(
              is.na(score_risque) ~ "Non évaluable",
              score_risque >= 0.7 ~ "Critique",
              score_risque >= 0.5 ~ "Élevé",
              score_risque >= 0.3 ~ "Modéré",
              TRUE ~ "Faible"
            ),
            tpr_pct = dplyr::if_else(is.na(tpr_moyen), NA_real_,
                                     round(tpr_moyen * 100, 1))
          ) |>
          dplyr::arrange(dplyr::desc(score_risque)),
        error = function(e) {
          logger::log_error("[RISQUE] calcul des scores : {conditionMessage(e)}")
          notify_error(paste("Erreur du calcul de risque :", conditionMessage(e)))
          tibble::tibble()
        })
    })

    # Carte des risques
    output$carte_risque <- leaflet::renderLeaflet({
      d <- df_scores()
      validate_data(d, "Cliquez sur 'Calculer les scores' pour afficher la carte.",
                    min_n = 1L)
      d <- d[stats::complete.cases(d$longitude, d$latitude, d$score_risque), ]
      validate_data(d,
        "Aucune coordonnée géographique (latitude/longitude) ni score exploitable — carte indisponible, tableau consultable ci-dessous.",
        min_n = 1L)
      
      pal <- leaflet::colorNumeric(
        palette = c("#1C9950", "#f1c40f", "#e67e22", "#c0392b"),
        domain = c(0, 1)
      )
      
      leaflet::leaflet(d) |>
        leaflet::addProviderTiles(leaflet::providers$CartoDB.Positron) |>
        leaflet::addCircleMarkers(
          lng = ~longitude,
          lat = ~latitude,
          radius = ~8 + score_risque * 15,
          color = ~pal(score_risque),
          fillColor = ~pal(score_risque),
          fillOpacity = 0.8,
          popup = ~glue::glue(
            "<b>{echapper_html(district_nom)}</b><br>",
            "Score: {round(score_risque * 100, 1)}%<br>",
            "Niveau: {echapper_html(niveau_risque)}<br>",
            "TPR: {ifelse(is.na(tpr_pct), 'N/D', paste0(tpr_pct, '%'))}"
          )
        ) |>
        leaflet::addLegend(
          position = "bottomright",
          pal = pal,
          values = ~score_risque,
          title = "Score de risque",
          labFormat = leaflet::labelFormat(suffix = "%", transform = function(x) round(x * 100, 0))
        )
    })
    
    # Distribution des scores
    output$plot_distribution <- plotly::renderPlotly({
      d <- df_scores()
      validate_data(d, "Aucun score calculé.")
      d <- d[!is.na(d$score_risque), ]
      validate_data(d, "Aucun score exploitable sur ces données.")
      
      plotly::plot_ly(
        d,
        x = ~score_risque * 100,
        type = "histogram",
        nbinsx = 20,
        marker = list(color = "#e74c3c")
      ) |> plotly::layout(
        xaxis = list(title = "Score de risque (%)"),
        yaxis = list(title = "Nombre de districts")
      )
    })
    
    # Tableau des districts à risque
    output$table_risque <- DT::renderDT({
      d <- df_scores()
      validate_data(d, "Aucun score calculé.")
      
      d |>
        dplyr::select(
          District = district_nom,
          Region = region_nom,
          `Score (%)` = score_risque,
          Niveau = niveau_risque,
          TPR = tpr_moyen
        ) |>
        dplyr::mutate(
          `Score (%)` = ifelse(is.na(`Score (%)`), "N/D",
                               as.character(round(`Score (%)` * 100, 1))),
          TPR = ifelse(is.na(TPR), "N/D",
                       as.character(round(TPR * 100, 1)))
        ) |>
        head(20) |>
        DT::datatable(
          options = list(pageLength = 10),
          rownames = FALSE
        ) |>
        DT::formatStyle(
          "Niveau",
          backgroundColor = DT::styleEqual(
            c("Faible", "Modéré", "Élevé", "Critique"),
            c("#1C9950", "#f1c40f", "#e67e22", "#c0392b")
          ),
          color = DT::styleEqual(
            c("Faible", "Modéré", "Élevé", "Critique"),
            c("white", "#212529", "white", "white")
          )
        )
    })
  })
}
