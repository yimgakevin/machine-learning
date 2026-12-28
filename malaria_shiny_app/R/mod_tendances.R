# =============================================================================
# R/mod_tendances.R
# Module Tendances Temporelles
# Malaria AI Decision System
# =============================================================================

#' UI du module Tendances
#' @param id Namespace Shiny
#' @export
mod_tendances_ui <- function(id) {
  ns <- shiny::NS(id)
  
  shiny::tagList(
    shiny::fluidRow(
      # Contrôles
      shiny::column(12,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("sliders"), " Paramètres d'analyse"),
          status = "primary", solidHeader = TRUE, width = 12,
          
          shiny::fluidRow(
            shiny::column(3,
              shinyWidgets::pickerInput(
                ns("var_analyse"),
                "Variable à analyser",
                choices = NULL, # Peuplé dynamiquement
                options = list(`live-search` = TRUE)
              )
            ),
            shiny::column(3,
              shinyWidgets::pickerInput(
                ns("methode_agg"),
                "Agrégation",
                choices = c(
                  "Somme" = "sum",
                  "Moyenne" = "mean",
                  "Médiane" = "median"
                ),
                selected = "sum"
              )
            ),
            shiny::column(3,
              shinyWidgets::checkboxGroupButtons(
                ns("comparaison"),
                "Afficher",
                choices = c(
                  "Moyenne mobile" = "ma"
                ),
                selected = "ma",
                justified = TRUE
              )
            ),
            shiny::column(3,
              shinyWidgets::materialSwitch(
                ns("log_scale"),
                "Échelle logarithmique",
                value = FALSE,
                status = "primary"
              )
            )
          )
        )
      )
    ),
    
    shiny::fluidRow(
      # Graphique principal
      shiny::column(12,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("chart-line"), " Évolution temporelle"),
          status = "info", solidHeader = TRUE, width = 12,
          
          shiny::div(
            class = "d-flex justify-content-end mb-2",
            shinyWidgets::downloadBttn(
              ns("dl_tendance"),
              "Export CSV",
              style = "minimal",
              size = "sm",
              color = "primary"
            )
          ),
          
          plotly::plotlyOutput(ns("plot_tendance"), height = "450px")
        )
      )
    ),
    
    shiny::fluidRow(
      # Saisonnalité
      shiny::column(6,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("calendar-alt"), " Saisonnalité"),
          status = "success", solidHeader = TRUE, width = 12,
          
          shiny::fluidRow(
            shiny::column(6,
              shinyWidgets::radioGroupButtons(
                ns("saison_type"),
                "Type",
                choices = c("Mensuelle" = "month", "Hebdomadaire" = "week"),
                selected = "month",
                justified = TRUE
              )
            )
          ),
          
          plotly::plotlyOutput(ns("plot_saisonnalite"), height = "350px")
        )
      ),
      
      # Comparaison annuelle
      shiny::column(6,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("balance-scale"), " Comparaison inter-annuelle"),
          status = "warning", solidHeader = TRUE, width = 12,
          plotly::plotlyOutput(ns("plot_comparaison_annee"), height = "400px")
        )
      )
    ),
    
    shiny::fluidRow(
      # Tableau des données
      shiny::column(12,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("table"), " Données agrégées"),
          status = "secondary", solidHeader = FALSE, width = 12,
          collapsible = TRUE, collapsed = TRUE,
          DT::DTOutput(ns("table_donnees"))
        )
      )
    )
  )
}

#' Serveur du module Tendances
#' @param id Namespace
#' @param df Reactive — tibble de cas
#' @param granularite Reactive — granularité temporelle
#' @export
mod_tendances_server <- function(id, df, granularite) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # ── Peuplement dynamique ────────────────────────────────────────────────
    shiny::observe(sans_erreur(function() {
      d <- df()
      shiny::req(is.data.frame(d), nrow(d) > 0)
      cols_num <- names(d)[sapply(d, is.numeric)]
      
      shinyWidgets::updatePickerInput(
        session, "var_analyse",
        choices = cols_num,
        selected = intersect(c("cas_confirmes", "deces", "tpr", cols_num[1]), cols_num)[1]
      )
    }, session, titre = "Mise à jour des variables impossible",
      contexte = "[TENDANCES] variables"))

    # Données préparées avec marqueurs temporels
    df_base <- shiny::reactive({
      d <- df()
      shiny::validate(shiny::need(
        is.data.frame(d) && nrow(d) > 0,
        "Aucune donnée disponible. Importez un jeu de données."
      ))
      
      # Si pas de colonne date, chercher une alternative
      date_col <- intersect(c("date", "date_consultation", "date_inclusion"), names(d))[1]
      shiny::validate(shiny::need(
        length(date_col) == 1L && !is.na(date_col),
        "Aucune colonne de date exploitable : tendances non calculables."
      ))
      
      gran <- tryCatch(granularite(), error = function(e) "month") %||% "month"
      
      dtv <- suppressWarnings(as.Date(d[[date_col]]))
      shiny::validate(shiny::need(
        any(!is.na(dtv)),
        "Aucune date valide dans les données : tendances non calculables."
      ))
      d$.date_tmp <- dtv
      d <- d[!is.na(d$.date_tmp), , drop = FALSE]
      # Calcul vectorise hors mutate (evite le case_when a condition scalaire,
      # deprecie dans dplyr 1.2)
      d$periode <- switch(
        gran,
        day = as.character(d$.date_tmp),
        week = as.character(lubridate::floor_date(d$.date_tmp, "week")),
        month = format(d$.date_tmp, "%Y-%m"),
        year = format(d$.date_tmp, "%Y"),
        format(d$.date_tmp, "%Y-%m")
      )
      d |>
        dplyr::mutate(
          annee = lubridate::year(.date_tmp),
          mois = lubridate::month(.date_tmp),
          semaine = lubridate::isoweek(.date_tmp)
        )
    })

    # Données agrégées selon la granularité (sur toutes les vars numériques)
    df_agg <- shiny::reactive({
      d <- df_base()
      methode <- input$methode_agg %||% "sum"
      
      agg_func <- function(x) {
        if (length(x) == 0 || all(is.na(x))) return(NA_real_)
        switch(methode,
          sum    = sum(x, na.rm = TRUE),
          mean   = mean(x, na.rm = TRUE),
          median = stats::median(x, na.rm = TRUE)
        )
      }
      
      d |>
        dplyr::group_by(periode, annee, mois, semaine) |>
        dplyr::summarise(
          dplyr::across(where(is.numeric), agg_func),
          .groups = "drop"
        ) |>
        dplyr::arrange(periode)
    })
    
    # Graphique de tendance principale
    output$plot_tendance <- plotly::renderPlotly({
      d <- df_agg()
      var <- input$var_analyse
      shiny::validate(
        shiny::need(nrow(d) > 0, "Aucune donnée agrégée disponible."),
        shiny::need(is.character(var) && length(var) == 1L &&
                      var %in% names(d),
                    "Sélectionnez une variable numérique à analyser."),
        shiny::need(any(!is.na(d[[var]])),
                    "Variable entièrement vide : tendance non calculable.")
      )
      
      # Calcul dynamique selon la sélection
      d$y <- d[[var]]
      
      # Moyenne mobile (7 périodes)
      if (nrow(d) >= 7) {
        d$ma <- zoo::rollapply(
          d$y, width = 7, fill = NA, align = "right",
          FUN = function(z) if (all(is.na(z))) NA_real_
                            else mean(z, na.rm = TRUE)
        )
      } else {
        d$ma <- rep(NA_real_, nrow(d))
      }
      
      p <- plotly::plot_ly()
      
      # Barres / Lignes (TPR et Taux en lignes, reste en barres)
      is_rate <- grepl("tpr|taux|rate|pct|pourcentage", tolower(var))
      
      if (is_rate) {
        p <- p |> plotly::add_lines(
          data = d, x = ~periode, y = ~y,
          line = list(color = "#c0392b", width = 2),
          name = var,
          hovertemplate = "%{x}<br>Valeur: %{y:.2f}<extra></extra>"
        )
      } else {
        p <- p |> plotly::add_bars(
          data = d, x = ~periode, y = ~y,
          marker = list(color = "#2980b9"),
          name = var,
          hovertemplate = "%{x}<br>Valeur: %{y:,.2f}<extra></extra>"
        )
      }
      
      # Moyenne mobile
      if ("ma" %in% input$comparaison && !all(is.na(d$ma))) {
        p <- p |> plotly::add_lines(
          data = d, x = ~periode, y = ~ma * ifelse(var == "tpr", 100, 1),
          line = list(color = "#e67e22", width = 2, dash = "dash"),
          name = "Moyenne mobile (7)",
          hovertemplate = "%{x}<br>MM7: %{y:.1f}<extra></extra>"
        )
      }
      
      p |> plotly::layout(
        xaxis = list(title = "", tickangle = -45),
        yaxis = list(
          title = var,
          type = ifelse(input$log_scale, "log", "linear")
        ),
        hovermode = "x unified",
        legend = list(orientation = "h", y = -0.2)
      )
    })
    
    # Saisonnalité
    output$plot_saisonnalite <- plotly::renderPlotly({
      d <- df_base()
      shiny::req(nrow(d) > 0)
      
      var <- input$var_analyse
      type <- input$saison_type
      methode <- input$methode_agg %||% "sum"
      shiny::validate(
        shiny::need(is.character(var) && length(var) == 1L &&
                      var %in% names(d),
                    "Sélectionnez une variable numérique à analyser."),
        shiny::need(any(!is.na(d[[var]])),
                    "Variable entièrement vide : saisonnalité non calculable.")
      )
      
      agg_func <- function(x) {
        if (length(x) == 0 || all(is.na(x))) return(NA_real_)
        switch(methode,
          sum    = sum(x, na.rm = TRUE),
          mean   = mean(x, na.rm = TRUE),
          median = stats::median(x, na.rm = TRUE)
        )
      }
      
      if (type == "month") {
        df_season <- d |>
          dplyr::group_by(mois = lubridate::month(.date_tmp, label = TRUE, abbr = TRUE)) |>
          dplyr::summarise(
            valeur = agg_func(.data[[var]]),
            .groups = "drop"
          )
        
        x_title <- "Mois"
        x_vals <- df_season$mois
      } else {
        df_season <- d |>
          dplyr::group_by(semaine = lubridate::isoweek(.date_tmp)) |>
          dplyr::summarise(
            valeur = agg_func(.data[[var]]),
            .groups = "drop"
          )
        
        x_title <- "Semaine"
        x_vals <- df_season$semaine
      }
      
      plotly::plot_ly(
        df_season,
        x = ~x_vals,
        y = ~valeur,
        type = "bar",
        marker = list(color = "#1C9950")
      ) |> plotly::layout(
        xaxis = list(title = x_title),
        yaxis = list(title = "Total"),
        showlegend = FALSE
      )
    })
    
    # Comparaison inter-annuelle
    output$plot_comparaison_annee <- plotly::renderPlotly({
      d <- df_base()
      shiny::req(nrow(d) > 0)
      
      var <- input$var_analyse
      methode <- input$methode_agg %||% "sum"
      shiny::validate(
        shiny::need(is.character(var) && length(var) == 1L &&
                      var %in% names(d),
                    "Sélectionnez une variable numérique à analyser."),
        shiny::need(any(!is.na(d[[var]])),
                    "Variable entièrement vide : comparaison annuelle non calculable.")
      )
      
      agg_func <- function(x) {
        if (length(x) == 0 || all(is.na(x))) return(NA_real_)
        switch(methode,
          sum    = sum(x, na.rm = TRUE),
          mean   = mean(x, na.rm = TRUE),
          median = stats::median(x, na.rm = TRUE)
        )
      }
      
      df_year <- d |>
        dplyr::group_by(annee, mois) |>
        dplyr::summarise(valeur = agg_func(.data[[var]]), .groups = "drop")
      
      annees <- unique(df_year$annee)
      
      p <- plotly::plot_ly()
      
      couleurs <- RColorBrewer::brewer.pal(max(3L, min(length(annees), 8)), "Set1")
      
      for (i in seq_along(annees)) {
        df_annee <- df_year |> dplyr::filter(annee == annees[i])
        
        p <- p |> plotly::add_lines(
          data = df_annee,
          x = ~mois,
          y = ~valeur,
          name = as.character(annees[i]),
          line = list(color = couleurs[i], width = 2)
        )
      }
      
      p |> plotly::layout(
        xaxis = list(title = "Mois", tickvals = 1:12),
        yaxis = list(title = "Valeur"),
        legend = list(orientation = "h", y = -0.2)
      )
    })
    
    # Tableau des données
    output$table_donnees <- DT::renderDT({
      d <- df_agg()
      shiny::req(nrow(d) > 0)
      var <- input$var_analyse
      shiny::validate(shiny::need(
        is.character(var) && length(var) == 1L && var %in% names(d),
        "Sélectionnez une variable numérique à afficher."
      ))
      
      d |>
        dplyr::select(periode, annee, mois, semaine, dplyr::all_of(var)) |>
        DT::datatable(
          options = list(pageLength = 25, scrollX = TRUE),
          rownames = FALSE
        ) |>
        DT::formatRound(columns = var, digits = 2)
    })
    
    # Export CSV
    output$dl_tendance <- shiny::downloadHandler(
      filename = function() glue::glue("tendances_{Sys.Date()}.csv"),
      content = function(file) {
        readr::write_csv(df_agg(), file)
      }
    )
  })
}
