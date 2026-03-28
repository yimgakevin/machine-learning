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
                choices = c(
                  "Cas confirmés" = "cas_confirmes",
                  "TPR" = "tpr",
                  "Décès" = "deces",
                  "Guérisons" = "guerisons",
                  "Hospitalisations" = "cas_hospitalises"
                ),
                selected = "cas_confirmes"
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
                  "Tendance" = "trend",
                  "Moyenne mobile" = "ma",
                  "Année précédente" = "prev_year"
                ),
                selected = c("trend", "ma"),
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
          title = shiny::tagList(shiny::icon("table"), " Données détaillées"),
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
    
    # Données agrégées selon la granularité
    df_agg <- shiny::reactive({
      d <- df()
      shiny::req(nrow(d) > 0)
      
      gran <- granularite() %||% "month"
      
      d |>
        dplyr::mutate(
          periode = dplyr::case_when(
            gran == "day" ~ as.character(date),
            gran == "week" ~ as.character(lubridate::floor_date(date, "week")),
            gran == "month" ~ format(date, "%Y-%m"),
            gran == "year" ~ format(date, "%Y"),
            TRUE ~ format(date, "%Y-%m")
          ),
          annee = lubridate::year(date),
          mois = lubridate::month(date),
          semaine = lubridate::isoweek(date)
        ) |>
        dplyr::group_by(periode, annee, mois, semaine) |>
        dplyr::summarise(
          cas_confirmes = sum(cas_confirmes, na.rm = TRUE),
          cas_testes = sum(cas_testes, na.rm = TRUE),
          deces = sum(deces, na.rm = TRUE),
          guerisons = sum(guerisons, na.rm = TRUE),
          cas_hospitalises = sum(cas_hospitalises, na.rm = TRUE),
          tpr = mean(tpr, na.rm = TRUE),
          .groups = "drop"
        ) |>
        dplyr::arrange(periode)
    })
    
    # Graphique de tendance principale
    output$plot_tendance <- plotly::renderPlotly({
      d <- df_agg()
      var <- input$var_analyse
      shiny::req(nrow(d) > 0, var)
      
      # Calcul de la variable selon la méthode d'agrégation
      if (input$methode_agg == "sum") {
        d$y <- d[[var]]
      } else if (input$methode_agg == "mean") {
        d$y <- d[[var]]
      } else {
        d$y <- d[[var]]
      }
      
      # Moyenne mobile (7 périodes)
      if (nrow(d) >= 7) {
        d$ma <- zoo::rollmean(d$y, k = 7, fill = NA, align = "right")
      } else {
        d$ma <- NA
      }
      
      p <- plotly::plot_ly()
      
      # Barres pour les cas, ligne pour TPR
      if (var == "tpr") {
        p <- p |> plotly::add_lines(
          data = d, x = ~periode, y = ~y * 100,
          line = list(color = "#c0392b", width = 2),
          name = "TPR (%)",
          hovertemplate = "%{x}<br>TPR: %{y:.1f}%<extra></extra>"
        )
      } else {
        p <- p |> plotly::add_bars(
          data = d, x = ~periode, y = ~y,
          marker = list(color = "#2980b9"),
          name = names(which(c(
            cas_confirmes = "Cas confirmés", tpr = "TPR",
            deces = "Décès", guerisons = "Guérisons",
            cas_hospitalises = "Hospitalisations"
          ) == var)),
          hovertemplate = "%{x}<br>Valeur: %{y:,}<extra></extra>"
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
          title = ifelse(var == "tpr", "TPR (%)", "Nombre"),
          type = ifelse(input$log_scale, "log", "linear")
        ),
        hovermode = "x unified",
        legend = list(orientation = "h", y = -0.2)
      )
    })
    
    # Saisonnalité
    output$plot_saisonnalite <- plotly::renderPlotly({
      d <- df()
      shiny::req(nrow(d) > 0)
      
      var <- input$var_analyse
      type <- input$saison_type
      
      if (type == "month") {
        df_season <- d |>
          dplyr::group_by(mois = lubridate::month(date, label = TRUE, abbr = TRUE)) |>
          dplyr::summarise(
            valeur = sum(.data[[var]], na.rm = TRUE),
            .groups = "drop"
          )
        
        x_title <- "Mois"
        x_vals <- df_season$mois
      } else {
        df_season <- d |>
          dplyr::group_by(semaine = lubridate::isoweek(date)) |>
          dplyr::summarise(
            valeur = sum(.data[[var]], na.rm = TRUE),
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
      d <- df()
      shiny::req(nrow(d) > 0)
      
      var <- input$var_analyse
      
      df_year <- d |>
        dplyr::mutate(
          annee = lubridate::year(date),
          mois = lubridate::month(date)
        ) |>
        dplyr::group_by(annee, mois) |>
        dplyr::summarise(valeur = sum(.data[[var]], na.rm = TRUE), .groups = "drop")
      
      annees <- unique(df_year$annee)
      
      p <- plotly::plot_ly()
      
      couleurs <- RColorBrewer::brewer.pal(min(length(annees), 8), "Set1")
      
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
      
      d |>
        dplyr::select(periode, cas_confirmes, cas_testes, tpr, deces, guerisons) |>
        dplyr::mutate(tpr = round(tpr * 100, 2)) |>
        DT::datatable(
          options = list(pageLength = 25, scrollX = TRUE),
          colnames = c("Période", "Cas confirmés", "Cas testés", "TPR (%)", "Décès", "Guérisons")
        )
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
