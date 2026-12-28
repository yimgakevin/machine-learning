# =============================================================================
# R/mod_stats_descriptives.R
# Module Statistiques Descriptives
# Malaria AI Decision System
# =============================================================================

#' UI du module Statistiques Descriptives
#' @param id Namespace Shiny
#' @export
mod_stats_descriptives_ui <- function(id) {
  ns <- shiny::NS(id)
  
  shiny::tagList(
    shiny::fluidRow(
      shiny::column(3,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("filter"), " Variables"),
          status = "primary", solidHeader = TRUE, width = 12,
          
          shiny::uiOutput(ns("var_select_ui")),
          
          shinyWidgets::pickerInput(
            ns("var_group"),
            "Variable de groupement",
            choices = c("Aucune" = "none"), # Mis à jour par le serveur
            selected = "none",
            options = list(`live-search` = TRUE)
          ),
          
          shiny::hr(),
          
          shinyWidgets::materialSwitch(
            ns("show_outliers"),
            "Afficher outliers",
            value = TRUE,
            status = "primary"
          )
        )
      ),
      
      shiny::column(9,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("calculator"), " Statistiques récapitulatives"),
          status = "info", solidHeader = TRUE, width = 12,
          
          shiny::uiOutput(ns("stats_summary"))
        )
      )
    ),
    
    shiny::fluidRow(
      shiny::column(6,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("chart-bar"), " Distribution"),
          status = "success", solidHeader = TRUE, width = 12,
          plotly::plotlyOutput(ns("plot_distribution"), height = "350px")
        )
      ),
      
      shiny::column(6,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("box"), " Boxplot par groupe"),
          status = "warning", solidHeader = TRUE, width = 12,
          plotly::plotlyOutput(ns("plot_boxplot"), height = "350px")
        )
      )
    ),
    
    shiny::fluidRow(
      shiny::column(12,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("table"), " Tableau statistique détaillé"),
          status = "secondary", solidHeader = FALSE, width = 12,
          collapsible = TRUE,
          DT::DTOutput(ns("table_stats"))
        )
      )
    )
  )
}

#' Serveur du module Statistiques Descriptives
#' @param id Namespace
#' @param df Reactive — tibble de cas
#' @export
mod_stats_descriptives_server <- function(id, df, df_individuel = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # Préférer les données individuelles (plus riches) quand disponibles
    df_filtered <- shiny::reactive({
      d_indiv <- if (!is.null(df_individuel)) df_individuel() else tibble::tibble()
      d <- if (!is.null(d_indiv) && nrow(d_indiv) > 0) d_indiv else df()
      shiny::req(nrow(d) > 0)
      d
    })

    # Variables numériques dynamiques
    output$var_select_ui <- shiny::renderUI({
      d <- df_filtered()
      shiny::req(nrow(d) > 0)

      cols_num <- names(d)[sapply(d, is.numeric)]
      if (length(cols_num) == 0) cols_num <- c("(aucune variable numérique)" = "")

      shinyWidgets::pickerInput(
        ns("var_select"),
        "Variable quantitative",
        choices = cols_num,
        selected = cols_num[1],
        options = list(`live-search` = TRUE)
      )
    })
    
    # Mise à jour de la variable de groupement
    shiny::observeEvent(df_filtered(), sans_erreur(function() {
      d <- df_filtered()
      shiny::req(nrow(d) > 0)
      cols_cat <- names(d)[sapply(d, function(x) is.character(x) || is.factor(x))]
      choices_grp <- c("Aucune" = "none", cols_cat)
      shinyWidgets::updatePickerInput(session, "var_group", choices = choices_grp, selected = "none")
    }, session, titre = "Mise à jour du groupement impossible",
      contexte = "[STATS-DESC] groupement"))
    
    # Statistiques récapitulatives
    output$stats_summary <- shiny::renderUI({
      d <- df_filtered()
      var <- input$var_select
      shiny::req(var)
      
      x <- d[[var]]
      
      stats <- stats_desc(x)
      
      # Test de normalité
      norm_test <- test_normalite(x)
      
      shiny::fluidRow(
        shiny::column(2, bs4Dash::bs4ValueBox(
          value = fmt_nombre(stats$moyenne),
          subtitle = "Moyenne",
          icon = shiny::icon("chart-line"),
          color = "primary"
        )),
        shiny::column(2, bs4Dash::bs4ValueBox(
          value = fmt_nombre(stats$mediane),
          subtitle = "Médiane",
          icon = shiny::icon("align-center"),
          color = "info"
        )),
        shiny::column(2, bs4Dash::bs4ValueBox(
          value = fmt_nombre(stats$ecart_type),
          subtitle = "Écart-type",
          icon = shiny::icon("arrows-alt-h"),
          color = "warning"
        )),
        shiny::column(2, bs4Dash::bs4ValueBox(
          value = paste0(fmt_nombre(stats$min), " - ", fmt_nombre(stats$max)),
          subtitle = "Min - Max",
          icon = shiny::icon("ruler"),
          color = "success"
        )),
        shiny::column(2, bs4Dash::bs4ValueBox(
          value = fmt_nombre(stats$n),
          subtitle = "N observations",
          icon = shiny::icon("database"),
          color = "secondary"
        )),
        shiny::column(2, bs4Dash::bs4ValueBox(
          value = if (is.na(norm_test$normal)) "N/D"
                  else if (isTRUE(norm_test$normal)) "Normale" else "Non normale",
          subtitle = if (is.na(norm_test$p_value)) "p = N/D"
                     else paste0("p = ", round(norm_test$p_value, 3)),
          icon = shiny::icon("chart-area"),
          color = if (is.na(norm_test$normal)) "secondary"
                  else if (isTRUE(norm_test$normal)) "success" else "danger"
        ))
      )
    })
    
    # Distribution
    output$plot_distribution <- plotly::renderPlotly({
      d <- df_filtered()
      var <- input$var_select
      shiny::req(var)
      
      x <- d[[var]]
      shiny::validate(shiny::need(
        !is.null(x) && any(!is.na(x)),
        "Variable non renseignée sur ces données : distribution non calculable."
      ))
      
      plotly::plot_ly(
        x = ~x,
        type = "histogram",
        nbinsx = 30,
        marker = list(color = "#2980b9", line = list(color = "white", width = 1))
      ) |> plotly::layout(
        xaxis = list(title = var),
        yaxis = list(title = "Fréquence"),
        bargap = 0.1
      )
    })
    
    # Boxplot par groupe
    output$plot_boxplot <- plotly::renderPlotly({
      d <- df_filtered()
      var <- input$var_select
      group <- input$var_group
      shiny::req(var)
      
      if (group == "none") {
        # Boxplot simple
        plotly::plot_ly(
          y = d[[var]],
          type = "box",
          boxpoints = ifelse(input$show_outliers, "outliers", FALSE),
          marker = list(color = "#c0392b"),
          line = list(color = "#c0392b")
        ) |> plotly::layout(
          yaxis = list(title = var)
        )
      } else {
        # Boxplot par groupe
        if (!group %in% names(d)) {
          return(plotly::plot_ly() |> plotly::add_annotations(
            text = "Variable de groupement non disponible",
            showarrow = FALSE
          ))
        }
        
        df_box <- d |>
          dplyr::group_by(groupe = .data[[group]]) |>
          dplyr::summarise(
            y = list(.data[[var]]),
            .groups = "drop"
          )
        
        p <- plotly::plot_ly()
        
        for (i in seq_len(nrow(df_box))) {
          p <- p |> plotly::add_boxplot(
            y = df_box$y[[i]],
            name = as.character(df_box$groupe[i]),
            boxpoints = ifelse(input$show_outliers, "outliers", FALSE)
          )
        }
        
        p |> plotly::layout(
          yaxis = list(title = var),
          showlegend = FALSE
        )
      }
    })
    
    # Tableau statistique détaillé
    output$table_stats <- DT::renderDT({
      d <- df_filtered()
      var <- input$var_select
      group <- input$var_group
      shiny::req(var)
      
      if (group == "none") {
        # Stats globales
        stats <- stats_desc(d[[var]])
        df_stats <- data.frame(
          Statistique = c("N", "Moyenne", "Médiane", "Écart-type", 
                          "Min", "Max", "Q25", "Q75"),
          Valeur = c(
            stats$n, round(stats$moyenne, 3), round(stats$mediane, 3),
            round(stats$ecart_type, 3), round(stats$min, 3),
            round(stats$max, 3), round(stats$q25, 3), round(stats$q75, 3)
          )
        )
      } else {
        # Stats par groupe
        if (!group %in% names(d)) {
          return(data.frame(Message = "Variable de groupement non disponible"))
        }
        
        df_stats <- d |>
          dplyr::group_by(Groupe = .data[[group]]) |>
          dplyr::summarise(
            N = dplyr::n(),
            Moyenne = round(mean(.data[[var]], na.rm = TRUE), 3),
            Mediane = round(median(.data[[var]], na.rm = TRUE), 3),
            `Ecart-type` = round(sd(.data[[var]], na.rm = TRUE), 3),
            Min = round(min(.data[[var]], na.rm = TRUE), 3),
            Max = round(max(.data[[var]], na.rm = TRUE), 3),
            .groups = "drop"
          )
      }
      
      DT::datatable(df_stats, options = list(pageLength = 15))
    })
  })
}
