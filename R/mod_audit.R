# =============================================================================
# R/mod_audit.R
# Module Audit Trail
# Malaria AI Decision System
# =============================================================================

#' UI du module Audit
#' @param id Namespace Shiny
#' @export
mod_audit_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::fluidRow(
      shiny::column(3,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("filter"), " Filtres"),
          status = "primary", solidHeader = TRUE, width = 12,
          
          shiny::dateRangeInput(
            ns("date_range"),
            "Période",
            start = Sys.Date() - 30,
            end = Sys.Date()
          ),
          
          shinyWidgets::pickerInput(
            ns("filtre_action"),
            "Type d'action",
            choices = c(
              "Toutes" = "all",
              "Import" = "IMPORT",
              "Modification" = "UPDATE",
              "Suppression" = "DELETE",
              "Connexion" = "LOGIN"
            ),
            selected = "all"
          ),
          shiny::hr(),
          
          shiny::actionButton(
            ns("btn_refresh"),
            "Actualiser",
            icon = shiny::icon("sync"),
            class = "btn-info btn-block"
          )
        )
      ),
      
      shiny::column(9,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("history"),
                                 " Historique des actions"),
          status = "info", solidHeader = TRUE, width = 12,
          DT::DTOutput(ns("table_audit"))
        )
      )
    ),
    
    shiny::fluidRow(
      shiny::column(6,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("chart-bar"), " Actions par type"),
          status = "success", solidHeader = TRUE, width = 12,
          plotly::plotlyOutput(ns("plot_actions"), height = "300px")
        )
      ),
      
      shiny::column(6,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("chart-line"),
                                 " Activité dans le temps"),
          status = "warning", solidHeader = TRUE, width = 12,
          plotly::plotlyOutput(ns("plot_temps"), height = "300px")
        )
      )
    )
  )
}

#' Serveur du module Audit
#' @param id Namespace
#' @param con Reactive — connexion DB
#' @export
mod_audit_server <- function(id, con) {
  shiny::moduleServer(id, function(input, output, session) {
    # Suppréssion des alertes linter pour les variables globales
    action <- NULL
    # Données d'audit
    audit_data <- shiny::reactive({
      input$btn_refresh
      
      # con est passé comme connexion DBI directe (et non un reactive),
      # cohérent avec les autres modules.
      c <- con
      shiny::req(!is.null(c), DBI::dbIsValid(c))
      # Récupérer les logs d'audit
      query <- "
        SELECT * FROM audit_log
        WHERE timestamp BETWEEN ? AND ?
        ORDER BY timestamp DESC
      "
      result <- tryCatch({
        DBI::dbGetQuery(c, query, params = list(
          as.character(input$date_range[1]),
          as.character(input$date_range[2])
        ))
      }, error = function(e) {
        # Si la table n'existe pas, retourner des données simulées
        data.frame(
          timestamp = Sys.time() - seq(0, 86400 * 7, length.out = 20),
          utilisateur = sample(c("admin", "analyste1", "analyste2"), 20,
                               replace = TRUE),
          action = sample(c("IMPORT", "LOGIN", "UPDATE"), 20, replace = TRUE),
          table_concernee = sample(c("cas_paludisme", "ref_districts", NA),
                                   20, replace = TRUE),
          details = "Action simulée pour démonstration",
          stringsAsFactors = FALSE
        )
      })
      
      # Filtrer par action
      if (input$filtre_action != "all") {
        result <- result |> dplyr::filter(action == input$filtre_action)
      }
      
      result
    })
    
    # Tableau d'audit
    output$table_audit <- DT::renderDT({
      d <- audit_data()
      if (nrow(d) == 0) {
        return(data.frame(Message = "Aucune entrée d'audit"))
      }
      
      d |>
        dplyr::mutate(
          timestamp = format(as.POSIXct(timestamp), "%d/%m/%Y %H:%M:%S")
        ) |>
        DT::datatable(
          options = list(pageLength = 15, scrollX = TRUE),
          rownames = FALSE
        )
    })
    
    # Plot actions par type
    output$plot_actions <- plotly::renderPlotly({
      d <- audit_data()
      
      if (nrow(d) == 0) {
        return(plotly::plot_ly() |> plotly::add_annotations(
          text = "Aucune donnée",
          showarrow = FALSE
        ))
      }
      
      df_plot <- d |>
        dplyr::count(action)
      
      plotly::plot_ly(
        df_plot,
        labels = ~action,
        values = ~n,
        type = "pie",
        marker = list(colors = c("#2980b9", "#1C9950", "#e67e22", "#c0392b"))
      )
    })
    
    # Plot activité dans le temps
    output$plot_temps <- plotly::renderPlotly({
      d <- audit_data()
      
      if (nrow(d) == 0) {
        return(plotly::plot_ly() |> plotly::add_annotations(
          text = "Aucune donnée",
          showarrow = FALSE
        ))
      }
      df_plot <- d |>
        dplyr::mutate(date = as.Date(timestamp)) |>
        dplyr::count(date)
      
      plotly::plot_ly(
        df_plot,
        x = ~date,
        y = ~n,
        type = "bar",
        marker = list(color = "#2980b9")
      ) |> plotly::layout(
        xaxis = list(title = ""),
        yaxis = list(title = "Nombre d'actions")
      )
    })
  })
}
