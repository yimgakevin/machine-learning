# Module Administration & Gestion Système
# Malaria AI Decision System
# =============================================================================

#' UI du module Administration
#' @param id Namespace Shiny
#' @export
mod_admin_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::fluidRow(
      shiny::column(3,
        bs4Dash::bs4Card(
          title = "Gestion Utilisateurs", status = "primary", width = 12,
          shiny::actionButton(
            ns("btn_new_user"), "Nouvel Utilisateur",
            icon = shiny::icon("user-plus"), class = "btn-primary btn-block"
          ),
          shiny::hr(),
          shinyWidgets::pickerInput(
            ns("admin_role_filter"), "Filtrer par rôle",
            choices = c("Admin", "Analyste", "Viewer")
          )
        )
      ),
      shiny::column(9,
        bs4Dash::bs4Card(
          title = "Logs Système & Audits",
          status = "gray", solidHeader = TRUE, width = 12,
          DT::DTOutput(ns("table_logs"))
        )
      )
    )
  )
}

# =============================================================================
# SERVEUR
# =============================================================================

#' Serveur du module Administration
#' @param id Namespace
#' @param rv_global ReactiveValues global
#' @param con Connexion DuckDB
#' @export
mod_admin_server <- function(id, rv_global, con) {
  shiny::moduleServer(id, function(input, output, session) {

    output$table_logs <- DT::renderDT({
      # Logs fictifs pour l'interface
      logs <- data.frame(
        Horodatage = Sys.time() - (1:10) * 3600,
        Utilisateur = c("admin", "analyste", "admin", "viewer"),
        Action = c("Connexion", "Export PDF", "Update DB", "Lecture"),
        Niveau = c("INFO", "INFO", "WARN", "INFO")
      )
      DT::datatable(logs, options = list(pageLength = 5))
    })
  })
}
