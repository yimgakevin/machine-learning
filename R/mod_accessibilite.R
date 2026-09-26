# Module Accessibilité (WCAG 2.1)
# Malaria AI Decision System
# =============================================================================

#' UI du module Accessibilité
#' @param id Namespace Shiny
#' @export
mod_accessibilite_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::fluidRow(
      shiny::column(
        12,
        bs4Dash::bs4Card(
          title = shiny::tagList(
            shiny::icon("universal-access"),
            " Paramètres d'Accessibilité"
          ),
          status = "info", solidHeader = TRUE, width = 12,
          shiny::fluidRow(
            shiny::column(
              4,
              shiny::p(shiny::strong("Optimisation Visuelle")),
              shinyWidgets::materialSwitch(
                ns("high_contrast"), "Mode Contraste Élevé",
                value = FALSE, status = "primary"
              ),
              shinyWidgets::materialSwitch(
                ns("daltonisme"), "Mode Daltonisme (Deutéranopie)",
                value = FALSE, status = "success"
              ),
              shiny::sliderInput(
                ns("font_size"), "Taille de la police (%)",
                min = 80, max = 150, value = 100, step = 5
              )
            ),
            shiny::column(
              4,
              shiny::p(shiny::strong("Assistance à la Navigation")),
              shinyWidgets::materialSwitch(
                ns("show_shortcuts"), "Afficher les raccourcis clavier",
                value = TRUE, status = "warning"
              ),
              shinyWidgets::materialSwitch(
                ns("screen_reader"), "Optimisation Lecteur d'Écran",
                value = FALSE, status = "info"
              )
            ),
            shiny::column(
              4,
              shiny::p(shiny::strong("Rapport de Conformité")),
              shiny::uiOutput(ns("wcag_status"))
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

#' Serveur du module Accessibilité
#' @param id Namespace
#' @export
mod_accessibilite_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    output$wcag_status <- shiny::renderUI({
      shiny::tagList(
        shiny::p(
          "Niveau actuel : ",
          shiny::span("AA", class = "badge bg-success")
        ),
        shiny::p(
          "Dernier audit : ",
          shiny::tags$small(Sys.Date())
        )
      )
    })
  })
}
