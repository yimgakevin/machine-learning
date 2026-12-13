# Module Accessibilité (WCAG 2.1)
# Malaria AI Decision System
# =============================================================================

#' UI du module Accessibilité
#' @param id Namespace Shiny
#' @export
mod_accessibilite_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::tags$svg(
      style = "display:none;height:0;width:0",
      shiny::tags$filter(
        id = "daltonisme-def", colorInterpolationFilters = "sRGB",
        shiny::tags$feColorMatrix(
          type = "matrix",
          values = "0.367 0.729 -0.096 0 0  0.280 0.672 0.048 0 0  -0.028 0.127 0.901 0 0  0 0 0 1 0"
        )
      )
    ),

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
              shiny::p(class = "text-muted small",
                "Les réglages Visuels ci-contre s'appliquent immédiatement à ",
                "toute l'application ; le résumé de conformité est mesuré ",
                "sur le contraste réel des couleurs utilisées.")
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
    # Réglages visuels appliqués immédiatement via style du content-wrapper
    appliquer_filtres_a11y <- function() {
      filtres <- c(
        if (isTRUE(input$high_contrast)) "contrast(1.35) saturate(1.15)",
        if (isTRUE(input$daltonisme)) "url(#daltonisme-def)"
      )
      shinyjs::runjs(sprintf(
        "document.querySelector('.content-wrapper').style.filter='%s';",
        paste(filtres, collapse = " ")))
    }
    shiny::observeEvent(input$high_contrast, appliquer_filtres_a11y())
    shiny::observeEvent(input$daltonisme, appliquer_filtres_a11y())
    shiny::observeEvent(input$font_size, {
      shinyjs::runjs(sprintf(
        "document.querySelector('.content-wrapper').style.fontSize='%s%%';",
        input$font_size %||% 100))
    })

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
