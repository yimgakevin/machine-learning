# mod_aide.R
# Module Aide, Documentation & Ressources

#' UI du module Aide
#' @param id Namespace Shiny
#' @export
mod_aide_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::fluidRow(
      shiny::column(4,
        bs4Dash::bs4Card(
          title = "Guide Utilisateur", status = "success", width = 12,
          shiny::h5("Introduction"),
          shiny::p("Le Malaria AI Decision System est une plateforme..."),
          shiny::h5("Fonctionnalités Clés"),
          shiny::tags$ul(
            shiny::tags$li("Prédictions de cas via XGBoost"),
            shiny::tags$li("Analyse de survie (Efficacité Thérapeutique)"),
            shiny::tags$li("Cartographie administrative multiniveaux")
          ),
          shiny::hr(),
          shiny::actionButton(
            ns("btn_walkthrough"), "Lancer le tour guidé",
            icon = shiny::icon("play-circle"), class = "btn-success btn-block"
          )
        )
      ),
      shiny::column(8,
        bs4Dash::bs4Card(
          title = "Ressources & Documentation OMS", status = "info", width = 12,
          shiny::tabsetPanel(
            shiny::tabPanel(
              "Protocoles",
              shiny::p(shiny::strong("Surveillance du paludisme")),
              shiny::tags$ul(
                shiny::tags$li(
                  shiny::tags$a(
                    href = paste0("https://www.who.int/publications/i/item/",
                                  "9789241565554"),
                    "Surveillance Systems (WHO)", target = "_blank"
                  )
                ),
                shiny::tags$li(
                  shiny::tags$a(
                    href = paste0("https://www.who.int/publications/i/item/",
                                  "9789241513104"),
                    "Stratification des zones (Transmission)", target = "_blank"
                  )
                )
              )
            ),
            shiny::tabPanel(
              "Assistance",
              shiny::p(shiny::strong("Support technique")),
              shiny::p("Contact : support@dsamid-malaria.org")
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

#' Serveur du module Aide
#' @param id Namespace
#' @export
mod_aide_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    # Logique d'affichage guidée
  })
}
