# Module Carte Statique (ggplot2/sf)
# Malaria AI Decision System
# =============================================================================

#' UI du module Carte Statique
#' @param id Namespace Shiny
#' @export
mod_carte_statique_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::fluidRow(
      shiny::column(4,
        bs4Dash::bs4Card(
          title = "Configuration", status = "primary", width = 12,
          shiny::selectInput(
            ns("var_map"), "Variable à afficher",
            choices = c(
              "Cas confirmés" = "cas_confirmes",
              "Incidence / 1000" = "incidence",
              "TPR (%)" = "tpr",
              "Nombre de décès" = "deces"
            )
          ),
          shiny::selectInput(
            ns("palette"), "Palette de couleurs",
            choices = c("Viridis", "YlOrRd", "Blues", "Spectral")
          ),
          shiny::hr(),
          shiny::actionButton(
            ns("btn_export"), "Exporter l'image",
            icon = shiny::icon("download"),
            class = "btn-secondary btn-block"
          )
        )
      ),
      shiny::column(8,
        bs4Dash::bs4Card(
          title = "Aperçu de la carte statique de choroplèthes",
          status = "primary", solidHeader = TRUE, width = 12,
          shiny::plotOutput(ns("plot_map"), height = "700px")
        )
      )
    )
  )
}

# =============================================================================
# SERVEUR
# =============================================================================

#' Serveur du module Carte Statique
#' @param id Namespace
#' @param df Reactive — tibble de cas
#' @param con Connexion DuckDB
#' @export
mod_carte_statique_server <- function(id, df, con) {
  shiny::moduleServer(id, function(input, output, session) {
    # Suppréssion des alertes linter pour les variables globales
    district_id <- district_nom <- cas_confirmes <- deces <- tpr <- NULL

    # ── Données agrégées par district ────────────────────────────────────────
    data_district <- shiny::reactive({
      d <- df()
      if (nrow(d) == 0) return(NULL)

      d |>
        dplyr::group_by(district_id,
                        district_nom) |>
        dplyr::summarise(
          cas_confirmes = sum(cas_confirmes, na.rm = TRUE),
          deces = sum(deces, na.rm = TRUE),
          tpr = mean(tpr, na.rm = TRUE),
          .groups = "drop"
        )
    })

    # ── Rendu de la carte statique ──────────────────────────────────────────
    output$plot_map <- shiny::renderPlot({
      stats <- data_district()
      shiny::req(stats)

      ggplot2::ggplot(stats) +
        ggplot2::aes(x = district_nom,
                     y = cas_confirmes) +
        ggplot2::geom_col(fill = "#2c3e50") +
        ggplot2::theme_minimal() +
        ggplot2::labs(
          title = "Aperçu de la distribution par district",
          x = "District",
          y = input$var_map
        ) +
        ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45,
                                                           hjust = 1))
    })
  })
}
