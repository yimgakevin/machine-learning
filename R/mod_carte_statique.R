# =============================================================================
# R/mod_carte_statique.R
# Module Carte Statique (ggplot2 pour export PDF/PNG)
# Malaria AI Decision System
# =============================================================================

#' UI du module Carte Statique
#' @param id Namespace Shiny
#' @export
mod_carte_statique_ui <- function(id) {
  ns <- shiny::NS(id)
  
  shiny::tagList(
    shiny::fluidRow(
      shiny::column(3,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("sliders"), " Options"),
          status = "primary", solidHeader = TRUE, width = 12,
          
          shinyWidgets::pickerInput(
            ns("var_carte"),
            "Variable",
            choices = c(
              "TPR" = "tpr",
              "Incidence / 1000" = "incidence_pour_1000",
              "Cas confirmés" = "cas_confirmes",
              "Décès" = "deces"
            ),
            selected = "tpr"
          ),
          
          shinyWidgets::pickerInput(
            ns("type_geom"),
            "Type de géométrie",
            choices = c(
              "Points" = "point",
              "Bubbles" = "bubble",
              "Voronoi" = "voronoi"
            ),
            selected = "bubble"
          ),
          
          shiny::hr(),
          
          shiny::sliderInput(
            ns("point_size"),
            "Taille des points",
            min = 1, max = 10, value = 4
          ),
          
          shinyWidgets::materialSwitch(
            ns("show_labels"),
            "Étiquettes",
            value = FALSE,
            status = "primary"
          ),
          
          shiny::hr(),
          
          shiny::downloadButton(
            ns("dl_pdf"),
            "Export PDF",
            class = "btn-outline-danger"
          ),
          
          shiny::br(), shiny::br(),
          
          shiny::downloadButton(
            ns("dl_png"),
            "Export PNG",
            class = "btn-outline-primary"
          )
        )
      ),
      
      shiny::column(9,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("map"), " Carte statique"),
          status = "success", solidHeader = TRUE, width = 12,
          
          shiny::plotOutput(ns("plot_carte"), height = "600px")
        )
      )
    )
  )
}

#' Serveur du module Carte Statique
#' @param id Namespace
#' @param df Reactive — tibble de cas
#' @param con Reactive — connexion DB
#' @export
mod_carte_statique_server <- function(id, df, con) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # Données agrégées
    df_districts <- shiny::reactive({
      d <- df()
      shiny::req(nrow(d) > 0)
      
      d |>
        dplyr::group_by(district_id, district_nom, region_nom, latitude, longitude) |>
        dplyr::summarise(
          cas_confirmes = sum(cas_confirmes, na.rm = TRUE),
          cas_testes = sum(cas_testes, na.rm = TRUE),
          deces = sum(deces, na.rm = TRUE),
          tpr = mean(tpr, na.rm = TRUE),
          incidence_pour_1000 = mean(incidence_pour_1000, na.rm = TRUE),
          population_totale = dplyr::first(population_totale),
          .groups = "drop"
        ) |>
        dplyr::filter(!is.na(latitude), !is.na(longitude))
    })
    
    # Plot réactif
    plot_carte <- shiny::reactive({
      d <- df_districts()
      var <- input$var_carte
      type <- input$type_geom
      
      shiny::req(nrow(d) > 0)
      
      # Labels
      label_var <- switch(var,
        tpr = "TPR (%)",
        incidence_pour_1000 = "Incidence / 1000",
        cas_confirmes = "Cas confirmés",
        deces = "Décès"
      )
      
      # Base du plot
      p <- ggplot2::ggplot(d, ggplot2::aes(
        x = longitude,
        y = latitude
      ))
      
      # Géométrie
      if (type == "point") {
        p <- p + ggplot2::geom_point(
          ggplot2::aes(color = .data[[var]]),
          size = input$point_size
        )
      } else if (type == "bubble") {
        p <- p + ggplot2::geom_point(
          ggplot2::aes(
            color = .data[[var]],
            size = .data[[var]]
          ),
          alpha = 0.7
        ) +
          ggplot2::scale_size_continuous(range = c(2, 15), guide = "none")
      } else if (type == "voronoi") {
        # Nécessite le package ggvoronoi
        p <- p + 
          ggplot2::geom_point(
            ggplot2::aes(color = .data[[var]]),
            size = 2,
            alpha = 0.5
          )
      }
      
      # Échelle de couleur
      if (var == "tpr") {
        p <- p + ggplot2::scale_color_gradientn(
          colors = c("#27ae60", "#f1c40f", "#e74c3c"),
          labels = scales::percent_format(),
          name = label_var
        )
      } else {
        p <- p + ggplot2::scale_color_gradientn(
          colors = c("#2ecc71", "#f39c12", "#c0392b"),
          name = label_var
        )
      }
      
      # Étiquettes
      if (input$show_labels) {
        p <- p + ggplot2::geom_text(
          ggplot2::aes(label = district_nom),
          size = 3,
          vjust = -1,
          check_overlap = TRUE
        )
      }
      
      # Thème et mise en forme
      p + 
        ggplot2::coord_quickmap() +
        ggplot2::labs(
          title = paste("Distribution du", label_var),
          subtitle = paste("Données agrégées par district"),
          x = "Longitude",
          y = "Latitude"
        ) +
        ggplot2::theme_minimal(base_size = 12) +
        ggplot2::theme(
          plot.title = ggplot2::element_text(face = "bold", size = 14),
          legend.position = "right"
        )
    })
    
    # Affichage
    output$plot_carte <- shiny::renderPlot({
      plot_carte()
    }, res = 96)
    
    # Export PDF
    output$dl_pdf <- shiny::downloadHandler(
      filename = function() glue::glue("carte_malaria_{Sys.Date()}.pdf"),
      content = function(file) {
        ggplot2::ggsave(
          file,
          plot = plot_carte(),
          device = "pdf",
          width = 12,
          height = 9
        )
      }
    )
    
    # Export PNG
    output$dl_png <- shiny::downloadHandler(
      filename = function() glue::glue("carte_malaria_{Sys.Date()}.png"),
      content = function(file) {
        ggplot2::ggsave(
          file,
          plot = plot_carte(),
          device = "png",
          width = 12,
          height = 9,
          dpi = 300
        )
      }
    )
  })
}
