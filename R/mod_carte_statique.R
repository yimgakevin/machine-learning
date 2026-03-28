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

          shinyWidgets::pickerInput(
            ns("palette_couleur"),
            shiny::tagList(shiny::icon("palette"), " Palette de couleurs"),
            choices = c(
              "Standard \u2014 Vert\u2013Jaune\u2013Rouge" = "standard",
              "Viridis \u2014 anti-daltonisme (WCAG)"     = "viridis",
              "OMS \u2014 Stratification risque paludisme" = "oms"
            ),
            selected = "standard",
            choicesOpt = list(
              subtext = c(
                "Classique \u00e9pid\u00e9mio",
                "Perceptuellement uniforme",
                "D\u2019apr\u00e8s la stratification risque OMS Afrique"
              )
            )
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
      
      # ── Échelle de couleur (3 palettes au choix) ─────────────────────────
      palette <- input$palette_couleur %||% "standard"
      p <- p + .scale_color_carte(palette, var, label_var)
      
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


# =============================================================================
# .scale_color_carte()
# Retourne la bonne ggplot2::scale_color_* selon la palette choisie
# =============================================================================

# Couleurs OMS WCAG-conformes (cohérentes avec mod_carte_interactive)
# Chaque couleur atteint ≥ 3:1 vs fond blanc (WCAG 1.4.11 Non-text Contrast)
.OMS_MALARIA_COLORS_GG <- c(
  "#81927B",   # Très faible — 3.32:1 vs blanc
  "#669C3D",   # Faible      — 3.29:1
  "#C78700",   # Modérée     — 3.05:1
  "#EF6F00",   # Élevée      — 3.02:1
  "#C0392B"    # Très élevée — 5.08:1
)

#' Construire le scale_color ggplot2 selon la palette et la variable
#' @param type "standard" | "viridis" | "oms"
#' @param var Nom de la variable cartographiée
#' @param label_var Libellé pour la légende
.scale_color_carte <- function(type, var, label_var) {
  lbl <- if (var == "tpr") scales::percent_format() else scales::label_comma()

  switch(type,

    "standard" = ggplot2::scale_color_gradientn(
      colors = if (var == "tpr") {
        c("#1C9950", "#f1c40f", "#e74c3c")   # Vert-Jaune-Rouge (TPR)
      } else {
        c("#2ecc71", "#D37C00", "#c0392b")   # Vert-Orange-Rouge (autres)
      },
      labels = lbl,
      name   = label_var
    ),

    "viridis"  = ggplot2::scale_color_viridis_c(
      option    = "viridis",
      direction = 1,
      labels    = lbl,
      name      = label_var
    ),

    "oms"      = ggplot2::scale_color_gradientn(
      colors = .OMS_MALARIA_COLORS_GG,
      labels = lbl,
      name   = label_var
    ),

    # fallback = standard
    ggplot2::scale_color_gradientn(
      colors = c("#2ecc71", "#D37C00", "#c0392b"),
      labels = lbl,
      name   = label_var
    )
  )
}
