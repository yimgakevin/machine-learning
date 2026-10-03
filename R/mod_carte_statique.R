# Module Carte Statique (choroplèthe sf/ggplot2 + export HD)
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
          shinyWidgets::pickerInput(
            ns("niveau"), "Niveau géographique",
            choices = c("Pays (monde)" = "pays", "Régions / districts" = "district")
          ),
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
          shiny::downloadButton(ns("carte_png"), "Exporter l'image (300 dpi)",
                                class = "btn-secondary btn-block")
        )
      ),
      shiny::column(8,
        bs4Dash::bs4Card(
          title = "Carte choroplèthe statique",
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
#' @param id Namespace Shiny
#' @param df Reactive — tibble de cas
#' @param con Connexion DuckDB
#' @export
mod_carte_statique_server <- function(id, df, con) {
  shiny::moduleServer(id, function(input, output, session) {
    district_id <- district_nom <- cas_confirmes <- deces <- tpr <- NULL

    dernier_plot <- shiny::reactiveVal(NULL)

    # ── Données agrégées ─────────────────────────────────────────────────────
    data_map <- shiny::reactive({
      d <- df()
      if (nrow(d) == 0) return(NULL)
      if (identical(input$niveau, "pays")) {
        agg <- agreger_par_pays(d)
        if (is.null(agg)) return(NULL)
        poly <- charger_polygones_gadm(1)
        joindre_pays_polygones(agg, poly)
      } else {
        # Niveau district : jointure par nom GADM quand possible
        agg <- d |>
          dplyr::group_by(district_id, district_nom) |>
          dplyr::summarise(
            cas_confirmes = sum(cas_confirmes, na.rm = TRUE),
            deces = sum(deces, na.rm = TRUE),
            tpr = mean(tpr, na.rm = TRUE),
            .groups = "drop"
          )
        poly <- charger_polygones_gadm(2)
        if (is.null(poly)) return(NULL)
        m <- merge(poly, agg, by.x = "NAME_2", by.y = "district_nom",
                   all = FALSE)
        if (nrow(m) == 0) NULL else m
      }
    })

    # ── Rendu ────────────────────────────────────────────────────────────────
    output$plot_map <- shiny::renderPlot({
      sf <- data_map()
      shiny::req(sf)
      var <- input$var_map
      if (!var %in% names(sf)) var <- "cas_confirmes"
      pal <- switch(input$palette,
        "Viridis" = ggplot2::scale_fill_viridis_c(option = "viridis"),
        "YlOrRd"  = ggplot2::scale_fill_gradient(low = "#fff7bc", high = "#d7301f"),
        "Blues"   = ggplot2::scale_fill_gradient(low = "#eff3ff", high = "#08519c"),
        ggplot2::scale_fill_distiller(palette = "Spectral")
      )

      p <- ggplot2::ggplot(sf) +
        ggplot2::geom_sf(ggplot2::aes(fill = .data[[var]]),
                         color = "#4a646e", linewidth = 0.15) +
        pal +
        ggplot2::labs(
          title = switch(var,
            "cas_confirmes" = "Cas confirmés cumulés",
            "deces"         = "Décès cumulés",
            "tpr"           = "TPR moyen",
            var),
          fill = var, caption = "Malaria AI Decision System — polygones GADM"
        ) +
        ggplot2::theme_minimal(base_size = 12) +
        ggplot2::theme(
          panel.grid = ggplot2::element_line(color = "#e8eff1"),
          plot.title = ggplot2::element_text(face = "bold")
        )
      dernier_plot(p)
      p
    })

    # ── Export haute résolution ──────────────────────────────────────────────
    output$carte_png <- shiny::downloadHandler(
      filename = function() sprintf("carte_malaria_%s_%s.png",
                                    input$niveau, format(Sys.Date(), "%Y%m%d")),
      content  = function(file) {
        ggplot2::ggsave(file, plot = dernier_plot(),
                        width = 12, height = 8, dpi = 300)
      }
    )
  })
}
