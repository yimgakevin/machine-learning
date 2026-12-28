# Module Carte Statique (choroplèthe sf/ggplot2 + export HD 300 dpi)
# Niveau pays (GADM L1) ou districts (GADM L2, jointure spatiale
# point-dans-polygone — indépendante des noms de districts).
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
            choices = c("Districts (choroplèthe)" = "district",
                        "Pays (monde)" = "pays")
          ),
          shiny::selectInput(
            ns("var_map"), "Indicateur à afficher",
            choices = c(
              "Cas confirmés" = "pos",
              "Consultations" = "consult",
              "TPR (%)" = "tpr",
              "Nombre de décès" = "deces"
            ),
            selected = "pos"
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
mod_carte_statique_server <- function(id, df, con, rv_global = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    onglet_actif <- function() {
      is.null(rv_global) ||
        "carte_statique" %in% (rv_global$visited_tabs %||% c())
    }

    dernier_plot <- shiny::reactiveVal(NULL)

    # ── Données agrégées — jointures GADM async dans un worker ──────────────
    # Le chargement des polygones + la jointure spatiale bloqueraient le
    # thread principal (websocket mort au login) : future_promise obligatoire.
    data_map <- shiny::reactiveVal(NULL)
    data_niveau <- shiny::reactiveVal("district")
    csm_running <- shiny::reactiveVal(FALSE)
    csm_pending <- shiny::reactiveVal(FALSE)
    csm_trigger <- shiny::reactiveVal(0L)

    shiny::observeEvent(list(df(), input$niveau, csm_trigger()), sans_erreur(function() {
      if (!onglet_actif()) return()
      d <- df()
      if (!is.data.frame(d) || nrow(d) == 0) {
        csm_pending(FALSE); data_map(NULL); return()
      }
      # Une demande arrive pendant qu'un worker tourne (ex : bascule
      # district → pays immédiate) : mémoriser et relancer dès la fin du
      # calcul en cours, sinon la dernière sélection serait perdue.
      if (isTRUE(csm_running())) { csm_pending(TRUE); return() }
      niveau <- input$niveau %||% "district"

      csm_running(TRUE)
      future_promise_isole({
        if (identical(niveau, "pays")) {
          agg <- agreger_par_pays(d)
          if (is.null(agg)) return(NULL)
          poly <- charger_polygones_gadm(1)
          sf <- joindre_pays_polygones(agg, poly)
          if (is.null(sf)) return(NULL)
          # normaliser les colonnes d'indicateurs
          sf$pos <- sf$cas_confirmes
          sf$consult <- sf$consultations %||% NA_real_
          sf$deces <- sf$deces
          sf$tpr <- 100 * (sf$tpr_moyen %||% NA_real_)
          sf
        } else {
          poly <- charger_polygones_gadm(2)
          if (is.null(poly)) return(NULL)
          sf <- agreger_districts_polygones(d, poly)
          if (is.null(sf)) return(NULL)
          sf$pos <- sf$Positifs
          sf$consult <- sf$Consultations
          sf$deces <- sf$Deces
          sf$tpr <- sf$Tpr
          sf
        }
      }, seed = TRUE) |>
        promises::then(
          onFulfilled = promises_sans_risque(function(sf) {
            csm_running(FALSE)
            if (!is.null(sf)) data_niveau(niveau)
            data_map(sf)
            if (isTRUE(csm_pending())) {
              csm_pending(FALSE)
              csm_trigger(csm_trigger() + 1L)
            }
          }),
          onRejected = promises_sans_risque(function(e) {
            csm_running(FALSE)
            csm_pending(FALSE)
            logger::log_error("[CARTE-STATIQUE] worker : {conditionMessage(e)}")
          })
        )
    }, contexte = "[CARTE-STATIQUE] jointure"))

    # ── Rendu ────────────────────────────────────────────────────────────────
    output$plot_map <- shiny::renderPlot({
      sf <- data_map()
      shiny::req(sf)
      var <- input$var_map
      if (!var %in% names(sf)) var <- "pos"
      var_label <- switch(var,
        pos = "Cas confirmés", consult = "Consultations",
        tpr = "TPR (%)", deces = "Décès")
      vals <- as.numeric(sf[[var]])
      shiny::validate(shiny::need(
        any(!is.na(vals)),
        "Indicateur non disponible pour ce niveau."))
      # garder les polygones avec valeurs (les vides restent en fond clair)
      sf_plot <- sf[!is.na(vals), , drop = FALSE]
      sf_fond <- sf[is.na(vals), , drop = FALSE]

      pal <- switch(input$palette,
        "Viridis" = ggplot2::scale_fill_viridis_c(option = "viridis"),
        "YlOrRd"  = ggplot2::scale_fill_gradient(low = "#fff7bc", high = "#d7301f"),
        "Blues"   = ggplot2::scale_fill_gradient(low = "#eff3ff", high = "#08519c"),
        ggplot2::scale_fill_distiller(palette = "Spectral")
      )
      # Le titre suit le niveau des données réellement chargées (pas la
      # sélection en cours) : évite « par pays » sur une carte districts
      # pendant que le worker calcule le nouveau niveau.
      titre_zone <- if (identical(data_niveau(), "pays")) "Pays" else "Districts sanitaires"

      p <- ggplot2::ggplot() +
        (if (nrow(sf_fond) > 0) {
          ggplot2::geom_sf(data = sf_fond, fill = "#f2f4f5",
                           color = "#4a646e", linewidth = 0.15)
        } else ggplot2::theme_void()) +
        ggplot2::geom_sf(data = sf_plot,
                         ggplot2::aes(fill = .data[[var]]),
                         color = "#4a646e", linewidth = 0.15) +
        pal +
        ggplot2::labs(
          title = paste0(var_label, " par ", tolower(titre_zone)),
          fill = var_label,
          caption = paste0("Malaria AI Decision System — polygones GADM ",
                           Sys.time() |> format("%d/%m/%Y"))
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
