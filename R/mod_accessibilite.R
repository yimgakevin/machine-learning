# =============================================================================
# R/mod_accessibilite.R
# Module Audit d'Accessibilité WCAG 2.1 — Contraste des couleurs
# Malaria AI Decision System — DSAMID Data Science & Analysis
# =============================================================================

#' UI du module Accessibilité
#' @param id Namespace Shiny
#' @export
mod_accessibilite_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    # ── CSS wcag-warning (ambre foncé WCAG AA) ──────────────────────────────
    # text-warning Bootstrap (#ffc107) échoue WCAG (1.63:1 sur blanc).
    # wcag-warning utilise #A76900 (4.50:1) — pleinement conforme AA.
    shiny::tags$style(shiny::HTML("
      .wcag-warning { color: #A76900 !important; }
      .wcag-swatch  { display: inline-block; width: 20px; height: 20px;
                      border: 1px solid #dee2e6; border-radius: 3px;
                      vertical-align: middle; margin-right: 4px; }
    ")),

    shiny::fluidRow(
      shiny::column(12,
        bs4Dash::bs4Card(
          title       = shiny::tagList(
            shiny::icon("universal-access"),
            " Audit WCAG 2.1 — Contraste des couleurs"
          ),
          status      = "primary", solidHeader = TRUE, width = 12,
          shiny::p(
            class = "text-muted",
            shiny::icon("info-circle"),
            " Audit automatique de toutes les paires (fg / bg) de l\u2019application.",
            " Crit\u00e8res WCAG 2.1\u202f:",
            shiny::strong(" §1.4.3 AA"), " — texte normal\u202f: 4.5\u202f:\u202f1 | grand texte\u202f: 3\u202f:\u202f1\u202f;",
            shiny::strong(" §1.4.6 AAA"), " — 7\u202f:\u202f1 / 4.5\u202f:\u202f1\u202f;",
            shiny::strong(" §1.4.11 AA"), " — composants UI / \u00e9l\u00e9ments graphiques\u202f: 3\u202f:\u202f1."
          )
        )
      )
    ),

    # ── KPI résumé ──────────────────────────────────────────────────────────
    shiny::fluidRow(
      shiny::column(3, bs4Dash::bs4ValueBox(
        value    = shiny::uiOutput(ns("kpi_total")),
        subtitle = "Paires auditées",
        icon     = shiny::icon("palette"),
        color    = "primary", width = 12
      )),
      shiny::column(3, bs4Dash::bs4ValueBox(
        value    = shiny::uiOutput(ns("kpi_aaa")),
        subtitle = "Niveau AAA (≥ 7:1)",
        icon     = shiny::icon("medal"),
        color    = "success", width = 12
      )),
      shiny::column(3, bs4Dash::bs4ValueBox(
        value    = shiny::uiOutput(ns("kpi_aa")),
        subtitle = "Niveau AA (≥ 4.5:1 / 3:1)",
        icon     = shiny::icon("check-circle"),
        color    = "info", width = 12
      )),
      shiny::column(3, bs4Dash::bs4ValueBox(
        value    = shiny::uiOutput(ns("kpi_fail")),
        subtitle = "Échecs WCAG",
        icon     = shiny::icon("triangle-exclamation"),
        color    = "danger", width = 12
      ))
    ),

    # ── Tableau complet ──────────────────────────────────────────────────────
    shiny::fluidRow(
      shiny::column(12,
        bs4Dash::bs4Card(
          title       = shiny::tagList(
            shiny::icon("table-list"), " Rapport complet d\u2019audit"
          ),
          status      = "secondary", solidHeader = FALSE, width = 12,
          collapsible = TRUE, collapsed = FALSE,
          shiny::fluidRow(
            shiny::column(3,
              shinyWidgets::pickerInput(
                ns("filtre_element"),
                "Filtrer par \u00e9l\u00e9ment",
                choices  = c("Tous" = "tous"),
                selected = "tous",
                multiple = FALSE
              )
            ),
            shiny::column(3,
              shinyWidgets::pickerInput(
                ns("filtre_statut"),
                "Filtrer par statut",
                choices = c(
                  "Tous"         = "tous",
                  "AAA"          = "AAA",
                  "AA"           = "AA",
                  "\u00c9checs" = "FAIL"
                ),
                selected = "tous"
              )
            )
          ),
          DT::DTOutput(ns("table_audit"))
        )
      )
    ),

    # ── Recommandations pour les échecs ───────────────────────────────────
    shiny::fluidRow(
      shiny::column(12,
        bs4Dash::bs4Card(
          title       = shiny::tagList(
            shiny::icon("wrench"), " Recommandations pour les \u00e9checs"
          ),
          status      = "warning", solidHeader = TRUE,
          width       = 12, collapsible = TRUE, collapsed = FALSE,
          shiny::uiOutput(ns("recommandations"))
        )
      )
    ),

    # ── Démonstration des palettes conformes ─────────────────────────────
    shiny::fluidRow(
      shiny::column(12,
        bs4Dash::bs4Card(
          title       = shiny::tagList(
            shiny::icon("swatchbook"), " Palettes cart. apr\u00e8s correction"
          ),
          status      = "info", solidHeader = FALSE,
          width       = 12, collapsible = TRUE, collapsed = TRUE,
          shiny::p(
            class = "text-muted small",
            "Couleurs utilis\u00e9es dans les modules cartographiques apr\u00e8s correction WCAG."
          ),
          plotly::plotlyOutput(ns("plot_palettes"), height = "320px")
        )
      )
    )
  )
}


#' Serveur du module Accessibilité
#' @param id Namespace
#' @export
mod_accessibilite_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── Audit réactif (recalculé une seule fois à l'ouverture) ───────────
    audit_data <- shiny::reactive({
      wcag_audit()
    })

    # ── Mise à jour du filtre élément ────────────────────────────────────
    shiny::observe({
      d <- audit_data()
      elements <- sort(unique(d$element))
      shinyWidgets::updatePickerInput(
        session, "filtre_element",
        choices  = c("Tous" = "tous", setNames(elements, elements)),
        selected = "tous"
      )
    })

    # ── Données filtrées ─────────────────────────────────────────────────
    audit_filtre <- shiny::reactive({
      d  <- audit_data()
      el <- input$filtre_element %||% "tous"
      st <- input$filtre_statut  %||% "tous"

      if (el != "tous") d <- d[d$element == el, ]
      if (st == "AAA")  d <- d[d$niveau == "AAA", ]
      if (st == "AA")   d <- d[grepl("^AA", d$niveau), ]
      if (st == "FAIL") d <- d[!d$conforme, ]
      d
    })

    # ── KPI ──────────────────────────────────────────────────────────────
    output$kpi_total <- shiny::renderUI({
      shiny::strong(nrow(audit_data()))
    })
    output$kpi_aaa <- shiny::renderUI({
      shiny::strong(sum(audit_data()$niveau == "AAA"))
    })
    output$kpi_aa <- shiny::renderUI({
      shiny::strong(sum(grepl("^AA", audit_data()$niveau)))
    })
    output$kpi_fail <- shiny::renderUI({
      n <- sum(!audit_data()$conforme)
      if (n == 0)
        shiny::span(shiny::icon("check"), " 0",
                    style = "color: #28a745;")
      else
        shiny::strong(n, style = "color: #dc3545;")
    })

    # ── Tableau d'audit ───────────────────────────────────────────────────
    output$table_audit <- DT::renderDT({
      d <- audit_filtre()
      shiny::req(nrow(d) > 0)

      # Construire les swatches HTML
      swatch <- function(bg, fg) {
        sprintf(
          paste0(
            "<span class='wcag-swatch' style='background:%s;",
            "border-color:%s;'></span>",
            "<code style='font-size:11px;'>%s</code>",
            " <span style='color:%s;background:%s;",
            "padding:1px 4px;border-radius:3px;font-size:11px;'>Aa</span>"
          ),
          bg, if (bg == "#ffffff") "#dee2e6" else bg,
          bg, fg, bg
        )
      }
      fg_swatch <- function(fg) {
        sprintf(
          "<code style='font-size:11px;color:%s'>%s</code>",
          fg, fg
        )
      }

      df_show <- data.frame(
        `Élément`    = d$element,
        `Contexte`   = d$contexte,
        `Fond`       = mapply(swatch, d$bg, d$fg),
        `Texte`      = sapply(d$fg, fg_swatch),
        `Ratio`      = d$ratio_fmt,
        `Type WCAG`  = d$type_wcag,
        `Niveau`     = d$niveau,
        `Conforme`   = ifelse(d$conforme, "\u2705", "\u274c"),
        check.names  = FALSE,
        stringsAsFactors = FALSE
      )

      DT::datatable(
        df_show,
        rownames = FALSE,
        escape   = FALSE,
        options  = list(
          dom        = "tip",
          pageLength = 20,
          ordering   = TRUE,
          columnDefs = list(
            list(className = "dt-center", targets = c(4, 5, 6, 7)),
            list(width = "18%", targets = 0),
            list(width = "25%", targets = 1)
          )
        )
      ) |>
        DT::formatStyle(
          "Niveau",
          backgroundColor = DT::styleEqual(
            c("AAA", "AA", "AA Large\u00b9", "FAIL"),
            c("#d4edda", "#d1ecf1", "#fff3cd", "#f8d7da")
          ),
          color = DT::styleEqual(
            c("AAA", "AA", "AA Large\u00b9", "FAIL"),
            c("#155724", "#0c5460", "#856404", "#721c24")
          ),
          fontWeight = "bold"
        ) |>
        DT::formatStyle(
          "Conforme",
          textAlign = "center",
          fontSize  = "18px"
        ) |>
        DT::formatStyle(
          "Ratio",
          backgroundColor = DT::styleInterval(
            c(3.0, 4.5, 7.0),
            c("#f8d7da", "#fff3cd", "#d4edda", "#d4edda")
          ),
          className = "dt-center"
        )
    })

    # ── Recommandations ───────────────────────────────────────────────────
    output$recommandations <- shiny::renderUI({
      d <- audit_data()
      fails <- d[!d$conforme, ]

      if (nrow(fails) == 0) {
        return(shiny::div(
          class = "alert alert-success",
          shiny::icon("check-circle"),
          shiny::strong(" Toutes les combinaisons sont conformes WCAG 2.1 !")
        ))
      }

      recs <- lapply(seq_len(nrow(fails)), function(i) {
        f       <- fails[i, ]
        best_fg <- wcag_best_text(f$bg)
        shiny::div(
          class = "border rounded p-3 mb-2",
          style = "border-left: 4px solid #ffc107 !important;",
          shiny::fluidRow(
            shiny::column(4,
              shiny::strong(f$contexte), shiny::br(),
              shiny::span(
                class = "badge",
                style = sprintf("background:%s; color:%s; font-size:12px;",
                                f$bg, f$fg),
                paste0("bg=", f$bg, " / fg=", f$fg)
              )
            ),
            shiny::column(2,
              shiny::p(
                class = "text-danger text-center",
                shiny::strong(f$ratio_fmt), shiny::br(),
                shiny::em("FAIL", style = "font-size:11px;")
              )
            ),
            shiny::column(6,
              shiny::tags$ul(
                class = "small mb-0",
                shiny::tags$li(
                  "Couleur de texte optimale\u202f: ",
                  shiny::span(
                    style = sprintf(
                      "background:%s;color:%s;padding:1px 6px;border-radius:3px;",
                      f$bg, best_fg),
                    best_fg
                  ),
                  sprintf(" (ratio\u202f%.1f\u202f:\u202f1)",
                          wcag_contrast(best_fg, f$bg))
                ),
                if (!is.na(f$suggestion_bg)) {
                  shiny::tags$li(
                    "Fond corrig\u00e9 recommand\u00e9\u202f: ",
                    shiny::span(
                      style = sprintf(
                        "background:%s;color:%s;padding:1px 6px;border-radius:3px;",
                        f$suggestion_bg, f$fg),
                      f$suggestion_bg
                    ),
                    sprintf(" (ratio\u202f%.1f\u202f:\u202f1)",
                            wcag_contrast(f$fg, f$suggestion_bg))
                  )
                },
                shiny::tags$li(
                  shiny::em(f$description, style = "color:#6c757d;")
                )
              )
            )
          )
        )
      })
      shiny::tagList(recs)
    })

    # ── Plot des palettes corrigées ───────────────────────────────────────
    output$plot_palettes <- plotly::renderPlotly({
      palettes <- list(
        list(
          nom    = "Standard — Vert-Jaune-Rouge",
          colors = c("#1C9950", "#f1c40f", "#e74c3c"),
          ratios = sapply(c("#1C9950","#f1c40f","#e74c3c"),
                          function(x) round(wcag_contrast(x, "#ffffff"), 2))
        ),
        list(
          nom    = "Viridis — anti-daltonisme",
          colors = scales::viridis_pal()(5),
          ratios = sapply(scales::viridis_pal()(5),
                          function(x) round(wcag_contrast(x, "#ffffff"), 2))
        ),
        list(
          nom    = "OMS — Stratification WCAG",
          colors = c("#81927B","#669C3D","#C78700","#EF6F00","#C0392B"),
          ratios = sapply(c("#81927B","#669C3D","#C78700","#EF6F00","#C0392B"),
                          function(x) round(wcag_contrast(x, "#ffffff"), 2))
        )
      )

      strips <- do.call(rbind, lapply(seq_along(palettes), function(i) {
        p <- palettes[[i]]
        n <- length(p$colors)
        data.frame(
          palette = p$nom,
          x       = seq_len(n),
          color   = p$colors,
          ratio   = p$ratios,
          label   = paste0(p$colors, "\n", p$ratios, ":1"),
          stringsAsFactors = FALSE
        )
      }))

      plotly::plot_ly(strips, x = ~x, y = ~palette,
                      type = "heatmap",
                      z    = ~ratio,
                      text = ~paste0("<b>", color, "</b><br>Ratio: ", ratio, ":1"),
                      hovertemplate = "%{text}<extra></extra>",
                      colorscale = list(
                        list(0, "#f8d7da"),
                        list(0.5, "#fff3cd"),
                        list(1, "#d4edda")
                      ),
                      zmin = 1, zmax = 10,
                      showscale = TRUE,
                      colorbar = list(
                        title = "Ratio WCAG",
                        tickvals = c(1, 3, 4.5, 7, 10),
                        ticktext = c("1:1\nFAIL", "3:1\nUI AA",
                                     "4.5:1\nAA", "7:1\nAAA", "10:1")
                      )
      ) |>
        plotly::layout(
          xaxis  = list(title = "Couleur dans la palette",
                        showticklabels = FALSE),
          yaxis  = list(title = ""),
          margin = list(l = 250, t = 30)
        )
    })
  })
}
