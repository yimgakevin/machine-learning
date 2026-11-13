# =============================================================================
# R/mod_dashboard.R
# Module Dashboard Principal — Version améliorée
# Détection dynamique de toutes les colonnes, aucun hardcoding
# Malaria AI Decision System
# =============================================================================

# =============================================================================
# UI
# =============================================================================
#' @export
mod_dashboard_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(

    # ── MESSAGE D'ACCUEIL (affiché quand pas de données) ─────────────────
    shiny::uiOutput(ns("welcome_or_dashboard"))
  )
}

# =============================================================================
# SERVER
# =============================================================================
#' @export
mod_dashboard_server <- function(id, df, alertes = NULL, rv_global = NULL, con = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── Helper : détecter les types de colonnes ────────────────────────────
    cols_numeric <- shiny::reactive({
      d <- df()
      shiny::req(is.data.frame(d), nrow(d) > 0)
      names(d)[sapply(d, is.numeric)]
    })

    cols_categorical <- shiny::reactive({
      d <- df()
      shiny::req(is.data.frame(d), nrow(d) > 0)
      names(d)[sapply(d, function(x) is.character(x) || is.factor(x))]
    })

    cols_date <- shiny::reactive({
      d <- df()
      shiny::req(is.data.frame(d), nrow(d) > 0)
      nms <- names(d)[sapply(d, function(x) inherits(x, "Date") || inherits(x, "POSIXt"))]
      # Aussi chercher les colonnes qui contiennent "date" dans le nom
      if (length(nms) == 0) {
        candidates <- names(d)[grepl("date|jour|day|time", names(d), ignore.case = TRUE)]
        for (cc in candidates) {
          parsed <- tryCatch(as.Date(d[[cc]]), error = function(e) NULL)
          if (!is.null(parsed) && !all(is.na(parsed))) {
            nms <- c(nms, cc)
          }
        }
      }
      nms
    })

    # ── UI principale : état vide ou dashboard ─────────────────────────────
    output$welcome_or_dashboard <- shiny::renderUI({
      d <- tryCatch(df(), error = function(e) NULL)

      if (is.null(d) || !is.data.frame(d) || nrow(d) == 0) {
        # État vide : message d'accueil
        shiny::div(
          style = "text-align: center; padding: 80px 40px;",
          shiny::icon("chart-line",
                      style = "font-size: 80px; color: #bdc3c7; margin-bottom: 20px;"),
          shiny::h2("Bienvenue sur le Dashboard",
                     style = "color: #2c3e50;"),
          shiny::p(
            "Aucune donnée n'est encore chargée. ",
            "Rendez-vous dans l'onglet ",
            shiny::strong("Import"),
            " pour charger votre jeu de données.",
            style = "color: #7f8c8d; font-size: 16px; max-width: 500px; margin: 0 auto;"
          ),
          shiny::br(),
          shiny::div(
            style = "margin-top: 20px;",
            shiny::icon("file-import", style = "font-size: 40px; color: #3498db;"),
            shiny::br(), shiny::br(),
            shiny::p(
              "Formats supportés : CSV, Excel, SPSS, Stata, SAS, Parquet, JSON",
              style = "color: #95a5a6; font-size: 13px;"
            )
          )
        )
      } else {
        # Dashboard complet — mise en page type Power BI
        shiny::tagList(

          # ── Barre de titre du rapport ──────────────────────────────────
          shiny::div(
            class = "pbi-report-header",
            shiny::div(
              shiny::h4(shiny::icon("chart-line"), " Vue d'ensemble — Malaria AI",
                        style = "margin:0; font-weight:800; letter-spacing:-.02em;"),
              shiny::span(class = "pbi-updated",
                          shiny::icon("rotate"), " Données actualisées à l'instant")
            )
          ),

          shiny::fluidRow(
            shiny::column(12,
              bs4Dash::bs4Card(
                title = shiny::tagList(shiny::icon("sliders"), " Filtres généraux"),
                status = "primary", solidHeader = TRUE, width = 12,
                shiny::fluidRow(
                  shiny::column(5, shiny::dateRangeInput(
                    ns("global_dates"), "Période d'analyse",
                    start = min(d$date, na.rm = TRUE), end = max(d$date, na.rm = TRUE),
                    min = min(d$date, na.rm = TRUE), max = max(d$date, na.rm = TRUE),
                    separator = " au "
                  )),
                  shiny::column(3, shiny::selectInput(
                    ns("global_granularity"), "Granularité",
                    choices = c("Jour" = "day", "Semaine" = "week", "Mois" = "month", "Année" = "year"),
                    selected = rv_global$granularite %||% "month"
                  )),
                  shiny::column(4, shiny::tags$div(
                    style = "padding-top: 29px; color: #5b6d73;",
                    shiny::icon("circle-info"), " Ces filtres s'appliquent à tous les modules."
                  ))
                )
              )
            )
          ),

          # ── RANGÉE DE TUILES KPI (style Power BI) ──────────────────────
          shiny::fluidRow(
            shiny::column(3, shiny::div(class = "pbi-kpi pbi-primary",
              shiny::div(class = "pbi-kpi-icon", shiny::icon("table")),
              shiny::div(class = "pbi-kpi-body",
                shiny::div(class = "pbi-kpi-value", scales::comma(nrow(d))),
                shiny::div(class = "pbi-kpi-label", "Observations")
              )
            )),
            shiny::column(3, shiny::div(class = "pbi-kpi pbi-info",
              shiny::div(class = "pbi-kpi-icon", shiny::icon("columns")),
              shiny::div(class = "pbi-kpi-body",
                shiny::div(class = "pbi-kpi-value", ncol(d)),
                shiny::div(class = "pbi-kpi-label", "Variables")
              )
            )),
            shiny::column(3, shiny::div(class = "pbi-kpi pbi-warning",
              shiny::div(class = "pbi-kpi-icon", shiny::icon("circle-question")),
              shiny::div(class = "pbi-kpi-body",
                shiny::div(class = "pbi-kpi-value",
                           paste0(round(sum(is.na(d)) / (nrow(d) * ncol(d)) * 100, 1), "%")),
                shiny::div(class = "pbi-kpi-label", "Valeurs manquantes")
              )
            )),
            shiny::column(3, shiny::div(class = "pbi-kpi pbi-success",
              shiny::div(class = "pbi-kpi-icon", shiny::icon("hashtag")),
              shiny::div(class = "pbi-kpi-body",
                shiny::div(class = "pbi-kpi-value", length(cols_numeric())),
                shiny::div(class = "pbi-kpi-label", "Mesures numériques")
              )
            ))
          ),

          # ── FILTRES INTELLIGENTS ────────────────────────────────────────
          shiny::fluidRow(
            shiny::column(12,
              bs4Dash::bs4Card(
                title = shiny::tagList(
                  shiny::icon("filter"), " Filtres Dynamiques"
                ),
                status = "primary", solidHeader = FALSE, width = 12,
                collapsible = TRUE, collapsed = TRUE,
                shiny::uiOutput(ns("dynamic_filters_ui")),
                shiny::br(),
                shiny::actionButton(
                  ns("btn_reset"), "Réinitialiser",
                  icon = shiny::icon("rotate-left"),
                  class = "btn-outline-secondary btn-sm"
                )
              )
            )
          ),

          # ── KPIs DYNAMIQUES (ajout/suppression) ────────────────────────
          shiny::fluidRow(
            shiny::column(12,
              bs4Dash::bs4Card(
                title = shiny::tagList(
                  shiny::icon("gauge"), " KPIs Personnalisables"
                ),
                status = "gray-dark", solidHeader = TRUE, width = 12,
                shiny::actionButton(ns("btn_add_kpi"),
                  shiny::tagList(shiny::icon("plus"), " Ajouter un KPI"),
                  class = "btn-success btn-sm"),
                shiny::hr(),
                shiny::uiOutput(ns("kpis_ui"))
              )
            )
          ),

          # ── GRAPHIQUES RECOMMANDÉS ─────────────────────────────────────
          shiny::fluidRow(
            shiny::column(12,
              bs4Dash::bs4Card(
                title = shiny::tagList(
                  shiny::icon("ranking-star"), " Top 10 districts"
                ),
                status = "success", solidHeader = TRUE, width = 12,
                plotly::plotlyOutput(ns("top_districts"), height = "360px")
              )
            )
          ),

          # ── GRAPHIQUES EXPLORATOIRES ────────────────────────────────────
          shiny::fluidRow(
            shiny::column(6,
              bs4Dash::bs4Card(
                title = shiny::tagList(
                  shiny::icon("chart-bar"), " Explorateur 1"
                ),
                status = "info", solidHeader = TRUE, width = 12,
                shiny::fluidRow(
                  shiny::column(6, shiny::uiOutput(ns("chart1_x_ui"))),
                  shiny::column(6, shiny::uiOutput(ns("chart1_y_ui")))
                ),
                plotly::plotlyOutput(ns("chart1_plot"), height = "400px")
              )
            ),
            shiny::column(6,
              bs4Dash::bs4Card(
                title = shiny::tagList(
                  shiny::icon("chart-pie"), " Proportions"
                ),
                status = "success", solidHeader = TRUE, width = 12,
                shiny::uiOutput(ns("pie_cat_ui")),
                plotly::plotlyOutput(ns("pie_plot"), height = "400px")
              )
            )
          ),

          shiny::fluidRow(
            shiny::column(12,
              bs4Dash::bs4Card(
                title = shiny::tagList(
                  shiny::icon("chart-line"), " Série Temporelle"
                ),
                status = "primary", solidHeader = TRUE, width = 12,
                shiny::fluidRow(
                  shiny::column(3, shiny::uiOutput(ns("ts_date_ui"))),
                  shiny::column(3, shiny::uiOutput(ns("ts_y_ui"))),
                  shiny::column(3, shiny::uiOutput(ns("ts_group_ui"))),
                  shiny::column(3, shinyWidgets::pickerInput(
                    ns("ts_agg"), "Agrégation",
                    choices = c("Jour" = "day", "Semaine" = "week",
                                "Mois" = "month", "Trimestre" = "quarter")
                  ))
                ),
                plotly::plotlyOutput(ns("time_plot"), height = "400px")
              )
            )
          ),

          # ── TABLEAU RÉCAPITULATIF ──────────────────────────────────────
          shiny::fluidRow(
            shiny::column(12,
              bs4Dash::bs4Card(
                title = shiny::tagList(
                  shiny::icon("table"), " Données Filtrées"
                ),
                status = "secondary", solidHeader = FALSE, width = 12,
                collapsible = TRUE,
                DT::DTOutput(ns("table_exploration"))
              )
            )
          )
        )
      }
    })

    shiny::observeEvent(input$global_dates, {
      dates <- input$global_dates
      if (!is.null(rv_global) && length(dates) == 2 && all(!is.na(dates))) {
        rv_global$date_debut <- as.Date(dates[1])
        rv_global$date_fin <- as.Date(dates[2])
      }
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$global_granularity, {
      if (!is.null(rv_global)) {
        rv_global$granularite <- input$global_granularity %||% "month"
      }
    }, ignoreInit = TRUE)

    # ── FILTRES DYNAMIQUES ─────────────────────────────────────────────────
    output$dynamic_filters_ui <- shiny::renderUI({
      d <- df()
      shiny::req(is.data.frame(d), nrow(d) > 0)
      cc <- cols_categorical()
      cc_valid <- cc[sapply(cc, function(col) {
        lu <- length(unique(stats::na.omit(d[[col]])))
        lu > 1 && lu < 100
      })]
      if (length(cc_valid) == 0) return(shiny::p("Pas de variables catégorielles à filtrer."))

      ui_elems <- lapply(cc_valid, function(col) {
        vals <- sort(unique(stats::na.omit(d[[col]])))
        shiny::column(3,
          shinyWidgets::pickerInput(
            ns(paste0("filter_", col)), col,
            choices = vals, selected = vals, multiple = TRUE,
            options = list(`actions-box` = TRUE, `live-search` = TRUE, size = 6)
          )
        )
      })
      do.call(shiny::tagList, lapply(seq(1, length(ui_elems), by = 4), function(i) {
        shiny::fluidRow(ui_elems[i:min(i + 3, length(ui_elems))])
      }))
    })

    shiny::observeEvent(input$btn_reset, {
      d <- df()
      for (col in cols_categorical()) {
        vals <- sort(unique(stats::na.omit(d[[col]])))
        shinyWidgets::updatePickerInput(session, paste0("filter_", col), selected = vals)
      }
    })

    # ── DONNÉES FILTRÉES ──────────────────────────────────────────────────
    df_filtered <- shiny::reactive({
      d <- df()
      shiny::req(is.data.frame(d), nrow(d) > 0)
      for (col in cols_categorical()) {
        fil_val <- input[[paste0("filter_", col)]]
        if (!is.null(fil_val)) {
          d <- d[d[[col]] %in% fil_val, ]
        }
      }
      d
    })

    # ── KPIs DYNAMIQUES : ajout / suppression / configuration ─────────────
    OPERATIONS_KPI <- c("Compter Lignes", "Compter Uniques", "Somme", "Moyenne",
                        "Médiane", "Min", "Max", "Écart-type")
    rv_kpis <- shiny::reactiveValues(liste = list())
    kpi_seq <- shiny::reactiveVal(0L)
    init_kpis <- shiny::reactiveVal(FALSE)

    # Initialisation : 2 KPIs par défaut (une seule fois)
    shiny::observe({
      d <- df()
      shiny::req(is.data.frame(d), nrow(d) > 0)
      if (init_kpis()) return()
      init_kpis(TRUE)
      num <- names(d)[sapply(d, is.numeric)]
      ajouter_kpi("Compter Lignes", NULL)
      if ("cas_confirmes" %in% num) ajouter_kpi("Somme", "cas_confirmes")
      else if (length(num)) ajouter_kpi("Somme", num[1])
    })

    ajouter_kpi <- function(type, var) {
      kpi_seq(kpi_seq() + 1L)
      id <- paste0("k", kpi_seq())
      l <- isolate(rv_kpis$liste)
      rv_kpis$liste <- c(l, list(list(id = id, type = type, var = var)))
    }

    shiny::observeEvent(input$btn_add_kpi, {
      num <- cols_numeric()
      ajouter_kpi("Compter Lignes", if (length(num)) num[1] else NULL)
    })

    # Suppression : ids stables (pas d'index) pour éviter les suppressions en chaîne
    shiny::observe({
      l <- isolate(rv_kpis$liste)
      for (k in l) {
        key <- paste0("kpi_del_", k$id)
        if (!is.null(input[[key]]) && input[[key]] > 0) {
          rv_kpis$liste <- Filter(function(x) x$id != k$id, isolate(rv_kpis$liste))
          break
        }
      }
    })

    # Synchronisation des choix (type/variable) vers l'état
    shiny::observe({
      l <- rv_kpis$liste
      for (k in l) {
        t <- input[[paste0("kpi_type_", k$id)]]
        v <- input[[paste0("kpi_var_", k$id)]]
        if (!is.null(t) && !identical(t, k$type)) {
          isolate({
            idx <- which(sapply(rv_kpis$liste, function(x) x$id == k$id))
            if (length(idx)) {
              rv_kpis$liste[[idx]]$type <- t
            }
          })
        }
        if (!is.null(v) && !identical(v, k$var)) {
          isolate({
            idx <- which(sapply(rv_kpis$liste, function(x) x$id == k$id))
            if (length(idx)) {
              rv_kpis$liste[[idx]]$var <- v
            }
          })
        }
      }
    })

    # Rendu des tuiles éditables
    output$kpis_ui <- shiny::renderUI({
      l <- rv_kpis$liste
      if (length(l) == 0) {
        return(shiny::p("Aucun KPI — cliquez « Ajouter un KPI ».",
                        style = "color:#607983;"))
      }
      cn <- tryCatch(cols_numeric(), error = function(e) character(0))
      cc <- tryCatch(cols_categorical(), error = function(e) character(0))

      tuiles <- lapply(l, function(k) {
        shiny::column(3,
          shiny::div(class = "pbi-kpi pbi-edit",
            shiny::actionButton(ns(paste0("kpi_del_", k$id)), "",
              icon = shiny::icon("xmark"),
              class = "pbi-kpi-del btn-sm"),
            shinyWidgets::pickerInput(
              ns(paste0("kpi_type_", k$id)), NULL,
              choices = OPERATIONS_KPI, selected = k$type),
            shinyWidgets::pickerInput(
              ns(paste0("kpi_var_", k$id)), NULL,
              choices = c(cn, cc), selected = k$var,
              options = list(`live-search` = TRUE)),
            shiny::uiOutput(ns(paste0("kpi_val_", k$id)))
          ))
      })
      shiny::fluidRow(tuiles)
    })

    # Valeurs calculées par KPI (df_filtered)
    calculer_kpi <- function(d, type, var) {
      tryCatch({
        if (type == "Compter Lignes") return(nrow(d))
        shiny::req(!is.null(var), var %in% names(d))
        switch(type,
          "Compter Uniques" = length(unique(stats::na.omit(d[[var]]))),
          "Somme"           = if (is.numeric(d[[var]])) sum(d[[var]], na.rm = TRUE) else NA_real_,
          "Moyenne"         = if (is.numeric(d[[var]])) mean(d[[var]], na.rm = TRUE) else NA_real_,
          "Médiane"         = if (is.numeric(d[[var]])) stats::median(d[[var]], na.rm = TRUE) else NA_real_,
          "Min"             = if (is.numeric(d[[var]])) min(d[[var]], na.rm = TRUE) else NA_real_,
          "Max"             = if (is.numeric(d[[var]])) max(d[[var]], na.rm = TRUE) else NA_real_,
          "Écart-type"      = if (is.numeric(d[[var]])) stats::sd(d[[var]], na.rm = TRUE) else NA_real_,
          NA_real_)
      }, error = function(e) NA_real_)
    }

    shiny::observe({
      l <- rv_kpis$liste
      shiny::req(length(l) > 0)
      for (k in l) {
        local({
          kk <- k
          output[[paste0("kpi_val_", kk$id)]] <- shiny::renderUI({
            d <- df_filtered()
            shiny::req(nrow(d) > 0)
            val <- calculer_kpi(d, kk$type, kk$var)
            display <- if (is.na(val)) "N/A" else scales::comma(round(val, 2))
            shiny::div(
              class = "pbi-kpi-value-sm",
              display,
              shiny::div(class = "pbi-kpi-label",
                paste(kk$type, if (!is.null(kk$var) && nzchar(kk$var %||% "")) paste0("— ", kk$var) else ""))
            )
          })
        })
      }
    })

    # ── GRAPHIQUE RECOMMANDÉ : Top 10 districts ────────────────────────────
    output$top_districts <- plotly::renderPlotly({
      d <- df_filtered()
      shiny::req(nrow(d) > 0)
      shiny::req(all(c("district_nom", "cas_confirmes") %in% names(d)))
      g <- d |>
        dplyr::group_by(district_nom) |>
        dplyr::summarise(cas = sum(cas_confirmes, na.rm = TRUE),
                         .groups = "drop") |>
        dplyr::arrange(dplyr::desc(cas)) |>
        head(10)
      shiny::req(nrow(g) > 0)
      plotly::plot_ly(
        data = g, x = ~cas, y = ~reorder(district_nom, cas),
        type = "bar", orientation = "h",
        marker = list(color = "#0b9d8e"),
        hovertemplate = "<b>%{y}</b><br>%{x:,.0f} cas<extra></extra>"
      ) |>
        plotly::layout(
          xaxis = list(title = "Cas confirmés"),
          yaxis = list(title = ""),
          margin = list(l = 10, r = 10, t = 10, b = 40)
        )
    })

    # ── EXPLORATEUR 1 (Barplot / Boxplot) ─────────────────────────────────
    output$chart1_x_ui <- shiny::renderUI({
      shinyWidgets::pickerInput(
        ns("chart1_x"), "Axe X (Regroupement)",
        choices = cols_categorical(),
        options = list(`live-search` = TRUE)
      )
    })
    output$chart1_y_ui <- shiny::renderUI({
      shinyWidgets::pickerInput(
        ns("chart1_y"), "Axe Y (Mesure)",
        choices = c("Compter occurrences", cols_numeric()),
        options = list(`live-search` = TRUE)
      )
    })

    output$chart1_plot <- plotly::renderPlotly({
      d <- df_filtered()
      vx <- input$chart1_x
      vy <- input$chart1_y
      shiny::req(nrow(d) > 0, vx %in% names(d), vy)

      if (vy == "Compter occurrences") {
        g <- d |>
          dplyr::count(.data[[vx]], name = "compte") |>
          dplyr::arrange(dplyr::desc(compte)) |>
          head(20)
        p <- ggplot2::ggplot(g, ggplot2::aes(
          x = stats::reorder(.data[[vx]], compte), y = compte
        )) +
          ggplot2::geom_col() +
          ggplot2::coord_flip() +
          ggplot2::labs(x = vx, y = "Occurrences") +
          ggplot2::theme_minimal()
      } else {
        shiny::req(vy %in% names(d))
        p <- ggplot2::ggplot(d, ggplot2::aes(
          x = .data[[vx]], y = .data[[vy]]
        )) +
          ggplot2::geom_boxplot() +
          ggplot2::labs(x = vx, y = vy) +
          ggplot2::theme_minimal() +
          ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
      }
      plotly::ggplotly(p)
    })

    # ── PIE CHART ─────────────────────────────────────────────────────────
    output$pie_cat_ui <- shiny::renderUI({
      shinyWidgets::pickerInput(
        ns("pie_cat"), "Dimension",
        choices = cols_categorical(),
        options = list(`live-search` = TRUE)
      )
    })

    output$pie_plot <- plotly::renderPlotly({
      d <- df_filtered()
      v <- input$pie_cat
      shiny::req(nrow(d) > 0, v %in% names(d))
      g <- d |>
        dplyr::count(.data[[v]]) |>
        tidyr::drop_na() |>
        dplyr::arrange(dplyr::desc(n)) |>
        head(15)
      plotly::plot_ly(
        g, labels = ~.data[[v]], values = ~n, type = "pie",
        hole = 0.4, textinfo = "label+percent"
      ) |>
        plotly::layout(showlegend = FALSE)
    })

    # ── SÉRIE TEMPORELLE ──────────────────────────────────────────────────
    output$ts_date_ui <- shiny::renderUI({
      cd <- cols_date()
      if (length(cd) == 0) {
        return(shiny::p("Aucune colonne date détectée", class = "text-muted"))
      }
      shinyWidgets::pickerInput(
        ns("ts_date"), "Colonne Date",
        choices = cd, selected = cd[1]
      )
    })
    output$ts_y_ui <- shiny::renderUI({
      shinyWidgets::pickerInput(
        ns("ts_y"), "Mesure",
        choices = c("Comptage", cols_numeric()),
        options = list(`live-search` = TRUE)
      )
    })
    output$ts_group_ui <- shiny::renderUI({
      shinyWidgets::pickerInput(
        ns("ts_group"), "Séparation",
        choices = c("Aucune", cols_categorical()),
        options = list(`live-search` = TRUE)
      )
    })

    output$time_plot <- plotly::renderPlotly({
      d <- df_filtered()
      shiny::req(nrow(d) > 0)
      date_col <- input$ts_date
      shiny::req(date_col, date_col %in% names(d))

      d$dt <- tryCatch(as.Date(d[[date_col]]), error = function(e) {
        as.Date(d[[date_col]], origin = "1970-01-01")
      })
      shiny::req(!all(is.na(d$dt)))

      agg <- input$ts_agg %||% "month"
      d$periode <- as.character(lubridate::floor_date(d$dt, unit = agg))

      vy <- input$ts_y
      vg <- input$ts_group
      shiny::req(vy, vg)

      if (vg == "Aucune") {
        if (vy == "Comptage") {
          g <- d |>
            dplyr::count(periode) |>
            tidyr::drop_na()
          p <- ggplot2::ggplot(g, ggplot2::aes(x = periode, y = n, group = 1)) +
            ggplot2::geom_line(linewidth = 0.8) +
            ggplot2::geom_point(size = 1.5) +
            ggplot2::theme_minimal() +
            ggplot2::labs(y = "Nombre d'observations") +
            ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
        } else {
          shiny::req(vy %in% names(d))
          g <- d |>
            dplyr::group_by(periode) |>
            dplyr::summarise(y = mean(.data[[vy]], na.rm = TRUE), .groups = "drop") |>
            tidyr::drop_na()
          p <- ggplot2::ggplot(g, ggplot2::aes(x = periode, y = y, group = 1)) +
            ggplot2::geom_line(linewidth = 0.8) +
            ggplot2::geom_point(size = 1.5) +
            ggplot2::theme_minimal() +
            ggplot2::labs(y = paste("Moyenne de", vy)) +
            ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
        }
      } else {
        shiny::req(vg %in% names(d))
        if (vy == "Comptage") {
          g <- d |>
            dplyr::count(periode, .data[[vg]]) |>
            tidyr::drop_na()
          p <- ggplot2::ggplot(g, ggplot2::aes(
            x = periode, y = n,
            color = .data[[vg]], group = .data[[vg]]
          )) +
            ggplot2::geom_line(linewidth = 0.8) +
            ggplot2::theme_minimal() +
            ggplot2::labs(y = "Nombre d'observations") +
            ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
        } else {
          shiny::req(vy %in% names(d))
          g <- d |>
            dplyr::group_by(periode, .data[[vg]]) |>
            dplyr::summarise(y = mean(.data[[vy]], na.rm = TRUE), .groups = "drop") |>
            tidyr::drop_na()
          p <- ggplot2::ggplot(g, ggplot2::aes(
            x = periode, y = y,
            color = .data[[vg]], group = .data[[vg]]
          )) +
            ggplot2::geom_line(linewidth = 0.8) +
            ggplot2::theme_minimal() +
            ggplot2::labs(y = paste("Moyenne de", vy)) +
            ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
        }
      }
      plotly::ggplotly(p)
    })

    # ── TABLEAU ──────────────────────────────────────────────────────────
    output$table_exploration <- DT::renderDT({
      d <- df_filtered()
      shiny::req(nrow(d) > 0)
      DT::datatable(
        d,
        options = list(
          pageLength = 15,
          scrollX = TRUE,
          dom = "Bfrtip",
          buttons = list(
            list(extend = "csv", text = "CSV"),
            list(extend = "excel", text = "Excel"),
            list(extend = "copy", text = "Copier")
          ),
          language = list(
            search = "Rechercher :",
            lengthMenu = "Afficher _MENU_ lignes",
            info = "_START_ à _END_ sur _TOTAL_",
            paginate = list(previous = "Précédent", `next` = "Suivant")
          )
        ),
        extensions = "Buttons",
        rownames = FALSE,
        class = "table-striped table-hover table-sm"
      )
    })

  })
}
