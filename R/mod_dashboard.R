# =============================================================================
# R/mod_dashboard.R
# MODULE DASHBOARD PRINCIPAL — ORCHESTRATEUR
#
# Dashboard expert de surveillance du paludisme organisé en 9 sous-vues :
#   1. Vue générale          (R/dashboard_tab_generale.R)
#   2. Profil épidémiologique (R/dashboard_tab_epidemio.R)
#   3. Diagnostic biologique  (R/dashboard_tab_diagnostic.R)
#   4. Profil clinique        (R/dashboard_tab_clinique.R)
#   5. Prise en charge        (R/dashboard_tab_therapeutique.R)
#   6. Prévention             (R/dashboard_tab_prevention.R)
#   7. Issues & suivi         (R/dashboard_tab_issues.R)
#   8. Qualité des données    (R/dashboard_tab_qualite.R)
#   9. Exploration libre      (ci-dessous : filtres dynamiques, explorateur,
#      KPIs personnalisables, table — fonctionnalités historiques conservées)
#
# Les filtres globaux (dashboard_filters) sont partagés par toutes les
# sous-vues via un réactif central. La signature du module est inchangée :
# mod_dashboard_server(id, df, alertes, rv_global, con)
# =============================================================================

# =============================================================================
# UI
# =============================================================================
#' @export
mod_dashboard_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::tagList(
    shiny::fluidRow(
      shiny::column(12,
        shiny::div(
          class = "d-flex justify-content-end mb-2",
          shiny::actionButton(ns("btn_print"), "Imprimer / PDF",
                              icon = shiny::icon("print"),
                              class = "btn-outline-secondary btn-sm mr-2"),
          shiny::bookmarkButton(label = "Lien de cette vue")
        )
      )
    ),
    shiny::uiOutput(ns("contenu"))
  )
}

# =============================================================================
# SERVER
# =============================================================================
#' @export
mod_dashboard_server <- function(id, df, alertes = NULL, rv_global = NULL, con = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── Helpers de détection de colonnes ────────────────────────────────────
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

    # Dimensions catégorielles exploitables (≤ 50 modalités) : exclut les
    # identifiants quasi uniques (id, subject_id…) qui gonflent les listes
    # déroulantes à plusieurs milliers d'options et bloquent le navigateur.
    cols_cat_dim <- shiny::reactive({
      d <- df()
      shiny::req(is.data.frame(d), nrow(d) > 0)
      cc <- cols_categorical()
      cc[vapply(cc, function(col) {
        lu <- length(unique(stats::na.omit(d[[col]])))
        lu > 1 && lu <= 50
      }, logical(1))]
    })

    cols_date <- shiny::reactive({
      d <- df()
      shiny::req(is.data.frame(d), nrow(d) > 0)
      # Ne proposer que des colonnes date réellement renseignées (évite les
      # colonnes vides comme date_inclusion qui bloqueraient le graphique).
      nms <- names(d)[sapply(d, function(x) {
        (inherits(x, "Date") || inherits(x, "POSIXt")) && any(!is.na(x))
      })]
      if (length(nms) == 0) {
        candidates <- names(d)[grepl("date|jour|day|time", names(d), ignore.case = TRUE)]
        for (cc in candidates) {
          parsed <- tryCatch(as.Date(d[[cc]]), error = function(e) NULL)
          if (!is.null(parsed) && any(!is.na(parsed))) nms <- c(nms, cc)
        }
      }
      nms
    })

    # ── Contenu : état vide ou dashboard complet ────────────────────────────
    # Ce rendu construit TOUTE l'UI du dashboard (filtres + 9 sous-vues). Il
    # ne doit dépendre que de la disponibilité des données, jamais des filtres
    # de période : sinon chaque changement de date détruit et recrée les
    # widgets (perte de focus, cartes Leaflet démontées en plein rendu) et la
    # requête DB filtrée par date_debut_r/date_fin_r déclenche un second rendu.
    # `df()` est donc lu isolément ; les sous-vues restent, elles, réactives.
    output$contenu <- shiny::renderUI({
      logger::log_info("[DASH] contenu: début du calcul")
      if (!is.null(rv_global)) rv_global$data_imported
      d <- tryCatch(shiny::isolate(df()), error = function(e) NULL)
      logger::log_info("[DASH] contenu: df = {if (is.null(d)) 'NULL' else nrow(d)} lignes")

      d_res <- if (is.null(d) || !is.data.frame(d) || nrow(d) == 0) {
        shiny::div(
          style = "text-align: center; padding: 80px 40px;",
          shiny::icon("chart-line",
                      style = "font-size: 80px; color: #bdc3c7; margin-bottom: 20px;"),
          shiny::h2("Bienvenue sur le Dashboard", style = "color: #2c3e50;"),
          shiny::p(
            "Aucune donnée n'est encore chargée. Rendez-vous dans l'onglet ",
            shiny::strong("Import"), " pour charger votre jeu de données.",
            style = "color: #7f8c8d; font-size: 16px; max-width: 500px; margin: 0 auto;"
          ),
          shiny::br(),
          shiny::p("Formats supportés : CSV, Excel, SPSS, Stata, SAS, Parquet, JSON",
                   style = "color: #95a5a6; font-size: 13px;")
        )
      } else {
        # plage de dates initiale calculée sur les données complètes
        dt_init <- suppressWarnings(as.Date(d$date))
        dates_init <- if (!all(is.na(dt_init))) {
          c(min(dt_init, na.rm = TRUE), max(dt_init, na.rm = TRUE))
        } else NULL
        shiny::tagList(
          # ── Filtres globaux (cascade géographique + période + âge + sexe) ──
          dashboard_filters_ui(ns("filtres"), dates = dates_init),

          # ── Navigation en 9 sous-vues ────────────────────────────────────
          # NOTE : bslib::navset_pill est utilisé directement (shiny::tabsetPanel
          # s'appuie aussi sur bslib, mais son hook de rendu dans renderUI
          # provoque « cannot coerce type 'closure' » avec ce mélange bs4Dash).
          bslib::navset_pill(
            id = ns("nav"),

            bslib::nav_panel(
              "Vue générale", dash_generale_ui(ns("vue_generale"))),
            bslib::nav_panel(
              "Profil épidémiologique", dash_epidemio_ui(ns("vue_epidemio"))),
            bslib::nav_panel(
              "Diagnostic biologique", dash_diagnostic_ui(ns("vue_diagnostic"))),
            bslib::nav_panel(
              "Profil clinique", dash_clinique_ui(ns("vue_clinique"))),
            bslib::nav_panel(
              "Prise en charge", dash_therapeutique_ui(ns("vue_therapeutique"))),
            bslib::nav_panel(
              "Prévention", dash_prevention_ui(ns("vue_prevention"))),
            bslib::nav_panel(
              "Issues & suivi", dash_issues_ui(ns("vue_issues"))),
            bslib::nav_panel(
              "Qualité des données", dash_qualite_ui(ns("vue_qualite"))),

            # ── Exploration libre (fonctionnalités historiques) ──────────
            bslib::nav_panel(
              "Exploration libre",
              shiny::br(),
              shiny::fluidRow(
                shiny::column(12,
                  bs4Dash::bs4Card(
                    title = shiny::tagList(shiny::icon("filter"), " Filtres Dynamiques"),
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
              shiny::fluidRow(
                shiny::column(12,
                  bs4Dash::bs4Card(
                    title = shiny::tagList(shiny::icon("gauge"), " KPIs Personnalisables"),
                    status = "gray-dark", solidHeader = TRUE, width = 12,
                    collapsible = TRUE, collapsed = TRUE,
                    shiny::actionButton(ns("btn_add_kpi"),
                      shiny::tagList(shiny::icon("plus"), " Ajouter un KPI"),
                      class = "btn-success btn-sm"),
                    shiny::hr(),
                    shiny::uiOutput(ns("kpis_ui"))
                  )
                )
              ),
              shiny::fluidRow(
                shiny::column(6,
                  bs4Dash::bs4Card(
                    title = shiny::tagList(shiny::icon("chart-bar"), " Explorateur"),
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
                    title = shiny::tagList(shiny::icon("chart-pie"), " Proportions"),
                    status = "success", solidHeader = TRUE, width = 12,
                    shiny::uiOutput(ns("pie_cat_ui")),
                    plotly::plotlyOutput(ns("pie_plot"), height = "400px")
                  )
                )
              ),
              shiny::fluidRow(
                shiny::column(12,
                  bs4Dash::bs4Card(
                    title = shiny::tagList(shiny::icon("chart-line"),
                                           " Série Temporelle configurable"),
                    status = "primary", solidHeader = TRUE, width = 12,
                    shiny::fluidRow(
                      shiny::column(3, shiny::uiOutput(ns("ts_date_ui"))),
                      shiny::column(3, shiny::uiOutput(ns("ts_y_ui"))),
                      shiny::column(3, shiny::uiOutput(ns("ts_group_ui"))),
                      shiny::column(3, shinyWidgets::pickerInput(
                        ns("ts_agg"), "Agrégation",
                        choices = c("Jour" = "day", "Semaine" = "week",
                                    "Mois" = "month", "Trimestre" = "quarter"),
                        selected = "month"
                      ))
                    ),
                    plotly::plotlyOutput(ns("time_plot"), height = "400px")
                  )
                )
              ),
              shiny::fluidRow(
                shiny::column(12,
                  bs4Dash::bs4Card(
                    title = shiny::tagList(shiny::icon("table"), " Données Filtrées"),
                    status = "secondary", solidHeader = FALSE, width = 12,
                    collapsible = TRUE, collapsed = TRUE,
                    DT::DTOutput(ns("table_exploration"))
                  )
                )
              )
            )
          ),

          # ── Exports des résultats filtrés ────────────────────────────────
          shiny::fluidRow(
            shiny::column(12,
              bs4Dash::bs4Card(
                title = shiny::tagList(shiny::icon("file-export"),
                                       " Exporter les données filtrées"),
                status = "secondary", solidHeader = TRUE, width = 12,
                shiny::p(class = "text-muted small",
                  "Export au format CSV ou Excel des enregistrements correspondant aux filtres actifs. ",
                  "Pour un rapport PDF complet, utilisez le module Rapports."),
                shiny::downloadButton(ns("dl_csv"), "CSV",
                                      class = "btn-primary btn-sm"),
                shiny::downloadButton(ns("dl_xlsx"), "Excel",
                                      class = "btn-success btn-sm")
              )
            )
          )
        )
      }
      logger::log_info("[DASH] contenu: rendu terminé")
      d_res
    })

    # Les sorties du dashboard restent suspendues tant que le pane
    # « Dashboard » est masqué. La commutation d'onglet de la sidebar
    # déclenche « shown.bs.tab » (voir app_ui.R), ce qui réveille Shiny au
    # premier affichage. Ne PAS forcer suspendWhenHidden = FALSE ici : le
    # dashboard serait calculé dès l'ouverture de la session, avant même la
    # connexion, et bloquerait le fil R (login retardé de plusieurs dizaines
    # de secondes).

    # ── Filtres globaux partagés ────────────────────────────────────────────
    filtres <- dashboard_filters_server("filtres", df = df, rv_global = rv_global)
    data_f <- filtres$data

    # ── Sous-vues spécialisées ──────────────────────────────────────────────
    dash_generale_server("vue_generale", data = data_f, dates = filtres$dates)
    dash_epidemio_server("vue_epidemio", data = data_f)
    dash_diagnostic_server("vue_diagnostic", data = data_f)
    dash_clinique_server("vue_clinique", data = data_f)
    dash_therapeutique_server("vue_therapeutique", data = data_f)
    dash_prevention_server("vue_prevention", data = data_f)
    dash_issues_server("vue_issues", data = data_f)
    dash_qualite_server("vue_qualite", data = data_f)

    # ── EXPLORATION LIBRE ───────────────────────────────────────────────────
    output$dynamic_filters_ui <- shiny::renderUI({
      d <- data_f()
      shiny::req(is.data.frame(d), nrow(d) > 0)
      cc <- cols_cat_dim()
      cc_valid <- cc[vapply(cc, function(col) {
        lu <- length(unique(stats::na.omit(d[[col]])))
        lu > 1 && lu < 100
      }, logical(1))]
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

    shiny::observeEvent(input$btn_reset, sans_erreur(function() {
      d <- data_f()
      for (col in cols_cat_dim()) {
        vals <- sort(unique(stats::na.omit(d[[col]])))
        shinyWidgets::updatePickerInput(session, paste0("filter_", col), selected = vals)
      }
    }, session, titre = "Réinitialisation des filtres impossible",
      contexte = "[DASH] reset filtres"))

    df_filtered <- shiny::reactive({
      d <- data_f()
      shiny::req(is.data.frame(d), nrow(d) > 0)
      for (col in cols_cat_dim()) {
        fil_val <- input[[paste0("filter_", col)]]
        if (!is.null(fil_val)) {
          d <- d[d[[col]] %in% fil_val, ]
        }
      }
      d
    })

    # ── KPIs DYNAMIQUES ─────────────────────────────────────────────────────
    OPERATIONS_KPI <- c("Compter Lignes", "Compter Uniques", "Somme", "Moyenne",
                        "Médiane", "Min", "Max", "Écart-type")
    rv_kpis <- shiny::reactiveValues(liste = list())
    kpi_seq <- shiny::reactiveVal(0L)
    init_kpis <- shiny::reactiveVal(FALSE)

    shiny::observe(sans_erreur(function() {
      d <- df()
      shiny::req(is.data.frame(d), nrow(d) > 0)
      if (init_kpis()) return()
      init_kpis(TRUE)
      num <- names(d)[sapply(d, is.numeric)]
      ajouter_kpi("Compter Lignes", NULL)
      if ("cas_positif" %in% num) ajouter_kpi("Somme", "cas_positif")
      else if (length(num)) ajouter_kpi("Somme", num[1])
    }, contexte = "[DASH] init KPIs"))

    ajouter_kpi <- function(type, var) {
      kpi_seq(kpi_seq() + 1L)
      id <- paste0("k", kpi_seq())
      l <- isolate(rv_kpis$liste)
      rv_kpis$liste <- c(l, list(list(id = id, type = type, var = var)))
    }

    shiny::observeEvent(input$btn_add_kpi, sans_erreur(function() {
      num <- cols_numeric()
      ajouter_kpi("Compter Lignes", if (length(num)) num[1] else NULL)
    }, session, titre = "Ajout de KPI impossible", contexte = "[DASH] ajout KPI"))

    shiny::observe(sans_erreur(function() {
      l <- isolate(rv_kpis$liste)
      for (k in l) {
        key <- paste0("kpi_del_", k$id)
        if (!is.null(input[[key]]) && input[[key]] > 0) {
          rv_kpis$liste <- Filter(function(x) x$id != k$id, isolate(rv_kpis$liste))
          break
        }
      }
    }, contexte = "[DASH] suppression KPI"))

    shiny::observe(sans_erreur(function() {
      l <- rv_kpis$liste
      for (k in l) {
        t <- input[[paste0("kpi_type_", k$id)]]
        v <- input[[paste0("kpi_var_", k$id)]]
        if (!is.null(t) && !identical(t, k$type)) {
          isolate({
            idx <- which(sapply(rv_kpis$liste, function(x) x$id == k$id))
            if (length(idx)) rv_kpis$liste[[idx]]$type <- t
          })
        }
        if (!is.null(v) && !identical(v, k$var)) {
          isolate({
            idx <- which(sapply(rv_kpis$liste, function(x) x$id == k$id))
            if (length(idx)) rv_kpis$liste[[idx]]$var <- v
          })
        }
      }
    }, contexte = "[DASH] sync KPI"))

    output$kpis_ui <- shiny::renderUI({
      l <- rv_kpis$liste
      if (length(l) == 0) {
        return(shiny::p("Aucun KPI — cliquez « Ajouter un KPI ».",
                        style = "color:#607983;"))
      }
      cn <- tryCatch(cols_numeric(), error = function(e) character(0))
      cc <- tryCatch(cols_cat_dim(), error = function(e) character(0))

      tuiles <- lapply(l, function(k) {
        shiny::column(3,
          shiny::div(class = "pbi-kpi pbi-primary",
            shiny::div(class = "d-flex justify-content-between",
              shiny::selectInput(paste0("kpi_type_", k$id), NULL,
                                 choices = OPERATIONS_KPI, selected = k$type,
                                 width = "50%"),
              shiny::selectInput(paste0("kpi_var_", k$id), NULL,
                                 choices = c("—" = "", cn, cc),
                                 selected = k$var, width = "45%")
            ),
            shiny::uiOutput(ns(paste0("kpi_val_", k$id))),
            shiny::p(shiny::strong(
              paste(k$type, if (!is.null(k$var) && nzchar(k$var %||% "")) paste0("— ", k$var) else "")),
              class = "small text-muted"),
            shiny::actionButton(paste0("kpi_del_", k$id), "",
                                icon = shiny::icon("trash"),
                                class = "btn-danger btn-sm")
          )
        )
      })
      shiny::fluidRow(tuiles)
    })

    # valeurs des tuiles KPI
    shiny::observe(sans_erreur(function() {
      l <- rv_kpis$liste
      for (kk in l) {
        local({
          k <- kk
          output[[paste0("kpi_val_", k$id)]] <- shiny::renderUI({
            d <- df_filtered()
            val <- tryCatch({
              x <- if (!is.null(k$var) && nzchar(k$var %||% "") && k$var %in% names(d)) {
                d[[k$var]]
              } else NULL
              xs <- if (!is.null(x) && is.numeric(x)) suppressWarnings(as.numeric(x)) else NULL
              a_des_valeurs <- !is.null(xs) && any(!is.na(xs))
              switch(k$type,
                "Compter Lignes" = scales::comma(nrow(d)),
                "Compter Uniques" = if (!is.null(x) && any(!is.na(x)))
                  scales::comma(length(unique(stats::na.omit(x)))) else "—",
                "Somme" = if (a_des_valeurs) scales::comma(sum(xs, na.rm = TRUE)) else "—",
                "Moyenne" = if (a_des_valeurs)
                  round(mean(xs, na.rm = TRUE), 2) else "—",
                "Médiane" = if (a_des_valeurs)
                  round(stats::median(xs, na.rm = TRUE), 2) else "—",
                "Min" = if (a_des_valeurs)
                  round(min(xs, na.rm = TRUE), 2) else "—",
                "Max" = if (a_des_valeurs)
                  round(max(xs, na.rm = TRUE), 2) else "—",
                "Écart-type" = {
                  if (!a_des_valeurs || sum(!is.na(xs)) < 2) "—" else {
                    v <- stats::sd(xs, na.rm = TRUE)
                    if (is.na(v)) "—" else round(v, 2)
                  }
                },
                "—")
            }, error = function(e) "—")
            shiny::div(class = "pbi-kpi-value", val)
          })
        })
      }
    }, contexte = "[DASH] valeurs KPI"))

    # ── EXPLORATEUR ─────────────────────────────────────────────────────────
    output$chart1_x_ui <- shiny::renderUI({
      shinyWidgets::pickerInput(
        ns("chart1_x"), "Axe X (Regroupement)",
        choices = cols_cat_dim(),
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
      shiny::validate(shiny::need(nrow(d) > 0, "Aucune donnée pour les filtres sélectionnés."))
      shiny::validate(shiny::need(
        !is.null(vx) && vx %in% names(d),
        "Choisissez une variable catégorielle pour l'axe X."
      ))
      shiny::validate(shiny::need(
        !is.null(vy) && nzchar(vy),
        "Choisissez une mesure pour l'axe Y."
      ))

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
        shiny::validate(shiny::need(vy %in% names(d), "Variable Y absente des données."))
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

    # ── PROPORTIONS ─────────────────────────────────────────────────────────
    output$pie_cat_ui <- shiny::renderUI({
      shinyWidgets::pickerInput(
        ns("pie_cat"), "Dimension",
        choices = cols_cat_dim(),
        options = list(`live-search` = TRUE)
      )
    })

    output$pie_plot <- plotly::renderPlotly({
      d <- df_filtered()
      v <- input$pie_cat
      shiny::validate(shiny::need(nrow(d) > 0, "Aucune donnée pour les filtres sélectionnés."))
      shiny::validate(shiny::need(
        !is.null(v) && v %in% names(d),
        "Choisissez une dimension catégorielle."
      ))
      g <- d |>
        dplyr::count(.data[[v]]) |>
        tidyr::drop_na() |>
        dplyr::arrange(dplyr::desc(n)) |>
        head(15)
      shiny::validate(shiny::need(nrow(g) > 0, "Aucune valeur renseignée pour cette dimension."))
      plotly::plot_ly(
        g, labels = ~.data[[v]], values = ~n, type = "pie",
        hole = 0.4, textinfo = "label+percent"
      ) |>
        plotly::layout(showlegend = FALSE)
    })

    # ── SÉRIE TEMPORELLE CONFIGURABLE ───────────────────────────────────────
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
        choices = c("Aucune", cols_cat_dim()),
        options = list(`live-search` = TRUE)
      )
    })

    output$time_plot <- plotly::renderPlotly({
      d <- df_filtered()
      shiny::validate(shiny::need(nrow(d) > 0, "Aucune donnée pour les filtres sélectionnés."))
      date_col <- input$ts_date
      shiny::validate(shiny::need(
        !is.null(date_col) && nzchar(date_col) && date_col %in% names(d),
        "Aucune colonne date exploitable sélectionnée."
      ))

      d$dt <- tryCatch(as.Date(d[[date_col]]), error = function(e) {
        as.Date(d[[date_col]], origin = "1970-01-01")
      })
      shiny::validate(shiny::need(
        any(!is.na(d$dt)),
        "Dates non renseignées dans la colonne choisie."
      ))

      agg <- input$ts_agg %||% "month"
      d$periode <- as.character(lubridate::floor_date(d$dt, unit = agg))

      vy <- input$ts_y
      vg <- input$ts_group
      shiny::validate(shiny::need(
        !is.null(vy) && nzchar(vy),
        "Choisissez une mesure."
      ))
      shiny::validate(shiny::need(
        !is.null(vg) && nzchar(vg),
        "Choisissez une option de séparation."
      ))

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
          shiny::validate(shiny::need(vy %in% names(d), "Variable Y absente des données."))
          g <- d |>
            dplyr::group_by(periode) |>
            dplyr::summarise(y = {
              v <- suppressWarnings(as.numeric(.data[[vy]]))
              if (all(is.na(v))) NA_real_ else mean(v, na.rm = TRUE)
            }, .groups = "drop") |>
            tidyr::drop_na()
          p <- ggplot2::ggplot(g, ggplot2::aes(x = periode, y = y, group = 1)) +
            ggplot2::geom_line(linewidth = 0.8) +
            ggplot2::geom_point(size = 1.5) +
            ggplot2::theme_minimal() +
            ggplot2::labs(y = paste("Moyenne de", vy)) +
            ggplot2::theme(axis.text.x = ggplot2::element_text(angle = 45, hjust = 1))
        }
      } else {
        shiny::validate(shiny::need(vg %in% names(d), "Variable de séparation absente des données."))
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
          shiny::validate(shiny::need(vy %in% names(d), "Variable Y absente des données."))
          g <- d |>
            dplyr::group_by(periode, .data[[vg]]) |>
            dplyr::summarise(y = {
              v <- suppressWarnings(as.numeric(.data[[vy]]))
              if (all(is.na(v))) NA_real_ else mean(v, na.rm = TRUE)
            }, .groups = "drop") |>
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

    # ── TABLE DES DONNÉES FILTRÉES ──────────────────────────────────────────
    output$table_exploration <- DT::renderDT({
      d <- df_filtered()
      shiny::validate(shiny::need(
        nrow(d) > 0,
        "Aucune donnée pour les filtres sélectionnés."
      ))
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
    }, server = TRUE)

    # ── Bouton Imprimer / PDF (impression navigateur de la vue courante) ───
    shiny::observeEvent(input$btn_print, shinyjs::runjs("window.print();"))

    # ── EXPORTS CSV / EXCEL ─────────────────────────────────────────────────
    output$dl_csv <- shiny::downloadHandler(
      filename = function() paste0("dashboard_filtre_", format(Sys.Date(), "%Y%m%d"), ".csv"),
      content = function(file) {
        utils::write.csv(df_filtered(), file, row.names = FALSE, fileEncoding = "UTF-8")
      }
    )

    output$dl_xlsx <- shiny::downloadHandler(
      filename = function() paste0("dashboard_filtre_", format(Sys.Date(), "%Y%m%d"), ".xlsx"),
      content = function(file) {
        openxlsx::write.xlsx(df_filtered(), file)
      }
    )
  })
}
