# =============================================================================
# R/mod_transversales.R
# Module Études Transversales — Enquêtes de Prévalence Paludisme
# Malaria AI Decision System — DSAMID
# =============================================================================

#' UI du module Études Transversales
#' @param id Namespace Shiny
#' @export
mod_transversales_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(

    # ── Callout pédagogique ────────────────────────────────────────────────
    shiny::div(
      class = "callout callout-info",
      shiny::h5(shiny::icon("chart-pie"), " Études Transversales"),
      shiny::p(
        "Une étude ", shiny::strong("transversale"), " (cross-sectional) mesure",
        " à un instant donné la ", shiny::strong("prévalence de l'infection"),
        " et ses facteurs associés. Elle ne suit pas les sujets dans le temps.",
        " Indicateur principal : ", shiny::strong("Prévalence (%) avec IC 95%"),
        " et ", shiny::strong("Rapport de Prévalence (RP)"), "."
      )
    ),

    # ── Source des données ─────────────────────────────────────────────────
    shiny::fluidRow(
      shiny::column(12,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("database"), " Source de données"),
          status = "primary", solidHeader = FALSE, width = 12,
          collapsible = TRUE,
          shiny::fluidRow(
            shiny::column(4,
              shinyWidgets::radioGroupButtons(
                ns("source_data"), "Source",
                choices  = c("Données simulées" = "sim",
                             "Données importées" = "import"),
                selected = "sim", status = "outline-primary", size = "sm"
              )
            ),
            shiny::column(3,
              shiny::conditionalPanel(
                condition = paste0("input['", ns("source_data"), "'] == 'sim'"),
                shiny::numericInput(ns("n_sujets"), "Taille échantillon",
                                    500, 50, 5000, step = 50)
              )
            ),
            shiny::column(2,
              shiny::actionButton(
                ns("btn_charger"),
                shiny::tagList(shiny::icon("play"), " Charger"),
                class = "btn-primary btn-block"
              )
            )
          )
        )
      )
    ),

    # ── KPIs ──────────────────────────────────────────────────────────────
    shiny::fluidRow(
      shiny::uiOutput(ns("kpi_n")),
      shiny::uiOutput(ns("kpi_prevalence")),
      shiny::uiOutput(ns("kpi_ic_low")),
      shiny::uiOutput(ns("kpi_ic_high"))
    ),

    # ── Onglets ───────────────────────────────────────────────────────────
    bs4Dash::bs4TabCard(
      id = ns("tab_transv"), width = 12,
      status = "info", solidHeader = TRUE, side = "left",

      # ── Tab 1 : Prévalence globale & par sous-groupe ────────────────────
      shiny::tabPanel(
        shiny::tagList(shiny::icon("chart-bar"), " Prévalence"),
        shiny::fluidRow(
          shiny::column(3,
            bs4Dash::bs4Card(
              title = "Paramètres", status = "info",
              solidHeader = TRUE, width = 12,
              shinyWidgets::pickerInput(
                ns("var_cas"), "Variable de cas (1 = positif)",
                choices = NULL
              ),
              shiny::hr(),
              shinyWidgets::materialSwitch(
                ns("stratifier"), "Stratifier par groupe",
                value = FALSE, status = "info"
              ),
              shiny::conditionalPanel(
                condition = paste0("input['", ns("stratifier"), "']"),
                shinyWidgets::pickerInput(
                  ns("var_strate"), "Variable de stratification",
                  choices = NULL
                )
              ),
              shiny::hr(),
              shinyWidgets::radioGroupButtons(
                ns("methode_ic"), "Méthode IC",
                choices  = c("Wilson" = "wilson",
                             "Clopper-Pearson" = "clopper_pearson"),
                selected = "wilson", size = "sm",
                status   = "outline-info"
              ),
              shiny::actionButton(
                ns("btn_prevalence"),
                shiny::tagList(shiny::icon("calculator"), " Calculer"),
                class = "btn-info btn-block mt-2"
              )
            )
          ),
          shiny::column(9,
            shiny::fluidRow(
              shiny::column(12,
                bs4Dash::bs4Card(
                  title = "Tableau de prévalence",
                  status = "info", solidHeader = TRUE, width = 12,
                  shiny::downloadButton(ns("dl_prevalence"), "CSV",
                    class = "btn-sm btn-outline-primary mb-2"),
                  DT::DTOutput(ns("table_prevalence"))
                )
              )
            ),
            shiny::fluidRow(
              shiny::column(12,
                bs4Dash::bs4Card(
                  title = "Prévalence avec IC 95%",
                  status = "primary", solidHeader = TRUE, width = 12,
                  plotly::plotlyOutput(ns("plot_prevalence"), height = "380px"),
                  shiny::uiOutput(ns("prev_interpretation"))
                )
              )
            ),
            shiny::fluidRow(
              shiny::column(6,
                bs4Dash::bs4Card(
                  title = shiny::tagList(shiny::icon("layer-group"),
                    " Effet de grappe (DEFF) — qualité de l'échantillonnage"),
                  status = "warning", solidHeader = TRUE, width = 12,
                  shinyWidgets::pickerInput(ns("var_grappe"),
                    "Identifiant de grappe / district", choices = NULL),
                  shiny::uiOutput(ns("deff_resultat"))
                )
              ),
              shiny::column(6,
                bs4Dash::bs4Card(
                  title = shiny::tagList(shiny::icon("search"),
                    " Facteurs associés — régression Poisson univariée"),
                  status = "danger", solidHeader = TRUE, width = 12,
                  shiny::uiOutput(ns("poisson_resultats"))
                )
              ),
              shiny::column(12,
                bs4Dash::bs4Card(
                  title = shiny::tagList(shiny::icon("battery-three-quarters"),
                    " Puissance — échantillon vs requis"),
                  status = "info", solidHeader = TRUE, width = 12,
                  shiny::fluidRow(
                    shiny::column(6,
                      shiny::numericInput(ns("pwr_precision"),
                        "Précision cible (%)", value = 3,
                        min = 0.1, max = 20, step = 0.5)),
                    shiny::column(6,
                      shiny::numericInput(ns("pwr_deff"),
                        "DEFF (effet de grappe)", value = 1,
                        min = 1, step = 0.1))
                  ),
                  shiny::uiOutput(ns("pwr_transv_resultat"))
                )
              )
            )
          )
        )
      ),

      # ── Tab 2 : Facteurs de risque (OR / RP) ───────────────────────────
      shiny::tabPanel(
        shiny::tagList(shiny::icon("biohazard"), " Facteurs de risque"),
        shiny::fluidRow(
          shiny::column(3,
            bs4Dash::bs4Card(
              title = "Configuration", status = "warning",
              solidHeader = TRUE, width = 12,
              shinyWidgets::pickerInput(
                ns("var_cas_fr"), "Variable de cas",
                choices = NULL
              ),
              shinyWidgets::pickerInput(
                ns("vars_fr"), "Covariables à tester",
                choices = NULL, multiple = TRUE,
                options = list(`actions-box` = TRUE)
              ),
              shinyWidgets::radioGroupButtons(
                ns("mesure_fr"), "Mesure d'association",
                choices  = c("OR" = "OR", "RP" = "RP"),
                selected = "OR", status = "outline-warning", size = "sm"
              ),
              shiny::actionButton(
                ns("btn_fr"),
                shiny::tagList(shiny::icon("play"), " Analyser"),
                class = "btn-warning btn-block mt-2"
              )
            )
          ),
          shiny::column(9,
            shiny::fluidRow(
              shiny::column(12,
                bs4Dash::bs4Card(
                  title = "Résultats — Facteurs de risque",
                  status = "warning", solidHeader = TRUE, width = 12,
                  shiny::p(class = "text-muted small",
                    shiny::icon("info-circle"),
                    " OR/RP > 1 = facteur de risque | OR/RP < 1 = facteur protecteur | ",
                    " Ligne rouge = absence d'association (OR/RP = 1)"
                  ),
                  plotly::plotlyOutput(ns("plot_fr"), height = "420px"),
                  shiny::uiOutput(ns("fr_interpretation"))
                )
              )
            ),
            shiny::fluidRow(
              shiny::column(12,
                bs4Dash::bs4Card(
                  title = "Tableau des estimations",
                  status = "secondary", solidHeader = FALSE, width = 12,
                  shiny::downloadButton(ns("dl_fr"), "CSV",
                    class = "btn-sm btn-outline-primary mb-2"),
                  DT::DTOutput(ns("table_fr"))
                )
              )
            )
          )
        )
      ),

      # ── Tab 3 : Répartition démographique ──────────────────────────────
      shiny::tabPanel(
        shiny::tagList(shiny::icon("users"), " Démographie"),
        shiny::fluidRow(
          shiny::column(4,
            bs4Dash::bs4Card(
              title = "Variables", status = "success",
              solidHeader = TRUE, width = 12,
              shinyWidgets::pickerInput(
                ns("var_cas_demo"), "Variable de cas", choices = NULL
              ),
              shinyWidgets::pickerInput(
                ns("var_age"), "Âge / Groupe d'âge", choices = NULL
              ),
              shinyWidgets::pickerInput(
                ns("var_sexe"), "Sexe", choices = NULL
              ),
              shiny::actionButton(
                ns("btn_demo"),
                shiny::tagList(shiny::icon("users"), " Visualiser"),
                class = "btn-success btn-block mt-2"
              )
            )
          ),
          shiny::column(8,
            shiny::fluidRow(
              shiny::column(6,
                bs4Dash::bs4Card(
                  title = "Prévalence par groupe d'âge",
                  status = "success", solidHeader = TRUE, width = 12,
                  plotly::plotlyOutput(ns("plot_age"), height = "320px")
                )
              ),
              shiny::column(6,
                bs4Dash::bs4Card(
                  title = "Prévalence par sexe",
                  status = "info", solidHeader = TRUE, width = 12,
                  plotly::plotlyOutput(ns("plot_sexe"), height = "320px")
                )
              )
            )
          )
        )
      ),

      # ── Tab 4 : Rapport de Prévalence entre deux groupes ────────────────
      shiny::tabPanel(
        shiny::tagList(shiny::icon("compress-alt"), " Rapport de Prévalence"),
        shiny::fluidRow(
          shiny::column(4,
            bs4Dash::bs4Card(
              title = "Comparaison de 2 groupes", status = "danger",
              solidHeader = TRUE, width = 12,
              shinyWidgets::pickerInput(ns("var_cas_rp"), "Variable de cas", choices = NULL),
              shinyWidgets::pickerInput(ns("var_groupe_rp"), "Variable de groupe", choices = NULL),
              shiny::uiOutput(ns("ui_groupes_rp")),
              shiny::actionButton(
                ns("btn_rp"),
                shiny::tagList(shiny::icon("calculator"), " Calculer RP"),
                class = "btn-danger btn-block mt-2"
              )
            )
          ),
          shiny::column(8,
            bs4Dash::bs4Card(
              title = "Résultat — Rapport de Prévalence",
              status = "danger", solidHeader = TRUE, width = 12,
              shiny::uiOutput(ns("rp_result"))
            )
          )
        )
      ),

      # ── Tab 5 : [EXPERT] Standardisation dâge ──────────────────────────────
      shiny::tabPanel(
        shiny::tagList(shiny::icon("sliders"),
          shiny::tags$span(class = "badge badge-danger ml-1", "EXPERT"),
          " Standardisation"
        ),
        shiny::div(
          class = "callout callout-danger",
          shiny::icon("graduation-cap"), " ",
          "La ", shiny::strong("standardisation directe"), " par âge permet de",
          " comparer des prévalences entre groupes/districts en éliminant l'effet",
          " confondant de la structure d'âge différente. Population standard : ",
          shiny::strong("OMS 2000"), "."
        ),
        shiny::fluidRow(
          shiny::column(3,
            bs4Dash::bs4Card(
              title = "Paramètres", status = "danger",
              solidHeader = TRUE, width = 12,
              shinyWidgets::pickerInput(ns("std_var_cas"),     "Variable de cas",      choices = NULL),
              shinyWidgets::pickerInput(ns("std_var_age_grp"), "Groupe d'âge",          choices = NULL),
              shinyWidgets::pickerInput(
                ns("std_var_groupe"), "Stratifier par (district / groupe)",
                choices = NULL
              ),
              shiny::actionButton(
                ns("btn_std"),
                shiny::tagList(shiny::icon("calculator"), " Standardiser"),
                class = "btn-danger btn-block mt-2"
              )
            )
          ),
          shiny::column(9,
            shiny::fluidRow(
              shiny::column(12,
                bs4Dash::bs4Card(
                  title = "Prévalence standardisée par âge (Méthode directe — Pop. OMS 2000)",
                  status = "danger", solidHeader = TRUE, width = 12,
                  plotly::plotlyOutput(ns("plot_std"), height = "380px")
                )
              )
            ),
            shiny::fluidRow(
              shiny::column(12,
                bs4Dash::bs4Card(
                  title = "Tableau de standardisation",
                  status = "secondary", solidHeader = FALSE, width = 12,
                  DT::DTOutput(ns("table_std"))
                )
              )
            )
          )
        )
      ),

      # ── Tab 6 : [EXPERT] Mantel-Haenszel ───────────────────────────────
      shiny::tabPanel(
        shiny::tagList(shiny::icon("layer-group"),
          shiny::tags$span(class = "badge badge-warning ml-1", "EXPERT"),
          " Mantel-Haenszel"
        ),
        shiny::div(
          class = "callout callout-warning",
          shiny::icon("graduation-cap"), " L'analyse de ",
          shiny::strong("Mantel-Haenszel"),
          " calcule un OR ajusté sur des strates (ex: district, saison) pour",
          " contrôler la confusion. Le test de Cochran-Mantel-Haenszel vérifie",
          " l'association globale."
        ),
        shiny::fluidRow(
          shiny::column(3,
            bs4Dash::bs4Card(
              title = "Paramètres", status = "warning",
              solidHeader = TRUE, width = 12,
              shinyWidgets::pickerInput(ns("mh_var_expo"),   "Exposition (cas-témoin)", choices = NULL),
              shinyWidgets::pickerInput(ns("mh_var_strate"), "Variable de strate",      choices = NULL),
              shiny::textInput(ns("mh_label_cas"),   "Label 'cas'",    value = "cas"),
              shiny::textInput(ns("mh_label_expo"),  "Label 'exposé'", value = "Oui"),
              shiny::actionButton(
                ns("btn_mh"),
                shiny::tagList(shiny::icon("calculator"), " Calculer"),
                class = "btn-warning btn-block mt-2"
              )
            )
          ),
          shiny::column(9,
            shiny::fluidRow(
              shiny::column(12,
                bs4Dash::bs4Card(
                  title = "OR de Mantel-Haenszel (CMH) par strate",
                  status = "warning", solidHeader = TRUE, width = 12,
                  shiny::uiOutput(ns("mh_result_global")),
                  plotly::plotlyOutput(ns("plot_mh"), height = "350px")
                )
              )
            ),
            shiny::fluidRow(
              shiny::column(12,
                bs4Dash::bs4Card(
                  title = "Détail par strate",
                  status = "secondary", solidHeader = FALSE, width = 12,
                  DT::DTOutput(ns("table_mh"))
                )
              )
            )
          )
        )
      ),

      # ── Tab 7 : Données brutes ─────────────────────────────────────────
      shiny::tabPanel(
        shiny::tagList(shiny::icon("table"), " Données"),
        shiny::fluidRow(
          shiny::column(12,
            bs4Dash::bs4Card(
              title = "Données de l'enquête",
              status = "secondary", solidHeader = FALSE, width = 12,
              shiny::downloadButton(ns("dl_data"), "CSV",
                                    class = "btn-sm btn-outline-primary mb-2"),
              DT::DTOutput(ns("table_data"))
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

#' Serveur du module Études Transversales
#' @param id Namespace
#' @param df Reactive tibble de données (peut être NULL)
#' @export
mod_transversales_server <- function(id, df = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns  <- session$ns
    rv  <- shiny::reactiveValues(data = NULL, prev_res = NULL, fr_res = NULL)

    # Garde explicite : un clic sans données chargées ne doit pas échouer
    # en silence (ancien comportement de req()).
    exige_donnees <- function() {
      if (is.null(rv$data)) {
        shinyWidgets::sendSweetAlert(session, title = "Aucune donnée",
          text = "Chargez d'abord des données (bouton « Charger » en haut du module).",
          type = "warning")
        return(FALSE)
      }
      TRUE
    }

    # ── Chargement ────────────────────────────────────────────────────────
    shiny::observeEvent(input$btn_charger, sans_erreur(function() {
      if ((input$source_data %||% "sim") == "sim") {
        rv$data <- simulate_transversale(n = input$n_sujets)
        shinyWidgets::sendSweetAlert(session, title = "Chargé",
          text = paste0(input$n_sujets, " participants simulés."), type = "success")
      } else {
        d <- if (!is.null(df)) tryCatch(df(), error = function(e) NULL) else NULL
        if (is.null(d) || nrow(d) == 0) {
          shinyWidgets::sendSweetAlert(session, title = "Aucune donnée",
            text = "Importez des données via le module Import.", type = "warning")
          return()
        }
        rv$data <- d
      }

      cols     <- names(rv$data)
      cols_num <- cols[sapply(rv$data, is.numeric)]
      cols_cat <- cols[sapply(rv$data, function(x) is.character(x) || is.factor(x))]
      cols_bin <- cols[sapply(rv$data, function(x) {
        u <- sort(unique(na.omit(x))); length(u) == 2 && all(u %in% c(0,1))
      })]

      candidats_cas <- if (length(cols_bin) > 0) cols_bin else cols_num
      pref <- function(prefs, candidats) {
        m <- intersect(prefs, candidats)
        if (length(m)) m[1] else candidats[1]
      }
      sel_cas <- pref(c("tdr_positif", "cas_positif", "resultat_tdr",
                        "test_positif", "positif"), candidats_cas)

      for (id_pick in c("var_cas","var_cas_fr","var_cas_demo","var_cas_rp"))
        shinyWidgets::updatePickerInput(session, id_pick, choices = candidats_cas,
                                       selected = sel_cas)
      for (id_pick in c("var_strate","var_groupe_rp"))
        shinyWidgets::updatePickerInput(session, id_pick, choices = cols_cat)
      sex_cand <- intersect(c("sexe", "Sexe", "gender", "sexe_biologique"), cols_cat)
      shinyWidgets::updatePickerInput(session, "var_sexe", choices = cols_cat,
        selected = if (length(sex_cand)) sex_cand[1] else cols_cat[1])
      age_cand <- c(cols_cat, cols_num)
      shinyWidgets::updatePickerInput(session, "var_age", choices = age_cand,
        selected = pref(c("age", "Age", "age_groupe", "tranche_age", "groupe_age"), age_cand))
      shinyWidgets::updatePickerInput(session, "vars_fr", choices = cols_cat,
                                     selected = utils::head(cols_cat, 5))
    }, session, titre = "Chargement impossible", contexte = "[TRANSV] chargement"))

    # ── KPIs globaux ──────────────────────────────────────────────────────
    prev_globale <- shiny::reactive({
      d <- rv$data; v <- input$var_cas
      if (is.null(d) || is.null(v) || !v %in% names(d)) return(NULL)
      n <- nrow(d); x <- sum(d[[v]] == 1, na.rm = TRUE)
      ic <- ic_wilson(x, n)
      list(n = n, x = x, prev = ic["estimate"]*100,
           lo = ic["lower"]*100, hi = ic["upper"]*100)
    })

    output$kpi_n <- shiny::renderUI({
      d <- rv$data
      n <- if (!is.null(d)) nrow(d) else 0
      kpi_box(n, "Participants", icon = shiny::icon("users"),
                           color = "primary", width = 12)
    })
    output$kpi_prevalence <- shiny::renderUI({
      p <- prev_globale()
      val <- if (!is.null(p)) paste0(round(p$prev, 1), "%") else "—"
      kpi_box(val, "Pr\u00e9valence globale TDR+",
                           icon = shiny::icon("percent"),
                           color = if (!is.null(p) && p$prev > 25) "danger" else "warning",
                           width = 12)
    })
    output$kpi_ic_low <- shiny::renderUI({
      p <- prev_globale()
      val <- if (!is.null(p)) paste0(round(p$lo, 1), "%") else "—"
      kpi_box(val, "IC 95% borne inf.",
                           icon = shiny::icon("arrow-down"), color = "info", width = 12)
    })
    output$kpi_ic_high <- shiny::renderUI({
      p <- prev_globale()
      val <- if (!is.null(p)) paste0(round(p$hi, 1), "%") else "—"
      kpi_box(val, "IC 95% borne sup.",
                           icon = shiny::icon("arrow-up"), color = "info", width = 12)
    })

    # ── Prévalence stratifiée (Tab 1) ────────────────────────────────────
    shiny::observeEvent(input$btn_prevalence, sans_erreur(function() {
      if (!exige_donnees()) return()
      d   <- rv$data
      v   <- shiny::req(input$var_cas)
      d$.cas <- as.integer(d[[v]] == 1)

      grp <- if (isTRUE(input$stratifier) && !is.null(input$var_strate) &&
                   input$var_strate %in% names(d))
        input$var_strate else NULL

      res <- calculate_prevalence(d, ".cas", group_by = grp,
                                   methode = input$methode_ic)

      output$table_prevalence <- DT::renderDT({
        DT::datatable(
          res |> dplyr::mutate(
            prevalence = round(prevalence, 2),
            lower = round(lower, 2), upper = round(upper, 2)
          ),
          rownames = FALSE,
          options  = list(pageLength = 20, scrollX = TRUE)
        )
      })

      output$plot_prevalence <- plotly::renderPlotly({
        y_col <- if (!is.null(grp)) grp else "Global"
        y_val <- if (!is.null(grp)) res[[grp]] else rep("Global", nrow(res))

        plotly::plot_ly(res,
          x = ~prevalence, y = y_val,
          type = "scatter", mode = "markers",
          error_x = list(type = "data", symmetric = FALSE,
                         arrayminus = ~prevalence - lower,
                         array      = ~upper - prevalence),
          marker    = list(size = 12, color = "#3498db"),
          text      = ~paste0(y_val, "<br>Prévalence\u00a0: ", round(prevalence,1),
                              "%<br>IC 95%\u00a0: [", round(lower,1), ";\u00a0",
                              round(upper,1), "]<br>n\u00a0=\u00a0", n_total),
          hoverinfo = "text"
        ) |>
          plotly::layout(
            xaxis = list(title = "Pr\u00e9valence (%)", range = c(0, 100)),
            yaxis = list(title = if (!is.null(grp)) grp else ""),
            margin = list(l = 150)
          )
      })
      rv$prev_res <- res
      output$prev_interpretation <- shiny::renderUI({
        shiny::div(class = "alert alert-info mt-2",
          shiny::strong("Lecture : "),
          if (!is.null(grp) && nrow(res) > 1) {
            i_max <- which.max(res$prevalence); i_min <- which.min(res$prevalence)
            paste0("prévalence la plus élevée : ", res[[grp]][i_max], " (",
                   round(res$prevalence[i_max], 1), "%, IC95 [",
                   round(res$lower[i_max], 1), " ; ", round(res$upper[i_max], 1),
                   "]) ; la plus faible : ", res[[grp]][i_min], " (",
                   round(res$prevalence[i_min], 1), "%). Écart = ",
                   round(res$prevalence[i_max] - res$prevalence[i_min], 1),
                   " points.")
          } else {
            paste0("prévalence globale : ", round(res$prevalence[1], 1),
                   "% (IC95 [", round(res$lower[1], 1), " ; ",
                   round(res$upper[1], 1), "]) sur ", res$n_pos[1], "/",
                   res$n_total[1], " cas. Activez la stratification pour ",
                   "comparer les sous-groupes.")
          })
      })
    }, session, titre = "Calcul de prévalence impossible", contexte = "[TRANSV] prévalence"))

    # ── DEFF : effet de grappe (qualité d'échantillonnage OMS) ───────────
    output$deff_resultat <- shiny::renderUI({
      d <- rv$data
      if (is.null(d) || nrow(d) == 0) {
        return(shiny::div(class = "alert alert-warning",
          " Chargez d'abord des données."))
      }
      vg <- input$var_grappe
      if (is.null(vg) || !vg %in% names(d)) {
        return(shiny::div(class = "alert alert-info",
          " Sélectionnez une variable de grappe (ex. district)."))
      }
      vc <- input$var_cas
      mesure <- if (!is.null(vc) && vc %in% names(d)) d[[vc]] else rep(1, nrow(d))
      res <- deff_grappes(mesure, d[[vg]])
      couleur <- if (!is.na(res$DEFF) && res$DEFF > 2) "danger"
                 else if (!is.na(res$DEFF) && res$DEFF > 1.5) "warning"
                 else "success"
      interpole <- if (!is.na(res$DEFF) && res$DEFF > 1.5)
        paste0(" IC élargi : l'échantillonnage par grappes réduit la précision — ",
               "augmentez le nombre de grappes.") else ""
      shiny::div(class = paste0("alert alert-", couleur),
        shiny::strong(paste0("DEFF = ",
          if (!is.na(res$DEFF)) round(res$DEFF, 2) else "N/D")),
        shiny::br(),
        shiny::tags$small(paste0("ICC = ",
          if (!is.na(res$icc)) round(res$icc, 3) else "N/D",
          " — taille moyenne des grappes : ",
          if (!is.na(res$m_moyen)) round(res$m_moyen, 1) else "N/D")),
        shiny::br(),
        shiny::tags$small(interpole))
    })

    # ── Puissance transversale : n requis vs n réel ──────────────────────
    output$pwr_transv_resultat <- shiny::renderUI({
      d <- rv$data
      if (is.null(d) || nrow(d) == 0) {
        return(shiny::div(class = "alert alert-warning",
          " Chargez des données."))
      }
      vc <- input$var_cas
      if (is.null(vc) || !vc %in% names(d)) {
        return(shiny::div(class = "alert alert-info",
          " Sélectionnez la variable de cas."))
      }
      n_reel <- nrow(d)
      p_obs <- mean(as.numeric(d[[vc]]), na.rm = TRUE)
      precision_cible <- input$pwr_precision %||% 3
      if (!is.finite(precision_cible) || precision_cible <= 0) precision_cible <- 3
      deff_cible <- input$pwr_deff %||% 1
      if (!is.finite(deff_cible) || deff_cible < 1) deff_cible <- 1
      res <- pwr_transversale(p_attendu = max(0.01, p_obs),
                              precision = precision_cible / 100, deff = deff_cible)
      precision_reelle <- if (n_reel > 0)
        round(1.96 * sqrt(p_obs * (1 - p_obs) / n_reel) * 100, 2) else NA
      couleur <- if (n_reel >= res$n_ajuste) "success" else "warning"
      shiny::div(class = paste0("alert alert-", couleur),
        shiny::strong(paste0("Échantillon : ", n_reel, " / ",
          res$n_ajuste, " requis")),
        shiny::br(),
        shiny::tags$small(paste0("Précision RÉELLE obtenue : ±",
          precision_reelle, "% (prévalence ", round(p_obs * 100, 1), "%)")),
        shiny::br(),
        shiny::tags$small(paste0("Requis : ±", precision_cible, "% avec DEFF=", deff_cible, " — ",
          if (n_reel >= res$n_ajuste) "objectif ATTEINT ✓"
          else paste0("manque ", res$n_ajuste - n_reel, " sujets"))))
    })


    # ── Facteurs associés : Poisson univarié sur les variables catégorielles ─
    output$poisson_resultats <- shiny::renderUI({
      d <- rv$data
      vc <- input$var_cas
      if (is.null(d) || nrow(d) == 0 || is.null(vc) || !vc %in% names(d)) {
        return(shiny::div(class = "alert alert-warning",
          " Chargez des données et sélectionnez la variable de cas."))
      }
      colonnes <- names(d)[sapply(d, function(x) {
        is.character(x) || is.factor(x) || is.logical(x)
      })]
      colonnes <- setdiff(colonnes, c(vc, "id", "sujet_id"))
      if (length(colonnes) == 0) {
        return(shiny::div(class = "alert alert-info",
          " Aucune variable catégorielle explicative disponible."))
      }
      d$.cas <- suppressWarnings(as.integer(d[[vc]]))
      if (all(is.na(d$.cas))) return(NULL)
      lignes <- list()
      for (v in head(colonnes, 12)) {
        dd <- d |> dplyr::select(.cas, expo = dplyr::all_of(v)) |>
          tidyr::drop_na(expo)
        if (length(unique(dd$expo)) < 2) next
        fit <- tryCatch(
          stats::glm(.cas ~ expo, family = stats::poisson(), data = dd),
          error = function(e) NULL)
        if (is.null(fit)) next
        s <- summary(fit)$coefficients
        if (nrow(s) < 2) next
        rp <- exp(s[2, 1])
        pv <- s[2, 4]
        p_txt <- if (pv < 0.001) " (p < 0.001)" else paste0(" (p = ", round(pv, 3), ")")
        badge <- if (pv < 0.05) shiny::span(class = "badge badge-danger ml-1", "ASSOCIÉ") else ""
        lignes[[length(lignes) + 1]] <- shiny::tags$li(
          shiny::strong(paste0(v, " : ")),
          paste0("RP = ", round(rp, 2), p_txt),
          badge)
      }
      if (length(lignes) == 0) {
        return(shiny::div(class = "alert alert-info",
          " Aucun modèle convergeable."))
      }
      shiny::tagList(
        shiny::tags$ul(lignes),
        shiny::div(class = "text-muted small",
          shiny::icon("info-circle"),
          " RP = ratio de prévalence (régression Poisson univariée)."))
    })

    # ── Facteurs de risque (Tab 2) ────────────────────────────────────────
    shiny::observeEvent(input$btn_fr, sans_erreur(function() {
      if (!exige_donnees()) return()
      d   <- rv$data
      v   <- shiny::req(input$var_cas_fr)
      vs  <- shiny::req(input$vars_fr)
      d$.cas <- as.integer(d[[v]] == 1)

      res <- tryCatch(
        analyze_risk_factors(d, ".cas", vs, mesure = input$mesure_fr),
        error = function(e) {
          shinyWidgets::sendSweetAlert(session, title = "Erreur", text = e$message,
                                       type = "error"); NULL
        }
      )
      shiny::req(!is.null(res), nrow(res) > 0)

      res$couleur <- ifelse(!is.na(res$p_value) & res$p_value < .05 & res$estimate > 1,
                     "#e74c3c",
                     ifelse(!is.na(res$p_value) & res$p_value < .05 & res$estimate < 1,
                     "#27ae60", "#95a5a6"))
      res$y_label <- paste0(res$variable, " : ", res$category)
      res <- res[order(res$estimate, decreasing = FALSE), ]
      rv$fr_res <- res

      output$plot_fr <- plotly::renderPlotly({
        plotly::plot_ly(res,
          x = ~estimate, y = ~y_label,
          type = "scatter", mode = "markers",
          error_x = list(type = "data", symmetric = FALSE,
                         arrayminus = ~estimate - lower, array = ~upper - estimate),
          marker    = list(size = 10, color = ~couleur),
          text      = ~paste0(y_label, "<br>", input$mesure_fr, " = ", label,
                              "<br>p = ", round(p_value, 3)),
          hoverinfo = "text"
        ) |>
          plotly::add_lines(
            x = c(1,1), y = c(0, nrow(res)+1),
            line = list(color = "#e74c3c", dash = "dash", width = 1.5),
            showlegend = FALSE, inherit = FALSE
          ) |>
          plotly::layout(
            xaxis  = list(title = paste(input$mesure_fr, "(IC 95%)"), type = "log"),
            yaxis  = list(title = "", autorange = "reversed"),
            margin = list(l = 220)
          )
      })

      output$table_fr <- DT::renderDT({
        DT::datatable(
          res |> dplyr::select(variable, category, reference,
                               estimate, lower, upper, p_value, label) |>
            dplyr::mutate(dplyr::across(c(estimate,lower,upper),
                                        ~round(.x, 3)),
                          p_value = round(p_value, 4)),
          rownames = FALSE,
          options  = list(pageLength = 15, scrollX = TRUE)
        ) |>
          DT::formatStyle("p_value",
            backgroundColor = DT::styleInterval(.05, c("#d4edda","white")))
      })
      output$fr_interpretation <- shiny::renderUI({
        sig <- !is.na(res$p_value) & res$p_value < 0.05
        txt <- paste0(sum(sig), " association(s) significative(s) sur ",
                      nrow(res), " testée(s) au seuil de 5%.")
        if (any(sig)) {
          i <- which(sig)[which.max(abs(log(res$estimate[sig])))]
          txt <- paste0(txt, " Effet le plus marqué : ", res$variable[i], " — ",
                        res$category[i], " (", input$mesure_fr, " = ",
                        round(res$estimate[i], 2), ", p = ",
                        round(res$p_value[i], 4), ").")
        } else {
          txt <- paste0(txt, " Aucune association significative détectée.")
        }
        shiny::div(class = "alert alert-info mt-2",
                   shiny::strong("Lecture : "), txt)
      })
    }, session, titre = "Analyse des facteurs de risque impossible",
      contexte = "[TRANSV] facteurs de risque"))

    # ── Démographie (Tab 3) ───────────────────────────────────────────────
    shiny::observeEvent(input$btn_demo, sans_erreur(function() {
      if (!exige_donnees()) return()
      d  <- rv$data
      v  <- shiny::req(input$var_cas_demo)
      va <- input$var_age
      vs <- input$var_sexe
      d$.cas <- as.integer(d[[v]] == 1)

      # Prévalence par âge
      if (!is.null(va) && va %in% names(d)) {
        p_age <- calculate_prevalence(d, ".cas", group_by = va)
        output$plot_age <- plotly::renderPlotly({
          plotly::plot_ly(p_age,
            x = ~.data[[va]], y = ~prevalence,
            type = "bar",
            error_y = list(type = "data", symmetric = FALSE,
                           arrayminus = ~prevalence - lower,
                           array      = ~upper - prevalence),
            marker = list(color = "#e74c3c",
                          line = list(color = "#c0392b", width = 1))
          ) |>
            plotly::layout(
              xaxis = list(title = va),
              yaxis = list(title = "Pr\u00e9valence (%)", range = c(0, 100))
            )
        })
      }

      # Prévalence par sexe
      if (!is.null(vs) && vs %in% names(d)) {
        p_sexe <- calculate_prevalence(d, ".cas", group_by = vs)
        cols_sexe <- grDevices::colorRampPalette(c("#3498db","#e74c3c","#27ae60"))(nrow(p_sexe))
        output$plot_sexe <- plotly::renderPlotly({
          plotly::plot_ly(p_sexe,
            labels = ~.data[[vs]], values = ~prevalence,
            type   = "pie",
            marker = list(colors = cols_sexe),
            textinfo = "label+percent",
            hovertemplate = paste0("%{label}<br>Pr\u00e9valence\u00a0: %{value:.1f}%",
                                   "<extra></extra>")
          ) |>
            plotly::layout(showlegend = TRUE)
        })
      }
    }, session, titre = "Analyse démographique impossible",
      contexte = "[TRANSV] démographie"))

    # ── Rapport de Prévalence (Tab 4) ─────────────────────────────────────
    shiny::observe(sans_erreur(function() {
      d <- rv$data; v <- input$var_groupe_rp
      if (is.null(d) || is.null(v) || !v %in% names(d)) return()
      grps <- unique(na.omit(as.character(d[[v]])))
      output$ui_groupes_rp <- shiny::renderUI(shiny::tagList(
        shiny::selectInput(ns("groupe_expose"),
          paste("Groupe exposé (", v, ")"), choices = grps),
        shiny::selectInput(ns("groupe_ref"),
          "Groupe référence", choices = rev(grps))
      ))
    }, session, titre = "Mise à jour des groupes impossible",
      contexte = "[TRANSV] groupes RP"))

    shiny::observeEvent(input$btn_rp, sans_erreur(function() {
      if (!exige_donnees()) return()
      d   <- rv$data
      v   <- shiny::req(input$var_cas_rp)
      vg  <- shiny::req(input$var_groupe_rp)
      g1  <- shiny::req(input$groupe_expose)
      g0  <- shiny::req(input$groupe_ref)

      d$.cas <- as.integer(d[[v]] == 1)
      d1 <- d[d[[vg]] == g1, ]; d0 <- d[d[[vg]] == g0, ]
      p1 <- 100 * sum(d1$.cas, na.rm=TRUE) / max(nrow(d1),1)
      p0 <- 100 * sum(d0$.cas, na.rm=TRUE) / max(nrow(d0),1)

      res <- tryCatch(
        calculate_prevalence_ratio(p1, p0, nrow(d1), nrow(d0)),
        error = function(e) NULL
      )

      output$rp_result <- shiny::renderUI({
        if (is.null(res)) return(shiny::div(class = "alert alert-danger",
                                            "Calcul impossible."))
        coul <- if (!is.na(res$p_value) && res$p_value < .05 && res$rp > 1)
          "danger" else if (!is.na(res$p_value) && res$p_value < .05 && res$rp < 1)
          "success" else "secondary"
        shiny::tagList(
          shiny::fluidRow(
            shiny::column(3, bs4Dash::bs4Card(
              title = "Prévalence : exposés", status = "warning",
              solidHeader = TRUE, width = 12,
              shiny::h2(paste0(round(p1,1), "%"), class = "text-center text-warning"),
              shiny::p(paste0("n = ", nrow(d1)), class = "text-muted text-center small")
            )),
            shiny::column(3, bs4Dash::bs4Card(
              title = "Prévalence : référence", status = "info",
              solidHeader = TRUE, width = 12,
              shiny::h2(paste0(round(p0,1), "%"), class = "text-center text-info"),
              shiny::p(paste0("n = ", nrow(d0)), class = "text-muted text-center small")
            )),
            shiny::column(3, bs4Dash::bs4Card(
              title = "RP (IC 95%)", status = coul,
              solidHeader = TRUE, width = 12,
              shiny::h2(round(res$rp, 2), class = "text-center"),
              shiny::p(res$label, class = "text-muted text-center small")
            )),
            shiny::column(3, bs4Dash::bs4Card(
              title = "p-valeur",
              status = if (!is.na(res$p_value) && res$p_value < .05) "danger" else "secondary",
              solidHeader = TRUE, width = 12,
              shiny::h2(round(res$p_value, 4), class = "text-center"),
              shiny::p(if (!is.na(res$p_value) && res$p_value < .05)
                "Significatif" else "Non significatif",
                class = "text-center small")
            ))
          )
        )
      })
    }, session, titre = "Calcul du rapport de prévalence impossible",
      contexte = "[TRANSV] RP"))

    # ── [EXPERT] Synchroniser pickers experts ────────────────────────────────
    shiny::observeEvent(rv$data, sans_erreur(function() {
      d <- rv$data; if (is.null(d)) return()
      cols_num <- names(d)[sapply(d, is.numeric)]
      cols_cat <- names(d)[sapply(d, function(x) is.character(x) || is.factor(x))]
      cols_bin <- names(d)[sapply(d, function(x) {
        u <- sort(unique(na.omit(x))); length(u)==2 && all(u %in% c(0,1)) })]
      cand <- if (length(cols_bin)>0) cols_bin else cols_num
      shinyWidgets::updatePickerInput(session, "std_var_cas",     choices = cand, selected = cand[1])
      shinyWidgets::updatePickerInput(session, "std_var_age_grp", choices = cols_cat)
      shinyWidgets::updatePickerInput(session, "std_var_groupe",  choices = c("Aucun"="", cols_cat))
      shinyWidgets::updatePickerInput(session, "mh_var_expo",     choices = cols_cat)
      shinyWidgets::updatePickerInput(session, "mh_var_strate",   choices = cols_cat)
    }, session, titre = "Synchronisation des variables impossible",
      contexte = "[TRANSV] sync variables"))

    # ── [EXPERT] Standardisation directe (Tab 5) ──────────────────────────────
    shiny::observeEvent(input$btn_std, sans_erreur(function() {
      if (!exige_donnees()) return()
      d   <- rv$data
      vc  <- shiny::req(input$std_var_cas)
      vag <- shiny::req(input$std_var_age_grp)
      vg  <- input$std_var_groupe
      d$.cas <- as.integer(d[[vc]] == 1)

      grp <- if (!is.null(vg) && nchar(vg) > 0 && vg %in% names(d)) vg else NULL
      res <- tryCatch(
        standardize_prevalence(d, ".cas", vag, group_by = grp),
        error = function(e) {
          shinyWidgets::sendSweetAlert(session, title = "Erreur",
            text = e$message, type = "error"); NULL }
      )
      shiny::req(!is.null(res))

      output$plot_std <- plotly::renderPlotly({
        if (!is.null(grp) && grp %in% names(res)) {
          plotly::plot_ly(res,
            x = ~.data[[grp]], y = ~prevalence_std, type = "bar",
            error_y = list(type="data", symmetric=FALSE,
                           arrayminus=~prevalence_std-lower_std,
                           array=~upper_std-prevalence_std),
            marker = list(color="#e74c3c", line=list(color="#c0392b",width=1)),
            text   = ~paste0(.data[[grp]], "<br>Prev. std = ", prevalence_std,
                             "%<br>IC : [", lower_std, "; ", upper_std, "]"),
            hoverinfo = "text"
          ) |>
          plotly::layout(
            xaxis = list(title = grp),
            yaxis = list(title = "Pr\u00e9valence standardis\u00e9e (%)", range=c(0,100))
          )
        } else {
          plotly::plot_ly(
            x="Globale standardis\u00e9e", y=res$prevalence_std, type="bar",
            error_y=list(type="data", symmetric=FALSE,
                         arrayminus=res$prevalence_std-res$lower_std,
                         array=res$upper_std-res$prevalence_std),
            marker=list(color="#e74c3c")
          ) |> plotly::layout(yaxis=list(title="Prev. std (%)",range=c(0,100)))
        }
      })
      output$table_std <- DT::renderDT(
        DT::datatable(res, rownames=FALSE, options=list(pageLength=20, scrollX=TRUE))
      )
    }, session, titre = "Standardisation impossible",
      contexte = "[TRANSV] standardisation"))

    # ── [EXPERT] Mantel-Haenszel (Tab 6) ─────────────────────────────────────
    shiny::observeEvent(input$btn_mh, sans_erreur(function() {
      if (!exige_donnees()) return()
      d  <- rv$data
      ve <- shiny::req(input$mh_var_expo)
      vs <- shiny::req(input$mh_var_strate)
      lc <- input$mh_label_cas
      le <- input$mh_label_expo
      # Le helper attend une colonne « statut » (valeurs = label_cas) : la
      # synthétiser depuis la variable de cas sélectionnée plutôt que
      # d'exiger cette colonne exacte dans les données importées/simulées.
      if (!"statut" %in% names(d)) {
        vc_mh <- input$var_cas %||% ""
        if (!nzchar(vc_mh) || !vc_mh %in% names(d)) {
          shinyWidgets::sendSweetAlert(session,
            title = "Variable de cas manquante",
            text = "Sélectionnez d'abord une variable de cas dans l'onglet Prévalence, ou ajoutez une colonne « statut » aux données.",
            type = "warning")
          return()
        }
        vals_mh <- d[[vc_mh]]
        d$statut <- if (any(vals_mh == 1, na.rm = TRUE))
          ifelse(vals_mh == 1, lc, "non_cas")
        else
          ifelse(as.character(vals_mh) == lc, lc, "non_cas")
      }

      res <- tryCatch(
        mantel_haenszel(d, ve, vs, label_cas=lc, label_expose=le),
        error = function(e) {
          shinyWidgets::sendSweetAlert(session, title="Erreur MH",
            text=e$message, type="error"); NULL }
      )
      shiny::req(!is.null(res))

      output$mh_result_global <- shiny::renderUI(shiny::div(
        class = paste0("alert alert-",
          if (!is.na(res$p_value) && res$p_value<.05) "danger" else "secondary"),
        shiny::strong("OR MH = "), round(res$or_mh,3), " | ",
        shiny::strong("p CMH = "), round(res$p_value,5), " \u2014 ",
        res$interpretation
      ))

      output$plot_mh <- plotly::renderPlotly({
        plotly::plot_ly(res$strates,
          x=~or_strate, y=~strate, type="scatter", mode="markers",
          marker=list(size=10, color="#3498db"),
          text=~paste0(strate,"<br>OR = ",round(or_strate,3),"<br>n = ",n),
          hoverinfo="text", name="OR par strate"
        ) |>
          plotly::add_lines(x=c(res$or_mh,res$or_mh), y=c(0,1),
            line=list(color="#e74c3c",dash="dash",width=2), yref="paper",
            showlegend=TRUE, inherit=FALSE,
            name=paste0("OR MH = ", round(res$or_mh,3)), yref="paper") |>
          plotly::add_lines(x=c(1,1), y=c(0,1),
            line=list(color="#95a5a6",dash="dot",width=1.5),
            showlegend=FALSE, inherit=FALSE, yref="paper") |>
          plotly::layout(
            xaxis = list(title="OR (strate)", type="log"),
            yaxis = list(title="", autorange="reversed")
          )
      })

      output$table_mh <- DT::renderDT(
        DT::datatable(
          res$strates |> dplyr::mutate(
            or_strate = round(or_strate, 3)),
          rownames=FALSE,
          options=list(pageLength=20, scrollX=TRUE))
      )
    }, session, titre = "Analyse Mantel-Haenszel impossible",
      contexte = "[TRANSV] Mantel-Haenszel"))

    # ── Données brutes (Tab 7) ─────────────────────────────────────────────
    output$table_data <- DT::renderDT({
      d <- shiny::req(rv$data)
      DT::datatable(d, rownames = FALSE,
                    options = list(pageLength = 15, scrollX = TRUE))
    })

    output$dl_prevalence <- shiny::downloadHandler(
      filename = function() paste0("prevalence_transv_", Sys.Date(), ".csv"),
      content  = function(file) {
        shiny::req(rv$prev_res)
        utils::write.csv(rv$prev_res, file, row.names = FALSE)
      }
    )

    output$dl_fr <- shiny::downloadHandler(
      filename = function() paste0("facteurs_risque_", Sys.Date(), ".csv"),
      content  = function(file) {
        shiny::req(rv$fr_res)
        utils::write.csv(rv$fr_res, file, row.names = FALSE)
      }
    )

    output$dl_data <- shiny::downloadHandler(
      filename = function() paste0("transversale_", Sys.Date(), ".csv"),
      content  = function(file) {
        if (!is.null(rv$data)) utils::write.csv(rv$data, file, row.names = FALSE)
      }
    )
  })
}
