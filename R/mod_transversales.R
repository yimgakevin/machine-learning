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
        carte_module(
          title = shiny::tagList(shiny::icon("database"), " Source de données"),
          status = "primary", solidHeader = FALSE, width = 12,
          collapsible = TRUE,
          shiny::fluidRow(
            shiny::column(4,
              shinyWidgets::radioGroupButtons(
                ns("source_data"), "Source",
                choices  = c("Données simulées" = "sim",
                             "Données importées" = "import",
                             "Fichier déposé" = "fichier"),
                selected = "sim", status = "outline-primary", size = "sm"
              )
            ),
            shiny::column(3,
              shiny::conditionalPanel(
                condition = paste0("input['", ns("source_data"), "'] == 'sim'"),
                shiny::numericInput(ns("n_sujets"), "Taille échantillon",
                                    500, 50, 5000, step = 50)
              ),
              shiny::conditionalPanel(
                condition = paste0("input['", ns("source_data"), "'] == 'fichier'"),
                shiny::fileInput(
                  ns("fichier_transv"), "Jeu de données transversal",
                  accept = c(".csv", ".tsv", ".xlsx", ".xls"),
                  buttonLabel = "Choisir un fichier",
                  placeholder = "Aucun fichier sélectionné"
                ),
                shiny::div(class = "text-muted small",
                  "Une ligne par participant ; une variable de cas binaire (0/1) ",
                  "est requise pour les analyses.")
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

      # ── Tab 0 : Description (Tableau 1) ───────────────────────────────────
      shiny::tabPanel(
        shiny::tagList(shiny::icon("table"), " Description"),
        shiny::fluidRow(
          shiny::column(12,
            carte_module(
              title = "Tableau 1 — Caractéristiques selon le statut de cas",
              status = "primary", solidHeader = TRUE, width = 12,
              shiny::p(class = "text-muted small",
                shiny::icon("info-circle"),
                " Comparaison cas (variable de cas de l'onglet Prévalence = 1) vs non-cas : ",
                "moyennes ± écart-type (test de Wilcoxon) ou proportions des modalités ",
                "les plus fréquentes (test du chi-deux)."),
              shiny::downloadButton(ns("dl_desc"), "CSV",
                class = "btn-sm btn-outline-primary mb-2"),
              DT::DTOutput(ns("table_desc")),
              shiny::uiOutput(ns("desc_interpretation"))
            )
          )
        )
      ),

      # ── Tab 1 : Prévalence globale & par sous-groupe ────────────────────
      shiny::tabPanel(
        shiny::tagList(shiny::icon("chart-bar"), " Prévalence"),
        shiny::fluidRow(
          shiny::column(3,
            carte_module(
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
              shiny::p(class = "text-muted small mt-2",
                shiny::icon("rotate"),
                " Mise à jour automatique : recalcul à chaque changement de variable.")
            )
          ),
          shiny::column(9,
            shiny::fluidRow(
              shiny::column(12,
                carte_module(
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
                carte_module(
                  title = "Prévalence avec IC 95%",
                  status = "primary", solidHeader = TRUE, width = 12,
                  plotly::plotlyOutput(ns("plot_prevalence"), height = "380px"),
                  shiny::uiOutput(ns("prev_interpretation"))
                )
              )
            ),
            shiny::fluidRow(
              shiny::column(6,
                carte_module(
                  title = shiny::tagList(shiny::icon("layer-group"),
                    " Effet de grappe (DEFF) — qualité de l'échantillonnage"),
                  status = "warning", solidHeader = TRUE, width = 12,
                  shinyWidgets::pickerInput(ns("var_grappe"),
                    "Identifiant de grappe / district", choices = NULL),
                  shiny::uiOutput(ns("deff_resultat"))
                )
              ),
              shiny::column(6,
                carte_module(
                  title = shiny::tagList(shiny::icon("search"),
                    " Facteurs associés — régression Poisson univariée"),
                  status = "danger", solidHeader = TRUE, width = 12,
                  shiny::uiOutput(ns("poisson_resultats"))
                )
              ),
              shiny::column(12,
                carte_module(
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
            carte_module(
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
              shiny::p(class = "text-muted small mt-2",
                shiny::icon("rotate"),
                " Mise à jour automatique : recalcul à chaque changement de variable.")
            )
          ),
          shiny::column(9,
            shiny::fluidRow(
              shiny::column(12,
                carte_module(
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
                carte_module(
                  title = "Tableau des estimations",
                  status = "secondary", solidHeader = FALSE, width = 12,
                  shiny::downloadButton(ns("dl_fr"), "CSV",
                    class = "btn-sm btn-outline-primary mb-2"),
                  DT::DTOutput(ns("table_fr"))
                )
              ),
              shiny::fluidRow(
                shiny::column(12,
                  carte_module(
                    title = "E-value — sensibilité aux confondeurs non mesurés",
                    status = "info", solidHeader = TRUE, width = 12,
                    shiny::p(class = "text-muted small",
                      "Pour l'association significative la plus forte du tableau ci-dessus."),
                    shiny::uiOutput(ns("evalue_fr"))
                  )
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
            carte_module(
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
              shiny::p(class = "text-muted small mt-2",
                shiny::icon("rotate"),
                " Mise à jour automatique : recalcul à chaque changement de variable.")
            )
          ),
          shiny::column(8,
            shiny::fluidRow(
              shiny::column(6,
                carte_module(
                  title = "Prévalence par groupe d'âge",
                  status = "success", solidHeader = TRUE, width = 12,
                  plotly::plotlyOutput(ns("plot_age"), height = "320px")
                )
              ),
              shiny::column(6,
                carte_module(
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
            carte_module(
              title = "Comparaison de 2 groupes", status = "danger",
              solidHeader = TRUE, width = 12,
              shinyWidgets::pickerInput(ns("var_cas_rp"), "Variable de cas", choices = NULL),
              shinyWidgets::pickerInput(ns("var_groupe_rp"), "Variable de groupe", choices = NULL),
              shiny::uiOutput(ns("ui_groupes_rp")),
              shiny::p(class = "text-muted small mt-2",
                shiny::icon("rotate"),
                " Mise à jour automatique : recalcul à chaque changement de groupe.")
            )
          ),
          shiny::column(8,
            carte_module(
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
            carte_module(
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
                carte_module(
                  title = "Prévalence standardisée par âge (Méthode directe — Pop. OMS 2000)",
                  status = "danger", solidHeader = TRUE, width = 12,
                  plotly::plotlyOutput(ns("plot_std"), height = "380px")
                )
              )
            ),
            shiny::fluidRow(
              shiny::column(12,
                carte_module(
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
            carte_module(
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
                carte_module(
                  title = "OR de Mantel-Haenszel (CMH) par strate",
                  status = "warning", solidHeader = TRUE, width = 12,
                  shiny::uiOutput(ns("mh_result_global")),
                  plotly::plotlyOutput(ns("plot_mh"), height = "350px")
                )
              )
            ),
            shiny::fluidRow(
              shiny::column(12,
                carte_module(
                  title = "Détail par strate",
                  status = "secondary", solidHeader = FALSE, width = 12,
                  DT::DTOutput(ns("table_mh"))
                )
              )
            )
          )
        )
      ),

      # ── Tab 7 : [EXPERT] Poisson multivariée ajustée ────────────────────
      shiny::tabPanel(
        shiny::tagList(shiny::icon("sliders"),
          shiny::tags$span(class = "badge badge-danger ml-1", "EXPERT"),
          " Poisson ajustée"
        ),
        shiny::div(
          class = "callout callout-danger",
          shiny::icon("graduation-cap"), " ",
          shiny::strong("Régression de Poisson multivariée"),
          " (lien log, erreurs standards robustes HC0 si disponibles) : ",
          "rapports de prévalence ajustés pour l'exposition d'intérêt."
        ),
        shiny::fluidRow(
          shiny::column(3,
            carte_module(
              title = "Paramètres", status = "danger",
              solidHeader = TRUE, width = 12,
              shinyWidgets::pickerInput(ns("mv_var_cas"), "Variable de cas", choices = NULL),
              shinyWidgets::pickerInput(ns("mv_var_expo"), "Exposition d'intérêt", choices = NULL),
              shinyWidgets::pickerInput(ns("mv_vars_ajust"), "Confondants à ajuster",
                choices = NULL, multiple = TRUE,
                options = list(`actions-box` = TRUE)),
              shiny::actionButton(
                ns("btn_mv"),
                shiny::tagList(shiny::icon("calculator"), " Ajuster"),
                class = "btn-danger btn-block mt-2"
              )
            )
          ),
          shiny::column(9,
            shiny::fluidRow(
              shiny::column(12,
                carte_module(
                  title = "RP ajustés — exposition d'intérêt",
                  status = "primary", solidHeader = TRUE, width = 12,
                  shiny::uiOutput(ns("mv_result")),
                  plotly::plotlyOutput(ns("plot_mv"), height = "320px")
                )
              )
            ),
            shiny::fluidRow(
              shiny::column(12,
                carte_module(
                  title = "Tableau complet du modèle",
                  status = "secondary", solidHeader = FALSE, width = 12,
                  shiny::downloadButton(ns("dl_mv"), "CSV",
                    class = "btn-sm btn-outline-primary mb-2"),
                  DT::DTOutput(ns("table_mv"))
                )
              )
            )
          )
        )
      ),

      # ── Tab 8 : Données brutes ─────────────────────────────────────────
      shiny::tabPanel(
        shiny::tagList(shiny::icon("table"), " Données"),
        shiny::fluidRow(
          shiny::column(12,
            carte_module(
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
    rv  <- shiny::reactiveValues(data = NULL, prev_res = NULL, fr_res = NULL,
                                 depose = NULL)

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

    # Placeholders initiaux des sorties remplies uniquement au clic sur un
    # bouton « Calculer » ou après chargement (évite l'état .recalculating
    # permanent au 1er affichage d'un sous-onglet)
    output$ui_groupes_rp <- shiny::renderUI({ NULL })
    output$plot_std      <- plotly::renderPlotly({ NULL })
    output$table_std     <- DT::renderDT({ NULL })
    output$mh_result_global <- shiny::renderUI({ NULL })
    output$plot_mh       <- plotly::renderPlotly({ NULL })
    output$table_mh      <- DT::renderDT({ NULL })

    # ── Dépôt d'un jeu de données transversal (même patron que cas-témoin) ──
    # Le fichier est lu et diagnostiqué dès le dépôt ; il devient le jeu de
    # la source « Fichier déposé » au clic sur « Charger ».
    shiny::observeEvent(input$fichier_transv, {
      tryCatch({
        dep <- input$fichier_transv
        ext <- tolower(tools::file_ext(dep$name))
        lire <- function(sep) {
          if (identical(sep, ",")) lire_fichier(dep$datapath, ext)
          else lire_fichier(dep$datapath, "txt", sep = sep)
        }
        d <- tryCatch(lire(","), error = function(e) NULL)
        if (is.data.frame(d) && ext %in% c("csv", "tsv", "txt") && ncol(d) < 2) {
          d2 <- tryCatch(lire(";"), error = function(e) NULL)
          if (is.data.frame(d2) && ncol(d2) > ncol(d)) d <- d2
        }
        shinyjs::reset("fichier_transv")
        if (!is.data.frame(d) || nrow(d) == 0 || ncol(d) < 2) {
          shinyWidgets::sendSweetAlert(session, title = "Fichier illisible",
            text = "Le fichier déposé n'a pas pu être lu (CSV/TSV/XLSX avec en-têtes attendu).",
            type = "error")
          return()
        }
        rv$depose <- d
        bin <- names(d)[sapply(d, function(x) {
          u <- sort(unique(na.omit(x))); length(u) == 2 && all(u %in% c(0, 1))
        })]
        diag_schema <- diagnostiquer_schema(d, list(binaire_01 = bin))
        shinyWidgets::sendSweetAlert(session, title = "Fichier pris en compte",
          text = paste0(dep$name, " — ", nrow(d), " lignes × ", ncol(d),
                        " colonnes. ",
                        if (length(bin))
                          paste0("Variable(s) de cas binaire(s) détectée(s) : ",
                                 paste(utils::head(bin, 5), collapse = ", "),
                                 ". Cliquez « Charger ».")
                        else
                          paste0(diag_schema$message,
                                 " : les analyses de prévalence exigeront une variable de cas valide.")),
          type = if (length(bin)) "success" else "warning")
      }, error = function(e) {
        logger::log_error("[TRANSV] dépôt de fichier : {conditionMessage(e)}")
        shinyWidgets::sendSweetAlert(session, title = "Fichier illisible",
          text = conditionMessage(e), type = "error")
      })
    })

    # ── Chargement ────────────────────────────────────────────────────────
    shiny::observeEvent(input$btn_charger, sans_erreur(function() {
      if ((input$source_data %||% "sim") == "sim") {
        rv$data <- simulate_transversale(n = input$n_sujets)
        shinyWidgets::sendSweetAlert(session, title = "Chargé",
          text = paste0(input$n_sujets, " participants simulés."), type = "success")
      } else if (identical(input$source_data, "fichier")) {
        if (is.null(rv$depose)) {
          shinyWidgets::sendSweetAlert(session, title = "Aucun fichier déposé",
            text = "Déposez d'abord un fichier (CSV/TSV/XLSX), puis cliquez « Charger ».",
            type = "warning")
          return()
        }
        rv$data <- as.data.frame(rv$depose)
        shinyWidgets::sendSweetAlert(session, title = "Fichier chargé",
          text = paste0(nrow(rv$data), " lignes chargées depuis le fichier déposé."),
          type = "success")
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
      sel_cas <- pref(c("tdr", "tdr_positif", "cas_positif", "resultat_tdr",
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
      if (is.null(d) || nrow(d) == 0 || is.null(v) || !v %in% names(d))
        return(NULL)
      pos <- .dash_pos_vect(d[[v]])
      if (all(is.na(pos))) return(NULL)
      ok <- !is.na(pos)
      n <- sum(ok); x <- sum(pos[ok])
      ic <- ic_wilson(x, n)
      list(n = n, x = x, prev = ic["estimate"]*100,
           lo = ic["lower"]*100, hi = ic["upper"]*100)
    })

    output$kpi_n <- shiny::renderUI({
      d <- rv$data
      n <- if (!is.null(d)) nrow(d) else "—"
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

    # ── Calcul de prévalence local (format de retour garanti) ─────────────
    # Implémenté ici plutôt que via calculate_prevalence() : format de
    # retour unique (n_pos, groupe nommé), insensible aux variantes.
    calc_prev_local <- function(d, groupe = NULL, methode = "wilson") {
      ligne <- function(dd) {
        n <- nrow(dd)
        x <- if (all(is.na(dd$.cas))) NA_real_ else sum(dd$.cas, na.rm = TRUE)
        ic <- if (n == 0 || is.na(x)) {
          c(NA_real_, NA_real_, NA_real_)
        } else if (identical(methode, "clopper_pearson")) {
          bt <- stats::binom.test(x, n)
          c(100 * x / n, 100 * bt$conf.int[1], 100 * bt$conf.int[2])
        } else {
          z <- stats::qnorm(0.975); p <- x / n; den <- 1 + z^2 / n
          cen <- (p + z^2 / (2 * n)) / den
          haf <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / den
          c(p * 100, max(0, cen - haf) * 100, min(1, cen + haf) * 100)
        }
        data.frame(n_total = n, n_pos = x, prevalence = ic[1],
                   lower = ic[2], upper = ic[3])
      }
      if (is.null(groupe)) return(ligne(d))
      parties <- split(d, d[[groupe]])
      res_g <- do.call(rbind, lapply(parties, ligne))
      res_g[[groupe]] <- names(parties)
      rownames(res_g) <- NULL
      res_g
    }

    # ── Description (Tab 0) : Tableau 1 cas vs non-cas — réactif ──────────
    desc_calc <- shiny::reactive({
      shiny::validate(shiny::need(!is.null(rv$data),
        "Chargez d'abord des données (bouton « Charger » en haut du module)."))
      d <- rv$data
      vc <- input$var_cas
      shiny::validate(shiny::need(vc,
        "Sélectionnez une variable de cas (onglet Prévalence)."))
      shiny::validate(shiny::need(vc %in% names(d),
        "Variable de cas absente des données chargées."))
      brut <- if (is.character(d[[vc]])) {
        s <- tolower(trimws(as.character(d[[vc]])))
        ifelse(!is.na(s) & nzchar(s),
               s %in% c("1", "true", "cas", "oui", "positif", "positive"),
               NA)
      } else .dash_pos_vect(d[[vc]])
      shiny::validate(shiny::need(
        any(!is.na(brut)),
        "Variable de cas entièrement vide : comparaison cas / non-cas impossible."
      ))
      est_cas <- brut %in% TRUE
      est_non <- brut %in% FALSE
      n_cas <- sum(est_cas); n_non <- sum(est_non)
      txt_prop <- function(xx) {
        xx <- as.character(xx); xx <- xx[!is.na(xx)]
        if (!length(xx)) return("—")
        pr <- sort(prop.table(table(xx)), decreasing = TRUE)
        pr <- pr[seq_len(min(3, length(pr)))]
        paste0(names(pr), " : ", round(100 * as.numeric(pr), 1), "%",
               collapse = " ; ")
      }
      fmt_num <- function(xx) {
        xx <- suppressWarnings(as.numeric(xx))
        if (length(xx) == 0 || all(is.na(xx))) return("—")
        m <- round(mean(xx, na.rm = TRUE), 2)
        s <- if (sum(!is.na(xx)) < 2) "—" else round(stats::sd(xx, na.rm = TRUE), 2)
        paste0(m, " ± ", s)
      }
      lignes <- lapply(setdiff(names(d), vc), function(col) {
        x <- d[[col]]
        if (is.numeric(x) && length(unique(na.omit(x))) > 10) {
          p <- tryCatch(
            suppressWarnings(stats::wilcox.test(x[est_cas], x[est_non])$p.value),
            error = function(e) NA_real_)
          data.frame(Variable = col, Type = "Continue",
            Cas = fmt_num(x[est_cas]),
            Non_cas = fmt_num(x[est_non]),
            p_value = p, stringsAsFactors = FALSE)
        } else {
          p <- tryCatch(
            suppressWarnings(stats::chisq.test(
              table(as.character(x), brut))$p.value),
            error = function(e) NA_real_)
          data.frame(Variable = col, Type = "Catégorielle",
            Cas = txt_prop(x[est_cas]), Non_cas = txt_prop(x[est_non]),
            p_value = p, stringsAsFactors = FALSE)
        }
      })
      out <- do.call(rbind, lignes)
      names(out)[3:4] <- c(paste0("Cas (n=", n_cas, ")"),
                           paste0("Non-cas (n=", n_non, ")"))
      out
    })

    output$table_desc <- DT::renderDT({
      DT::datatable(desc_calc(), rownames = FALSE,
                    options = list(pageLength = 25, scrollX = TRUE)) |>
        DT::formatStyle("p_value",
          backgroundColor = DT::styleInterval(.05, c("#d4edda", "white")))
    })

    output$desc_interpretation <- shiny::renderUI({
      tab <- desc_calc()
      sig <- sum(!is.na(tab$p_value) & tab$p_value < 0.05)
      shiny::div(class = "alert alert-info mt-2",
        shiny::strong("Lecture : "),
        paste0(nrow(tab), " variables comparées entre cas et non-cas, ",
               sig, " différence(s) significative(s) au seuil de 5%. ",
               "Comparaisons univariées non ajustées : croiser avec les ",
               "facteurs de risque (onglet suivant) et la Poisson ajustée."))
    })

    # ── Prévalence stratifiée (Tab 1) — réactive : mise à jour automatique ──
    prev_calc <- shiny::reactive({
      shiny::validate(shiny::need(!is.null(rv$data),
        "Chargez d'abord des données (bouton « Charger » en haut du module)."))
      d   <- rv$data
      v   <- input$var_cas
      shiny::validate(shiny::need(v, "Sélectionnez une variable de cas."))
      shiny::validate(shiny::need(v %in% names(d),
        "Variable de cas absente des données chargées."))
      cas_v <- as.integer(.dash_pos_vect(d[[v]]))
      shiny::validate(shiny::need(any(!is.na(cas_v)),
        "Variable de cas entièrement vide : prévalence non calculable."))
      d$.cas <- cas_v

      grp <- if (isTRUE(input$stratifier) && !is.null(input$var_strate) &&
                   input$var_strate %in% names(d))
        input$var_strate else NULL

      res <- calc_prev_local(d, grp, methode = input$methode_ic %||% "wilson")
      shiny::validate(shiny::need(
        nrow(res) > 0 && any(!is.na(res$prevalence)),
        "Aucune prévalence calculable : cas ou strate non renseignés."
      ))
      list(res = res, grp = grp)
    })

    output$table_prevalence <- DT::renderDT({
        pc_prev <- prev_calc(); res <- pc_prev$res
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
        pc_prev <- prev_calc(); res <- pc_prev$res; grp <- pc_prev$grp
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
      output$prev_interpretation <- shiny::renderUI({
        pc_prev <- prev_calc(); res <- pc_prev$res; grp <- pc_prev$grp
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
      if (is.null(vc) || !vc %in% names(d)) {
        return(shiny::div(class = "alert alert-info",
          " Sélectionnez la variable de cas."))
      }
      mesure <- .dash_pos_vect(d[[vc]])
      ok <- !is.na(mesure) & !is.na(d[[vg]])
      if (!any(ok)) {
        return(shiny::div(class = "alert alert-info",
          " Variable de cas ou de grappe non renseignée : DEFF non calculable."))
      }
      res <- deff_grappes(as.integer(mesure[ok]), d[[vg]][ok])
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
      cas_pwr <- .dash_pos_vect(d[[vc]])
      if (all(is.na(cas_pwr))) {
        return(shiny::div(class = "alert alert-info",
          " Variable de cas entièrement vide : puissance non calculable."))
      }
      n_reel <- sum(!is.na(cas_pwr))
      p_obs <- mean(as.integer(cas_pwr), na.rm = TRUE)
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
      d$.cas <- as.integer(.dash_pos_vect(d[[vc]]))
      if (all(is.na(d$.cas))) {
        return(shiny::div(class = "alert alert-info",
          " Variable de cas entièrement vide : modèles non calculables."))
      }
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

    # ── Facteurs de risque (Tab 2) — réactif : mise à jour automatique ─────
    fr_calc <- shiny::reactive({
      shiny::validate(shiny::need(!is.null(rv$data),
        "Chargez d'abord des données (bouton « Charger » en haut du module)."))
      d   <- rv$data
      v   <- input$var_cas_fr
      vs  <- input$vars_fr
      shiny::validate(shiny::need(v, "Sélectionnez une variable de cas."),
                      shiny::need(v %in% names(d),
                                  "Variable de cas absente des données chargées."),
                      shiny::need(length(vs) > 0,
                                  "Sélectionnez au moins une covariable."))
      cas_fr <- as.integer(.dash_pos_vect(d[[v]]))
      shiny::validate(shiny::need(any(!is.na(cas_fr)),
        "Variable de cas entièrement vide : facteurs de risque non calculables."))
      d$.cas <- cas_fr

      res <- tryCatch(
        analyze_risk_factors(d, ".cas", vs, mesure = input$mesure_fr),
        error = function(e) e
      )
      if (inherits(res, "error")) {
        shiny::validate(shiny::need(FALSE,
          paste("Erreur d'analyse :", conditionMessage(res))))
      }
      shiny::validate(shiny::need(!is.null(res) && nrow(res) > 0,
        "Aucune association calculable pour ces variables."))

      res$couleur <- ifelse(!is.na(res$p_value) & res$p_value < .05 & res$estimate > 1,
                     "#e74c3c",
                     ifelse(!is.na(res$p_value) & res$p_value < .05 & res$estimate < 1,
                     "#27ae60", "#95a5a6"))
      res$y_label <- paste0(res$variable, " : ", res$category)
      res[order(res$estimate, decreasing = FALSE), ]
    })

      output$plot_fr <- plotly::renderPlotly({
        res <- fr_calc()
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
        res <- fr_calc()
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
        res <- fr_calc()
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

    # ── E-value (confusion non mesurée) pour l'association la plus forte ──
    output$evalue_fr <- shiny::renderUI({
      res <- fr_calc()
      evalue_de <- function(rr) {
        if (is.null(rr) || length(rr) == 0 || is.na(rr) || rr <= 0) return(NA_real_)
        x <- if (rr < 1) 1 / rr else rr
        x + sqrt(x * (x - 1))
      }
      sig <- !is.na(res$p_value) & res$p_value < 0.05 & !is.na(res$estimate)
      if (!any(sig)) {
        return(shiny::div(class = "alert alert-warning",
          " Aucune association significative : E-value non calculée."))
      }
      candidats <- res[sig, ]
      i <- which.max(abs(log(candidats$estimate)))
      r <- candidats[i, ]
      e_pt <- evalue_de(r$estimate)
      borne <- if (r$estimate >= 1) r$lower else r$upper
      e_ci <- if (!is.na(borne) &&
                  ((r$estimate >= 1 && borne > 1) || (r$estimate < 1 && borne < 1)))
        evalue_de(borne) else 1
      shiny::div(class = "alert alert-info",
        shiny::strong(paste0("E-value = ", round(e_pt, 2),
          " (borne d'IC la plus proche de 1 : ", round(e_ci, 2), ")")),
        shiny::br(),
        shiny::tags$small(paste0(
          "Pour « ", r$variable, " — ", r$category, " » (", input$mesure_fr,
          " = ", round(r$estimate, 2), "). Un confondeur non mesuré devrait ",
          "être associé à la fois à l'exposition et au cas avec un ratio ",
          "d'au moins ", round(e_pt, 2), " pour expliquer l'association observée."))
      )
    })

    # ── Démographie (Tab 3) — réactive : mise à jour automatique ──────────
    demo_calc <- shiny::reactive({
      shiny::validate(shiny::need(!is.null(rv$data),
        "Chargez d'abord des données (bouton « Charger » en haut du module)."))
      d  <- rv$data
      v  <- input$var_cas_demo
      shiny::validate(shiny::need(v, "Sélectionnez une variable de cas."))
      shiny::validate(shiny::need(v %in% names(d),
        "Variable de cas absente des données chargées."))
      va <- input$var_age
      vs <- input$var_sexe
      cas_d <- as.integer(.dash_pos_vect(d[[v]]))
      shiny::validate(shiny::need(any(!is.na(cas_d)),
        "Variable de cas entièrement vide : démographie non calculable."))
      d$.cas <- cas_d
      list(
        p_age  = if (!is.null(va) && va %in% names(d))
                   calc_prev_local(d, va) else NULL,
        p_sexe = if (!is.null(vs) && vs %in% names(d))
                   calc_prev_local(d, vs) else NULL,
        va = va, vs = vs
      )
    })

    output$plot_age <- plotly::renderPlotly({
      dc <- demo_calc(); p_age <- dc$p_age; va <- dc$va
      shiny::validate(shiny::need(!is.null(p_age),
        "Sélectionnez une variable d'âge / groupe d'âge valide."))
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
    output$plot_sexe <- plotly::renderPlotly({
      dc <- demo_calc(); p_sexe <- dc$p_sexe; vs <- dc$vs
      shiny::validate(shiny::need(!is.null(p_sexe),
        "Sélectionnez une variable de sexe valide."))
      cols_sexe <- grDevices::colorRampPalette(c("#3498db","#e74c3c","#27ae60"))(nrow(p_sexe))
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

    # ── Rapport de prévalence — réactif : mise à jour automatique ──────────
    rp_calc <- shiny::reactive({
      shiny::validate(shiny::need(!is.null(rv$data),
        "Chargez d'abord des données (bouton « Charger » en haut du module)."))
      d   <- rv$data
      v   <- input$var_cas_rp
      vg  <- input$var_groupe_rp
      g1  <- input$groupe_expose
      g0  <- input$groupe_ref
      shiny::validate(
        shiny::need(v, "Sélectionnez une variable de cas."),
        shiny::need(vg, "Sélectionnez une variable de groupe."),
        shiny::need(g1, "Sélectionnez le groupe exposé."),
        shiny::need(g0, "Sélectionnez le groupe de référence."))

      cas_rp <- as.integer(.dash_pos_vect(d[[v]]))
      shiny::validate(shiny::need(any(!is.na(cas_rp)),
        "Variable de cas entièrement vide : rapport de prévalence non calculable."))
      d$.cas <- cas_rp
      d1 <- d[!is.na(d[[vg]]) & d[[vg]] == g1, ]
      d0 <- d[!is.na(d[[vg]]) & d[[vg]] == g0, ]
      shiny::validate(
        shiny::need(any(!is.na(d1$.cas)), "Groupe exposé : cas non renseignés."),
        shiny::need(any(!is.na(d0$.cas)), "Groupe de référence : cas non renseignés.")
      )
      p1 <- 100 * sum(d1$.cas, na.rm=TRUE) / sum(!is.na(d1$.cas))
      p0 <- 100 * sum(d0$.cas, na.rm=TRUE) / sum(!is.na(d0$.cas))
      n1 <- sum(!is.na(d1$.cas)); n0 <- sum(!is.na(d0$.cas))

      res <- tryCatch(
        calculate_prevalence_ratio(p1, p0, n1, n0),
        error = function(e) NULL
      )
      list(res = res, p1 = p1, p0 = p0, d1 = d1, d0 = d0, n1 = n1, n0 = n0)
    })

      output$rp_result <- shiny::renderUI({
        pc_rp <- rp_calc(); res <- pc_rp$res; p1 <- pc_rp$p1; p0 <- pc_rp$p0
        d1 <- pc_rp$d1; d0 <- pc_rp$d0
        if (is.null(res)) return(shiny::div(class = "alert alert-danger",
                                            "Calcul impossible."))
        coul <- if (!is.na(res$p_value) && res$p_value < .05 && res$rp > 1)
          "danger" else if (!is.na(res$p_value) && res$p_value < .05 && res$rp < 1)
          "success" else "secondary"
        shiny::tagList(
          shiny::fluidRow(
            shiny::column(3, carte_module(
              title = "Prévalence : exposés", status = "warning",
              solidHeader = TRUE, width = 12,
              shiny::h2(paste0(round(p1,1), "%"), class = "text-center text-warning"),
              shiny::p(paste0("n = ", pc_rp$n1), class = "text-muted text-center small")
            )),
            shiny::column(3, carte_module(
              title = "Prévalence : référence", status = "info",
              solidHeader = TRUE, width = 12,
              shiny::h2(paste0(round(p0,1), "%"), class = "text-center text-info"),
              shiny::p(paste0("n = ", pc_rp$n0), class = "text-muted text-center small")
            )),
            shiny::column(3, carte_module(
              title = "RP (IC 95%)", status = coul,
              solidHeader = TRUE, width = 12,
              shiny::h2(round(res$rp, 2), class = "text-center"),
              shiny::p(res$label, class = "text-muted text-center small")
            )),
            shiny::column(3, carte_module(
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
      shinyWidgets::updatePickerInput(session, "mv_var_cas",      choices = cand, selected = cand[1])
      shinyWidgets::updatePickerInput(session, "mv_var_expo",     choices = cols_cat)
      shinyWidgets::updatePickerInput(session, "mv_vars_ajust",   choices = cols_cat)
    }, session, titre = "Synchronisation des variables impossible",
      contexte = "[TRANSV] sync variables"))

    # ── [EXPERT] Standardisation directe (Tab 5) ──────────────────────────────
    shiny::observeEvent(input$btn_std, sans_erreur(function() {
      if (!exige_donnees()) return()
      d   <- rv$data
      vc  <- shiny::req(input$std_var_cas)
      vag <- shiny::req(input$std_var_age_grp)
      vg  <- input$std_var_groupe
      if (!vc %in% names(d)) {
        shinyWidgets::sendSweetAlert(session, title = "Variable de cas invalide",
          text = "La variable de cas sélectionnée est absente des données.",
          type = "warning")
        return()
      }
      cas_std <- as.integer(.dash_pos_vect(d[[vc]]))
      if (all(is.na(cas_std))) {
        shinyWidgets::sendSweetAlert(session, title = "Variable de cas invalide",
          text = "La variable de cas sélectionnée est entièrement vide.",
          type = "warning")
        return()
      }
      d$.cas <- cas_std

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
        pos_mh <- .dash_pos_vect(vals_mh)
        if (all(is.na(pos_mh))) {
          shinyWidgets::sendSweetAlert(session,
            title = "Variable de cas non renseignée",
            text = "La variable de cas sélectionnée est entièrement vide : analyse de Mantel-Haenszel impossible.",
            type = "warning")
          return()
        }
        d$statut <- ifelse(pos_mh %in% TRUE, lc,
                           ifelse(pos_mh %in% FALSE, "non_cas", NA_character_))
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

    # ── [EXPERT] Poisson multivariée ajustée (Tab 7) — async worker ───────
    mv_res <- shiny::reactiveVal(NULL)
    mv_running <- shiny::reactiveVal(FALSE)

    output$table_mv <- DT::renderDT({
      res <- shiny::req(mv_res())
      DT::datatable(res$tab, rownames = FALSE,
        options = list(pageLength = 20, scrollX = TRUE)) |>
        DT::formatStyle("p_value",
          backgroundColor = DT::styleInterval(.05, c("#d4edda", "white")))
    })

    output$mv_result <- shiny::renderUI({
      if (isTRUE(mv_running())) return(shiny::div(class = "alert alert-info",
        shiny::icon("spinner", class = "fa-spin"), " Ajustement en cours…"))
      res <- shiny::req(mv_res())
      ex_rows <- res$ex_rows; ex <- res$ex; aj <- res$aj
      if (nrow(ex_rows) == 0) {
        return(shiny::div(class = "alert alert-warning",
          " Exposition sans coefficient estimé (modalité de référence ou variable constante)."))
      }
      coul <- if (any(!is.na(ex_rows$p_value) & ex_rows$p_value < .05)) "success" else "secondary"
      shiny::div(class = paste0("alert alert-", coul),
        shiny::strong(paste0("RP ajusté(s) pour « ", ex, " »",
          if (length(aj)) paste0(" (ajusté sur : ", paste(aj, collapse = ", "), ")") else " (non ajusté)", " :")),
        shiny::tags$ul(lapply(seq_len(nrow(ex_rows)), function(i) {
          shiny::tags$li(paste0(ex_rows$terme[i], " : RP = ", ex_rows$RP[i],
            " (IC95 [", ex_rows$IC95_inf[i], " ; ", ex_rows$IC95_sup[i],
            "]), p = ", ex_rows$p_value[i]))
        })))
    })

    output$plot_mv <- plotly::renderPlotly({
      res <- shiny::req(mv_res())
      ex_rows <- res$ex_rows
      shiny::req(nrow(ex_rows) > 0)
      plotly::plot_ly(ex_rows,
        x = ~RP, y = ~terme, type = "scatter", mode = "markers",
        error_x = list(type = "data", symmetric = FALSE,
                       arrayminus = ~RP - IC95_inf, array = ~IC95_sup - RP),
        marker = list(size = 11, color = "#c0392b"),
        text = ~paste0(terme, "<br>RP ajusté = ", RP,
                       "<br>IC95 : [", IC95_inf, " ; ", IC95_sup, "]<br>p = ", p_value),
        hoverinfo = "text") |>
        plotly::add_lines(x = c(1, 1), y = c(0, nrow(ex_rows) + 1),
          line = list(color = "#7f8c8d", dash = "dash"), inherit = FALSE,
          showlegend = FALSE, yref = "paper") |>
        plotly::layout(xaxis = list(title = "RP ajusté (IC 95%)", type = "log"),
                       yaxis = list(title = ""))
    })

    shiny::observeEvent(input$btn_mv, sans_erreur(function() {
      if (!exige_donnees()) return()
      if (isTRUE(mv_running())) return()
      d  <- rv$data
      vc <- input$mv_var_cas %||% ""
      ex <- input$mv_var_expo %||% ""
      if (!nzchar(vc) || !vc %in% names(d) || !nzchar(ex) || !ex %in% names(d)) {
        shinyWidgets::sendSweetAlert(session, title = "Variables manquantes",
          text = "Sélectionnez une variable de cas et une exposition d'intérêt.",
          type = "warning")
        return()
      }
      aj <- intersect(setdiff(input$mv_vars_ajust %||% character(0), ex), names(d))
      mv_running(TRUE)
      compteur_incrementer("workers_actifs")
      compteur_incrementer("workers_total")
      mv_res(NULL)
      future_promise_isole({
        tryCatch({
          d$.cas <- as.integer(.dash_pos_vect(d[[vc]]))
          if (all(is.na(d$.cas)))
            return(list(erreur = "Variable de cas entièrement vide : modèle impossible."))
          vars_mod <- c(ex, aj)
          keep <- character(0)
          for (v in vars_mod) {
            if (is.character(d[[v]]) || is.logical(d[[v]])) d[[v]] <- as.factor(d[[v]])
            nv <- length(unique(na.omit(d[[v]])))
            if (nv >= 2 && nv <= 25) keep <- c(keep, v)
          }
          if (!ex %in% keep)
            return(list(erreur = "La variable d'exposition doit avoir entre 2 et 25 modalités."))
          form <- stats::as.formula(paste(".cas ~", paste(keep, collapse = " + ")))
          fit <- stats::glm(form, family = stats::poisson(), data = d)
          co_mat <- tryCatch({
            as.matrix(lmtest::coeftest(fit,
                                       vcov = sandwich::vcovHC(fit, type = "HC0")))
          }, error = function(e) summary(fit)$coefficients)
          tab <- data.frame(
            terme = rownames(co_mat),
            RP = round(exp(co_mat[, 1]), 3),
            IC95_inf = round(exp(co_mat[, 1] - 1.96 * co_mat[, 2]), 3),
            IC95_sup = round(exp(co_mat[, 1] + 1.96 * co_mat[, 2]), 3),
            p_value = signif(co_mat[, 4], 3),
            stringsAsFactors = FALSE, check.names = FALSE)
          ex_rows <- tab[startsWith(tab$terme, ex), , drop = FALSE]
          if (nrow(ex_rows) == 0) ex_rows <- tab[tab$terme == ex, , drop = FALSE]
          list(tab = tab, ex_rows = ex_rows, ex = ex, aj = aj)
        }, error = function(e) list(erreur = conditionMessage(e)))
      }, seed = TRUE) |>
        promises::then(
          onFulfilled = promises_sans_risque(function(res) {
            mv_running(FALSE)
            compteur_incrementer("workers_actifs", -1L)
            if (!is.null(res$erreur)) {
              shinyWidgets::sendSweetAlert(session, title = "Échec du modèle",
                text = res$erreur, type = "error")
              return()
            }
            mv_res(res)
          }),
          onRejected = promises_sans_risque(function(e) {
            mv_running(FALSE)
            compteur_incrementer("workers_actifs", -1L)
            shinyWidgets::sendSweetAlert(session, title = "Échec du modèle",
              text = conditionMessage(e), type = "error")
            logger::log_error("[TRANSV] Poisson ajustée worker : {conditionMessage(e)}")
          })
        )
    }, session, titre = "Poisson multivariée impossible",
      contexte = "[TRANSV] Poisson ajustée"))

    # ── Données brutes (Tab 8) ─────────────────────────────────────────────
    output$table_data <- DT::renderDT({
      d <- shiny::req(rv$data)
      DT::datatable(d, rownames = FALSE,
                    options = list(pageLength = 15, scrollX = TRUE))
    })

    output$dl_desc <- shiny::downloadHandler(
      filename = function() paste0("tableau1_transv_", Sys.Date(), ".csv"),
      content  = function(file) {
        res <- tryCatch(desc_calc(), error = function(e) NULL)
        shiny::req(res)
        utils::write.csv(res, file, row.names = FALSE)
      }
    )

    output$dl_mv <- shiny::downloadHandler(
      filename = function() paste0("poisson_ajustee_transv_", Sys.Date(), ".csv"),
      content  = function(file) {
        res <- tryCatch(mv_res()$tab, error = function(e) NULL)
        shiny::req(res)
        utils::write.csv(res, file, row.names = FALSE)
      }
    )

    output$dl_prevalence <- shiny::downloadHandler(
      filename = function() paste0("prevalence_transv_", Sys.Date(), ".csv"),
      content  = function(file) {
        res <- tryCatch(prev_calc()$res, error = function(e) NULL)
        shiny::req(res)
        utils::write.csv(res, file, row.names = FALSE)
      }
    )

    output$dl_fr <- shiny::downloadHandler(
      filename = function() paste0("facteurs_risque_", Sys.Date(), ".csv"),
      content  = function(file) {
        res <- tryCatch(fr_calc(), error = function(e) NULL)
        shiny::req(res)
        utils::write.csv(res, file, row.names = FALSE)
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
