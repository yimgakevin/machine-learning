# =============================================================================
# R/mod_longitudinales.R
# Module Études Longitudinales — Cohortes Paludisme
# Malaria AI Decision System — DSAMID
# =============================================================================

#' UI du module Études Longitudinales
#' @param id Namespace Shiny
#' @export
mod_longitudinales_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(

    # ── Callout pédagogique ────────────────────────────────────────────────
    shiny::div(
      class = "callout callout-info",
      shiny::h5(shiny::icon("timeline"), " Études Longitudinales — Cohortes"),
      shiny::p(
        "Les études ", shiny::strong("longitudinales"), " suivent des sujets",
        " dans le temps pour mesurer l'", shiny::strong("incidence"),
        " d'un événement (premier épisode, décès, guérison) et l'évolution",
        " de biomarqueurs. Elles permettent d'estimer le",
        shiny::strong("taux d'incidence"), " (Poisson), les",
        shiny::strong("courbes de rétention"), " et les",
        shiny::strong("trajectoires biologiques"), " (hémoglobine, parasitémie)."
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
            shiny::column(4,
              shiny::conditionalPanel(
                condition = paste0("input['", ns("source_data"), "'] == 'sim'"),
                shiny::fluidRow(
                  shiny::column(6,
                    shiny::numericInput(ns("n_sujets"),  "Nb sujets",  200, 20, 2000)),
                  shiny::column(6,
                    shiny::numericInput(ns("n_visites"), "Nb visites", 6,   2,  24))
                )
              ),
              shiny::conditionalPanel(
                condition = paste0("input['", ns("source_data"), "'] == 'fichier'"),
                shiny::fileInput(
                  ns("fichier_longi"), "Jeu de données longitudinal",
                  accept = c(".csv", ".tsv", ".xlsx", ".xls"),
                  buttonLabel = "Choisir un fichier",
                  placeholder = "Aucun fichier sélectionné"
                ),
                shiny::div(class = "text-muted small",
                  "Format long : une ligne par visite, avec identifiant sujet, ",
                  "numéro de visite ou temps de suivi et variable événement.")
              )
            ),
            shiny::column(4,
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
      shiny::uiOutput(ns("kpi_n_sujets")),
      shiny::uiOutput(ns("kpi_n_visites")),
      shiny::uiOutput(ns("kpi_n_events")),
      shiny::uiOutput(ns("kpi_retention"))
    ),

    # ── Onglets ───────────────────────────────────────────────────────────
    bs4Dash::bs4TabCard(
      id = ns("tab_long"), width = 12,
      status = "success", solidHeader = TRUE, side = "left",

      # ── Tab 0 : Description de la cohorte ─────────────────────────────────
      shiny::tabPanel(
        shiny::tagList(shiny::icon("table"), " Description"),
        shiny::fluidRow(
          shiny::column(12,
            carte_module(
              title = "Caractéristiques de la cohorte à l'inclusion (1 ligne par sujet)",
              status = "primary", solidHeader = TRUE, width = 12,
              shiny::p(class = "text-muted small",
                shiny::icon("info-circle"),
                " Première visite de chaque sujet, décrite globalement et ",
                "par groupe (variable de groupe de l'onglet Incidence)."),
              shiny::downloadButton(ns("dl_cohorte"), "CSV",
                class = "btn-sm btn-outline-primary mb-2"),
              DT::DTOutput(ns("table_cohorte")),
              shiny::uiOutput(ns("cohorte_interpretation"))
            )
          )
        )
      ),

      # ── Tab 1 : Incidence ────────────────────────────────────────────────
      shiny::tabPanel(
        shiny::tagList(shiny::icon("chart-line"), " Taux d'Incidence"),
        shiny::fluidRow(
          shiny::column(3,
            carte_module(
              title = "Paramètres", status = "success",
              solidHeader = TRUE, width = 12,
              shinyWidgets::pickerInput(
                ns("var_event"), "Variable événement (1=oui)",
                choices = NULL
              ),
              shinyWidgets::pickerInput(
                ns("var_temps"), "Variable temps (jours ou mois)",
                choices = NULL
              ),
              shinyWidgets::pickerInput(
                ns("var_groupe_inc"), "Stratifier par",
                choices = NULL
              ),
              shiny::hr(),
              shiny::selectInput(
                ns("unite_temps"), "Unité du dénominateur",
                choices = c("personnes-années" = "personnes-ann\u00e9es",
                            "personnes-mois"   = "personnes-mois")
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
                  title = "Taux d'incidence pour 1 000 unités-temps (Poisson exact)",
                  status = "success", solidHeader = TRUE, width = 12,
                  shiny::p(class = "text-muted small",
                    shiny::icon("info-circle"),
                    " IC 95% de Garwood (Poisson exact). Chaque barre = un groupe/bras."
                  ),
                  plotly::plotlyOutput(ns("plot_incidence"), height = "380px"),
                  shiny::uiOutput(ns("inc_interpretation"))
                )
              )
            ),
            shiny::fluidRow(
              shiny::column(12,
                carte_module(
                  title = "Tableau des taux d'incidence",
                  status = "secondary", solidHeader = FALSE, width = 12,
                  shiny::downloadButton(ns("dl_incidence"), "CSV",
                    class = "btn-sm btn-outline-primary mb-2"),
                  DT::DTOutput(ns("table_incidence"))
                )
              )
            ),
            shiny::fluidRow(
              shiny::column(12,
                carte_module(
                  title = shiny::tagList(shiny::icon("balance-scale"),
                    " IRR — ratio de taux d'incidence entre groupes (person-temps)"),
                  status = "info", solidHeader = TRUE, width = 12,
                  shiny::p(class = "text-muted small",
                    "IRR = taux d'incidence du groupe 1 / groupe 0. IC 95 % exact, ",
                    "test du score de Poisson. IRR > 1 : le groupe 1 a plus d'épisodes."),
                  shiny::uiOutput(ns("irr_resultats"))
                )
              ),
              shiny::column(12,
                carte_module(
                  title = shiny::tagList(shiny::icon("battery-three-quarters"),
                    " Puissance OBSERVÉE de l'étude"),
                  status = "success", solidHeader = TRUE, width = 12,
                  shiny::uiOutput(ns("pwr_longi_resultat"))
                )
              )
            )
          )
        )
      ),

      # ── Tab 2 : Rétention de la cohorte ──────────────────────────────────
      shiny::tabPanel(
        shiny::tagList(shiny::icon("people-group"), " Rétention"),
        shiny::fluidRow(
          shiny::column(3,
            carte_module(
              title = "Paramètres", status = "warning",
              solidHeader = TRUE, width = 12,
              shinyWidgets::pickerInput(
                ns("var_groupe_ret"), "Stratifier par bras/groupe",
                choices = NULL
              ),
              shinyWidgets::pickerInput(
                ns("var_present"), "Variable présence à la visite (1=présent)",
                choices = NULL
              ),
              shiny::p(class = "text-muted small mt-2",
                shiny::icon("rotate"),
                " Mise à jour automatique : recalcul à chaque changement de variable.")
            )
          ),
          shiny::column(9,
            carte_module(
              title = "Courbe de rétention par visite",
              status = "warning", solidHeader = TRUE, width = 12,
              shiny::p(class = "text-muted small",
                shiny::icon("info-circle"),
                " Pourcentage de sujets encore présents à chaque visite de suivi."
              ),
              plotly::plotlyOutput(ns("plot_retention"), height = "400px")
            )
          )
        )
      ),

      # ── Tab 3 : Trajectoire biomarqueur ──────────────────────────────────
      shiny::tabPanel(
        shiny::tagList(shiny::icon("dna"), " Biomarqueurs"),
        shiny::fluidRow(
          shiny::column(3,
            carte_module(
              title = "Paramètres", status = "danger",
              solidHeader = TRUE, width = 12,
              shinyWidgets::pickerInput(
                ns("var_biomarker"), "Biomarqueur à suivre",
                choices = NULL
              ),
              shinyWidgets::pickerInput(
                ns("var_temps_bio"), "Variable temps / visite",
                choices = NULL
              ),
              shinyWidgets::pickerInput(
                ns("var_groupe_bio"), "Stratifier par",
                choices = NULL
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
                  title = "Trajectoire longitudinale du biomarqueur (Moyenne ± IC 95%)",
                  status = "danger", solidHeader = TRUE, width = 12,
                  shiny::p(class = "text-muted small",
                    shiny::icon("info-circle"),
                    " Ruban = IC 95% autour de la moyenne. Chaque point = une visite."
                  ),
                  plotly::plotlyOutput(ns("plot_biomarker"), height = "420px")
                )
              )
            ),
            shiny::fluidRow(
              shiny::column(12,
                carte_module(
                  title = "Tableau de résumé par visite",
                  status = "secondary", solidHeader = FALSE, width = 12,
                  shiny::downloadButton(ns("dl_biomarker"), "CSV",
                    class = "btn-sm btn-outline-primary mb-2"),
                  DT::DTOutput(ns("table_biomarker"))
                )
              )
            )
          )
        )
      ),

      # ── Tab 4 : Suivi des épisodes dans le temps ──────────────────────────
      shiny::tabPanel(
        shiny::tagList(shiny::icon("calendar-days"), " Suivi des épisodes"),
        shiny::fluidRow(
          shiny::column(3,
            carte_module(
              title = "Paramètres", status = "info",
              solidHeader = TRUE, width = 12,
              shinyWidgets::pickerInput(
                ns("var_episode"), "Variable épisode paludisme",
                choices = NULL
              ),
              shinyWidgets::pickerInput(
                ns("var_visite_ep"), "Variable visite / période",
                choices = NULL
              ),
              shinyWidgets::pickerInput(
                ns("var_groupe_ep"), "Stratifier par",
                choices = NULL
              ),
              shiny::p(class = "text-muted small mt-2",
                shiny::icon("rotate"),
                " Mise à jour automatique : recalcul à chaque changement de variable.")
            )
          ),
          shiny::column(9,
            carte_module(
              title = "Incidence cumulée des épisodes par visite",
              status = "info", solidHeader = TRUE, width = 12,
              plotly::plotlyOutput(ns("plot_episode"), height = "420px")
            )
          )
        )
      ),

      # ── Tab 5 : [EXPERT] Modèle mixte lme4 ──────────────────────────────
      shiny::tabPanel(
        shiny::tagList(shiny::icon("chart-line"),
          shiny::tags$span(class="badge badge-danger ml-1", "EXPERT"),
          " Modèle Mixte"
        ),
        shiny::div(
          class = "callout callout-danger",
          shiny::icon("graduation-cap"), " Le ",
          shiny::strong("modèle linéaire mixte (lme4)"),
          " tient compte de la ", shiny::tags$i("non-indépendance"),
          " des mesures répétées sur le même sujet (effet aléatoire sujet).",
          " L'ICC mesure la proportion de variance due aux sujets."
        ),
        shiny::fluidRow(
          shiny::column(3,
            carte_module(
              title = "Paramètres", status = "danger",
              solidHeader = TRUE, width = 12,
              shinyWidgets::pickerInput(ns("lme_outcome"), "Variable réponse (continue)", choices = NULL),
              shinyWidgets::pickerInput(ns("lme_temps"),   "Variable temps / visite",    choices = NULL),
              shinyWidgets::pickerInput(ns("lme_groupe"),  "Interaction avec groupe",     choices = NULL),
              shiny::actionButton(
                ns("btn_lme"),
                shiny::tagList(shiny::icon("play"), " Ajuster le modèle"),
                class = "btn-danger btn-block mt-2"
              )
            )
          ),
          shiny::column(9,
            shiny::fluidRow(
              shiny::column(4,
                carte_module(title="ICC", status="danger", solidHeader=TRUE, width=12,
                  shiny::uiOutput(ns("lme_icc")))
              ),
              shiny::column(4,
                carte_module(title="AIC", status="secondary", solidHeader=FALSE, width=12,
                  shiny::uiOutput(ns("lme_aic")))
              ),
              shiny::column(4,
                carte_module(title="Formule", status="secondary", solidHeader=FALSE, width=12,
                  shiny::uiOutput(ns("lme_formula")))
              )
            ),
            shiny::fluidRow(
              shiny::column(12,
                carte_module(
                  title = "Effets fixes (modèle mixte)",
                  status = "danger", solidHeader = TRUE, width = 12,
                  DT::DTOutput(ns("table_lme"))
                )
              )
            )
          )
        )
      ),

      # ── Tab 6 : [EXPERT] Cochran-Armitage + Binomial Négatif ────────────
      shiny::tabPanel(
        shiny::tagList(shiny::icon("arrow-trend-up"),
          shiny::tags$span(class="badge badge-warning ml-1", "EXPERT"),
          " Tendance & NB"
        ),
        shiny::div(
          class = "callout callout-warning",
          shiny::icon("graduation-cap"), " ",
          shiny::strong("Test de Cochran-Armitage"),
          " (tendance linéaire sur données ordinales) + ",
          shiny::strong("Régression Binomiale Négative"),
          " pour modéliser les comptages d'épisodes surdispersés (IRR par bras)."
        ),
        shiny::fluidRow(
          shiny::column(3,
            carte_module(
              title="Cochran-Armitage", status="warning",
              solidHeader=TRUE, width=12,
              shinyWidgets::pickerInput(ns("ca_var_cas"),     "Variable binaire (cas)", choices=NULL),
              shinyWidgets::pickerInput(ns("ca_var_ordinal"), "Variable ordinale",      choices=NULL),
              shiny::actionButton(ns("btn_ca"),
                shiny::tagList(shiny::icon("arrow-trend-up"), " Tester"),
                class="btn-warning btn-block mt-2")
            ),
            carte_module(
              title="Binomial Négatif", status="info",
              solidHeader=TRUE, width=12,
              shinyWidgets::pickerInput(ns("nb_var_count"), "Variable comptage",  choices=NULL),
              shinyWidgets::pickerInput(ns("nb_covariables"), "Covariables (IRR)",
                choices=NULL, multiple=TRUE,
                options=list(`actions-box`=TRUE)),
              shiny::actionButton(ns("btn_nb"),
                shiny::tagList(shiny::icon("calculator"), " Ajuster NB"),
                class="btn-info btn-block mt-2")
            )
          ),
          shiny::column(9,
            carte_module(
              title="Résultat Cochran-Armitage", status="warning",
              solidHeader=TRUE, width=12,
              shiny::uiOutput(ns("ca_result"))
            ),
            carte_module(
              title="Incidence Rate Ratios (IR — Binomial Négatif)",
              status="info", solidHeader=TRUE, width=12,
              plotly::plotlyOutput(ns("plot_nb"), height="320px"),
              DT::DTOutput(ns("table_nb"))
            )
          )
        )
      ),

      # ── Tab 7 : [EXPERT] Cox temps-à-événement ───────────────────────────
      shiny::tabPanel(
        shiny::tagList(shiny::icon("gear"),
          shiny::tags$span(class = "badge badge-danger ml-1", "EXPERT"),
          " Cox (survie)"
        ),
        shiny::div(
          class = "callout callout-danger",
          shiny::icon("graduation-cap"), " ",
          shiny::strong("Modèle de Cox"),
          " temps-à-premier-événement dérivé du format long : pour chaque ",
          "sujet, temps = temps de l'événement ou dernière visite (censure), ",
          "événement = survenue d'au moins un épisode."
        ),
        shiny::fluidRow(
          shiny::column(3,
            carte_module(
              title = "Paramètres", status = "danger",
              solidHeader = TRUE, width = 12,
              shinyWidgets::pickerInput(ns("cox_temps"), "Variable temps", choices = NULL),
              shinyWidgets::pickerInput(ns("cox_event"), "Variable événement", choices = NULL),
              shinyWidgets::pickerInput(ns("cox_groupe"), "Groupe (optionnel)", choices = NULL),
              shinyWidgets::pickerInput(ns("cox_vars"), "Covariables de base",
                choices = NULL, multiple = TRUE,
                options = list(`actions-box` = TRUE)),
              shiny::actionButton(
                ns("btn_cox"),
                shiny::tagList(shiny::icon("calculator"), " Ajuster Cox"),
                class = "btn-danger btn-block mt-2"
              )
            )
          ),
          shiny::column(9,
            shiny::fluidRow(
              shiny::column(12,
                carte_module(
                  title = "Résumé du modèle de Cox",
                  status = "primary", solidHeader = TRUE, width = 12,
                  shiny::uiOutput(ns("cox_result"))
                )
              )
            ),
            shiny::fluidRow(
              shiny::column(6,
                carte_module(
                  title = "Courbes de survie (Kaplan-Meier par groupe)",
                  status = "success", solidHeader = TRUE, width = 12,
                  plotly::plotlyOutput(ns("plot_cox_km"), height = "340px")
                )
              ),
              shiny::column(6,
                carte_module(
                  title = "Hazard Ratios (HR) ajustés",
                  status = "warning", solidHeader = TRUE, width = 12,
                  plotly::plotlyOutput(ns("plot_cox_forest"), height = "340px")
                )
              )
            ),
            shiny::fluidRow(
              shiny::column(12,
                carte_module(
                  title = "Tableau du modèle de Cox",
                  status = "secondary", solidHeader = FALSE, width = 12,
                  shiny::downloadButton(ns("dl_cox"), "CSV",
                    class = "btn-sm btn-outline-primary mb-2"),
                  DT::DTOutput(ns("table_cox"))
                )
              )
            )
          )
        )
      ),

      # ── Tab 8 : Données brutes ───────────────────────────────────────────
      shiny::tabPanel(
        shiny::tagList(shiny::icon("table"), " Données"),
        shiny::fluidRow(
          shiny::column(12,
            carte_module(
              title = "Données longitudinales (format long)",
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

#' Serveur du module Études Longitudinales
#' @param id Namespace
#' @param df Reactive tibble (peut être NULL)
#' @export
mod_longitudinales_server <- function(id, df = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    rv <- shiny::reactiveValues(data = NULL, inc_res = NULL, traj_res = NULL,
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

    # Palette de couleurs
    COLORS <- c("#e74c3c","#3498db","#27ae60","#f39c12","#9b59b6","#1abc9c")

    # Placeholders initiaux des sorties remplies uniquement au clic sur un
    # bouton « Calculer » (évite l'état .recalculating permanent au 1er affichage)
    output$ca_result <- shiny::renderUI({ NULL })
    output$plot_nb   <- plotly::renderPlotly({ NULL })
    output$table_nb  <- DT::renderDT({ NULL })

    # ── Dépôt d'un jeu de données longitudinal (même patron que cas-témoin) ──
    shiny::observeEvent(input$fichier_longi, {
      tryCatch({
        dep <- input$fichier_longi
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
        shinyjs::reset("fichier_longi")
        if (!is.data.frame(d) || nrow(d) == 0 || ncol(d) < 2) {
          shinyWidgets::sendSweetAlert(session, title = "Fichier illisible",
            text = "Le fichier déposé n'a pas pu être lu (CSV/TSV/XLSX avec en-têtes attendu).",
            type = "error")
          return()
        }
        rv$depose <- d
        bin <- names(d)[sapply(d, function(x) {
          u <- sort(unique(na.omit(x))); length(u) == 2 && all(u %in% c(0L, 1L))
        })]
        diag_schema <- diagnostiquer_schema(d, list(
          sujet = c("sujet_id", "id_sujet", "patient_id"),
          temps = c("visite_num", "jours_suivi", "temps_jours", "visite",
                    "temps", "duree_suivi")))
        if (!length(bin))
          diag_schema$manquantes <- c(diag_schema$manquantes,
                                      "événement binaire 0/1")
        ok_glob <- length(diag_schema$manquantes) == 0
        shinyWidgets::sendSweetAlert(session, title = "Fichier pris en compte",
          text = paste0(dep$name, " — ", nrow(d), " lignes × ", ncol(d),
                        " colonnes. ",
                        if (ok_glob)
                          "Identifiant sujet, variable de temps et événement binaire détectés. Cliquez « Charger »."
                        else
                          paste0("Diagnostic : ",
                                 paste(diag_schema$manquantes, collapse = ", "),
                                 ".")),
          type = if (ok_glob) "success" else "warning")
      }, error = function(e) {
        logger::log_error("[LONGI] dépôt de fichier : {conditionMessage(e)}")
        shinyWidgets::sendSweetAlert(session, title = "Fichier illisible",
          text = conditionMessage(e), type = "error")
      })
    })

    # ── Chargement ────────────────────────────────────────────────────────
    shiny::observeEvent(input$btn_charger, sans_erreur(function() {
      if ((input$source_data %||% "sim") == "sim") {
        rv$data <- simulate_longitudinale(
          n_sujets  = input$n_sujets %||% 200L,
          n_visites = input$n_visites %||% 6L
        )
        shinyWidgets::sendSweetAlert(session, title = "Chargé",
          text = paste0((input$n_sujets %||% 200L), " sujets simulés × ",
                        (input$n_visites %||% 6L),
                        " visites = ", nrow(rv$data), " lignes simulées."),
          type = "success")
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
      cols_bin <- cols[sapply(rv$data, function(x) {
        u <- sort(unique(na.omit(x))); length(u) == 2 && all(u %in% c(0L,1L))
      })]
      cols_cat <- cols[sapply(rv$data, function(x)
        is.character(x) || is.factor(x))]

      # Sélection par défaut intelligente : préférer les variables au sens
      # attendu (événement = « episode », temps = « jours_suivi »...) plutôt
      # que la 1re colonne numérique venue (âge !).
      pref <- function(prefs, candidats) {
        m <- intersect(prefs, candidats)
        if (length(m)) m[1] else candidats[1]
      }
      ev_cand <- if (length(cols_bin) > 0) cols_bin else cols_num
      shinyWidgets::updatePickerInput(session, "var_event",
        choices = ev_cand,
        selected = pref(c("episode", "event", "evenement", "cas_positif"), ev_cand))
      shinyWidgets::updatePickerInput(session, "var_temps",   choices = cols_num,
        selected = pref(c("jours_suivi", "temps_jours", "duree_suivi", "temps_suivi",
                          "visite_num", "mois_suivi"), cols_num))
      shinyWidgets::updatePickerInput(session, "var_episode", choices = cols_bin,
        selected = pref(c("episode", "event", "evenement"), cols_bin))
      shinyWidgets::updatePickerInput(session, "var_visite_ep",choices = cols_num,
        selected = pref(c("visite_num", "visite", "periode"), cols_num))
      shinyWidgets::updatePickerInput(session, "var_biomarker",choices = cols_num,
        selected = pref(c("hb_g_dl", "hemoglobine_g_dl", "hemoglobine",
                          "parasitemie_ul", "parasitemie", "parasit_value"), cols_num))
      shinyWidgets::updatePickerInput(session, "var_temps_bio",choices = cols_num,
        selected = pref(c("visite_num", "jours_suivi", "temps_jours", "visite", "temps"), cols_num))
      for (id_pick in c("var_groupe_inc","var_groupe_ret","var_groupe_bio",
                         "var_groupe_ep"))
        shinyWidgets::updatePickerInput(session, id_pick,
          choices = c("Aucun" = "", cols_cat), selected = "")
      shinyWidgets::updatePickerInput(session, "var_present",
        choices = cols_bin,
        selected = pref(c("present", "present_visite", "retention"), cols_bin))
    }, session, titre = "Chargement impossible", contexte = "[LONGI] chargement"))

    # ── KPIs ─────────────────────────────────────────────────────────────
    output$kpi_n_sujets <- shiny::renderUI({
      d <- rv$data
      id_col <- if (!is.null(d))
        intersect(c("sujet_id", "id_sujet", "patient_id", "id"), names(d))[1]
      n <- if (!is.null(d) && !is.na(id_col)) {
        v <- d[[id_col]]
        if (all(is.na(v))) "—" else dplyr::n_distinct(v, na.rm = TRUE)
      } else "—"
      kpi_box(n, "Sujets", icon = shiny::icon("users"),
                           color = "success", width = 12)
    })
    output$kpi_n_visites <- shiny::renderUI({
      d <- rv$data
      v <- if (!is.null(d) && "visite_num" %in% names(d))
        suppressWarnings(as.numeric(d$visite_num)) else NULL
      n <- if (!is.null(v) && any(!is.na(v))) max(v, na.rm = TRUE) else "—"
      kpi_box(n, "Visites (max)", icon = shiny::icon("calendar-check"),
                           color = "info", width = 12)
    })
    output$kpi_n_events <- shiny::renderUI({
      d <- rv$data; v <- input$var_event
      n <- if (!is.null(d) && !is.null(v) && v %in% names(d)) {
        x <- suppressWarnings(as.numeric(d[[v]]))
        if (all(is.na(x))) "—" else sum(x == 1, na.rm = TRUE)
      } else "—"
      kpi_box(n, "\u00c9v\u00e9nements", icon = shiny::icon("virus"),
                           color = "danger", width = 12)
    })
    output$kpi_retention <- shiny::renderUI({
      d <- rv$data; v <- input$var_present
      pct <- if (!is.null(d) && !is.null(v) && v %in% names(d)) {
        x <- suppressWarnings(as.numeric(d[[v]]))
        if (all(is.na(x))) NA_real_ else round(100 * mean(x == 1, na.rm = TRUE), 1)
      } else NA_real_
      kpi_box(if (is.na(pct)) "—" else paste0(pct, "%"), "Présence aux visites",
                           icon = shiny::icon("user-check"),
                           color = if (is.na(pct)) "secondary" else
                             if (pct >= 90) "success" else "warning",
                           width = 12)
    })

    # ── Description de la cohorte (Tab 0) — réactive ──────────────────────
    desc_cohorte <- shiny::reactive({
      shiny::validate(shiny::need(!is.null(rv$data),
        "Chargez d'abord des données (bouton « Charger » en haut du module)."))
      d <- rv$data
      id_col <- intersect(c("sujet_id", "id_sujet", "patient_id", "id"), names(d))[1]
      shiny::validate(shiny::need(!is.na(id_col),
        "Colonne identifiant sujet requise (sujet_id, id_sujet...)."))
      base <- d[!duplicated(d[[id_col]]), , drop = FALSE]
      vg <- input$var_groupe_inc %||% ""
      if (!nzchar(vg) || !vg %in% names(base))
        vg <- intersect(c("groupe", "bras"), names(base))[1]
      groupes <- if (!is.na(vg)) unique(na.omit(as.character(base[[vg]]))) else character(0)
      fmt_num <- function(x) {
        x <- suppressWarnings(as.numeric(x))
        if (length(x) == 0 || all(is.na(x))) return("—")
        paste0(round(mean(x, na.rm = TRUE), 2), " ± ",
               round(stats::sd(x, na.rm = TRUE), 2))
      }
      fmt_cat <- function(x) {
        xx <- as.character(x); xx <- xx[!is.na(xx)]
        if (!length(xx)) return("—")
        pr <- sort(prop.table(table(xx)), decreasing = TRUE)
        pr <- pr[seq_len(min(3, length(pr)))]
        paste0(names(pr), " : ", round(100 * as.numeric(pr), 1), "%",
               collapse = " ; ")
      }
      exclure <- c(id_col, vg, "date_inclusion", "date_visite", "date")
      cols <- setdiff(names(base), intersect(exclure, names(base)))
      lignes <- lapply(cols, function(col) {
        x <- base[[col]]
        est_num <- is.numeric(x) && length(unique(na.omit(x))) > 10
        ligne <- data.frame(
          Variable = col,
          Type = if (est_num) "Continue" else "Catégorielle",
          Ensemble = if (est_num) fmt_num(x) else fmt_cat(x),
          stringsAsFactors = FALSE, check.names = FALSE)
        for (g in groupes) {
          ligne[[paste0("« ", g, " »")]] <- if (est_num)
            fmt_num(x[as.character(base[[vg]]) == g])
          else
            fmt_cat(x[as.character(base[[vg]]) == g])
        }
        ligne
      })
      out <- do.call(rbind, lignes)
      list(table = out, n_sujets = nrow(base), n_lignes = nrow(d),
           groupes = groupes, vg = vg)
    })

    output$table_cohorte <- DT::renderDT({
      DT::datatable(desc_cohorte()$table, rownames = FALSE,
                    options = list(pageLength = 25, scrollX = TRUE))
    })

    output$cohorte_interpretation <- shiny::renderUI({
      dc <- desc_cohorte()
      shiny::div(class = "alert alert-info mt-2",
        shiny::strong("Lecture : "),
        paste0(dc$n_sujets, " sujets suivis (", dc$n_lignes, " visites au total)",
               if (!is.na(dc$vg))
                 paste0(", répartis en ", length(dc$groupes), " groupe(s) selon « ",
                        dc$vg, " ».")
               else "."))
    })

    # ── Taux d'Incidence (Tab 1) — réactif : mise à jour automatique ──
    inc_calc <- shiny::reactive({
      shiny::validate(shiny::need(!is.null(rv$data),
        "Chargez d'abord des données (bouton « Charger » en haut du module)."))
      d  <- rv$data
      ve <- input$var_event
      vt <- input$var_temps
      shiny::validate(shiny::need(ve, "Sélectionnez une variable événement."),
                      shiny::need(vt, "Sélectionnez une variable temps."))
      # Inputs fantômes : unite_temps/var_groupe_inc peuvent ne pas être
      # délivrés → grepl(NULL) ou nchar(NULL) tuerait l'observer en silence.
      vg <- input$var_groupe_inc %||% ""
      un <- input$unite_temps %||% "mois"

      # Facteur de conversion selon unité
      fact <- if (grepl("ann", un)) 365 else 30

      calcul_taux <- function(dd) {
        ev <- suppressWarnings(as.numeric(dd[[ve]]))
        tp <- suppressWarnings(as.numeric(dd[[vt]]))
        if (all(is.na(ev)) || all(is.na(tp))) return(NULL)
        n_ev <- sum(ev == 1, na.rm = TRUE)
        pt   <- sum(tp, na.rm = TRUE) / fact
        if (pt <= 0) return(NULL)
        res  <- calculate_incidence_rate_poisson(n_ev, pt, unite = un)
        data.frame(n_events = n_ev, person_time = round(pt,1),
                   taux = res$taux, lower = res$lower, upper = res$upper,
                   label = res$label, stringsAsFactors = FALSE)
      }

      if (nchar(vg) > 0 && vg %in% names(d)) {
        df_res <- d |>
          dplyr::group_by(groupe = .data[[vg]]) |>
          dplyr::group_modify(~ calcul_taux(.x)) |>
          dplyr::ungroup()
        y_col  <- "groupe"
      } else {
        r <- calcul_taux(d)
        df_res <- if (!is.null(r)) dplyr::mutate(r, groupe = "Global") else NULL
        y_col  <- "groupe"
      }
      shiny::validate(shiny::need(!is.null(df_res) && nrow(df_res) > 0,
        "Événements ou temps de suivi non renseignés : taux d'incidence incalculable pour ces variables."))
      list(df_res = df_res, un = un)
    })

    output$plot_incidence <- plotly::renderPlotly({
      ic <- inc_calc(); df_res <- ic$df_res; un <- ic$un; y_col <- "groupe"
        plotly::plot_ly(df_res,
          x = ~taux, y = ~.data[[y_col]],
          type = "bar", orientation = "h",
          error_x = list(type = "data", symmetric = FALSE,
                         arrayminus = ~taux - lower, array = ~upper - taux),
          marker    = list(color = COLORS[seq_len(nrow(df_res))]),
          text      = ~paste0(.data[[y_col]], "<br>Taux = ", round(taux,2),
                              "<br>IC 95% : ", label,
                              "<br>Événements : ", n_events,
                              "<br>Personnes-temps : ", person_time),
          hoverinfo = "text"
        ) |>
          plotly::layout(
            xaxis = list(title = paste("Taux pour 1 000", un)),
            yaxis = list(title = "", autorange = "reversed")
          )
      })

      output$table_incidence <- DT::renderDT({
        df_res <- inc_calc()$df_res
        DT::datatable(df_res |> dplyr::mutate(
          taux  = round(taux, 2), lower = round(lower,2), upper = round(upper,2)),
          rownames = FALSE,
          options = list(pageLength = 15, scrollX = TRUE))
      })
      output$inc_interpretation <- shiny::renderUI({
        ic <- inc_calc(); df_res <- ic$df_res; un <- ic$un
        if (nrow(df_res) < 1) return(NULL)
        i_max <- which.max(df_res$taux); i_min <- which.min(df_res$taux)
        ratio <- if (!is.na(df_res$taux[i_min]) && df_res$taux[i_min] > 0)
          df_res$taux[i_max] / df_res$taux[i_min] else NA_real_
        shiny::div(class = "alert alert-info mt-2",
          shiny::strong("Lecture : "),
          if (nrow(df_res) > 1)
            paste0("taux le plus élevé dans « ", df_res$groupe[i_max], " » (",
                   round(df_res$taux[i_max], 2), ") vs « ", df_res$groupe[i_min],
                   " » (", round(df_res$taux[i_min], 2), ") — ratio ",
                   ifelse(is.na(ratio), "N/D", paste0(round(ratio, 2), "×")), ".")
          else
            paste0("taux global : ", round(df_res$taux[1], 2),
                   " pour 1 000 ", un, " (", df_res$n_events[1], " événements)."))
      })

    # ── Résolution générique des variables IRR / puissance ─────────────────
    # N'exige PAS le schéma exact des données simulées (episode/groupe/
    # jours_suivi) : on part des variables sélectionnées dans l'UI, avec
    # repli sur les noms usuels, et on convertit le temps selon son nom
    # (jours → années-personnes, mois → mois-personnes).
    resoudre_vars_irr <- function(d) {
      choisit <- function(prefs, sel) {
        cand <- unique(c(sel %||% "", prefs))
        m <- intersect(cand[nzchar(cand)], names(d))
        if (length(m)) m[1] else NA_character_
      }
      ve <- choisit(c("episode", "event", "evenement", "cas_positif"),
                    input$var_episode %||% "")
      vg <- choisit(c("groupe", "bras"),
                    input$var_groupe_ep %||% input$var_groupe_inc %||% "")
      vt <- choisit(c("jours_suivi", "temps_jours", "duree_suivi", "temps_suivi", "mois_suivi"),
                    input$var_temps %||% "")
      conv <- if (!is.na(vt) && grepl("jour|day", vt)) 365
              else if (!is.na(vt) && grepl("mois|month", vt)) 12 else 1
      list(ve = ve, vg = vg, vt = vt, conv = conv,
           unite_pt = if (conv == 365) "années-personnes"
                      else if (conv == 12) "mois-personnes"
                      else "unités-temps (variable sélectionnée)")
    }

    # ── IRR entre groupes (person-temps, IC exact, test de Poisson) ──────
    output$irr_resultats <- shiny::renderUI({
      d <- rv$data
      if (is.null(d) || nrow(d) == 0) {
        return(shiny::div(class = "alert alert-warning",
          " Chargez des données longitudinales pour calculer l'IRR."))
      }
      v <- resoudre_vars_irr(d)
      if (is.na(v$ve) || is.na(v$vg) || is.na(v$vt)) {
        return(shiny::div(class = "alert alert-warning",
          paste0(" Variables requises introuvables. Sélectionnez une variable",
                 " événement (épisode), une variable de groupe et une variable",
                 " de temps de suivi dans les paramètres ci-dessus.")))
      }
      par_groupe <- d |>
        dplyr::group_by(groupe = .data[[v$vg]]) |>
        dplyr::summarise(
          episodes = sum(as.numeric(.data[[v$ve]]), na.rm = TRUE),
          pt = sum(as.numeric(.data[[v$vt]]), na.rm = TRUE) / v$conv,
          .groups = "drop"
        )
      if (nrow(par_groupe) < 2) {
        return(shiny::div(class = "alert alert-warning",
          " Deux groupes nécessaires pour l'IRR."))
      }
      groupes <- par_groupe$groupe
      g1 <- par_groupe |> dplyr::filter(groupe == groupes[1])
      g0 <- par_groupe |> dplyr::filter(groupe == groupes[2])
      res <- irr_poisson(g1$episodes[1], g1$pt[1], g0$episodes[1], g0$pt[1])
      couleur <- if (!is.na(res$p_value) && res$p_value < 0.05)
        "danger" else "success"
      shiny::div(class = paste0("alert alert-", couleur),
        shiny::strong(paste0("IRR (", groupes[1], " vs ", groupes[2], ") : ",
          if (!is.na(res$IRR)) paste0(round(res$IRR, 2), "×") else "N/D")),
        shiny::br(),
        shiny::tags$small(paste0(
          "IC 95 % : [", if (!is.na(res$lower)) round(res$lower, 2) else "N/D",
          " – ", if (!is.na(res$upper)) round(res$upper, 2) else "N/D",
          "] — p = ",
          if (!is.na(res$p_value)) {
            if (res$p_value < 0.001) "< 0.001" else round(res$p_value, 4)
          } else "N/D")),
        shiny::br(),
        shiny::tags$small(paste0(
          "Événements : ", g1$episodes[1], " (", round(g1$pt[1], 1), " ", v$unite_pt, ") vs ",
          g0$episodes[1], " (", round(g0$pt[1], 1), " ", v$unite_pt, ")")),
        shiny::br(),
        shiny::tags$small(paste0(
          "Variables utilisées — événement : ", v$ve, " | groupe : ", v$vg,
          " | temps : ", v$vt, ".")))
    })

    # ── Puissance cohorte (événements requis) ────────────────────────────
    output$pwr_longi_resultat <- shiny::renderUI({
      if (is.null(rv$data) || nrow(rv$data) == 0) {
        return(shiny::div(class = "alert alert-warning",
          " Chargez des données pour calculer la puissance observée."))
      }
      v <- resoudre_vars_irr(rv$data)
      if (is.na(v$ve) || is.na(v$vg) || is.na(v$vt)) return(NULL)
      # Puissance OBSERVÉE à partir des données réelles
      par_g <- rv$data |>
        dplyr::group_by(groupe = .data[[v$vg]]) |>
        dplyr::summarise(
          ep = sum(as.numeric(.data[[v$ve]]), na.rm = TRUE),
          pt = sum(as.numeric(.data[[v$vt]]), na.rm = TRUE) / v$conv,
          .groups = "drop"
        )
      if (nrow(par_g) < 2) return(NULL)
      g1 <- par_g$ep[1]; pt1 <- par_g$pt[1]
      g0 <- par_g$ep[2]; pt0 <- par_g$pt[2]
      if (g1 <= 0 || g0 <= 0 || pt1 <= 0 || pt0 <= 0) {
        return(shiny::div(class = "alert alert-warning",
          " Puissance non calculable : événements nuls ou temps de suivi nul dans un groupe."))
      }
      irr_obs <- (g1 / pt1) / (g0 / pt0)
      se <- sqrt(1 / g1 + 1 / g0)
      z <- stats::qnorm(0.975)
      pui <- stats::pnorm(abs(log(irr_obs)) / se - z)
      couleur <- if (pui >= 0.8) "success" else if (pui >= 0.5) "warning" else "danger"
      shiny::div(class = paste0("alert alert-", couleur),
        shiny::strong("Puissance OBSERVÉE de l'étude : "),
        shiny::strong(paste0(round(pui * 100, 0), "%")),
        shiny::br(),
        shiny::tags$small(paste0("IRR observé : ", round(irr_obs, 2),
          " — événements totaux : ", g1 + g0,
          " — puissance ≥ 80% = conclusion fiable.")),
        shiny::br(),
        shiny::tags$small(paste0(
          "Variables : événement = ", v$ve, ", groupe = ", v$vg,
          ", temps = ", v$vt, " (", v$unite_pt, ").")))
    })

    # ── Rétention (Tab 2) ──────────────────────────────────────────────────
    # ── Rétention (Tab 2) — réactive : mise à jour automatique ──
    ret_calc <- shiny::reactive({
      shiny::validate(shiny::need(!is.null(rv$data),
        "Chargez d'abord des données (bouton « Charger » en haut du module)."))
      d  <- rv$data
      vp <- input$var_present
      shiny::validate(shiny::need(vp,
        "Sélectionnez une variable de présence à la visite."))
      vg <- input$var_groupe_ret %||% ""

      shiny::validate(shiny::need("visite_num" %in% names(d),
        "Colonne « visite_num » requise pour la rétention."))

      calcul_ret <- function(dd) {
        dd |>
          dplyr::group_by(visite_num) |>
          dplyr::summarise(
            n_total   = dplyr::n(),
            n_present = sum(.data[[vp]] == 1, na.rm = TRUE),
            retention = round(100 * n_present / n(), 1),
            .groups   = "drop"
          )
      }
      list(d = d, vg = vg, calcul_ret = calcul_ret)
    })

    output$plot_retention <- plotly::renderPlotly({
      rc_ret <- ret_calc(); d <- rc_ret$d; vg <- rc_ret$vg; calcul_ret <- rc_ret$calcul_ret
        p <- plotly::plot_ly()

        if (nchar(vg) > 0 && vg %in% names(d)) {
          groupes <- unique(na.omit(d[[vg]]))
          for (i in seq_along(groupes)) {
            df_g <- calcul_ret(d[d[[vg]] == groupes[i], ])
            p <- p |> plotly::add_lines(
              data = df_g, x = ~visite_num, y = ~retention,
              name   = groupes[i],
              line   = list(color = COLORS[i], width = 2.5),
              marker = list(size = 8, color = COLORS[i]),
              mode   = "lines+markers",
              text   = ~paste0("Visite ", visite_num, " — ", groupes[i],
                               "<br>Rétention : ", retention,
                               "%<br>n = ", n_present, "/", n_total),
              hoverinfo = "text"
            )
          }
        } else {
          df_g <- calcul_ret(d)
          p <- p |> plotly::add_lines(
            data = df_g, x = ~visite_num, y = ~retention,
            name   = "Global", line = list(color = COLORS[1], width = 2.5),
            marker = list(size = 8), mode = "lines+markers"
          )
        }
        p |> plotly::layout(
          xaxis     = list(title = "Num\u00e9ro de visite"),
          yaxis     = list(title = "Rétention (%)", range = c(0, 105)),
          hovermode = "x unified",
          shapes    = list(list(type="line", x0=0, x1=1, y0=80, y1=80,
                                xref="paper", line=list(dash="dash",
                                color="#e74c3c", width=1.5)))
        )
      })

    # ── Trajectoire biomarqueur (Tab 3) — réactive : mise à jour automatique ──
    bio_calc <- shiny::reactive({
      shiny::validate(shiny::need(!is.null(rv$data),
        "Chargez d'abord des données (bouton « Charger » en haut du module)."))
      d  <- rv$data
      vb <- input$var_biomarker
      vt <- input$var_temps_bio
      shiny::validate(shiny::need(vb, "Sélectionnez un biomarqueur."),
                      shiny::need(vt, "Sélectionnez une variable temps."))
      vg <- input$var_groupe_bio %||% ""

      grp <- if (nchar(vg) > 0 && vg %in% names(d)) vg else NULL
      traj <- calculate_biomarker_trajectory(d, vt, vb, col_groupe = grp)
      list(traj = traj, grp = grp, vt = vt, vb = vb)
    })

    output$plot_biomarker <- plotly::renderPlotly({
      bc <- bio_calc(); traj <- bc$traj; grp <- bc$grp; vt <- bc$vt; vb <- bc$vb
      vt_plot <- intersect(c("temps", vt), names(traj))[1]
        p <- plotly::plot_ly()
        groupes <- if (!is.null(grp)) unique(na.omit(traj[[grp]])) else "Global"

        for (i in seq_along(groupes)) {
          dt <- if (!is.null(grp)) traj[traj[[grp]] == groupes[i],] else traj
          p <- p |>
            plotly::add_ribbons(
              data = dt, x = ~.data[[vt_plot]],
              ymin = ~lower, ymax = ~upper,
              fillcolor = paste0(sprintf("%s40", substr(COLORS[i],1,7))),
              line = list(color = "transparent"), showlegend = FALSE,
              name = paste0(groupes[i], " (IC 95%)")
            ) |>
            plotly::add_lines(
              data = dt, x = ~.data[[vt_plot]], y = ~moy,
              name   = groupes[i],
              line   = list(color = COLORS[i], width = 2.5),
              marker = list(size = 8, color = COLORS[i]),
              mode   = "lines+markers",
              text   = ~paste0(groupes[i], " — ", .data[[vt_plot]],
                               "<br>Moyenne : ", round(moy,2),
                               "<br>IC 95% : [", round(lower,2), ";\u00a0", round(upper,2), "]",
                               "<br>n = ", n),
              hoverinfo = "text"
            )
        }
        p |> plotly::layout(
          xaxis     = list(title = vt),
          yaxis     = list(title = vb),
          hovermode = "x unified"
        )
      })

      output$table_biomarker <- DT::renderDT({
        traj <- bio_calc()$traj
        DT::datatable(
          traj |> dplyr::mutate(
            dplyr::across(c(moy, se, lower, upper), ~round(.x, 2))),
          rownames = FALSE,
          options  = list(pageLength = 15, scrollX = TRUE)
        )
      })

    # ── Épisodes par visite (Tab 4) — réactive : mise à jour automatique ──
    ep_calc <- shiny::reactive({
      shiny::validate(shiny::need(!is.null(rv$data),
        "Chargez d'abord des données (bouton « Charger » en haut du module)."))
      d  <- rv$data
      ve <- input$var_episode
      vv <- input$var_visite_ep
      shiny::validate(shiny::need(ve, "Sélectionnez une variable épisode."),
                      shiny::need(vv, "Sélectionnez une variable visite/période."))
      vg <- input$var_groupe_ep %||% ""

      calcul_ep <- function(dd) {
        dd |>
          dplyr::group_by(visite = .data[[vv]]) |>
          dplyr::summarise(
            n_total    = dplyr::n(),
            n_episodes = sum(.data[[ve]] == 1, na.rm = TRUE),
            pct        = round(100 * n_episodes / n(), 1),
            .groups    = "drop"
          )
      }
      list(d = d, vg = vg, vv = vv, calcul_ep = calcul_ep)
    })

    output$plot_episode <- plotly::renderPlotly({
      ec <- ep_calc(); d <- ec$d; vg <- ec$vg; vv <- ec$vv; calcul_ep <- ec$calcul_ep
        p <- plotly::plot_ly()
        if (nchar(vg) > 0 && vg %in% names(d)) {
          groupes <- unique(na.omit(d[[vg]]))
          for (i in seq_along(groupes)) {
            dg <- calcul_ep(d[d[[vg]] == groupes[i], ])
            p <- p |> plotly::add_lines(
              data = dg, x = ~visite, y = ~pct,
              name = groupes[i],
              line = list(color = COLORS[i], width = 2.5),
              mode = "lines+markers",
              text = ~paste0("Visite ", visite, " — ", groupes[i],
                             "<br>Épisodes : ", pct, "%<br>n = ", n_total),
              hoverinfo = "text"
            )
          }
        } else {
          dg <- calcul_ep(d)
          p <- p |> plotly::add_lines(
            data = dg, x = ~visite, y = ~pct,
            name = "Global", line = list(color = COLORS[1], width = 2.5),
            mode = "lines+markers"
          )
        }
        p |> plotly::layout(
          xaxis     = list(title = vv),
          yaxis     = list(title = "% avec \u00e9pisode"),
          hovermode = "x unified"
        )
      })

    # ── [EXPERT] Sync pickers ──────────────────────────────────────────────
    shiny::observeEvent(rv$data, sans_erreur(function() {
      d <- rv$data; if (is.null(d)) return()
      cols_num <- names(d)[sapply(d, is.numeric)]
      cols_cat <- names(d)[sapply(d, function(x) is.character(x)||is.factor(x))]
      cols_bin <- names(d)[sapply(d, function(x) {
        u <- sort(unique(na.omit(x))); length(u)==2 && all(u%in%c(0L,1L)) })]
      shinyWidgets::updatePickerInput(session, "lme_outcome", choices=cols_num)
      shinyWidgets::updatePickerInput(session, "lme_temps",   choices=cols_num)
      shinyWidgets::updatePickerInput(session, "lme_groupe",  choices=c("Aucun"="",cols_cat))
      shinyWidgets::updatePickerInput(session, "ca_var_cas",  choices=cols_bin)
      shinyWidgets::updatePickerInput(session, "ca_var_ordinal", choices=c(cols_cat,cols_num))
      shinyWidgets::updatePickerInput(session, "nb_var_count", choices=cols_num)
      shinyWidgets::updatePickerInput(session, "nb_covariables", choices=cols_cat,
        selected=utils::head(cols_cat,2))
      cox_pref <- function(prefs, cand) {
        m <- intersect(prefs, cand)
        if (length(m)) m[1] else cand[1]
      }
      shinyWidgets::updatePickerInput(session, "cox_temps", choices=cols_num,
        selected=cox_pref(c("jours_suivi","temps_jours","duree_suivi","temps_suivi","visite_num"), cols_num))
      shinyWidgets::updatePickerInput(session, "cox_event", choices=cols_bin,
        selected=cox_pref(c("episode","event","evenement"), cols_bin))
      shinyWidgets::updatePickerInput(session, "cox_groupe", choices=c("Aucun"="",cols_cat))
      shinyWidgets::updatePickerInput(session, "cox_vars", choices=c(cols_cat, cols_num))
    }, session, titre = "Synchronisation des variables impossible",
      contexte = "[LONGI] sync variables"))

    # ── [EXPERT] Modèle mixte lme4 (Tab 5) ───────────────────────────────
    # ── [EXPERT] Modèle mixte lme4 (Tab 5) — calcul async worker ─────────
    lme_res <- shiny::reactiveVal(NULL)
    lme_running <- shiny::reactiveVal(FALSE)

    output$lme_icc <- shiny::renderUI({
      if (isTRUE(lme_running())) return(shiny::p(
        shiny::icon("spinner", class = "fa-spin"), " Ajustement en cours…",
        class = "text-center text-muted"))
      res <- shiny::req(lme_res())
      shiny::h3(paste0(round(res$ICC * 100, 1), "%"),
        class = "text-center text-danger",
        title = "Intraclass Correlation Coefficient")
    })
    output$lme_aic <- shiny::renderUI({
      if (isTRUE(lme_running())) return(shiny::p(
        shiny::icon("spinner", class = "fa-spin"), " …", class = "text-center text-muted"))
      res <- shiny::req(lme_res())
      shiny::h3(round(res$AIC, 1), class = "text-center text-muted")
    })
    output$lme_formula <- shiny::renderUI({
      res <- shiny::req(lme_res())
      shiny::code(res$formula)
    })
    output$table_lme <- DT::renderDT({
      res <- shiny::req(lme_res())
      cf <- as.data.frame(res$summary)
      cf$term <- rownames(cf)
      DT::datatable(
        cf |> dplyr::select(term, dplyr::everything()) |>
          dplyr::mutate(dplyr::across(where(is.numeric), ~round(.x, 4))),
        rownames = FALSE,
        options = list(pageLength = 15, scrollX = TRUE)
      )
    })

    shiny::observeEvent(input$btn_lme, sans_erreur(function() {
      if (!exige_donnees()) return()
      if (isTRUE(lme_running())) return()
      d   <- rv$data
      vy  <- input$lme_outcome %||% ""
      vt  <- input$lme_temps %||% ""
      vg  <- input$lme_groupe %||% ""
      if (!nzchar(vy) || !nzchar(vt) || !"sujet_id" %in% names(d)) {
        shinyWidgets::sendSweetAlert(session, title = "Variables manquantes",
          text = "Sélectionnez un outcome et un temps, avec la colonne « sujet_id » requise pour l'effet aléatoire.",
          type = "warning")
        return()
      }
      grp <- if (nchar(vg) > 0 && vg %in% names(d)) vg else NULL
      lme_running(TRUE)
      compteur_incrementer("workers_actifs")
      compteur_incrementer("workers_total")
      lme_res(NULL)
      future_promise_isole({
        tryCatch(
          fit_mixed_model(d, vy, vt, var_groupe = grp, var_sujet = "sujet_id"),
          error = function(e) list(erreur = conditionMessage(e))
        )
      }, seed = TRUE) |>
        promises::then(
          onFulfilled = promises_sans_risque(function(res) {
            lme_running(FALSE)
            compteur_incrementer("workers_actifs", -1L)
            if (!is.null(res$erreur)) {
              shinyWidgets::sendSweetAlert(session, title = "Erreur lme4",
                text = res$erreur, type = "error")
              return()
            }
            lme_res(res)
          }),
          onRejected = promises_sans_risque(function(e) {
            lme_running(FALSE)
            compteur_incrementer("workers_actifs", -1L)
            shinyWidgets::sendSweetAlert(session, title = "Erreur lme4",
              text = conditionMessage(e), type = "error")
            logger::log_error("[LONGI] lme4 worker : {conditionMessage(e)}")
          })
        )
    }, session, titre = "Modèle mixte impossible", contexte = "[LONGI] lme4"))

    # ── [EXPERT] Cochran-Armitage (Tab 6) ────────────────────────────────
    shiny::observeEvent(input$btn_ca, sans_erreur(function() {
      if (!exige_donnees()) return()
      d  <- rv$data
      vc <- shiny::req(input$ca_var_cas)
      vo <- shiny::req(input$ca_var_ordinal)
      d$.cas <- as.integer(d[[vc]]==1)

      res <- tryCatch(
        cochran_armitage_test(d, ".cas", vo),
        error = function(e) { shinyWidgets::sendSweetAlert(
          session, title="Erreur CA", text=e$message, type="error"); NULL }
      )
      shiny::req(!is.null(res))

      output$ca_result <- shiny::renderUI(shiny::tagList(
        shiny::fluidRow(
          shiny::column(4, carte_module(
            title="Statistique T", status="warning",
            solidHeader=TRUE, width=12,
            shiny::h2(round(res$statistic,3), class="text-center text-warning")
          )),
          shiny::column(4, carte_module(
            title="p-valeur",
            status=if(res$p_value<.05)"danger" else "secondary",
            solidHeader=TRUE, width=12,
            shiny::h2(round(res$p_value,5), class="text-center")
          )),
          shiny::column(4, carte_module(
            title="Interprétation", status="info",
            solidHeader=TRUE, width=12,
            shiny::p(res$interpretation, class="text-center font-weight-bold small")
          ))
        ),
        shiny::div(class="mt-2",
          plotly::renderPlotly(plotly::plot_ly(
            x=as.character(res$levels), y=res$proportions*100,
            type="bar", marker=list(color="#f39c12"),
            text=paste0(round(res$proportions*100,1),"%"),
            textposition="outside"
          ) |> plotly::layout(
            xaxis=list(title=vo),
            yaxis=list(title="% positifs",range=c(0,100))
          ))
        )
      ))
    }, session, titre = "Test de Cochran-Armitage impossible",
      contexte = "[LONGI] Cochran-Armitage"))

    # ── [EXPERT] Binomial Négatif (Tab 6) ──────────────────────────────
    shiny::observeEvent(input$btn_nb, sans_erreur(function() {
      if (!exige_donnees()) return()
      d   <- rv$data
      vct <- shiny::req(input$nb_var_count)
      cvs <- shiny::req(input$nb_covariables)

      res <- tryCatch(
        fit_negative_binomial(d, vct, cvs),
        error = function(e) { shinyWidgets::sendSweetAlert(
          session, title="Erreur NB", text=e$message, type="error"); NULL }
      )
      shiny::req(!is.null(res))

      res$couleur <- ifelse(!is.na(res$p_value) & res$p_value<.05 & res$IRR>1,
                     "#e74c3c",
                     ifelse(!is.na(res$p_value) & res$p_value<.05 & res$IRR<1,
                     "#27ae60", "#95a5a6"))

      output$plot_nb <- plotly::renderPlotly(
        plotly::plot_ly(res,
          x=~IRR, y=~variable, type="scatter", mode="markers",
          error_x=list(type="data", symmetric=FALSE,
                       arrayminus=~IRR-lower, array=~upper-IRR),
          marker=list(size=10, color=~couleur),
          text=~paste0(variable,"<br>IRR=",round(IRR,3),
                       "<br>IC:[{",round(lower,3),";",round(upper,3),"]",
                       "<br>p=",round(p_value,4)),
          hoverinfo="text"
        ) |>
        plotly::add_lines(x=c(1,1), y=c(0,1),
          line=list(color="#7f8c8d",dash="dash"), inherit=FALSE,
          showlegend=FALSE, yref="paper") |>
        plotly::layout(
          xaxis=list(title="IRR (IC 95%)", type="log"),
          yaxis=list(title="", autorange="reversed")
        )
      )

      output$table_nb <- DT::renderDT(
        DT::datatable(
          res |> dplyr::select(-couleur) |>
            dplyr::mutate(dplyr::across(c(IRR,lower,upper), ~round(.x,3)),
                          p_value=round(p_value,4)),
          rownames=FALSE,
          options=list(pageLength=15, scrollX=TRUE)
        ) |> DT::formatStyle("p_value",
          backgroundColor=DT::styleInterval(.05, c("#d4edda","white")))
      )
    }, session, titre = "Régression binomiale négative impossible",
      contexte = "[LONGI] binomial négatif"))

    # ── [EXPERT] Cox temps-à-événement (Tab 7) — async worker ─────────────
    cox_res <- shiny::reactiveVal(NULL)
    cox_running <- shiny::reactiveVal(FALSE)

    output$table_cox <- DT::renderDT({
      res <- shiny::req(cox_res())
      DT::datatable(res$tab, rownames = FALSE,
        options = list(pageLength = 20, scrollX = TRUE)) |>
        DT::formatStyle("p_value",
          backgroundColor = DT::styleInterval(.05, c("#d4edda", "white")))
    })

    output$plot_cox_forest <- plotly::renderPlotly({
      res <- shiny::req(cox_res()); tab <- res$tab
      plotly::plot_ly(tab,
        x = ~HR, y = ~terme, type = "scatter", mode = "markers",
        error_x = list(type = "data", symmetric = FALSE,
                       arrayminus = ~HR - IC95_inf, array = ~IC95_sup - HR),
        marker = list(size = 11, color = "#c0392b"),
        text = ~paste0(terme, "<br>HR = ", HR, "<br>IC95 : [", IC95_inf,
                       " ; ", IC95_sup, "]<br>p = ", p_value),
        hoverinfo = "text") |>
        plotly::add_lines(x = c(1, 1), y = c(0, nrow(tab) + 1),
          line = list(color = "#7f8c8d", dash = "dash"), inherit = FALSE,
          showlegend = FALSE, yref = "paper") |>
        plotly::layout(xaxis = list(title = "Hazard Ratio (IC 95%)", type = "log"),
                       yaxis = list(title = ""))
    })

    output$cox_result <- shiny::renderUI({
      if (isTRUE(cox_running())) return(shiny::div(class = "alert alert-info",
        shiny::icon("spinner", class = "fa-spin"), " Ajustement en cours…"))
      res <- shiny::req(cox_res())
      coul <- if (any(!is.na(res$tab$p_value) & res$tab$p_value < .05))
        "success" else "secondary"
      shiny::div(class = paste0("alert alert-", coul),
        shiny::strong("Modèle de Cox ajusté — "),
        paste0(res$n, " sujets, ", res$n_event, " événement(s) : ",
               if (isTRUE(res$avec_groupe))
                 paste0("HR du groupe ", res$vg, " et des covariables dans le forest plot ci-contre.")
               else "HR des covariables dans le forest plot ci-contre."),
        shiny::br(),
        shiny::tags$small(paste0(
          "Temps = ", res$vt, " ; événement = ", res$ve,
          " (premier épisode par sujet). HR > 1 : risque instantané plus élevé.")))
    })

    output$plot_cox_km <- plotly::renderPlotly({
      res <- shiny::req(cox_res()); sf <- res$sf
      shiny::validate(shiny::need(!is.null(sf),
        "Sélectionnez un groupe pour afficher les courbes de Kaplan-Meier."))
      grp_sf <- sf$strata
      p_km <- plotly::plot_ly()
      for (g in unique(grp_sf)) {
        sel <- grp_sf == g
        tt <- c(0, sf$time[sel]); ss <- c(1, sf$surv[sel])
        p_km <- p_km |> plotly::add_lines(
          x = tt, y = ss, name = g, mode = "lines",
          line = list(width = 2.5),
          text = ~paste0("Temps : ", tt, "<br>Survie : ", round(100 * ss, 1), "%"),
          hoverinfo = "text")
      }
      p_km |> plotly::layout(
        xaxis = list(title = res$vt),
        yaxis = list(title = "Survie sans événement (%)",
                     range = c(0, 1.05), tickformat = ".0%"),
        hovermode = "x unified")
    })

    shiny::observeEvent(input$btn_cox, sans_erreur(function() {
      if (!exige_donnees()) return()
      if (isTRUE(cox_running())) return()
      d <- rv$data
      vt <- input$cox_temps %||% ""
      ve <- input$cox_event %||% ""
      vg <- input$cox_groupe %||% ""
      covs <- intersect(input$cox_vars %||% character(0), names(d))
      if (!nzchar(vt) || !vt %in% names(d)) {
        shinyWidgets::sendSweetAlert(session, title = "Variable temps manquante",
          text = "Sélectionnez une variable de temps numérique.", type = "warning")
        return()
      }
      if (!nzchar(ve) || !ve %in% names(d)) {
        shinyWidgets::sendSweetAlert(session, title = "Variable événement manquante",
          text = "Sélectionnez une variable événement binaire (0/1).", type = "warning")
        return()
      }
      id_col <- intersect(c("sujet_id", "id_sujet", "patient_id", "id"), names(d))[1]
      if (is.na(id_col)) {
        shinyWidgets::sendSweetAlert(session, title = "Identifiant sujet manquant",
          text = "Une colonne sujet_id (1 ligne par visite) est requise pour dériver le temps-à-événement.",
          type = "warning")
        return()
      }
      cox_running(TRUE)
      compteur_incrementer("workers_actifs")
      compteur_incrementer("workers_total")
      cox_res(NULL)
      future_promise_isole({
        tryCatch({
          temps_num <- suppressWarnings(as.numeric(d[[vt]]))
          est_ev <- !is.na(d[[ve]]) & d[[ve]] == 1
          idx <- split(seq_len(nrow(d)), d[[id_col]])
          t_event <- vapply(idx, function(ii) {
            tt <- temps_num[ii]; ee <- est_ev[ii]
            if (any(ee)) min(tt[ee], na.rm = TRUE) else max(tt, na.rm = TRUE)
          }, numeric(1))
          ev_any <- vapply(idx, function(ii) any(est_ev[ii]), logical(1))
          base <- d[!duplicated(d[[id_col]]), , drop = FALSE]
          cle <- match(as.character(base[[id_col]]), names(t_event))
          dat <- base
          dat$.time <- t_event[cle]
          dat$.event <- as.integer(ev_any[cle])
          dat <- dat[!is.na(dat$.time) & dat$.time > 0, , drop = FALSE]
          if (nrow(dat) < 10 || sum(dat$.event) < 2)
            return(list(erreur = "Au moins 10 sujets et 2 événements sont requis pour un modèle de Cox."))
          vars_mod <- c(if (nzchar(vg) && vg %in% names(dat)) vg,
                        setdiff(covs, vg))
          keep <- character(0)
          for (v in vars_mod) {
            if (is.character(dat[[v]]) || is.logical(dat[[v]]))
              dat[[v]] <- as.factor(dat[[v]])
            nv <- length(unique(na.omit(dat[[v]])))
            if (nv >= 2 && nv <= 25) keep <- c(keep, v)
          }
          if (!length(keep))
            return(list(erreur = "Sélectionnez un groupe et/ou des covariables avec au moins 2 modalités."))
          form <- stats::as.formula(paste("survival::Surv(.time, .event) ~",
                                          paste(keep, collapse = " + ")))
          fit <- survival::coxph(form, data = dat)
          sm <- summary(fit)
          co <- sm$coefficients; ci <- sm$conf.int
          tab <- data.frame(
            terme = rownames(co),
            HR = round(ci[, "exp(coef)"], 3),
            IC95_inf = round(ci[, "lower .95"], 3),
            IC95_sup = round(ci[, "upper .95"], 3),
            p_value = signif(co[, "Pr(>|z|)"], 3),
            stringsAsFactors = FALSE, check.names = FALSE)
          sf <- if (nzchar(vg) && vg %in% keep) {
            tryCatch(
              survival::survfit(stats::as.formula(
                paste("survival::Surv(.time, .event) ~", vg)), data = dat),
              error = function(e) NULL)
          } else NULL
          list(tab = tab, sf = sf, vg = vg, vt = vt, ve = ve,
               n = nrow(dat), n_event = sum(dat$.event),
               avec_groupe = nzchar(vg) && vg %in% keep)
        }, error = function(e) list(erreur = conditionMessage(e)))
      }, seed = TRUE) |>
        promises::then(
          onFulfilled = promises_sans_risque(function(res) {
            cox_running(FALSE)
            compteur_incrementer("workers_actifs", -1L)
            if (!is.null(res$erreur)) {
              shinyWidgets::sendSweetAlert(session, title = "Échec du modèle de Cox",
                text = res$erreur, type = "error")
              return()
            }
            cox_res(res)
          }),
          onRejected = promises_sans_risque(function(e) {
            cox_running(FALSE)
            compteur_incrementer("workers_actifs", -1L)
            shinyWidgets::sendSweetAlert(session, title = "Échec du modèle de Cox",
              text = conditionMessage(e), type = "error")
            logger::log_error("[LONGI] Cox worker : {conditionMessage(e)}")
          })
        )
    }, session, titre = "Modèle de Cox impossible",
      contexte = "[LONGI] Cox"))

    # ── Données brutes (Tab 8) ─────────────────────────────────────────────
    output$table_data <- DT::renderDT({
      d <- shiny::req(rv$data)
      DT::datatable(d, rownames = FALSE,
                    options = list(pageLength = 15, scrollX = TRUE))
    })

    output$dl_cohorte <- shiny::downloadHandler(
      filename = function() paste0("description_cohorte_", Sys.Date(), ".csv"),
      content  = function(file) {
        res <- tryCatch(desc_cohorte()$table, error = function(e) NULL)
        shiny::req(res)
        utils::write.csv(res, file, row.names = FALSE)
      }
    )

    output$dl_cox <- shiny::downloadHandler(
      filename = function() paste0("cox_longi_", Sys.Date(), ".csv"),
      content  = function(file) {
        res <- tryCatch(cox_res()$tab, error = function(e) NULL)
        shiny::req(res)
        utils::write.csv(res, file, row.names = FALSE)
      }
    )

    output$dl_incidence <- shiny::downloadHandler(
      filename = function() paste0("incidence_longi_", Sys.Date(), ".csv"),
      content  = function(file) {
        res <- tryCatch(inc_calc()$df_res, error = function(e) NULL)
        shiny::req(res)
        utils::write.csv(res, file, row.names = FALSE)
      }
    )

    output$dl_biomarker <- shiny::downloadHandler(
      filename = function() paste0("trajectoire_biomarkeur_", Sys.Date(), ".csv"),
      content  = function(file) {
        res <- tryCatch(bio_calc()$traj, error = function(e) NULL)
        shiny::req(res)
        utils::write.csv(res, file, row.names = FALSE)
      }
    )

    output$dl_data <- shiny::downloadHandler(
      filename = function() paste0("longitudinale_", Sys.Date(), ".csv"),
      content  = function(file) {
        if (!is.null(rv$data)) utils::write.csv(rv$data, file, row.names = FALSE)
      }
    )
  })
}
