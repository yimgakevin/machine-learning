# =============================================================================
# R/mod_cas_temoin.R
# Module Études Cas-Témoin — Paludisme
# Analyses : OR brut/ajusté, Forest Plot, McNemar, données simulées
# Malaria AI Decision System — DSAMID
# =============================================================================

#' UI du module Cas-Témoin
#' @param id Namespace Shiny
#' @export
mod_cas_temoin_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(

    # ── Callout pédagogique ────────────────────────────────────────────────
    shiny::div(
      class = "callout callout-info",
      shiny::h5(shiny::icon("magnifying-glass-chart"), " Études Cas-Témoin"),
      shiny::p(
        "Les études ", shiny::strong("cas-témoin"), " comparent des sujets ayant",
        " développé le paludisme (", shiny::em("cas"), ") à des sujets sains",
        " (", shiny::em("témoins"), ") pour identifier les",
        " facteurs de risque d'exposition. L'",
        shiny::strong("Odds Ratio (OR)"), " mesure l'association entre",
        " l'exposition et la maladie."
      )
    ),

    # ── Chargement des données ─────────────────────────────────────────────
    shiny::fluidRow(
      shiny::column(12,
        bs4Dash::bs4Card(
          title       = shiny::tagList(shiny::icon("database"), " Source de données"),
          status      = "primary", solidHeader = FALSE, width = 12,
          collapsible = TRUE, collapsed = FALSE,
          shiny::fluidRow(
            shiny::column(4,
              shinyWidgets::radioGroupButtons(
                ns("source_data"), "Source",
                choices  = c("Données simulées" = "sim",
                             "Données importées" = "import"),
                selected = "sim", status = "outline-primary", size = "sm"
              )
            ),
            shiny::column(4,
              shiny::conditionalPanel(
                condition = paste0("input['", ns("source_data"), "'] == 'sim'"),
                shiny::fluidRow(
                  shiny::column(6,
                    shiny::numericInput(ns("n_cas"),    "Nb cas",    150, 10, 2000)),
                  shiny::column(6,
                    shiny::numericInput(ns("n_temoins"), "Nb témoins", 300, 10, 4000))
                )
              ),
              # Jeu de données cas-témoins déposé par l'utilisateur
              shiny::conditionalPanel(
                condition = paste0("input['", ns("source_data"), "'] == 'import'"),
                shiny::fileInput(
                  ns("fichier_ct"),
                  "Jeu de données cas-témoins",
                  accept = c(".csv", ".tsv", ".xlsx", ".xls"),
                  buttonLabel = "Choisir un fichier",
                  placeholder = "Aucun fichier sélectionné"
                ),
                shiny::div(
                  class = "text-muted small",
                  "Une ligne par sujet, une colonne « statut » valant « cas » ou ",
                  "« temoin » ; les autres colonnes sont les variables d'exposition."
                )
              )
            ),
            shiny::column(4,
              shiny::actionButton(
                ns("btn_charger"), shiny::tagList(shiny::icon("play"), " Charger"),
                class = "btn-primary btn-block"
              )
            )
          )
        )
      )
    ),

    # ── KPIs ──────────────────────────────────────────────────────────────
    shiny::fluidRow(
      shiny::uiOutput(ns("kpi_n_cas")),
      shiny::uiOutput(ns("kpi_n_temoins")),
      shiny::uiOutput(ns("kpi_ratio")),
      shiny::uiOutput(ns("kpi_exposes"))
    ),

    # ── Onglets d'analyse ─────────────────────────────────────────────────
    bs4Dash::bs4TabCard(
      id = ns("tab_ct"), width = 12,
      status = "warning", solidHeader = TRUE, side = "left",

      # ── Tab 1 : Tableau descriptif ──────────────────────────────────────
      shiny::tabPanel(
        shiny::tagList(shiny::icon("table"), " Description"),
        shiny::fluidRow(
          shiny::column(4,
            bs4Dash::bs4Card(
              title = "Paramètres", status = "primary",
              solidHeader = TRUE, width = 12,
              shinyWidgets::pickerInput(
                ns("var_exposition"), "Variable d'exposition principale",
                choices  = NULL, multiple = FALSE
              ),
              shiny::hr(),
              shinyWidgets::pickerInput(
                ns("vars_descriptives"), "Variables à décrire",
                choices = NULL, multiple = TRUE,
                options = list(`actions-box` = TRUE)
              ),
              shiny::actionButton(
                ns("btn_decrire"),
                shiny::tagList(shiny::icon("table-list"), " Décrire"),
                class = "btn-info btn-block mt-2"
              )
            )
          ),
          shiny::column(8,
            bs4Dash::bs4Card(
              title = "Tableau 1 — Caractéristiques des cas et témoins",
              status = "info", solidHeader = TRUE, width = 12,
              DT::DTOutput(ns("table_desc"))
            )
          )
        )
      ),

      # ── Tab 2 : OR Brut (Table 2×2) ─────────────────────────────────────
      shiny::tabPanel(
        shiny::tagList(shiny::icon("calculator"), " OR Brut"),
        shiny::fluidRow(
          shiny::column(4,
            bs4Dash::bs4Card(
              title = "Paramètres", status = "warning",
              solidHeader = TRUE, width = 12,
              shinyWidgets::pickerInput(
                ns("var_or_brut"), "Variable d'exposition",
                choices = NULL
              ),
              shiny::actionButton(
                ns("btn_or_brut"),
                shiny::tagList(shiny::icon("calculator"), " Calculer OR"),
                class = "btn-warning btn-block mt-2"
              ),
              shiny::hr(),
              shiny::uiOutput(ns("or_brut_result"))
            )
          ),
          shiny::column(8,
            bs4Dash::bs4Card(
              title = "Table 2×2 et Odds Ratio",
              status = "warning", solidHeader = TRUE, width = 12,
              DT::DTOutput(ns("table_2x2")),
              shiny::hr(),
              plotly::plotlyOutput(ns("plot_or_brut"), height = "200px")
            )
          )
        )
      ),

      # ── Tab 3 : Forest Plot (OR multiples) ──────────────────────────────
      shiny::tabPanel(
        shiny::tagList(shiny::icon("chart-bar"), " Forest Plot"),
        shiny::fluidRow(
          shiny::column(3,
            bs4Dash::bs4Card(
              title = "Variables", status = "success",
              solidHeader = TRUE, width = 12,
              shinyWidgets::pickerInput(
                ns("vars_forest"), "Variables à analyser",
                choices = NULL, multiple = TRUE,
                options = list(`actions-box` = TRUE,
                               `select-all-text` = "Toutes",
                               `deselect-all-text` = "Aucune")
              ),
              shiny::actionButton(
                ns("btn_forest"),
                shiny::tagList(shiny::icon("chart-bar"), " Générer"),
                class = "btn-success btn-block mt-2"
              )
            )
          ),
          shiny::column(9,
            bs4Dash::bs4Card(
              title = "Forest Plot — Odds Ratios bruts par facteur",
              status = "success", solidHeader = TRUE, width = 12,
              shiny::p(class = "text-muted small",
                shiny::icon("info-circle"),
                " OR > 1 = facteur de risque, OR < 1 = facteur protecteur.",
                " La ligne verticale en pointillé matérialise OR = 1 (absence d'association)."
              ),
              plotly::plotlyOutput(ns("plot_forest"), height = "450px")
            )
          )
        )
      ),

      # ── Tab 4 : OR Ajusté (Régression logistique) ───────────────────────
      shiny::tabPanel(
        shiny::tagList(shiny::icon("sliders"), " OR Ajusté"),
        shiny::fluidRow(
          shiny::column(3,
            bs4Dash::bs4Card(
              title = "Modèle logistique", status = "danger",
              solidHeader = TRUE, width = 12,
              shinyWidgets::pickerInput(
                ns("vars_logit"), "Covariables",
                choices = NULL, multiple = TRUE,
                options = list(`actions-box` = TRUE)
              ),
              shiny::actionButton(
                ns("btn_logit"),
                shiny::tagList(shiny::icon("play"), " Ajuster le modèle"),
                class = "btn-danger btn-block mt-2"
              ),
              shiny::hr(),
              shiny::uiOutput(ns("logit_fit_info"))
            )
          ),
          shiny::column(9,
            shiny::fluidRow(
              shiny::column(12,
                bs4Dash::bs4Card(
                  title = "OR ajustés — Régression logistique multivariée",
                  status = "danger", solidHeader = TRUE, width = 12,
                  DT::DTOutput(ns("table_or_ajuste"))
                )
              )
            ),
            shiny::fluidRow(
              shiny::column(12,
                bs4Dash::bs4Card(
                  title = "Forest Plot — OR ajustés",
                  status = "secondary", solidHeader = FALSE, width = 12,
                  plotly::plotlyOutput(ns("plot_forest_ajuste"), height = "380px")
                )
              )
            )
          )
        )
      ),

      # ── Tab 5 : McNemar (apparié) ────────────────────────────────────────
      shiny::tabPanel(
        shiny::tagList(shiny::icon("link"), " McNemar (Apparié)"),
        shiny::div(
          class = "callout callout-warning",
          shiny::icon("info-circle"), " ",
          "Le test de McNemar s'applique aux études cas-témoin ",
          shiny::strong("appariées"), " (une paire cas-témoin par ligne).",
          " Sélectionnez les colonnes d'exposition pour le cas et son témoin."
        ),
        shiny::fluidRow(
          shiny::column(4,
            bs4Dash::bs4Card(
              title = "Appariement", status = "warning",
              solidHeader = TRUE, width = 12,
              shinyWidgets::pickerInput(ns("col_cas_expo"),    "Exposition (cas)",    choices = NULL),
              shinyWidgets::pickerInput(ns("col_temoin_expo"), "Exposition (témoin)", choices = NULL),
              shiny::actionButton(
                ns("btn_mcnemar"),
                shiny::tagList(shiny::icon("calculator"), " Calculer"),
                class = "btn-warning btn-block mt-2"
              )
            )
          ),
          shiny::column(8,
            bs4Dash::bs4Card(
              title = "Résultat McNemar", status = "info",
              solidHeader = TRUE, width = 12,
              shiny::uiOutput(ns("mcnemar_result"))
            )
          )
        )
      ),

      # ── Tab 6 : [EXPERT] ROC du modèle logistique ──────────────────────
      shiny::tabPanel(
        shiny::tagList(shiny::icon("chart-area"),
          shiny::tags$span(class = "badge badge-danger ml-1", "EXPERT"),
          " ROC & AUC"
        ),
        shiny::div(
          class = "callout callout-danger",
          shiny::icon("graduation-cap"), " ",
          "Courbe ROC du modèle logistique ajusté. Lancez d'abord l'onglet ",
          shiny::strong("OR Ajusté"), ". L'AUC (électivité) mesure la capacité",
          " discriminante du modèle — 1 = parfait, 0.5 = aléatoire."
        ),
        shiny::fluidRow(
          shiny::column(3,
            bs4Dash::bs4Card(
              title = "Configuration", status = "danger",
              solidHeader = TRUE, width = 12,
              shinyWidgets::pickerInput(
                ns("vars_roc"), "Covariables (même modèle)",
                choices = NULL, multiple = TRUE,
                options = list(`actions-box` = TRUE)
              ),
              shiny::actionButton(
                ns("btn_roc"),
                shiny::tagList(shiny::icon("chart-area"), " Calculer ROC"),
                class = "btn-danger btn-block mt-2"
              ),
              shiny::hr(),
              shiny::uiOutput(ns("roc_auc_badge"))
            )
          ),
          shiny::column(9,
            shiny::fluidRow(
              shiny::column(12,
                bs4Dash::bs4Card(
                  title = "Courbe ROC — Modèle logistique multivarié",
                  status = "danger", solidHeader = TRUE, width = 12,
                  plotly::plotlyOutput(ns("plot_roc"), height = "400px")
                )
              )
            ),
            shiny::fluidRow(
              shiny::column(12,
                bs4Dash::bs4Card(
                  title = "Test de Fisher exact (petits effectifs)",
                  status = "secondary", solidHeader = FALSE, width = 12,
                  collapsible = TRUE, collapsed = TRUE,
                  shiny::p(class = "text-muted small",
                    shiny::icon("info-circle"),
                    " Le test exact de Fisher est recommandé quand un effectif < 5."
                  ),
                  shiny::uiOutput(ns("fisher_result"))
                )
              )
            )
          )
        )
      ),

      # ── Tab 7 : [EXPERT] E-value ─────────────────────────────────────
      shiny::tabPanel(
        shiny::tagList(shiny::icon("shield-halved"),
          shiny::tags$span(class = "badge badge-warning ml-1", "EXPERT"),
          " E-value"
        ),
        shiny::div(
          class = "callout callout-warning",
          shiny::icon("graduation-cap"), " Analyse de sensibilité (VanderWeele & Ding 2017) —",
          " L", shiny::strong("'E-value"), " quantifie la force minimale d'un facteur",
          " confondant <em>non mesuré</em> nécessaire pour réduire l'association observée à zéro."
        ),
        shiny::fluidRow(
          shiny::column(4,
            bs4Dash::bs4Card(
              title = "Paramètres", status = "warning",
              solidHeader = TRUE, width = 12,
              shiny::numericInput(ns("or_evalue"), "OR observé", 2.5, 0.01, 100, step = 0.1),
              shiny::numericInput(ns("or_lower_evalue"), "Borne inf. IC 95%", 1.5, 0.01, 100, step = 0.1),
              shiny::actionButton(
                ns("btn_evalue"),
                shiny::tagList(shiny::icon("calculator"), " Calculer E-value"),
                class = "btn-warning btn-block mt-2"
              )
            )
          ),
          shiny::column(8,
            bs4Dash::bs4Card(
              title = "Résultat E-value",
              status = "warning", solidHeader = TRUE, width = 12,
              shiny::uiOutput(ns("evalue_result"))
            ),
            bs4Dash::bs4Card(
              title = "Visualisation de la zone de réfutabilité",
              status = "secondary", solidHeader = FALSE, width = 12,
              plotly::plotlyOutput(ns("plot_evalue"), height = "280px")
            )
          )
        )
      ),

      # ── Puissance & Confondants (rang mondial) ─────────────────────────
      shiny::tabPanel(
        shiny::tagList(shiny::icon("calculator"), " Puissance & Confondants"),
        shiny::fluidRow(
          shiny::column(6,
            bs4Dash::bs4Card(
              title = shiny::tagList(shiny::icon("calculator"),
                " Taille d'échantillon (Schlesselmann)"),
              status = "info", solidHeader = TRUE, width = 12,
              shiny::numericInput(ns("pwr_expo_tem"), "Exposition attendue chez témoins (%)",
                                  30, min = 5, max = 95),
              shiny::numericInput(ns("pwr_or"), "OR à détecter", 2.0, min = 1.1, max = 10),
              shiny::actionButton(ns("btn_pwr_ct"), "Calculer",
                class = "btn-info btn-block"),
              shiny::uiOutput(ns("pwr_ct_resultat"))
            )
          ),
          shiny::column(6,
            bs4Dash::bs4Card(
              title = shiny::tagList(shiny::icon("star"),
                " Score de qualité (Newcastle-Ottawa adapté paludisme)"),
              status = "success", solidHeader = TRUE, width = 12,
              shinyWidgets::materialSwitch(ns("no_cas_repr"), "Cas représentatifs",
                value = TRUE, status = "success"),
              shinyWidgets::materialSwitch(ns("no_periode"), "Période connue",
                value = TRUE, status = "success"),
              shinyWidgets::materialSwitch(ns("no_temoins_repr"), "Témoins représentatifs",
                value = TRUE, status = "success"),
              shinyWidgets::materialSwitch(ns("no_age"), "Âge ajusté",
                value = FALSE, status = "warning"),
              shinyWidgets::materialSwitch(ns("no_autre"), "Autre facteur ajusté",
                value = FALSE, status = "warning"),
              shinyWidgets::materialSwitch(ns("no_eval"), "Évaluation ciee",
                value = TRUE, status = "success"),
              shinyWidgets::materialSwitch(ns("no_suivi_suff"), "Suivi suffisant",
                value = TRUE, status = "success"),
              shinyWidgets::materialSwitch(ns("no_suivi_comp"), "Suivi complet",
                value = TRUE, status = "success"),
              shiny::uiOutput(ns("no_resultat"))
            )
          )
        )
      ),

      # ── Tab 8 : [EXPERT] PAR / NNT ─────────────────────────────────
      shiny::tabPanel(
        shiny::tagList(shiny::icon("percent"),
          shiny::tags$span(class = "badge badge-info ml-1", "EXPERT"),
          " PAR & NNT"
        ),
        shiny::div(
          class = "callout callout-info",
          shiny::icon("graduation-cap"), " ",
          shiny::strong("PAR"), " = Risque Attribuable dans la Population (impact sur la santé publique — OMS).",
          shiny::br(),
          shiny::strong("NNT"), " = Nombre de sujets à protéger pour éviter 1 cas supplémentaire."
        ),
        shiny::fluidRow(
          shiny::column(4,
            bs4Dash::bs4Card(
              title = "Entrées", status = "info",
              solidHeader = TRUE, width = 12,
              shiny::numericInput(ns("par_or"),      "OR de l'exposition", 2.5, 0.01, 100, 0.1),
              shiny::numericInput(ns("par_p_expo"), "Prévalence exposition pop. (%)", 40, 0.1, 99, 0.5),
              shiny::hr(),
              shiny::numericInput(ns("nnt_p_ctrl"), "Taux de cas contrôle (%)", 30, 0, 100, 0.5),
              shiny::numericInput(ns("nnt_p_trt"),  "Taux de cas traités/protégés (%)", 15, 0, 100, 0.5),
              shiny::actionButton(
                ns("btn_par"),
                shiny::tagList(shiny::icon("calculator"), " Calculer"),
                class = "btn-info btn-block mt-2"
              )
            )
          ),
          shiny::column(8,
            shiny::uiOutput(ns("par_result"))
          )
        )
      ),

      # ── Tab 9 : Données brutes ─────────────────────────────────────────
      shiny::tabPanel(
        shiny::tagList(shiny::icon("table"), " Données"),
        shiny::fluidRow(
          shiny::column(12,
            bs4Dash::bs4Card(
              title = "Jeu de données complet",
              status = "secondary", solidHeader = FALSE, width = 12,
              shiny::fluidRow(
                shiny::column(12,
                  shiny::downloadButton(ns("dl_data"), "Télécharger CSV",
                                        class = "btn-sm btn-outline-primary mb-2")
                )
              ),
              DT::DTOutput(ns("table_data"))
            )
          )
        )
      )
    )
  )
}


#' Variables catégorielles analysables d'un jeu cas-témoins
#'
#' Écarte la colonne de statut — c'est la variable de résultat, non une
#' exposition — et les identifiants (colonnes nommées « id », « *_id »,
#' « identifiant », ou dont toutes les valeurs sont distinctes).
#'
#' @param d Data frame
#' @return Vecteur de noms de colonnes
colonnes_analyse_cas_temoin <- function(d) {
  if (is.null(d) || nrow(d) == 0L) return(character(0))
  est_cat <- vapply(d, function(x) {
    is.character(x) || is.factor(x) || is.logical(x)
  }, logical(1))
  cat <- names(d)[est_cat]
  est_id <- grepl("^(id|[a-z0-9_.]*_id|identifiant)$", tolower(cat)) |
    vapply(cat, function(c) dplyr::n_distinct(d[[c]]) == nrow(d), logical(1))
  setdiff(cat[!est_id], "statut")
}

#' Fichier déposé dans un fileInput, quelle que soit la forme reçue
#'
#' Un navigateur envoie un tableau de descriptions de fichiers (une table
#' d'une ligne côté R) ; la valeur peut aussi arriver sous forme de liste
#' nommée. Un contrôle écrit pour la seule forme « table » levait une erreur
#' « missing value where TRUE/FALSE needed » avec l'autre.
#'
#' @param f Valeur de l'entrée (input$xxx d'un fileInput)
#' @return Liste `chemin` (fichier temporaire) et `nom`, ou NULL si aucun
#'   fichier déposé
ct_fichier_depose <- function(f) {
  if (is.null(f) || !is.list(f) || is.null(f$datapath)) return(NULL)
  premier <- function(x) {
    x <- as.character(x)
    if (length(x) == 0L || is.na(x[1]) || !nzchar(x[1])) NA_character_ else x[1]
  }
  chemin <- premier(f$datapath)
  if (is.na(chemin)) return(NULL)
  nom <- premier(f$name)
  list(chemin = chemin, nom = if (is.na(nom)) "fichier" else nom)
}

# =============================================================================
# SERVEUR
# =============================================================================

#' Serveur du module Cas-Témoin
#' @param id Namespace
#' @param df Reactive — tibble de cas (données importées, peut être NULL)
#' @param con Connexion DBI (peut être NULL)
#' @export
mod_cas_temoin_server <- function(id, df = NULL, con = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    rv <- shiny::reactiveValues(data = NULL, import = NULL)

    # Placeholder initial : le handler réel est réassigné au clic sur
    # « Décrire ». Sans lui, Shiny 1.13 laisse cette sortie visible dans un
    # état .recalculating permanent.
    output$table_desc <- DT::renderDT({ NULL })

    # Placeholders initiaux des sorties remplies uniquement au clic sur un
    # bouton « Calculer » (évite l'état .recalculating permanent au 1er affichage)
    output$or_brut_result    <- shiny::renderUI({ NULL })
    output$table_2x2         <- DT::renderDT({ NULL })
    output$plot_or_brut      <- plotly::renderPlotly({ NULL })
    output$plot_forest       <- plotly::renderPlotly({ NULL })
    output$logit_fit_info    <- shiny::renderUI({ NULL })
    output$table_or_ajuste   <- DT::renderDT({ NULL })
    output$plot_forest_ajuste <- plotly::renderPlotly({ NULL })
    output$mcnemar_result    <- shiny::renderUI({ NULL })
    output$roc_auc_badge     <- shiny::renderUI({ NULL })
    output$plot_roc          <- plotly::renderPlotly({ NULL })
    output$fisher_result     <- shiny::renderUI({ NULL })
    output$evalue_result     <- shiny::renderUI({ NULL })
    output$plot_evalue       <- plotly::renderPlotly({ NULL })
    output$par_result        <- shiny::renderUI({ NULL })

    # ── Dépôt d'un jeu de données cas-témoins ───────────────────────────────
    # Le fichier est lu et contrôlé dès le dépôt ; il devient le jeu de la
    # source « Données importées » au clic sur « Charger ». Tout le traitement
    # est sous tryCatch : une erreur ici serait fatale à la session.
    shiny::observeEvent(input$fichier_ct, {
      tryCatch({
        depose <- ct_fichier_depose(input$fichier_ct)
        if (is.null(depose)) return()
        nom <- depose$nom
        ext <- tolower(sub("^.*[.]", "", nom))
        # Un CSV « français » utilise souvent le point-virgule : si la lecture
        # par défaut ne donne qu'une colonne, on réessaie avec ce séparateur.
        lire <- function(sep) {
          if (identical(sep, ",")) lire_fichier(depose$chemin, ext)
          else lire_fichier(depose$chemin, "txt", sep = sep)
        }
        d <- tryCatch(lire(","), error = function(e) NULL)
        if (is.data.frame(d) && ext %in% c("csv", "tsv", "txt") && ncol(d) < 2L) {
          d2 <- tryCatch(lire(";"), error = function(e) NULL)
          if (is.data.frame(d2) && ncol(d2) > ncol(d)) d <- d2
        }
        # Permettre de déposer à nouveau le même fichier
        shinyjs::reset("fichier_ct")

        if (is.null(d) || !is.data.frame(d)) {
          shinyWidgets::sendSweetAlert(
            session, title = "Fichier illisible",
            text = paste0("« ", nom, "» n'a pas pu être lu (", ext, "). ",
              "Formats acceptés : CSV, TSV, Excel (.xlsx, .xls)."),
            type = "error")
          return()
        }
        prepa <- preparer_cas_temoin(d)
        if (!isTRUE(prepa$ok)) {
          logger::log_info("[CT-DIAG] fichier refusé : {prepa$message}")
          shinyWidgets::sendSweetAlert(
            session, title = "Fichier refusé",
            text = paste0(prepa$message, " Déposez un fichier dont une colonne ",
              "« statut » vaut « cas » ou « temoin » pour chaque sujet."),
            type = "error")
          return()
        }
        rv$import <- prepa$donnees
        # Le dépôt exprime l'intention d'analyser ce fichier : la source
        # « Données importées » est sélectionnée
        shinyWidgets::updateRadioGroupButtons(
          session, "source_data", selected = "import")
        logger::log_info("[CT-DIAG] fichier cas-témoins accepté : {prepa$message}")
        shinyWidgets::sendSweetAlert(
          session, title = "Fichier pris en compte",
          text = paste0("« ", nom, "» : ", prepa$message,
            " Cliquez sur « Charger » pour l'analyser."),
          type = "success")
      }, error = function(e) {
        logger::log_error("[CT-DIAG] dépôt de fichier : {conditionMessage(e)}")
        shinyWidgets::sendSweetAlert(
          session, title = "Fichier non traité",
          text = paste0("Le fichier n'a pas pu être traité : ",
            conditionMessage(e)),
          type = "error")
      })
    })

    # ── Chargement des données ───────────────────────────────────────────
    shiny::observeEvent(input$btn_charger, sans_erreur(function() {
      logger::log_info("[CT-DIAG] btn_charger cliqué")
      # Inputs fantômes : source_data/n_cas/n_temoins peuvent ne pas être
      # délivrés (binding capricieux) → défauts UI obligatoires.
      if ((input$source_data %||% "sim") == "sim") {
        logger::log_info("[CT-DIAG] branche sim — simulate lancé")
        sim_res <- tryCatch(
          simulate_cas_temoin(
            n_cas     = input$n_cas %||% 150L,
            n_temoins = input$n_temoins %||% 300L
          ),
          error = function(e) {
            logger::log_error("[CT-DIAG] simulate ERREUR : {conditionMessage(e)}")
            NULL
          }
        )
        logger::log_info(paste0("[CT-DIAG] simulate terminé — ",
                                if (is.null(sim_res)) "NULL" else paste0(nrow(sim_res), " lignes")))
        rv$data <- sim_res
        logger::log_info(paste0("[CT-DIAG] rv$data setté — ",
                                if (is.null(rv$data)) "NULL" else paste0(nrow(rv$data), " lignes")))
        shinyWidgets::sendSweetAlert(
          session,
          title = "Données simulées chargées",
          text  = paste0((input$n_cas %||% 150L) + (input$n_temoins %||% 300L),
                         " sujets générés."),
          type  = "success"
        )
      } else {
        logger::log_info("[CT-DIAG] branche données importées")
        if (!is.null(rv$import)) {
          # Jeu cas-témoins déposé dans le module (déjà contrôlé)
          rv$data <- rv$import
        } else {
          # Sans dépôt de fichier : données de surveillance importées dans
          # l'application (module Import). Ce n'est un jeu cas-témoins que s'il
          # comporte une colonne de statut « cas » / « temoin ».
          d <- if (!is.null(df)) tryCatch(df(), error = function(e) NULL) else NULL
          if (is.null(d) || nrow(d) == 0L) {
            shinyWidgets::sendSweetAlert(
              session, title = "Aucune donnée",
              text = paste0("Aucun jeu de données disponible. Déposez un ",
                "fichier cas-témoins (colonne « statut » valant « cas » ou ",
                "« temoin ») ci-dessus, ou utilisez les données simulées."),
              type = "warning"
            )
            return()
          }
          prepa <- preparer_cas_temoin(d)
          if (!isTRUE(prepa$ok)) {
            logger::log_info("[CT-DIAG] données de surveillance incompatibles")
            shinyWidgets::sendSweetAlert(
              session, title = "Format incompatible",
              text = paste0("Les données de surveillance importées dans ",
                "l'application ne constituent pas un jeu cas-témoins : ",
                prepa$message, " Déposez votre fichier cas-témoins ci-dessus."),
              type = "warning"
            )
            return()
          }
          rv$data <- prepa$donnees
        }
      }

      # Mettre à jour les pickerInputs avec les variables analysables
      # (ni la colonne de statut, ni les identifiants : les premiers résultats
      # portent ainsi sur une vraie variable d'exposition)
      cols_cat <- colonnes_analyse_cas_temoin(rv$data)
      if (length(cols_cat) == 0L) {
        shinyWidgets::sendSweetAlert(
          session, title = "Aucune variable catégorielle",
          text = paste0("Le jeu de données ne contient aucune variable ",
            "catégorielle exploitable en dehors du statut."),
          type = "warning")
      }
      premiere <- if (length(cols_cat) > 0L) cols_cat[1] else NULL
      shinyWidgets::updatePickerInput(session, "var_exposition",
                                      choices = cols_cat, selected = premiere)
      shinyWidgets::updatePickerInput(session, "var_or_brut",
                                      choices = cols_cat, selected = premiere)
      shinyWidgets::updatePickerInput(session, "vars_forest",     choices = cols_cat,
                                     selected = utils::head(cols_cat, 5))
      shinyWidgets::updatePickerInput(session, "vars_logit",      choices = cols_cat,
                                     selected = utils::head(cols_cat, 4))
      shinyWidgets::updatePickerInput(session, "vars_descriptives", choices = cols_cat,
                                     selected = utils::head(cols_cat, 6))
      shinyWidgets::updatePickerInput(session, "col_cas_expo",    choices = cols_cat,
                                      selected = premiere)
      shinyWidgets::updatePickerInput(session, "col_temoin_expo", choices = cols_cat,
                                      selected = premiere)
    }, session, titre = "Chargement impossible", contexte = "[CT] chargement"))

    # ── KPIs ─────────────────────────────────────────────────────────────
    compter_statut <- function(d, valeur) {
      if (!"statut" %in% names(d)) return(NA_integer_)
      st <- as.character(d$statut)
      if (all(is.na(st) | !nzchar(trimws(st)))) return(NA_integer_)
      as.integer(sum(st == valeur, na.rm = TRUE))
    }
    output$kpi_n_cas <- shiny::renderUI({
      d <- shiny::req(rv$data)
      n <- compter_statut(d, "cas")
      shiny::div(class = "alert alert-danger",
        shiny::icon("user-injured"), " ",
        shiny::strong(if (is.na(n)) "N/D" else scales::comma(n)), " cas")
    })
    output$kpi_n_temoins <- shiny::renderUI({
      d <- shiny::req(rv$data)
      n <- compter_statut(d, "temoin")
      shiny::div(class = "alert alert-success",
        shiny::icon("user-shield"), " ",
        shiny::strong(if (is.na(n)) "N/D" else scales::comma(n)), " témoins")
    })
    output$kpi_ratio <- shiny::renderUI({
      d <- shiny::req(rv$data)
      nc <- compter_statut(d, "cas")
      nt <- compter_statut(d, "temoin")
      r  <- if (is.na(nc) || is.na(nt)) "N/D"
            else if (nc > 0) paste0("1 : ", round(nt / nc, 1)) else "—"
      shiny::div(class = "alert alert-info",
        shiny::icon("scale-balanced"), " ",
        shiny::strong(if (is.na(nc) || is.na(nt)) "Ratio témoins/cas : N/D"
                      else r), if (!is.na(nc) && !is.na(nt)) " ratio témoins/cas" else "")
    })
    output$kpi_exposes <- shiny::renderUI({
      d <- shiny::req(rv$data)
      v <- input$var_exposition
      if (is.null(v) || !v %in% names(d))
        return(shiny::div(class = "alert alert-warning",
                          shiny::icon("biohazard"), " Exposés : N/D"))
      x <- as.character(d[[v]])
      if (all(is.na(x) | !nzchar(trimws(x))))
        return(shiny::div(class = "alert alert-warning",
                          shiny::icon("biohazard"), " Exposés : N/D"))
      n <- sum(x == "Oui", na.rm = TRUE)
      shiny::div(class = "alert alert-info",
        shiny::icon("biohazard"), " ",
        shiny::strong(scales::comma(n)), " exposés (", v, ")")
    })

    # ── Tableau descriptif (Tab 1) ────────────────────────────────────────
    shiny::observeEvent(input$btn_decrire, sans_erreur(function() {
      d  <- shiny::req(rv$data)
      vs <- shiny::req(input$vars_descriptives)

      desc <- purrr::map_dfr(vs, function(v) {
        if (!v %in% names(d)) return(NULL)
        d |>
          dplyr::group_by(statut, val = as.character(.data[[v]])) |>
          dplyr::summarise(n = dplyr::n(), .groups = "drop") |>
          tidyr::pivot_wider(names_from = statut, values_from = n,
                             values_fill = 0) |>
          dplyr::mutate(Variable = v) |>
          dplyr::rename(`Modalité` = val)
      })

      output$table_desc <- DT::renderDT({
        DT::datatable(desc, rownames = FALSE,
                      options = list(pageLength = 20, scrollX = TRUE))
      })
    }, session, titre = "Description impossible", contexte = "[CT] description"))

    # ── OR Brut (Tab 2) ────────────────────────────────────────────────────
    shiny::observeEvent(input$btn_or_brut, sans_erreur(function() {
      d  <- shiny::req(rv$data)
      v  <- shiny::req(input$var_or_brut)
      shiny::validate(shiny::need("statut" %in% names(d), "Colonne 'statut' manquante"))

      res <- tryCatch(
        calculate_odds_ratio(d, v, label_cas = "cas"),
        error = function(e) NULL
      )
      if (is.null(res)) {
        output$or_brut_result <- shiny::renderUI(
          shiny::div(class = "alert alert-danger", "Calcul impossible."))
        return()
      }

      couleur <- if (res$or > 1 && res$p_value < 0.05) "danger"
                 else if (res$or < 1 && res$p_value < 0.05) "success"
                 else "secondary"

      output$or_brut_result <- shiny::renderUI(shiny::tagList(
        shiny::div(
          class = paste0("alert alert-", couleur),
          shiny::strong("OR = "), res$label, shiny::br(),
          shiny::strong("p = "), round(res$p_value, 4),
          shiny::br(),
          if (res$p_value < 0.05)
            shiny::span(class = "badge badge-danger", "Significatif p < 0.05")
          else
            shiny::span(class = "badge badge-secondary", "Non significatif")
        )
      ))

      # Table 2×2
      t2 <- as.data.frame(res$table_2x2)
      output$table_2x2 <- DT::renderDT(
        DT::datatable(t2, options = list(dom = "t", ordering = FALSE))
      )

      # Graphique simple OR
      df_plot <- data.frame(
        label = res$label, or = res$or, lo = res$lower, hi = res$upper
      )
      output$plot_or_brut <- plotly::renderPlotly({
        plotly::plot_ly(df_plot, x = ~or, y = ~label, type = "scatter",
                        mode = "markers",
                        error_x = list(type = "data",
                                       symmetric = FALSE,
                                       arrayminus = ~or - lo,
                                       array      = ~hi - or),
                        marker = list(size = 12, color = "#e74c3c")) |>
          plotly::add_lines(x = c(1, 1), y = c(0.5, 1.5),
                            line = list(color = "#7f8c8d", dash = "dash"),
                            showlegend = FALSE, inherit = FALSE) |>
          plotly::layout(xaxis = list(title = "Odds Ratio", type = "log"),
                         yaxis = list(title = ""))
      })
    }, session, titre = "Calcul OR impossible", contexte = "[CT] OR brut"))

    # ── Forest Plot brut (Tab 3) ────────────────────────────────────────────
    # ── Puissance (Schlesselmann) + Newcastle-Ottawa ─────────────────────
    output$pwr_ct_resultat <- shiny::renderUI({
      if (input$btn_pwr_ct == 0) {
        return(shiny::div(class = "alert alert-info",
          shiny::icon("calculator"), " Cliquez « Calculer »."))
      }
      res <- pwr_cas_temoin(
        p_expo_temins = (input$pwr_expo_tem %||% 30) / 100,
        or_cible = input$pwr_or %||% 2.0)
      shiny::div(class = "alert alert-success",
        shiny::h4(shiny::strong(paste0(res$n_cas, " cas + ", res$n_temins, " témoins"))),
        shiny::tags$small(paste0("Exposition attendue chez cas : ", res$p_cas * 100,
                            "% — OR à détecter : ", input$pwr_or %||% 2.0)))
    })

    output$no_resultat <- shiny::renderUI({
      no <- newcastle_ottawa(list(
        cas_repr = input$no_cas_repr, periode_connue = input$no_periode,
        temoins_repr = input$no_temoins_repr, age_ajuste = input$no_age,
        autre_facteur_ajuste = input$no_autre, eval_ciee = input$no_eval,
        suivi_suffisant = input$no_suivi_suff, suivi_complet = input$no_suivi_comp))
      couleur <- if (no$score >= 7) "success" else if (no$score >= 5) "warning"
                 else "danger"
      shiny::div(class = paste0("alert alert-", couleur),
        shiny::h3(shiny::strong(paste0(no$score, " / ", no$max, " étoiles"))),
        shiny::strong(no$qualite),
        shiny::br(),
        shiny::tags$small(paste0("Sélection : ", no$selection, "/3 — ",
                            "Comparabilité : ", no$comparabilite, "/2 — ",
                            "Issue : ", no$issue, "/3")))
    })

    ct_running <- shiny::reactiveVal(FALSE)

    # ── Forest plot OR bruts — calcul async dans un worker ────────────────
    shiny::observeEvent(input$btn_forest, sans_erreur(function() {
      d  <- shiny::req(rv$data)
      vs <- shiny::req(input$vars_forest)
      if (isTRUE(ct_running())) return()

      ct_running(TRUE)
      future_promise_isole({
        purrr::map_dfr(vs, function(v) {
          tryCatch({
            res <- calculate_odds_ratio(d, v, label_cas = "cas")
            data.frame(variable = v, or = res$or, lo = res$lower, hi = res$upper,
                       p_value = res$p_value, label = res$label,
                       stringsAsFactors = FALSE)
          }, error = function(e) NULL)
        })
      }, seed = TRUE) |>
        promises::then(
          onFulfilled = promises_sans_risque(function(results) {
            ct_running(FALSE)
            if (is.null(results) || nrow(results) == 0) return()

            results$sig       <- results$p_value < 0.05
            results$couleur   <- ifelse(results$sig & results$or > 1, "#e74c3c",
                                   ifelse(results$sig & results$or < 1, "#27ae60", "#95a5a6"))
            results <- results[order(results$or, decreasing = FALSE), ]

            output$plot_forest <- plotly::renderPlotly({
              plotly::plot_ly(results,
                x    = ~or,
                y    = ~variable,
                type = "scatter", mode = "markers",
                error_x = list(type = "data", symmetric = FALSE,
                               arrayminus = ~or - lo, array = ~hi - or),
                marker      = list(size = 10, color = ~couleur),
                text        = ~paste0(variable, "<br>OR = ", label,
                                      "<br>p = ", round(p_value, 3)),
                hoverinfo   = "text"
              ) |>
                plotly::add_lines(
                  x = c(1, 1), y = c(0, nrow(results) + 1),
                  line = list(color = "#7f8c8d", dash = "dash", width = 1.5),
                  showlegend = FALSE, inherit = FALSE
                ) |>
                plotly::layout(
                  xaxis = list(title = "Odds Ratio (IC 95%)", type = "log"),
                  yaxis = list(title = "", autorange = "reversed"),
                  margin  = list(l = 160),
                  shapes  = list(
                    list(type="line", x0=1, x1=1, y0=0, y1=1,
                         yref="paper", line=list(dash="dash", color="#7f8c8d"))
                  )
                )
            })
          }),
          onRejected = promises_sans_risque(function(e) {
            ct_running(FALSE)
            logger::log_error("[CASE-TEMOIN] forest : {conditionMessage(e)}")
          })
        )
    }, session, titre = "Forest plot impossible", contexte = "[CT] forest"))

    # ── OR Ajustés — Régression logistique (Tab 4) — async worker ──────────
    shiny::observeEvent(input$btn_logit, sans_erreur(function() {
      d  <- shiny::req(rv$data)
      vs <- shiny::req(input$vars_logit)
      shiny::validate(shiny::need("statut" %in% names(d), "Colonne 'statut' manquante"))
      if (isTRUE(ct_running())) return()

      ct_running(TRUE)
      future_promise_isole({
        tryCatch(
          calculate_or_multivariate(d, "statut", vs, label_cas = "cas"),
          error = function(e) list(erreur = conditionMessage(e))
        )
      }, seed = TRUE) |>
        promises::then(
          onFulfilled = promises_sans_risque(function(res) {
            ct_running(FALSE)
            if (!is.null(res$erreur)) {
              shinyWidgets::sendSweetAlert(session, title = "Erreur",
                text = res$erreur, type = "error")
              return()
            }
            shiny::req(!is.null(res))

            output$logit_fit_info <- shiny::renderUI(shiny::div(
              class = "alert alert-success",
              shiny::icon("check"), " Modèle ajusté sur ", nrow(d), " sujets et ",
              length(vs), " covariables."
            ))

            output$table_or_ajuste <- DT::renderDT({
              DT::datatable(
                res |>
                  dplyr::mutate(
                    OR    = round(OR, 3),
                    lower = round(lower, 3),
                    upper = round(upper, 3),
                    p_value = round(p_value, 4)
                  ),
                rownames = FALSE,
                options  = list(pageLength = 20, scrollX = TRUE)
              ) |>
                DT::formatStyle("p_value",
                  backgroundColor = DT::styleInterval(0.05, c("#d4edda", "white")))
            })

            res$couleur <- ifelse(res$p_value < 0.05 & res$OR > 1, "#e74c3c",
                           ifelse(res$p_value < 0.05 & res$OR < 1, "#27ae60", "#95a5a6"))
            res <- res[order(res$OR), ]

            output$plot_forest_ajuste <- plotly::renderPlotly({
              plotly::plot_ly(res,
                x = ~OR, y = ~variable, type = "scatter", mode = "markers",
                error_x = list(type = "data", symmetric = FALSE,
                               arrayminus = ~OR - lower, array = ~upper - OR),
                marker    = list(size = 10, color = ~couleur),
                text      = ~paste0(variable, "<br>OR ajusté = ", label,
                                    "<br>p = ", round(p_value, 3)),
                hoverinfo = "text"
              ) |>
                plotly::add_lines(
                  x = c(1, 1), y = c(0, nrow(res) + 1),
                  line = list(color = "#7f8c8d", dash = "dash", width = 1.5),
                  showlegend = FALSE, inherit = FALSE
                ) |>
                plotly::layout(
                  xaxis = list(title = "OR ajusté (IC 95%)", type = "log"),
                  yaxis = list(title = "", autorange = "reversed"),
                  margin = list(l = 180)
                )
            })
          }),
          onRejected = promises_sans_risque(function(e) {
            ct_running(FALSE)
            shinyWidgets::sendSweetAlert(session, title = "Erreur",
              text = conditionMessage(e), type = "error")
            logger::log_error("[CASE-TEMOIN] logit : {conditionMessage(e)}")
          })
        )
    }, session, titre = "Régression impossible", contexte = "[CT] logit"))

    # ── McNemar (Tab 5) ────────────────────────────────────────────────────
    shiny::observeEvent(input$btn_mcnemar, sans_erreur(function() {
      d  <- shiny::req(rv$data)
      c1 <- shiny::req(input$col_cas_expo)
      c2 <- shiny::req(input$col_temoin_expo)

      res <- tryCatch(
        calculate_mcnemar(d, c1, c2),
        error = function(e) NULL
      )

      output$mcnemar_result <- shiny::renderUI({
        if (is.null(res)) {
          return(shiny::div(class = "alert alert-danger",
                            "Calcul McNemar impossible avec ces colonnes."))
        }
        shiny::tagList(
          shiny::fluidRow(
            shiny::column(4,
              bs4Dash::bs4Card(
                title = "OR McNemar", status = "primary",
                solidHeader = TRUE, width = 12,
                shiny::h2(round(res$OR_mcnemar, 2),
                          class = "text-center text-primary"),
                shiny::p(paste("Paires discordantes b =", res$b, "c =", res$c),
                         class = "text-muted text-center small")
              )
            ),
            shiny::column(4,
              bs4Dash::bs4Card(
                title = "p-value", status = if (!is.na(res$p_value) && res$p_value < 0.05) "danger" else "secondary",
                solidHeader = TRUE, width = 12,
                shiny::h2(round(res$p_value, 4), class = "text-center"),
                shiny::p("Test de McNemar", class = "text-muted text-center small")
              )
            ),
            shiny::column(4,
              bs4Dash::bs4Card(
                title = "Interpr\u00e9tation",
                status = if (!is.na(res$p_value) && res$p_value < 0.05) "danger" else "success",
                solidHeader = TRUE, width = 12,
                shiny::p(res$interpretation, class = "text-center font-weight-bold")
              )
            )
          )
        )
      })
    }, session, titre = "Test de McNemar impossible", contexte = "[CT] McNemar"))

    # ── [EXPERT] Synchroniser vars_roc ────────────────────────────────────────
    shiny::observeEvent(rv$data, sans_erreur(function() {
      d <- rv$data; if (is.null(d)) return()
      cols_cat <- colonnes_analyse_cas_temoin(d)
      shinyWidgets::updatePickerInput(session, "vars_roc",
        choices = cols_cat, selected = utils::head(cols_cat, 4))
    }, session, titre = "Mise à jour impossible", contexte = "[CT] variables"))

    # ── [EXPERT] ROC du modèle logistique (Tab 6) — async worker ──────────────
    shiny::observeEvent(input$btn_roc, sans_erreur(function() {
      d  <- shiny::req(rv$data)
      vs <- shiny::req(input$vars_roc)
      shiny::validate(shiny::need("statut" %in% names(d), "Colonne 'statut' manquante"))
      if (isTRUE(ct_running())) return()

      ct_running(TRUE)
      future_promise_isole({
        d$.y <- as.integer(d$statut == "cas")
        fm   <- as.formula(paste(".y ~", paste(vs, collapse = " + ")))
        tryCatch({
          m      <- glm(fm, data = d, family = binomial())
          scores <- predict(m, type = "response")
          roc    <- compute_roc_auc(d$.y, scores)
          if (is.null(roc)) list(erreur = "ROC indisponible") else
            list(roc = roc, vars = vs)
        }, error = function(e) list(erreur = conditionMessage(e)))
      }, seed = TRUE) |>
        promises::then(
          onFulfilled = promises_sans_risque(function(res) {
            ct_running(FALSE)
            if (!is.null(res$erreur)) {
              notify_error(res$erreur)
              return()
            }
            roc <- shiny::req(res$roc)

      output$roc_auc_badge <- shiny::renderUI(shiny::div(
        class = paste0("alert alert-",
          if (roc$auc >= .8) "success" else if (roc$auc >= .7) "warning" else "danger"),
        shiny::strong(roc$auc_label), shiny::br(), roc$interpretation
      ))

      output$plot_roc <- plotly::renderPlotly({
        df_roc <- data.frame(fpr = roc$fpr, tpr = roc$tpr)
        plotly::plot_ly(df_roc, x = ~fpr, y = ~tpr,
          type = "scatter", mode = "lines",
          line = list(color = "#e74c3c", width = 2.5), name = roc$auc_label) |>
          plotly::add_lines(x = c(0,1), y = c(0,1),
            line = list(color = "#95a5a6", dash = "dash"),
            showlegend = FALSE, inherit = FALSE) |>
          plotly::layout(
            xaxis = list(title = "Taux de faux positifs (1 \u2212 Sp\u00e9cificit\u00e9)"),
            yaxis = list(title = "Taux de vrais positifs (Sensibilit\u00e9)"),
            annotations = list(list(x=.7, y=.2,
              text = paste0("<b>", roc$auc_label, "</b><br>", roc$interpretation),
              showarrow = FALSE, bgcolor = "rgba(255,255,255,0.85)",
              bordercolor = "#e74c3c"))
          )
      })

      # Fisher exact sur la 1ère variable
      v1 <- vs[1]
      if (v1 %in% names(d)) {
        expo <- as.character(d[[v1]])
        lbl  <- names(sort(table(expo), decreasing = TRUE))[1]
        a <- sum(d$statut=="cas"  & expo==lbl, na.rm=TRUE)
        b <- sum(d$statut!="cas"  & expo==lbl, na.rm=TRUE)
        c <- sum(d$statut=="cas"  & expo!=lbl, na.rm=TRUE)
        d2 <- sum(d$statut!="cas" & expo!=lbl, na.rm=TRUE)
        fe <- fisher_exact(a, b, c, d2)
        output$fisher_result <- shiny::renderUI(shiny::div(
          class = paste0("alert alert-",
            if (!is.na(fe$p_value) && fe$p_value < .05) "danger" else "secondary"),
          shiny::strong("Variable : "), v1, shiny::br(),
          shiny::strong("OR Fisher = "), round(fe$or, 3), " | ",
          shiny::strong("IC 95% : "), round(fe$lower,3), " \u2013 ", round(fe$upper,3), " | ",
          shiny::strong("p = "), round(fe$p_value, 5)
        ))
      }
          }),
          onRejected = promises_sans_risque(function(e) {
            ct_running(FALSE)
            notify_error(conditionMessage(e))
            logger::log_error("[CASE-TEMOIN] roc : {conditionMessage(e)}")
          })
        )
    }, session, titre = "ROC impossible", contexte = "[CT] ROC"))

    # ── [EXPERT] E-value (Tab 7) ──────────────────────────────────────────────
    shiny::observeEvent(input$btn_evalue, sans_erreur(function() {
      or_val <- shiny::req(input$or_evalue)
      lo_val <- input$or_lower_evalue
      ev <- calculate_evalue(or_val, lo_val)

      output$evalue_result <- shiny::renderUI(shiny::tagList(
        shiny::fluidRow(
          shiny::column(4, bs4Dash::bs4Card(
            title = "E-value (estimation)", status = "warning",
            solidHeader = TRUE, width = 12,
            shiny::h2(round(ev$evalue, 2), class = "text-center text-warning"),
            shiny::p("RR confondant minimal", class = "text-center text-muted small")
          )),
          shiny::column(4, bs4Dash::bs4Card(
            title = "E-value (borne IC inf.)", status = "info",
            solidHeader = TRUE, width = 12,
            shiny::h2(if (!is.na(ev$evalue_lower)) round(ev$evalue_lower,2) else "\u2014",
                      class = "text-center text-info"),
            shiny::p("Plus conservateur", class = "text-center text-muted small")
          )),
          shiny::column(4, bs4Dash::bs4Card(
            title = "OR observ\u00e9", status = "danger",
            solidHeader = TRUE, width = 12,
            shiny::h2(round(or_val, 2), class = "text-center text-danger"),
            shiny::p("Entr\u00e9 manuellement", class = "text-center text-muted small")
          ))
        ),
        shiny::div(class = "alert alert-secondary mt-2",
          shiny::icon("comment-dots"), " ", ev$interpretation)
      ))

      ev_vals <- seq(1, max(or_val * 2, 4), length.out = 150)
      ev_line <- ev_vals + sqrt(ev_vals * (ev_vals - 1))
      output$plot_evalue <- plotly::renderPlotly({
        plotly::plot_ly() |>
          plotly::add_lines(x = ev_vals, y = ev_line,
            line = list(color = "#e74c3c", width = 2), name = "E-value courbe") |>
          plotly::add_markers(x = or_val, y = ev$evalue,
            marker = list(size = 14, color = "#e74c3c", symbol = "star"),
            name = paste0("OR = ", round(or_val,2), " \u2192 E-value = ", round(ev$evalue,2))) |>
          plotly::layout(
            xaxis = list(title = "OR observ\u00e9"),
            yaxis = list(title = "E-value minimale requise"),
            shapes = list(list(type="line", x0=0, x1=max(ev_vals),
              y0=ev$evalue, y1=ev$evalue,
              line=list(dash="dot", color="#f39c12", width=1.5)))
          )
      })
    }, session, titre = "Calcul E-value impossible", contexte = "[CT] E-value"))

    # ── [EXPERT] PAR & NNT (Tab 8) ────────────────────────────────────────────
    shiny::observeEvent(input$btn_par, sans_erreur(function() {
      or_in <- shiny::req(input$par_or)
      p_exp <- shiny::req(input$par_p_expo) / 100
      p_ctl <- shiny::req(input$nnt_p_ctrl) / 100
      p_trt <- shiny::req(input$nnt_p_trt)  / 100

      par <- calculate_par(or_in, p_exp)
      nnt <- calculate_nnt(p_ctl, p_trt)

      output$par_result <- shiny::renderUI(shiny::tagList(
        shiny::fluidRow(
          shiny::column(4, bs4Dash::bs4Card(
            title = "PAR (%)",
            status = if (par$par_pct > 30) "danger" else "warning",
            solidHeader = TRUE, width = 12,
            shiny::h2(paste0(par$par_pct, "%"), class = "text-center"),
            shiny::p("Risque Attribuable Population",
                     class = "text-center text-muted small")
          )),
          shiny::column(4, bs4Dash::bs4Card(
            title = nnt$type,
            status = if (nnt$type == "NNT (b\u00e9n\u00e9fice)") "success" else "danger",
            solidHeader = TRUE, width = 12,
            shiny::h2(nnt$nnt, class = "text-center"),
            shiny::p(paste0("DAR = ", round(nnt$ard * 100, 1), "%"),
                     class = "text-center text-muted small")
          )),
          shiny::column(4, bs4Dash::bs4Card(
            title = "Interpr\u00e9tation",
            status = "info", solidHeader = TRUE, width = 12,
            shiny::p(par$interpretation, class = "small")
          ))
        )
      ))
    }, session, titre = "Calcul PAR/NNT impossible", contexte = "[CT] PAR-NNT"))

    # ── Données brutes (Tab 9) ─────────────────────────────────────────────

    output$table_data <- DT::renderDT({
      d <- shiny::req(rv$data)
      DT::datatable(d, rownames = FALSE,
                    options = list(pageLength = 15, scrollX = TRUE)) |>
        DT::formatStyle("statut",
          backgroundColor = DT::styleEqual(
            c("cas", "temoin"), c("#f8d7da", "#d4edda")))
    })

    output$dl_data <- shiny::downloadHandler(
      filename = function() paste0("cas_temoin_", Sys.Date(), ".csv"),
      content  = function(file) {
        d <- rv$data
        if (!is.null(d)) utils::write.csv(d, file, row.names = FALSE)
      }
    )
  })
}
