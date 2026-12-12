# mod_tes.R
# Module TES — Études d'Efficacité Thérapeutique (Protocole OMS)

if (getRversion() >= "2.15.1") {
  utils::globalVariables(
    c("bras_traitement", "age_mois", "sexe", "classification",
      "jour_classification", "motif", "date_inclusion", "statut",
      "n_acpr_bras", "n_total_bras")
  )
}

# Pour le linter (alternative aux globalVariables si non détecté)
bras_traitement <- age_mois <- sexe <- classification <- NULL
jour_classification <- motif <- date_inclusion <- statut <- NULL
n_acpr_bras <- n_total_bras <- NULL

# =============================================================================
# CONSTANTES
# =============================================================================

.tes_jours <- c(0L, 1L, 2L, 3L, 7L, 14L, 21L, 28L, 42L)

.tes_classifications <- c(
  "ACPR", "ETF", "LCF", "LPF", "Retrait", "LTFU", "Indéterminé"
)

# Couleurs des issues, identiques dans tous les graphiques du module
.tes_couleurs <- c(
  ACPR = "#059669", ETF = "#dc2626", LCF = "#ea580c", LPF = "#d97706",
  Retrait = "#64748b", LTFU = "#94a3b8", "Indéterminé" = "#a21caf",
  "Non classé" = "#cbd5e1"
)

# =============================================================================
# UI
# =============================================================================

#' UI du module TES
#' @param id Namespace Shiny
#' @export
mod_tes_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    # ── Callout pédagogique ──────────────────────────────────────────────────
    shiny::div(
      class = "callout callout-info",
      shiny::h5(shiny::icon("graduation-cap"), " Protocole OMS — TES"),
      shiny::p(
        "Les ",
        shiny::strong("Études d'Efficacité Thérapeutique (TES)"),
        " suivent le protocole WHO/HTM/GMP/2009.3. Les patients avec un ",
        "TDR positif à J0 sont inclus et traités. Le suivi à J1-J28 ",
        "détermine si le traitement est efficace (ACPR) ou échoue (ETF...)."
      ),
      shiny::p(
        shiny::strong("Seuils OMS :"),
        " ≥\u200995% = 1re ligne acceptable | ",
        "<\u200990% = révision de politique requise | ",
        "<\u200985% = changement nécessaire."
      )
    ),

    # ── Filtres globaux TES ──────────────────────────────────────────────────
    shiny::fluidRow(
      shiny::column(12,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("filter"), " Filtres de cohorte"),
          status = "primary", solidHeader = FALSE, width = 12,
          collapsible = TRUE, collapsed = TRUE,
          shiny::fluidRow(
            shiny::column(3,
              shiny::dateRangeInput(
                ns("dates_inclusion"), "Fenêtre d'inclusion",
                start = Sys.Date() - 365, end = Sys.Date(),
                language = "fr", separator = "→"
              )
            ),
            shiny::column(3,
              shinyWidgets::pickerInput(
                ns("filtre_bras"), "Bras de traitement",
                choices = NULL,
                multiple = TRUE,
                options = list(`actions-box` = TRUE,
                               `select-all-text` = "Tous",
                               `deselect-all-text` = "Aucun")
              )
            ),
            shiny::column(3,
              shinyWidgets::pickerInput(
                ns("filtre_classification"), "Classification",
                choices = .tes_classifications,
                selected = .tes_classifications, multiple = TRUE,
                options = list(`actions-box` = TRUE)
              )
            ),
            shiny::column(3,
              shiny::numericInput(
                ns("jour_final"), "Endpoint (jours)",
                value = 28L, min = 14L, max = 42L, step = 7L
              )
            )
          )
        )
      )
    ),

    # ── KPIs cohorte ─────────────────────────────────────────────────────────
    shiny::fluidRow(
      shiny::uiOutput(ns("kpi_inclus")),
      shiny::uiOutput(ns("kpi_actifs")),
      shiny::uiOutput(ns("kpi_acpr")),
      shiny::uiOutput(ns("kpi_echecs")),
      shiny::uiOutput(ns("kpi_efficacite")),
      shiny::uiOutput(ns("kpi_j3_pos"))
    ),

    # ── Onglets principaux ───────────────────────────────────────────────────
    bs4Dash::bs4TabCard(
      id = ns("tes_tabs"), width = 12,
      status = "danger", solidHeader = TRUE,
      side = "left",

      # Onglet 1 — Enregistrement
      shiny::tabPanel(
        shiny::tagList(shiny::icon("user-plus"), " Enregistrement"),
        shiny::fluidRow(
          shiny::column(4,
            bs4Dash::bs4Card(
              title = "Nouveau patient",
              status = "success", solidHeader = TRUE, width = 12,
              shiny::dateInput(ns("pat_date"), "Date d'inclusion",
                               value = Sys.Date(), language = "fr"),
              shiny::textInput(ns("pat_site"), "Site / Centre de santé"),
              shiny::selectInput(ns("pat_bras"), "Bras de traitement",
                                 choices = .tes_bras),
              shiny::textInput(ns("pat_protocole"), "Nom du protocole",
                               value = "TES 2026"),
              shiny::hr(),
              shiny::fluidRow(
                shiny::column(4,
                  shiny::numericInput(ns("pat_age"), "Âge (mois)",
                                      value = 24, min = 0, max = 600)
                ),
                shiny::column(4,
                  shiny::selectInput(ns("pat_sexe"), "Sexe",
                                     choices = c("M", "F"))
                ),
                shiny::column(4,
                  shiny::numericInput(ns("pat_poids"), "Poids (kg)",
                                      value = 12.0, min = 3, max = 120,
                                      step = 0.5)
                )
              ),
              shiny::fluidRow(
                shiny::column(4,
                  shiny::numericInput(ns("pat_temp"), "T° J0 (°C)",
                                      value = 38.5, min = 35, max = 42,
                                      step = 0.1)
                ),
                shiny::column(4,
                  shiny::numericInput(ns("pat_para"), "Parasitémie J0 (p/µL)",
                                      value = 5000, min = 0, max = 500000)
                ),
                shiny::column(4,
                  shiny::numericInput(ns("pat_hb"), "Hb J0 (g/dL)",
                                      value = 9.0, min = 3, max = 18,
                                      step = 0.1)
                )
              ),
              shiny::hr(),
              shiny::actionButton(
                ns("btn_enregistrer"), "Enregistrer",
                icon = shiny::icon("save"),
                class = "btn-success btn-block"
              ),
              shiny::uiOutput(ns("msg_enregistrement"))
            )
          ),
          shiny::column(8,
            bs4Dash::bs4Card(
              title = shiny::tagList(shiny::icon("list"), " Cohorte"),
              status = "primary", solidHeader = TRUE, width = 12,
              DT::DTOutput(ns("table_patients"))
            )
          )
        )
      ),

      # Onglet Suivi
      shiny::tabPanel(
        shiny::tagList(shiny::icon("clipboard-check"), " Suivi J0-J28"),
        shiny::fluidRow(
          shiny::column(4,
            bs4Dash::bs4Card(
              title = "Saisie de visite",
              status = "warning", solidHeader = TRUE, width = 12,
              shiny::selectInput(ns("vis_patient"), "Patient", choices = NULL),
              shiny::selectInput(
                ns("vis_jour"), "Jour d'étude",
                choices = setNames(.tes_jours, paste0("J", .tes_jours))
              ),
              shiny::dateInput(ns("vis_date"), "Date visite",
                               value = Sys.Date()),
              shiny::hr(),
              shiny::fluidRow(
                shiny::column(
                  6,
                  shiny::numericInput(
                    ns("vis_temp"), "Température (°C)",
                    value = 37.0, min = 35, max = 42, step = 0.1
                  )
                ),
                shiny::column(
                  6,
                  shiny::numericInput(
                    ns("vis_para"), "Parasitémie (p/µL)",
                    value = 0, min = 0, max = 500000
                  )
                )
              ),
              shiny::fluidRow(
                shiny::column(
                  4,
                  shinyWidgets::materialSwitch(
                    ns("vis_tdr"), "TDR+",
                    value = FALSE, status = "danger"
                  )
                ),
                shiny::column(
                  4,
                  shinyWidgets::materialSwitch(
                    ns("vis_fievre"), "Fièvre",
                    value = FALSE, status = "warning"
                  )
                ),
                shiny::column(
                  4,
                  shinyWidgets::materialSwitch(
                    ns("vis_danger"), "Danger",
                    value = FALSE, status = "danger"
                  )
                )
              ),
              shiny::textAreaInput(ns("vis_obs"), "Observations", rows = 2),
              shiny::hr(),
              shiny::actionButton(
                ns("btn_visite"), "Enregistrer",
                icon = shiny::icon("save"), class = "btn-warning btn-block"
              ),
              shiny::uiOutput(ns("msg_visite")),
              shiny::uiOutput(ns("alerte_etf"))
            )
          ),
          shiny::column(8,
            bs4Dash::bs4Card(
              title = "Calendrier & Retards",
              status = "info", solidHeader = TRUE, width = 12,
              DT::DTOutput(ns("table_visites")),
              shiny::hr(),
              DT::DTOutput(ns("table_retards"))
            )
          )
        )
      ),

      # Onglet Classification
      shiny::tabPanel(
        shiny::tagList(shiny::icon("clipboard-list"), " Classification OMS"),
        shiny::fluidRow(
          shiny::column(12,
            bs4Dash::bs4Card(
              title = "Résultats de classification",
              status = "danger", solidHeader = TRUE, width = 12,
              shiny::actionButton(
                ns("btn_simuler"), "Simuler cohorte démo (3 bras × 120)",
                icon = shiny::icon("flask-vial"), class = "btn-info mb-3"
              ),
              shiny::actionButton(
                ns("btn_classifier"), "Reclassifier cohorte",
                icon = shiny::icon("gears"), class = "btn-danger mb-3"
              ),
              DT::DTOutput(ns("table_outcomes"))
            )
          )
        ),
        shiny::fluidRow(
          shiny::column(6,
            bs4Dash::bs4Card(
              title = "Répartition des outcomes",
              plotly::plotlyOutput(ns("plot_outcomes_pie"), height = "350px")
            )
          ),
          shiny::column(6,
            bs4Dash::bs4Card(
              title = "Chronologie des sorties",
              plotly::plotlyOutput(ns("plot_exits_timeline"), height = "350px")
            )
          )
        )
      ),

      # Onglet Analyse OMS — ITT / per-protocole / Fisher / Wilson
      shiny::tabPanel(
        shiny::tagList(shiny::icon("balance-scale"), " Analyse OMS"),
        shiny::fluidRow(
          shiny::column(12,
            bs4Dash::bs4Card(
              title = shiny::tagList(shiny::icon("table"),
                " ACPR par bras — intention de traiter (ITT) vs per-protocole"),
              status = "danger", solidHeader = TRUE, width = 12,
              shiny::p(class = "text-muted small",
                "ITT : tous les patients randomisés. Per-protocole : uniquement ",
                "les patients évaluables (classification renseignée). Seuil OMS : ",
                "efficacité >= 90 % pour un traitement de 1re ligne."),
              DT::DTOutput(ns("table_oms"))
            )
          )
        ),
        shiny::fluidRow(
          shiny::column(12,
            bs4Dash::bs4Card(
              title = shiny::tagList(shiny::icon("flask"),
                " Comparaison statistique entre bras (Fisher exact, p-values)"),
              status = "warning", solidHeader = TRUE, width = 12,
              shiny::uiOutput(ns("fisher_resultats"))
            )
          )
        )
      ),

      # ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
      # Onglet Protocole & Design — puissance, non-infériorité, CONSORT,
      # randomisation, registre (rang mondial OMS)
      # ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
      shiny::tabPanel(
        shiny::tagList(shiny::icon("clipboard-check"), " Protocole & Design"),

        # ── Puissance & taille d'échantillon ──────────────────────────────
        shiny::fluidRow(
          shiny::column(6,
            bs4Dash::bs4Card(
              title = shiny::tagList(shiny::icon("calculator"),
                " Taille d'échantillon TES (précision sur l'ACPR)"),
              status = "info", solidHeader = TRUE, width = 12,
              shiny::fluidRow(
                shiny::column(6,
                  shiny::numericInput(ns("pwr_acpr"), "ACPR attendu (%)",
                                      93, min = 50, max = 100),
                  shiny::numericInput(ns("pwr_precision"),
                    "Précision (± %)", 5, min = 1, max = 15)
                ),
                shiny::column(6,
                  shiny::numericInput(ns("pwr_lfu"), "Perdus de vue (%)",
                                      10, min = 0, max = 40),
                  shiny::numericInput(ns("pwr_nbras"), "Nb de bras",
                                      3, min = 1, max = 10, step = 1),
                  shiny::actionButton(ns("btn_pwr_tes"), "Calculer",
                    class = "btn-info btn-block mt-3")
                )
              ),
              shiny::uiOutput(ns("pwr_tes_resultat"))
            )
          ),
          shiny::column(6,
            bs4Dash::bs4Card(
              title = shiny::tagList(shiny::icon("random"),
                " Randomisation centralisée par blocs"),
              status = "success", solidHeader = TRUE, width = 12,
              shiny::numericInput(ns("rnd_n"), "Nb patients à randomiser",
                                  120, min = 6, max = 2000),
              shiny::textInput(ns("rnd_bras"), "Bras (séparés par des virgules)",
                               value = "Bras A, Bras B"),
              shinyWidgets::materialSwitch(ns("rnd_seed_fixed"),
                "Graine fixe (reproductibilité)", value = TRUE,
                status = "success"),
              shiny::actionButton(ns("btn_rnd"), "Randomiser",
                class = "btn-success btn-block"),
              DT::DTOutput(ns("table_rnd"))
            )
          )
        ),

        # ── Non-infériorité OMS ───────────────────────────────────────────
        shiny::fluidRow(
          shiny::column(12,
            bs4Dash::bs4Card(
              title = shiny::tagList(shiny::icon("balance-scale"),
                " Analyse de NON-INFÉRIORITÉ (marge OMS)"),
              status = "danger", solidHeader = TRUE, width = 12,
              shiny::p(class = "text-muted small",
                "Le bras expérimental est non-inférieur si la borne inférieure ",
                "de l'IC 95 % de (ACPR_exp - ACPR_comp) est > -marge. ",
                "Marge standard OMS : -10 % (zones sensibles : -5 %)."),
              shiny::fluidRow(
                shiny::column(3, shiny::numericInput(ns("ni_comp"),
                  "ACPR comparateur (n)", 100, min = 10, max = 5000)),
                shiny::column(3, shiny::numericInput(ns("ni_comp_x"),
                  "ACPR comparateur (succès)", 90, min = 0, max = 5000)),
                shiny::column(3, shiny::numericInput(ns("ni_exp"),
                  "ACPR expérimental (n)", 100, min = 10, max = 5000)),
                shiny::column(3, shiny::numericInput(ns("ni_exp_x"),
                  "ACPR expérimental (succès)", 88, min = 0, max = 5000))
              ),
              shiny::fluidRow(
                shiny::column(6, shinyWidgets::pickerInput(ns("ni_marge"),
                  "Marge de non-infériorité",
                  choices = c("-10 % (OMS standard)" = "0.10",
                              "-5 % (zone de résistance)" = "0.05"),
                  selected = "0.10")),
                shiny::column(6, shiny::actionButton(ns("btn_ni"),
                  "Analyser la non-infériorité", class = "btn-danger btn-block mt-3"))
              ),
              shiny::uiOutput(ns("ni_resultat"))
            )
          )
        ),

        # ── CONSORT ───────────────────────────────────────────────────────
        shiny::fluidRow(
          shiny::column(12,
            bs4Dash::bs4Card(
              title = shiny::tagList(shiny::icon("project-diagram"),
                " Diagramme de flux CONSORT (données réelles)"),
              status = "primary", solidHeader = TRUE, width = 12,
              shiny::uiOutput(ns("consort_diagram"))
            )
          )
        ),

        # ── Registre du protocole ─────────────────────────────────────────
        shiny::fluidRow(
          shiny::column(12,
            bs4Dash::bs4Card(
              title = shiny::tagList(shiny::icon("archive"),
                " Registre du protocole (métadonnées)"),
              status = "secondary", solidHeader = FALSE, width = 12,
              shiny::fluidRow(
                shiny::column(3, shiny::textInput(ns("reg_num"),
                  "N° protocole", "WHO/HTM/GMP/2009.3")),
                shiny::column(3, shiny::textInput(ns("reg_sponsor"),
                  "Promoteur", "OMS / Programme national")),
                shiny::column(3, shiny::textInput(ns("reg_zone"),
                  "Zone de résistance", "Zone 1 — sensible")),
                shiny::column(3, shiny::textInput(ns("reg_version"),
                  "Version protocole", "v1.0"))
              )
            )
          )
        )
      )
    )
  )
}

# =============================================================================
# SERVER
# =============================================================================

#' Serveur du module TES
#' @param id Namespace
#' @param df Reactive — tibble de cas
#' @param con Connexion DBI
#' @export
mod_tes_server <- function(id, df, con) {
  shiny::moduleServer(id, function(input, output, session) {
    # Suppréssion des alertes linter pour les variables globales
    bras_traitement <- age_mois <- sexe <- classification <- NULL
    jour_classification <- motif <- date_inclusion <- statut <- NULL
    n_acpr_bras <- n_total_bras <- NULL
    jour <- n <- patient_id <- jour_etude <- present <- NULL
    parasitemie <- tdr_positif <- fievre <- signes_danger <- NULL

    trigger_refresh <- shiny::reactiveVal(0L)

    patients <- shiny::reactive({
      trigger_refresh()
      # Input fantôme : dates_inclusion ne parvient pas toujours → repli
      # sur 10 ans de données (le picker UI reste fonctionnel si délivré).
      d_rng <- input$dates_inclusion
      if (is.null(d_rng) || length(d_rng) != 2) {
        d_rng <- c(Sys.Date() - 3650, Sys.Date())
      }
      bras_sel <- input$filtre_bras
      if (!is.null(bras_sel)) bras_sel <- bras_sel[nzchar(bras_sel)]
      p <- requeter_patients_tes(con, d_rng[1], d_rng[2], bras_sel)
      # Porte d'import de session : rien n'est visible avant une importation
      if (nrow(df()) == 0) return(p[0, , drop = FALSE])
      if (nrow(p) == 0L) return(p)

      # Filtre de classification : appliqué dès ici, pour que les KPI, les
      # tableaux et les analyses portent tous sur la même cohorte. Les
      # patients non classés ne passent que lorsque toutes les
      # classifications sont sélectionnées (réglage initial du filtre).
      cls_sel <- input$filtre_classification
      if (length(cls_sel) > 0L && !all(.tes_classifications %in% cls_sel)) {
        cls <- p$classification
        cls[is.na(cls) | !nzchar(cls)] <- "Non classé"
        p <- p[cls %in% cls_sel, , drop = FALSE]
      }
      p
    })

    # Bras proposés = ceux présents dans les données (aucun traitement codé en dur)
    shiny::observeEvent(patients(), sans_erreur(function() {
      bras <- sort(unique(as.character(patients()$bras_traitement)))
      bras <- bras[!is.na(bras) & nzchar(bras)]
      if (length(bras)) {
        shinyWidgets::updatePickerInput(session, "filtre_bras",
                                        choices = bras, selected = bras)
      }
    }, contexte = "[TES] bras dynamiques"))

    # Visites des patients de la cohorte affichée (une seule requête pour
    # tout l'onglet Suivi et les KPI qui en dépendent)
    visites <- shiny::reactive({
      p <- patients()
      if (nrow(p) == 0L) {
        # Cohorte vide : tibble typé (et non sans colonne), pour que les
        # calculs qui le lisent aient des colonnes vides et non des NULL
        return(tibble::tibble(
          patient_id = character(0), jour_etude = integer(0),
          present = logical(0), parasitemie = numeric(0),
          tdr_positif = logical(0), fievre = logical(0),
          signes_danger = logical(0)
        ))
      }
      requeter_visites_tes(con, p$id)
    })

    # Endpoint retenu dans les filtres (28 ou 42 jours selon protocole)
    jour_final <- shiny::reactive({
      j <- suppressWarnings(as.integer(input$jour_final %||% 28L))
      if (is.na(j)) 28L else j
    })

    outcomes <- shiny::reactive({
      trigger_refresh()
      pats <- patients()
      if (nrow(pats) == 0L) return(tibble::tibble())
      pats |>
        dplyr::select(
          id,
          bras_traitement,
          age_mois,
          sexe,
          classification,
          jour_classification,
          motif
        )
    })

    # ── KPIs de cohorte ──────────────────────────────────────────────────
    output$kpi_inclus <- shiny::renderUI({
      shiny::req(nrow(patients()) > 0)
      kpi_box(nrow(patients()), "Inclus",
                           icon = shiny::icon("user-plus"), color = "primary")
    })

    output$kpi_actifs <- shiny::renderUI({
      shiny::req(nrow(patients()) > 0)
      p <- patients()
      kpi_box(sum(p$statut %in% "actif", na.rm = TRUE), "Actifs",
              icon = shiny::icon("user-check"), color = "info")
    })

    output$kpi_acpr <- shiny::renderUI({
      shiny::req(nrow(patients()) > 0)
      p <- patients()
      n <- sum(p$classification %in% "ACPR", na.rm = TRUE)
      kpi_box(n, "ACPR", icon = shiny::icon("check-circle"),
              color = "success")
    })

    output$kpi_echecs <- shiny::renderUI({
      shiny::req(nrow(patients()) > 0)
      p <- patients()
      kpi_box(sum(p$classification %in% c("ETF", "LCF", "LPF"), na.rm = TRUE),
              "Échecs (ETF + LCF + LPF)",
              icon = shiny::icon("triangle-exclamation"), color = "danger")
    })

    output$kpi_efficacite <- shiny::renderUI({
      shiny::req(nrow(patients()) > 0)
      p <- patients()
      ev <- p[p$classification %in% c("ACPR", "ETF", "LCF", "LPF"), , drop = FALSE]
      eff <- if (nrow(ev) > 0) {
        round(sum(ev$classification == "ACPR") / nrow(ev) * 100, 1)
      } else {
        NA
      }
      kpi_box(
        if (is.na(eff)) "N/A" else paste0(eff, "%"),
        "Efficacité", icon = shiny::icon("shield-halved"),
        color = "olive"
      )
    })

    output$kpi_j3_pos <- shiny::renderUI({
      shiny::req(nrow(patients()) > 0)
      v <- visites()
      j3 <- v[v$jour_etude %in% 3L & v$present %in% TRUE, , drop = FALSE]
      n_pos <- sum((!is.na(j3$parasitemie) & j3$parasitemie > 0) |
                     j3$tdr_positif %in% TRUE, na.rm = TRUE)
      kpi_box(n_pos, "Parasitémie J3 positive",
              icon = shiny::icon("microscope"), color = "warning")
    })

    # ── Onglet Classification OMS : répartition et chronologie des issues ──
    issues_cohorte <- shiny::reactive({
      p <- patients()
      if (nrow(p) == 0L) return(NULL)
      cls <- p$classification
      cls[is.na(cls) | !nzchar(cls)] <- "Non classé"
      tibble::tibble(
        classification = factor(cls, levels = c(.tes_classifications, "Non classé")),
        jour           = suppressWarnings(as.numeric(p$jour_classification))
      )
    })

    output$table_outcomes <- DT::renderDT({
      shiny::req(nrow(patients()) > 0)
      o <- shiny::req(issues_cohorte())
      tab <- o |>
        dplyr::group_by(classification) |>
        dplyr::summarise(
          n = dplyr::n(),
          pct = round(100 * dplyr::n() / nrow(o), 1),
          jour_moyen = if (all(is.na(jour))) NA_real_
                       else round(mean(jour, na.rm = TRUE), 1),
          .groups = "drop"
        ) |>
        dplyr::arrange(classification)
      DT::datatable(
        data.frame(
          Classification = as.character(tab$classification),
          Patients       = tab$n,
          `Part de la cohorte` = paste0(tab$pct, " %"),
          `Jour moyen de sortie` = ifelse(is.na(tab$jour_moyen), "—",
                                          paste0("J", tab$jour_moyen)),
          check.names = FALSE, row.names = NULL
        ),
        rownames = FALSE, options = list(dom = "t", pageLength = 20)
      )
    })

    output$plot_outcomes_pie <- plotly::renderPlotly({
      shiny::req(nrow(patients()) > 0)
      o <- shiny::req(issues_cohorte())
      tab <- dplyr::count(o, classification, name = "n") |> dplyr::filter(n > 0)
      plotly::plot_ly(
        tab, labels = ~classification, values = ~n, type = "pie", hole = 0.4,
        textinfo = "label+percent",
        marker = list(colors = unname(.tes_couleurs[as.character(tab$classification)])),
        hovertemplate = "%{label} : %{value} patient(s)<extra></extra>"
      ) |>
        plotly::layout(
          showlegend = TRUE,
          uniformtext = list(minsize = 11, mode = "hide"),
          margin = list(t = 20, b = 20, l = 20, r = 20)
        )
    })

    output$plot_exits_timeline <- plotly::renderPlotly({
      shiny::req(nrow(patients()) > 0)
      o <- shiny::req(issues_cohorte())
      j <- o[!is.na(o$jour) & o$classification != "Non classé", , drop = FALSE]
      if (nrow(j) == 0L) {
        return(plotly::plot_ly() |> plotly::layout(
          annotations = list(text = "Aucune sortie classée à ce jour",
                             showarrow = FALSE),
          xaxis = list(visible = FALSE), yaxis = list(visible = FALSE)
        ))
      }
      tab <- dplyr::count(j, jour, classification, name = "n")
      p <- plotly::plot_ly()
      for (cl in intersect(names(.tes_couleurs), unique(as.character(tab$classification)))) {
        tc <- tab[as.character(tab$classification) == cl, , drop = FALSE]
        p <- plotly::add_bars(
          p, data = tc, x = ~jour, y = ~n, name = cl,
          marker = list(color = .tes_couleurs[[cl]]),
          hovertemplate = paste0(cl, " — J%{x} : %{y} patient(s)<extra></extra>")
        )
      }
      p |>
        plotly::layout(
          barmode = "stack",
          xaxis = list(title = "Jour d'étude de la sortie", dtick = 1),
          yaxis = list(title = "Patients"),
          legend = list(title = list(text = "Issue")),
          margin = list(t = 20, b = 40, l = 40, r = 20)
        )
    })

    # ── Reclassifier la cohorte (issues OMS depuis les visites) ──────────
    # (sans_erreur : une erreur d'observateur fermerait la session)
    shiny::observeEvent(input$btn_classifier, sans_erreur(function() {
      jf <- jour_final()
      out <- tryCatch(
        classifier_tous_patients(con, NULL, jf),
        error = function(e) {
          logger::log_error("[TES] classifier : {conditionMessage(e)}")
          NULL
        }
      )
      # Message annoncé avant l'invalidation des données : il part au client
      # dès ce cycle, sans attendre le recalcul des tableaux et graphiques.
      n_out <- if (is.null(out)) 0L else nrow(out)
      shinyWidgets::sendSweetAlert(
        session,
        title = if (n_out > 0) "Classification terminée" else "Aucune issue",
        text = paste0(n_out, " patient(s) classifié(s) selon le protocole OMS ",
                      "(endpoint J", jf, ").",
                      if (n_out == 0) paste0(" Vérifiez que des visites existent.") else ""),
        type = if (n_out > 0) "success" else "warning")
      trigger_refresh(trigger_refresh() + 1L)
      invisible(NULL)
    }, session, titre = "Classification impossible", contexte = "[TES] classifier"))

    # ── Simulation d'une cohorte TES démo (protocole OMS 2009.3) ─────────
    # Chaque clic ajoute une cohorte nouvelle (graine annoncée, pour
    # reproduire les données) ; les identifiants portent un numéro de lot,
    # donc plusieurs simulations peuvent cohabiter dans la base. L'état du
    # générateur aléatoire du processus est restauré ensuite.
    shiny::observeEvent(input$btn_simuler, sans_erreur(function() {
      if (is.null(con) || !DBI::dbIsValid(con)) {
        shinyWidgets::sendSweetAlert(
          session, title = "Base indisponible",
          text = "La base de données n'est pas accessible : la cohorte n'a pas été enregistrée.",
          type = "error")
        return()
      }
      etat_alea <- if (exists(".Random.seed", envir = .GlobalEnv)) {
        get(".Random.seed", envir = .GlobalEnv)
      } else NULL
      on.exit(if (!is.null(etat_alea)) assign(".Random.seed", etat_alea, envir = .GlobalEnv),
              add = TRUE)

      # Graine dérivée de l'horloge : le générateur du processus est restauré
      # en sortie, un tirage par sample.int() redonnait la même graine (donc
      # la même cohorte) à chaque clic.
      graine <- as.integer((as.numeric(Sys.time()) * 1000) %% .Machine$integer.max)
      sim <- tryCatch(
        simulate_cohorte_tes(n_taille = 120, seed = graine),
        error = function(e) NULL
      )
      if (is.null(sim)) {
        shinyWidgets::sendSweetAlert(
          session, title = "Simulation impossible",
          text = "La génération de la cohorte a échoué. Réessayez.",
          type = "error")
        return()
      }
      n_pat <- tryCatch(inserer_patient_tes(con, sim$patients),
                        error = function(e) NA_integer_)
      n_vis <- if (!is.na(n_pat)) {
        tryCatch(inserer_visite_tes(con, sim$visites),
                 error = function(e) NA_integer_)
      } else NA_integer_
      if (is.na(n_pat) || is.na(n_vis)) {
        logger::log_error("[TES] simuler : écriture en base impossible")
        shinyWidgets::sendSweetAlert(
          session, title = "Simulation non enregistrée",
          text = paste0("L'écriture en base a échoué",
                        if (!is.na(n_pat)) paste0(" (patients écrits : ", n_pat, ")") else "",
                        ". Vérifiez que la base est accessible, puis réessayez."),
          type = "error")
      } else {
        shinyWidgets::sendSweetAlert(
          session, title = "Cohorte TES simulée",
          text = paste0(n_pat, " patients et ", n_vis,
                        " visites ajoutés à la base (graine ", graine, ").",
                        " Lancez « Reclassifier cohorte » pour calculer les issues OMS."),
          type = "success")
      }
      # Après le message, pour qu'il parte au client avant le recalcul
      # des tableaux et graphiques
      trigger_refresh(trigger_refresh() + 1L)
      invisible(NULL)
    }, session, titre = "Simulation impossible", contexte = "[TES] simuler"))

    # ── Analyse OMS : ACPR par bras, ITT vs per-protocole, Fisher, Wilson ──
    acpr_par_bras <- shiny::reactive({
      p <- patients()
      shiny::req(nrow(p) > 0)
      p <- p |>
        dplyr::mutate(
          evaluable  = !is.na(classification) & classification != "",
          acpr       = classification == "ACPR",
          pp         = evaluable
        )
      bras_list <- sort(unique(p$bras_traitement))
      rows <- lapply(bras_list, function(b) {
        pb   <- p |> dplyr::filter(bras_traitement == b)
        itt_n  <- nrow(pb)
        itt_x  <- sum(pb$acpr, na.rm = TRUE)
        pb_pp  <- pb |> dplyr::filter(pp)
        pp_n   <- nrow(pb_pp)
        pp_x   <- sum(pb_pp$acpr, na.rm = TRUE)
        w_itt  <- ic_wilson(itt_x, itt_n)
        w_pp   <- ic_wilson(pp_x, pp_n)
        tibble::tibble(
          Bras     = b,
          ITT_n    = itt_n,
          ITT_ACPR = itt_x,
          ITT_pct  = if (itt_n > 0) round(itt_x / itt_n * 100, 1) else NA_real_,
          ITT_inf  = round(w_itt["lower"] * 100, 1),
          ITT_sup  = round(w_itt["upper"] * 100, 1),
          PP_n     = pp_n,
          PP_ACPR  = pp_x,
          PP_pct   = if (pp_n > 0) round(pp_x / pp_n * 100, 1) else NA_real_,
          PP_inf   = round(w_pp["lower"] * 100, 1),
          PP_sup   = round(w_pp["upper"] * 100, 1)
        )
      })
      dplyr::bind_rows(rows)
    })

    output$table_oms <- DT::renderDT({
      shiny::req(nrow(patients()) > 0)
      t <- tryCatch(acpr_par_bras(), error = function(e) tibble::tibble())
      if (nrow(t) == 0) {
        return(DT::datatable(
          data.frame(Message = "Aucun patient TES dans la base pour la période."),
          rownames = FALSE))
      }
      DT::datatable(t, rownames = FALSE,
                    options = list(pageLength = 10)) |>
        DT::formatStyle(
          "ITT_pct", "PP_pct",
          backgroundColor = DT::styleInterval(
            c(90), c("#f8d7da", "#d4edda")))
    })

    output$fisher_resultats <- shiny::renderUI({
      p <- patients()
      if (nrow(p) < 5) {
        return(shiny::div(class = "alert alert-warning",
          " Moins de 5 patients — comparaison non pertinente."))
      }
      p2 <- p |>
        dplyr::filter(!is.na(classification), classification != "") |>
        dplyr::mutate(succes = classification == "ACPR")
      bras_list <- sort(unique(p2$bras_traitement))
      if (length(bras_list) < 2) {
        return(shiny::div(class = "alert alert-warning",
          " Un seul bras — comparaison entre bras impossible."))
      }
      lignes <- list()
      for (i in seq_along(bras_list)) {
        for (j in seq_along(bras_list)) {
          if (j <= i) next
          b1 <- bras_list[i]
          b2 <- bras_list[j]
          p12 <- p2 |> dplyr::filter(bras_traitement %in% c(b1, b2))
          tab <- table(p12$bras_traitement, p12$succes)
          if (nrow(tab) < 2 || ncol(tab) < 2) next
          ft <- stats::fisher.test(tab)
          lignes[[length(lignes) + 1]] <- shiny::tags$li(
            shiny::strong(paste0(b1, " vs ", b2, " : ")),
            paste0("p = ", if (ft$p.value < 0.001) "< 0.001"
                   else round(ft$p.value, 3),
                   " — ",
                   if (ft$p.value < 0.05) "DIFFÉRENCE SIGNIFICATIVE"
                   else "pas de différence significative"))
        }
      }
      if (length(lignes) == 0) {
        return(shiny::div(class = "alert alert-info",
          " Données insuffisantes pour la comparaison."))
      }
      shiny::tagList(
        shiny::tags$ul(lignes),
        shiny::div(class = "text-muted small",
          shiny::icon("info-circle"),
          " Test exact de Fisher sur l'ACPR — significatif si p < 0.05."))
    })

    # ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
    # PROTOCOLE & DESIGN (rang mondial)
    # ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

    # Puissance & taille d'échantillon
    output$pwr_tes_resultat <- shiny::renderUI({
      if (input$btn_pwr_tes == 0) {
        return(shiny::div(class = "alert alert-info",
          shiny::icon("calculator"), " Cliquez « Calculer »."))
      }
      p_att <- (input$pwr_acpr %||% 93) / 100
      prec <- (input$pwr_precision %||% 5) / 100
      lfu <- (input$pwr_lfu %||% 10) / 100
      res <- pwr_tes_precision(p_att, prec, lfu,
                                n_bras = input$pwr_nbras %||% 3)
      shiny::div(class = "alert alert-success",
        shiny::h4(shiny::strong(paste0(res$n_par_bras_random, " patients par bras"))),
        shiny::p(paste0("Analyse complète : ", res$n_par_bras_analyse,
                        " patients par bras (sans perdus de vue).")),
        shiny::p(paste0("Total ", res$n_bras, " bras : ", res$n_total, " patients à randomiser.")),
        shiny::tags$small(paste0("Formule OMS : n = z²·P(1-P)/d², gonflé par ",
                            round(lfu * 100), "% de perdus de vue.")))
    })

    # Randomisation centralisée
    output$table_rnd <- DT::renderDT({
      if (input$btn_rnd == 0) {
        return(DT::datatable(data.frame(Message = "Cliquez « Randomiser »."),
                             rownames = FALSE))
      }
      seed <- if (isTRUE(input$rnd_seed_fixed)) 42 else NULL
      n <- input$rnd_n %||% 120
      bras_rnd <- trimws(unlist(strsplit(input$rnd_bras %||% "", ",")))
      bras_rnd <- bras_rnd[nzchar(bras_rnd)]
      if (length(bras_rnd) < 1) bras_rnd <- c("Bras A", "Bras B")
      ass <- randomiser_blocs(n, bras_rnd, seed = seed)
      DT::datatable(
        tibble::tibble(Patient = paste0("TES_", seq_len(n)),
                       Bras = ass) |>
          dplyr::group_by(Bras) |>
          dplyr::summarise(N = dplyr::n(), .groups = "drop"),
        rownames = FALSE, options = list(pageLength = 5))
    })

    # Non-infériorité
    output$ni_resultat <- shiny::renderUI({
      if (input$btn_ni == 0) {
        return(shiny::div(class = "alert alert-info",
          shiny::icon("balance-scale"),
          " Renseignez les ACPR et cliquez « Analyser »."))
      }
      res <- non_inferiorite_tes(
        input$ni_comp_x %||% 90, input$ni_comp %||% 100,
        input$ni_exp_x %||% 88, input$ni_exp %||% 100,
        as.numeric(input$ni_marge %||% "0.10"))
      couleur <- if (res$non_inferieur) "success" else "danger"
      verdict <- if (res$non_inferieur)
        "✓ NON-INFÉRIEUR — le bras expérimental est accepté (OMS)"
        else "✗ INFÉRIEUR — non-infériorité NON démontrée"
      shiny::div(class = paste0("alert alert-", couleur),
        shiny::h4(verdict),
        shiny::p(paste0("ACPR comparateur : ",
          round(res$p_comp * 100, 1), "% — expérimental : ",
          round(res$p_exp * 100, 1), "%")),
        shiny::p(paste0("Différence : ", round(res$diff * 100, 1), "% ",
          "[", round(res$ic_inf * 100, 1), "% – ",
          round(res$ic_sup * 100, 1), "%]")),
        shiny::p(paste0("Borne inférieure : ", round(res$ic_inf * 100, 1),
          "% vs marge -", round(as.numeric(input$ni_marge %||% "0.10") * 100),
          "% — p unilatéral = ",
          if (res$p_one_sided < 0.001) "< 0.001"
          else round(res$p_one_sided, 4))))
    })

    # CONSORT (données réelles)
    output$consort_diagram <- shiny::renderUI({
      shiny::req(nrow(patients()) > 0)
      p <- patients()
      n_rand <- nrow(p)
      if (n_rand == 0) {
        return(shiny::div(class = "alert alert-warning",
          " Aucun patient TES — simulez une cohorte pour générer le CONSORT."))
      }
      bras_list <- sort(unique(p$bras_traitement))
      evaluable <- p |> dplyr::filter(!is.na(classification),
                                       classification != "")
      ltfu <- p |> dplyr::filter(is.na(classification) | classification == "")
      blocs <- shiny::tagList(
        shiny::div(class = "text-center mb-3",
          shiny::div(class = "alert alert-primary d-inline-block",
            shiny::strong(paste0("Randomisés : ", n_rand)),
            shiny::br(), shiny::tags$small("Protocole OMS 2009.3"))
        ),
        shiny::fluidRow(
          lapply(bras_list, function(b) {
            pb <- p |> dplyr::filter(bras_traitement == b)
            pe <- pb |> dplyr::filter(!is.na(classification), classification != "")
            pl <- pb |> dplyr::filter(is.na(classification) | classification == "")
            shiny::column(4,
              shiny::div(class = "alert alert-info text-center",
                shiny::strong(paste0("Bras ", b, " : ", nrow(pb), " randomisés"))),
              shiny::div(class = "alert alert-success text-center",
                shiny::strong(paste0("Analysés : ", nrow(pe)))),
              if (nrow(pl) > 0)
                shiny::div(class = "alert alert-warning text-center",
                  shiny::strong(paste0("Perdus de vue : ", nrow(pl))))
              else NULL)
          })
        ),
        shiny::div(class = "text-center",
          shiny::tags$small(class = "text-muted",
            paste0("Analysés total : ", nrow(evaluable), "/",
                   n_rand, " (",
                   if (n_rand > 0) round(nrow(evaluable) / n_rand * 100, 1) else 0,
                   "%) — période courante")))
      )
      blocs
    })

    # ── Suivi J0-J28 : saisie des visites, calendrier, retards, alerte ETF ──
    # Messages de saisie vides tant que rien n'a été saisi (une sortie jamais
    # définie resterait indéfiniment « en calcul »)
    output$msg_enregistrement <- shiny::renderUI(NULL)
    output$msg_visite <- shiny::renderUI(NULL)

    # Patients de la cohorte affichée. La sélection en cours est conservée
    # quand la cohorte est rafraîchie (saisie de plusieurs visites d'un même
    # patient). Sous sans_erreur : une erreur d'observateur fermerait la
    # session.
    shiny::observeEvent(patients(), sans_erreur(function() {
      p <- patients()
      # Au premier calcul la sélection n'existe pas encore (NULL) : `%in%`
      # donnerait logical(0), que `if` refuse.
      courant <- shiny::isolate(input$vis_patient)
      garder  <- length(courant) == 1L && !is.na(courant) && courant %in% p$id
      if (nrow(p) == 0L) {
        shiny::updateSelectInput(session, "vis_patient", choices = character(0))
        return(invisible(NULL))
      }
      libelles <- paste0(p$id, " — ", p$bras_traitement, " — inclus le ",
                         format(p$date_inclusion, "%d/%m/%Y"))
      shiny::updateSelectInput(
        session, "vis_patient",
        choices  = stats::setNames(p$id, libelles),
        selected = if (garder) courant
      )
      invisible(NULL)
    }, session, titre = "Cohorte indisponible", contexte = "[TES] cohorte"))

    suivi <- shiny::reactive({
      calendrier_suivi_tes(patients(), visites(), jour_final = jour_final())
    })

    output$table_visites <- DT::renderDT({
      shiny::req(nrow(patients()) > 0)
      cal <- suivi()$calendrier
      if (is.null(cal)) {
        return(DT::datatable(data.frame(Message = "Aucun patient dans la cohorte."),
                             rownames = FALSE, options = list(dom = "t")))
      }
      DT::datatable(cal, rownames = FALSE,
                    options = list(pageLength = 10, scrollX = TRUE)) |>
        DT::formatStyle(
          names(cal)[-(1:3)],
          color = DT::styleEqual(c("retard", "—"), c("#b91c1c", "#94a3b8")),
          fontWeight = DT::styleEqual("retard", "600"),
          textAlign = "center"
        )
    })

    output$table_retards <- DT::renderDT({
      shiny::req(nrow(patients()) > 0)
      r <- suivi()$retards
      if (is.null(r)) {
        return(DT::datatable(
          data.frame(Message = "Aucune visite en retard dans la cohorte."),
          rownames = FALSE, options = list(dom = "t")))
      }
      DT::datatable(r, rownames = FALSE,
                    options = list(pageLength = 5, scrollX = TRUE)) |>
        DT::formatStyle("Retards", fontWeight = "600")
    })

    # Vigilance des échecs précoces : les critères ETF du protocole sont lus
    # directement dans les visites (J1-J3), indépendamment de la dernière
    # classification enregistrée — un critère rempli mais non encore classé
    # est signalé comme tel.
    output$alerte_etf <- shiny::renderUI({
      p <- patients()
      v <- visites()
      if (nrow(p) == 0L) return(NULL)
      precoces <- v[v$jour_etude %in% c(1L, 2L, 3L) & v$present %in% TRUE, ,
                    drop = FALSE]
      danger <- !is.na(precoces$parasitemie) & precoces$parasitemie > 0 &
        precoces$signes_danger %in% TRUE
      tdr3   <- precoces$jour_etude %in% 3L & precoces$tdr_positif %in% TRUE &
        precoces$fievre %in% TRUE
      signales   <- unique(precoces$patient_id[danger | tdr3])
      a_verifier <- setdiff(signales, p$id[p$classification %in% "ETF"])
      n_etf      <- sum(p$classification %in% "ETF", na.rm = TRUE)
      if (length(a_verifier) > 0L) {
        return(shiny::div(
          class = "alert alert-danger",
          shiny::icon("triangle-exclamation"), " ",
          shiny::strong("Critère d'échec précoce (ETF) non classé : "),
          length(a_verifier), " patient(s) (",
          paste(utils::head(a_verifier, 5), collapse = ", "),
          if (length(a_verifier) > 5) "…" else "",
          "). Lancez « Reclassifier cohorte », puis confirmez cliniquement ",
          "(traitement de 2e ligne, PCR de correction)."
        ))
      }
      if (n_etf > 0L) {
        return(shiny::div(
          class = "alert alert-warning",
          shiny::icon("clipboard-check"), " ",
          shiny::strong(paste0(n_etf, " échec(s) précoce(s) (ETF)")),
          " dans la cohorte — à confirmer cliniquement."
        ))
      }
      shiny::div(class = "alert alert-success",
        shiny::icon("circle-check"),
        " Aucun échec précoce (ETF) signalé dans la cohorte.")
    })

    # Enregistrement d'une visite. Une seule visite présente par jour d'étude :
    # l'algorithme de classification lit la première visite trouvée pour un
    # jour donné, une seconde saisie serait ignorée.
    shiny::observeEvent(input$btn_visite, sans_erreur(function() {
      message_visite <- function(classe, texte) {
        output$msg_visite <<- shiny::renderUI(shiny::div(class = classe, texte))
      }
      pid  <- input$vis_patient
      jour <- suppressWarnings(as.integer(input$vis_jour %||% NA_integer_))
      if (is.null(pid) || length(pid) != 1L || is.na(pid) || !nzchar(pid)) {
        message_visite("alert alert-warning",
                       "Sélectionnez un patient dans la cohorte.")
        return()
      }
      if (is.na(jour)) {
        message_visite("alert alert-warning",
                       "Indiquez le jour d'étude de la visite.")
        return()
      }
      if (is.null(con) || !DBI::dbIsValid(con)) {
        message_visite("alert alert-danger",
                       "La base de données n'est pas accessible.")
        return()
      }
      if (compter_visites_tes(con, pid, jour) > 0L) {
        message_visite("alert alert-warning", shiny::tagList(
          shiny::strong(paste0("Une visite J", jour, " existe déjà pour ", pid, ".")),
          " Elle n'a pas été remplacée."
        ))
        return()
      }
      nouvelle <- data.frame(
        id            = paste0("VIS_", gsub("[^0-9]", "",
                               format(Sys.time(), "%Y%m%d%H%M%OS3"))),
        patient_id    = pid,
        jour_etude    = jour,
        date_visite   = as.character(input$vis_date %||% Sys.Date()),
        present       = TRUE,
        temperature   = as.numeric(input$vis_temp %||% NA_real_),
        parasitemie   = as.numeric(input$vis_para %||% NA_real_),
        tdr_positif   = isTRUE(input$vis_tdr),
        hemoglobine   = NA_real_,
        fievre        = isTRUE(input$vis_fievre),
        signes_danger = isTRUE(input$vis_danger),
        observations  = trimws(input$vis_obs %||% ""),
        saisi_par     = "utilisateur",
        stringsAsFactors = FALSE
      )
      res <- tryCatch(inserer_visite_tes(con, nouvelle),
                      error = function(e) e)
      if (inherits(res, "error")) {
        logger::log_error("[TES] visite : {conditionMessage(res)}")
        message_visite("alert alert-danger", paste0(
          "Visite non enregistrée : ", conditionMessage(res)))
        return()
      }
      trigger_refresh(trigger_refresh() + 1L)
      message_visite("alert alert-success", shiny::tagList(
        shiny::icon("check"), " ",
        shiny::strong(paste0("Visite J", jour, " enregistrée pour ", pid, ".")),
        if (isTRUE(input$vis_danger)) shiny::tags$div(
          class = "small",
          "Signes de danger saisis : critère d'échec précoce à évaluer — ",
          "lancez « Reclassifier cohorte »."
        ) else NULL
      ))
      invisible(NULL)
    }, session, titre = "Visite non enregistrée", contexte = "[TES] visite"))

    # Enregistrement
    shiny::observeEvent(input$btn_enregistrer, sans_erreur(function() {
      if (input$pat_para <= 0) {
        output$msg_enregistrement <- shiny::renderUI(
          shiny::div(class = "alert alert-danger", "Parasitémie J0 requise")
        )
        return()
      }
      new_pat <- data.frame(
        id = paste0("PAT_", gsub("[^0-9]", "",
                                 format(Sys.time(), "%Y%m%d%H%M%OS3"))),
        date_inclusion = as.character(input$pat_date),
        site_id = input$pat_site, district_id = NA_character_,
        protocole = input$pat_protocole, bras_traitement = input$pat_bras,
        age_mois = input$pat_age, sexe = input$pat_sexe,
        poids_kg = input$pat_poids, temperature_j0 = input$pat_temp,
        parasitemie_j0 = input$pat_para, hemoglobine_j0 = input$pat_hb,
        espece = "P.falciparum", signes_danger_j0 = FALSE, statut = "actif",
        saisi_par = "utilisateur", date_import = as.character(Sys.time()),
        stringsAsFactors = FALSE
      )
      tryCatch({
        inserer_patient_tes(con, new_pat)
        trigger_refresh(trigger_refresh() + 1L)
        output$msg_enregistrement <- shiny::renderUI(
          shiny::div(class = "alert alert-success", "Patient enregistré")
        )
      }, error = function(e) {
        output$msg_enregistrement <- shiny::renderUI(
          shiny::div(class = "alert alert-danger", e$message)
        )
      })
    }, session, titre = "Patient non enregistré", contexte = "[TES] enregistrement"))

    output$table_patients <- DT::renderDT({
      shiny::req(nrow(patients()) > 0)
      p <- patients()
      if (nrow(p) == 0L) return(NULL)
      p |>
        dplyr::select(
          id,
          date_inclusion,
          bras_traitement,
          statut,
          classification
        ) |>
        DT::datatable(rownames = FALSE, options = list(pageLength = 10))
    })

    # Analyses Efficacité par bras
    output$plot_efficacite_bras <- plotly::renderPlotly({
      shiny::req(nrow(patients()) > 0)
      o <- outcomes()
      shiny::req(nrow(o) > 0)
      ev <- o |>
        dplyr::filter(
          classification %in% c("ACPR", "ETF", "LCF", "LPF")
        )
      if (nrow(ev) == 0) return(NULL)
      stats <- ev |>
        dplyr::group_by(bras_traitement) |>
        dplyr::summarise(
          n_total_bras = dplyr::n(),
          n_acpr_bras = sum(classification == "ACPR"),
          eff_bras = round(n_acpr_bras /
                             n_total_bras * 100, 1),
          .groups = "drop"
        )
      plotly::plot_ly(
        stats, x = ~bras_traitement, y = ~eff_bras, type = "bar",
        marker = list(color = "#1C9950")
      ) |>
        plotly::layout(yaxis = list(range = c(0, 100)))
    })
  })
}
