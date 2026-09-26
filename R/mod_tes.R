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

.tes_bras <- c(
  "AL (Artéméther-Luméfantrine)"           = "AL",
  "ASAQ (Artésunate-Amodiaquine)"          = "ASAQ",
  "DHP (Dihydroartémisinine-Pipéraquine)"  = "DHP",
  "AS+SP (Artésunate + SP)"                = "AS_SP",
  "CQ (Chloroquine)"                       = "CQ",
  "Autre"                                  = "AUTRE"
)

.tes_jours <- c(0L, 1L, 2L, 3L, 7L, 14L, 21L, 28L, 42L)

.tes_classifications <- c(
  "ACPR", "ETF", "LCF", "LPF", "Retrait", "LTFU", "Indéterminé"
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
                choices = .tes_bras, selected = unname(.tes_bras),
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
      bs4Dash::bs4ValueBoxOutput(ns("kpi_inclus"),   width = 2),
      bs4Dash::bs4ValueBoxOutput(ns("kpi_actifs"),   width = 2),
      bs4Dash::bs4ValueBoxOutput(ns("kpi_acpr"),     width = 2),
      bs4Dash::bs4ValueBoxOutput(ns("kpi_echecs"),   width = 2),
      bs4Dash::bs4ValueBoxOutput(ns("kpi_efficacite"), width = 2),
      bs4Dash::bs4ValueBoxOutput(ns("kpi_j3_pos"),   width = 2)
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

    trigger_refresh <- shiny::reactiveVal(0L)

    patients <- shiny::reactive({
      trigger_refresh()
      requeter_patients_tes(
        con, input$dates_inclusion[1],
        input$dates_inclusion[2], input$filtre_bras
      )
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

    # KPIs
    output$kpi_inclus <- bs4Dash::renderbs4ValueBox({
      bs4Dash::bs4ValueBox(nrow(patients()), "Inclus",
                           icon = shiny::icon("user-plus"), color = "primary")
    })

    output$kpi_acpr <- bs4Dash::renderbs4ValueBox({
      p <- patients()
      n <- if (nrow(p) > 0) {
        sum(p$classification == "ACPR", na.rm = TRUE)
      } else {
        0L
      }
      bs4Dash::bs4ValueBox(n, "ACPR", icon = shiny::icon("check-circle"),
                           color = "success")
    })

    output$kpi_efficacite <- bs4Dash::renderbs4ValueBox({
      p <- patients()
      ev <- p[p$classification %in% c("ACPR", "ETF", "LCF", "LPF"), ]
      eff <- if (nrow(ev) > 0) {
        round(sum(ev$classification == "ACPR") / nrow(ev) * 100, 1)
      } else {
        NA
      }
      bs4Dash::bs4ValueBox(
        if (is.na(eff)) "N/A" else paste0(eff, "%"),
        "Efficacité", icon = shiny::icon("shield-halved"),
        color = "olive"
      )
    })

    # Enregistrement
    shiny::observeEvent(input$btn_enregistrer, {
      if (input$pat_para <= 0) {
        output$msg_enregistrement <- shiny::renderUI(
          shiny::div(class = "alert alert-danger", "Parasitémie J0 requise")
        )
        return()
      }
      new_pat <- data.frame(
        id = paste0("PAT_", format(Sys.time(), "%Y%m%d%H%M%S")),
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
    })

    output$table_patients <- DT::renderDT({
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
