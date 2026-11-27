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
      shiny::uiOutput(ns("kpi_inclus")),
      shiny::uiOutput(ns("kpi_actifs")),
      shiny::uiOutput(ns("kpi_acpr")),
      shiny::uiOutput(ns("kpi_echecs")),
      shiny::uiOutput(ns("kpi_efficacite")),
      shiny::uiOutput(ns("kpi_j3_pos")),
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
      # Input fantôme : dates_inclusion ne parvient pas toujours → repli
      # sur 10 ans de données (le picker UI reste fonctionnel si délivré).
      d_rng <- input$dates_inclusion
      if (is.null(d_rng) || length(d_rng) != 2) {
        d_rng <- c(Sys.Date() - 3650, Sys.Date())
      }
      bras_sel <- input$filtre_bras
      if (!is.null(bras_sel)) bras_sel <- bras_sel[nzchar(bras_sel)]
      requeter_patients_tes(con, d_rng[1], d_rng[2], bras_sel)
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
    # ── Reclassifier la cohorte (issues OMS depuis les visites) ──────────
    shiny::observeEvent(input$btn_classifier, {
      out <- tryCatch(
        classifier_tous_patients(con, NULL, 28L),
        error = function(e) {
          logger::log_error("[TES] classifier : {conditionMessage(e)}")
          NULL
        }
      )
      trigger_refresh(trigger_refresh() + 1L)
      n_out <- if (is.null(out)) 0 else nrow(out)
      shinyWidgets::sendSweetAlert(
        session,
        title = if (n_out > 0) "Classification terminée" else "Aucune issue",
        text = paste0(n_out, " patient(s) classifié(s) selon le protocole OMS.",
                      if (n_out == 0) " Vérifiez que les visites J28 existent." else ""),
        type = if (n_out > 0) "success" else "warning")
    })

    # ── Simulation d'une cohorte TES démo (protocole OMS 2009.3) ─────────
    shiny::observeEvent(input$btn_simuler, {
      sim <- simulate_cohorte_tes(n_taille = 120)
      inserer_patient_tes(con, sim$patients)
      inserer_visite_tes(con, sim$visites)
      trigger_refresh(trigger_refresh() + 1L)
      shinyWidgets::sendSweetAlert(
        session, title = "Cohorte TES simulée",
        text = paste0(nrow(sim$patients), " patients et ",
                      nrow(sim$visites), " visites insérés.",
                      " Lancez « Reclassifier cohorte » pour les issues OMS."),
        type = "success")
    })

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
          ITT_inf  = round(w_itt[1] * 100, 1),
          ITT_sup  = round(w_itt[2] * 100, 1),
          PP_n     = pp_n,
          PP_ACPR  = pp_x,
          PP_pct   = if (pp_n > 0) round(pp_x / pp_n * 100, 1) else NA_real_,
          PP_inf   = round(w_pp[1] * 100, 1),
          PP_sup   = round(w_pp[2] * 100, 1)
        )
      })
      dplyr::bind_rows(rows)
    })

    output$table_oms <- DT::renderDT({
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

    output$kpi_inclus <- shiny::renderUI({
      kpi_box(nrow(patients()), "Inclus",
                           icon = shiny::icon("user-plus"), color = "primary")
    })

    output$kpi_acpr <- shiny::renderUI({
      p <- patients()
      n <- if (nrow(p) > 0) {
        sum(p$classification == "ACPR", na.rm = TRUE)
      } else {
        0L
      }
      kpi_box(n, "ACPR", icon = shiny::icon("check-circle"),
                           color = "success")
    })

    output$kpi_efficacite <- shiny::renderUI({
      p <- patients()
      ev <- p[p$classification %in% c("ACPR", "ETF", "LCF", "LPF"), ]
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
