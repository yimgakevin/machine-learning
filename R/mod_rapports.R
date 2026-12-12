# =============================================================================
# R/mod_rapports.R
# Module Génération de Rapports — officer (Word) + rmarkdown (HTML)
# Malaria AI Decision System
# =============================================================================

#' UI du module Rapports
#' @param id Namespace Shiny
#' @export
mod_rapports_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::fluidRow(

      # ── Panneau de configuration ─────────────────────────────────────────
      shiny::column(4,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("gears"), " Configuration"),
          status = "primary", solidHeader = TRUE, width = 12,

          shiny::textInput(ns("titre"),       "Titre du rapport",
                           value = "Rapport de surveillance du paludisme"),
          shiny::textInput(ns("institution"), "Institution",
                           value = "Ministère de la Santé"),
          shiny::textInput(ns("auteur"),      "Auteur",
                           value = "Équipe surveillance épidémiologique"),
          shiny::textAreaInput(ns("intro"),   "Introduction", rows = 3,
            value = paste(
              "Ce rapport présente l'analyse épidémiologique du paludisme",
              "pour la période sélectionnée, conformément aux indicateurs OMS."
            )
          ),

          shiny::hr(),
          shiny::strong("Mappage des Variables"),
          shiny::uiOutput(ns("mapping_ui")),

          shiny::hr(),
          shiny::strong("Sections à inclure"),
          shiny::checkboxGroupInput(
            ns("sections"), NULL,
            choices = c(
              "Résumé exécutif"       = "resume",
              "Indicateurs clés"      = "kpi",
              "Tendances temporelles" = "tendances",
              "Analyse par district"  = "districts",
              "Alertes"               = "alertes",
              "Recommandations OMS"   = "reco"
            ),
            selected = c("resume", "kpi", "tendances", "alertes", "reco")
          ),

          shiny::hr(),
          shiny::selectInput(ns("modele"), "Modèle de rapport",
            choices = c(
              "Rapport de surveillance"      = "surveillance",
              "Bulletin épidémiologique"     = "beh",
              "Rapport de synthèse annuel"   = "annuel"),
            selected = "surveillance"),
          shiny::radioButtons(
            ns("format"), "Format",
            choices = c("Word (.docx)" = "docx", "HTML" = "html",
                        "PowerPoint (.pptx)" = "pptx"),
            selected = "docx", inline = FALSE
          ),

          shiny::hr(),
          shiny::downloadButton(ns("btn_generer"),
            shiny::tagList(shiny::icon("file-download"), " Générer le rapport"),
            class = "btn-success btn-block"
          ),
          shiny::br(),
          shiny::uiOutput(ns("statut"))
        )
      ),

      # ── Aperçu ──────────────────────────────────────────────────────────
      shiny::column(8,
        bs4Dash::bs4Card(
          title  = shiny::tagList(shiny::icon("eye"), " Aperçu en direct"),
          status = "info", solidHeader = TRUE, width = 12,
          height = "680px",
          style  = "overflow-y:auto;",
          shiny::uiOutput(ns("apercu"))
        )
      )
    ),

    # ━━━━━━━━ Comparaison de périodes + inter-années + historique ━━━━━━━━
    shiny::fluidRow(
      shiny::column(12,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("balance-scale"),
            " Comparaison de périodes (standard WER OMS)"),
          status = "info", solidHeader = TRUE, width = 12,
          shiny::uiOutput(ns("resume_directionnel")),
          shiny::br(),
          shiny::uiOutput(ns("comparaison_kpis"))
        )
      )
    ),
    shiny::fluidRow(
      shiny::column(6,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("chart-line"),
            " Comparaison inter-années (3 dernières années)"),
          status = "primary", solidHeader = TRUE, width = 12,
          plotly::plotlyOutput(ns("plot_inter_annees"), height = "380px")
        )
      ),
      shiny::column(6,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("history"),
            " Historique des rapports générés"),
          status = "secondary", solidHeader = FALSE, width = 12,
          DT::DTOutput(ns("historique_rapports"))
        )
      )
    )
  )
}


#' Serveur du module Rapports
#' @param id Namespace
#' @param df Reactive — tibble de cas
#' @param alertes Reactive — tibble d'alertes
#' @param date_debut Reactive — date début
#' @param date_fin Reactive — date fin
#' @export
mod_rapports_server <- function(id, df, alertes, date_debut, date_fin, rv_global = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── Modèles de rapports : pré-configuration ───────────────────────────
    shiny::observeEvent(input$modele, sans_erreur(function() {
      if (identical(input$modele, "beh")) {
        shiny::updateTextInput(session, "titre",
          value = "Bulletin Épidémiologique Hebdomadaire — Paludisme")
        shiny::updateTextInput(session, "intro", value = paste(
          "Ce bulletin hebdomadaire présente la situation épidémiologique du",
          "paludisme : cas notifiés, taux de positivité, décès et alertes,",
          "conformément aux indicateurs OMS de surveillance."))
        shiny::updateCheckboxGroupInput(session, "sections",
          selected = c("resume", "kpi", "tendances", "alertes"))
      } else if (identical(input$modele, "annuel")) {
        shiny::updateTextInput(session, "titre",
          value = "Rapport Annuel de Lutte contre le Paludisme")
        shiny::updateTextInput(session, "intro", value = paste(
          "Ce rapport annuel synthétise la situation du paludisme sur",
          "l'ensemble de l'année : tendances, charges de morbidité par",
          "district, performance des interventions et recommandations",
          "stratégiques pour l'année suivante."))
        shiny::updateCheckboxGroupInput(session, "sections",
          selected = c("resume", "kpi", "tendances", "districts", "reco"))
      } else {
        shiny::updateTextInput(session, "titre",
          value = "Rapport de surveillance du paludisme")
        shiny::updateCheckboxGroupInput(session, "sections",
          selected = c("resume", "kpi", "tendances", "alertes", "reco"))
      }
    }, session, titre = "Pré-configuration du rapport impossible",
      contexte = "[RAPPORTS] modèle"))

    # ── Mappage Dynamique ───────────────────────────────────────────────────
    # ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
    # RANG MONDIAL : Comparaison de périodes + inter-années + historique
    # ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━

    # Comparaison période courante vs précédente (standard WER OMS)
    comparaison_data <- shiny::reactive({
      d <- df()
      if (nrow(d) == 0) return(NULL)
      date_fin_r <- max(d$date, na.rm = TRUE)
      duree <- as.numeric(date_fin_r - date_debut)
      date_debut_prec <- date_debut - duree - 1
      date_fin_prec <- date_debut - 1

      cur <- d |> dplyr::filter(date >= date_debut, date <= date_fin_r)
      prec <- d |>
        dplyr::filter(date >= date_debut_prec, date <= date_fin_prec)

      calc <- function(dd) {
        if (nrow(dd) == 0) return(list(cas = 0, deces = 0, hop = 0, tpr = NA))
        list(
          cas = sum(dd$cas_confirmes, na.rm = TRUE),
          deces = sum(dd$deces, na.rm = TRUE),
          hop = sum(dd$cas_hospitalises, na.rm = TRUE),
          tpr = if (sum(dd$cas_testes, na.rm = TRUE) > 0)
            round(sum(dd$cas_confirmes, na.rm = TRUE) /
                    sum(dd$cas_testes, na.rm = TRUE) * 100, 1) else NA
        )
      }
      cur_s <- calc(cur)
      prec_s <- calc(prec)
      pct_change <- function(cur_v, prec_v) {
        if (is.null(prec_v) || prec_v == 0 || is.na(prec_v)) return(NA_real_)
        round((cur_v - prec_v) / prec_v * 100, 1)
      }
      list(
        periode_cur = paste(format(date_debut, "%d/%m/%Y"), "-",
                            format(date_fin_r, "%d/%m/%Y")),
        periode_prec = paste(format(date_debut_prec, "%d/%m/%Y"), "-",
                             format(date_fin_prec, "%d/%m/%Y")),
        cur = cur_s, prec = prec_s,
        cas_change = pct_change(cur_s$cas, prec_s$cas),
        deces_change = pct_change(cur_s$deces, prec_s$deces),
        hop_change = pct_change(cur_s$hop, prec_s$hop)
      )
    })

    # Historique des rapports générés
    rapports_historique <- shiny::reactiveVal(
      tibble::tibble(
        Horodatage = character(), Titre = character(),
        Format = character(), Période = character(), Fichier = character()
      )
    )

    # Comparaison inter-années (3 dernières années)
    inter_annees_data <- shiny::reactive({
      d <- df()
      if (nrow(d) == 0) return(NULL)
      annee_courante <- max(lubridate::year(d$date), na.rm = TRUE)
      annees <- (annee_courante - 2):annee_courante
      d |>
        dplyr::filter(lubridate::year(date) %in% annees) |>
        dplyr::mutate(
          annee = lubridate::year(date),
          semaine = lubridate::week(date)
        ) |>
        dplyr::group_by(annee, semaine) |>
        dplyr::summarise(cas = sum(cas_confirmes, na.rm = TRUE),
                         .groups = "drop")
    })

    output$plot_inter_annees <- plotly::renderPlotly({
      ia <- inter_annees_data()
      shiny::req(ia, nrow(ia) > 0)
      annees <- sort(unique(ia$annee))
      couleurs <- c("#1f77b4", "#ff7f0e", "#d62728")
      p <- plotly::plot_ly()
      for (i in seq_along(annees)) {
        ia_s <- ia |> dplyr::filter(annee == annees[i])
        p <- p |>
          plotly::add_lines(data = ia_s, x = ~semaine, y = ~cas,
                            name = as.character(annees[i]),
                            line = list(color = couleurs[i], width = 2))
      }
      p |> plotly::layout(
        title = "Comparaison inter-années (3 dernières années)",
        xaxis = list(title = "Semaine"), yaxis = list(title = "Cas confirmés"),
        hovermode = "x unified",
        legend = list(orientation = "h", y = -0.2))
    })

    # Comparaison des périodes (KPI avec flèches)
    output$comparaison_kpis <- shiny::renderUI({
      cd <- comparaison_data()
      shiny::req(cd)

      arrow_fn <- function(change) {
        if (is.na(change)) return(shiny::icon("minus", class = "text-muted"))
        if (change > 0) shiny::icon("arrow-up", class = "text-danger")
        else if (change < 0) shiny::icon("arrow-down", class = "text-success")
        else shiny::icon("equals", class = "text-muted")
      }

      kpi_comp <- function(label, cur_v, prec_v, change) {
        shiny::column(3,
          shiny::div(class = "text-center",
            shiny::h5(shiny::strong(label)),
            shiny::h3(shiny::strong(scales::comma(cur_v))),
            arrow_fn(change), " ",
            shiny::span(class = if (is.na(change) || change == 0) "text-muted"
                        else if (change > 0) "text-danger" else "text-success",
              paste0(if (!is.na(change) && change > 0) "+" else "",
                     if (!is.na(change)) change else "—", "%")),
            shiny::tags$small(class = "text-muted",
              paste0("vs ", scales::comma(prec_v)))))
      }

      shiny::fluidRow(
        kpi_comp("Cas confirmés", cd$cur$cas, cd$prec$cas, cd$cas_change),
        kpi_comp("Décès", cd$cur$deces, cd$prec$deces, cd$deces_change),
        kpi_comp("Hospitalisations", cd$cur$hop, cd$prec$hop, cd$hop_change),
        kpi_comp("TPR (%)", cd$cur$tpr, cd$prec$tpr, NA_real_)
      )
    })

    # Historique des rapports
    output$historique_rapports <- DT::renderDT({
      DT::datatable(rapports_historique(),
                    rownames = FALSE, options = list(pageLength = 5))
    })

    # Résumé exécutif directionnel
    output$resume_directionnel <- shiny::renderUI({
      cd <- comparaison_data()
      shiny::req(cd)
      cas_ch <- cd$cas_change
      deces_ch <- cd$deces_change

      dir_cas <- if (!is.na(cas_ch) && cas_ch > 10) "en HAUSSE SIGNIFICATIVE"
                 else if (!is.na(cas_ch) && cas_ch > 0) "en légère hausse"
                 else if (!is.na(cas_ch) && cas_ch < -10) "en BAISSE SIGNIFICATIVE"
                 else if (!is.na(cas_ch) && cas_ch < 0) "en légère baisse"
                 else "STABLE"
      icone_cas <- if (!is.na(cas_ch) && cas_ch > 0) shiny::icon("arrow-trend-up", class = "text-danger")
                  else if (!is.na(cas_ch) && cas_ch < 0) shiny::icon("arrow-trend-down", class = "text-success")
                  else shiny::icon("equals", class = "text-muted")

      shiny::div(class = if (!is.na(cas_ch) && cas_ch > 10) "alert alert-danger"
                 else if (!is.na(cas_ch) && cas_ch < -10) "alert alert-success"
                 else "alert alert-warning",
        shiny::h4(shiny::icon("file-alt"), " Résumé exécutif directionnel"),
        shiny::p(
          icone_cas, " Les cas confirmés sont ", shiny::strong(dir_cas),
          shiny::strong(" (", scales::comma(cd$cur$cas), " cas"),
          " vs ", scales::comma(cd$prec$cas), " période précédente, ",
          if (!is.na(cas_ch) && cas_ch > 0) paste0("+", cas_ch)
          else if (!is.na(cas_ch)) paste0(cas_ch), "%)."),
        shiny::p(paste0("Comparé à : ", cd$periode_prec)),
        shiny::tags$small(class = "text-muted",
          " Standard WER — Weekly Epidemiological Record OMS"))
    })

    output$mapping_ui <- shiny::renderUI({
      d <- df()
      shiny::req(is.data.frame(d), nrow(d) > 0)
      cols_num <- names(d)[sapply(d, is.numeric)]
      cols_cat <- names(d)[sapply(d, function(x) is.character(x) || is.factor(x))]
      
      shiny::tagList(
        shinyWidgets::pickerInput(ns("col_cas"), "Colonne des Cas", choices = cols_num, selected = intersect(c("cas_confirmes", cols_num), names(d))[1], options=list(`live-search`=TRUE)),
        shinyWidgets::pickerInput(ns("col_deces"), "Colonne des Décès", choices = cols_num, selected = intersect(c("deces", cols_num), names(d))[1], options=list(`live-search`=TRUE)),
        shinyWidgets::pickerInput(ns("col_tpr"), "Colonne du TPR", choices = cols_num, selected = intersect(c("tpr", cols_num), names(d))[1], options=list(`live-search`=TRUE)),
        shinyWidgets::pickerInput(ns("col_district"), "Colonne des Districts", choices = cols_cat, selected = intersect(c("district_id", "district_nom", "district", cols_cat), names(d))[1], options=list(`live-search`=TRUE))
      )
    })

    # ── KPIs calculés ───────────────────────────────────────────────────────
    kpis <- shiny::reactive({
      d <- df()
      if (is.null(d) || nrow(d) == 0) return(NULL)
      v_cas <- input$col_cas
      v_dec <- input$col_deces
      v_tpr <- input$col_tpr
      v_dist <- input$col_district
      
      shiny::req(v_cas, v_dec, v_tpr, v_dist)
      
      list(
        cas      = sum(d[[v_cas]], na.rm = TRUE),
        deces    = sum(d[[v_dec]], na.rm = TRUE),
        hosp     = if("cas_hospitalises" %in% names(d)) sum(d$cas_hospitalises, na.rm = TRUE) else 0,
        tpr      = round(mean(d[[v_tpr]], na.rm = TRUE) * 100, 1),
        cfr      = round(sum(d[[v_dec]], na.rm=TRUE) / pmax(sum(d[[v_cas]], na.rm=TRUE), 1) * 100, 2),
        districts = dplyr::n_distinct(d[[v_dist]]),
        n_alertes = if (!is.null(alertes()) && nrow(alertes()) > 0) nrow(alertes()) else 0L
      )
    })

    # ── Aperçu HTML ─────────────────────────────────────────────────────────
    output$apercu <- shiny::renderUI({
      d  <- df()
      kp <- kpis()
      al <- alertes()
      dd <- tryCatch(date_debut(), error = function(e) Sys.Date() - 365)
      df_  <- tryCatch(date_fin(),   error = function(e) Sys.Date())

      shiny::tagList(
        # En-tête
        shiny::div(
          style = "background:#2c3e50; color:#fff; padding:20px 24px 16px;
                   border-radius:6px; margin-bottom:20px;",
          shiny::h3(input$titre,       style = "margin:0; font-size:20px;"),
          shiny::p(input$institution,  style = "margin:4px 0 0; opacity:.8; font-size:13px;"),
          shiny::p(
            paste("Période :", format(dd, "%d/%m/%Y"), "→", format(df_, "%d/%m/%Y"),
                  "| Auteur :", input$auteur),
            style = "margin:4px 0 0; opacity:.7; font-size:12px;"
          )
        ),

        # KPIs
        if ("kpi" %in% input$sections && !is.null(kp)) shiny::tagList(
          shiny::h4(shiny::icon("chart-bar"), " Indicateurs clés"),
          shiny::fluidRow(
            .kpi_box("Cas confirmés",  scales::comma(kp$cas),      "blue"),
            .kpi_box("Décès",          scales::comma(kp$deces),    "red"),
            .kpi_box("TPR moyen",      paste0(kp$tpr, "%"),        "orange"),
            .kpi_box("CFR",            paste0(kp$cfr, "%"),        "purple"),
            .kpi_box("Districts",      kp$districts,               "teal"),
            .kpi_box("Alertes actives",kp$n_alertes,               "darkred")
          ),
          shiny::hr()
        ),

        # Résumé
        if ("resume" %in% input$sections) shiny::tagList(
          shiny::h4(shiny::icon("align-left"), " Résumé exécutif"),
          shiny::p(input$intro),
          if (!is.null(kp)) shiny::p(
            style = "background:#f8f9fa; padding:12px; border-left:4px solid #3498db; border-radius:4px;",
            glue::glue(
              "Durant la période, {scales::comma(kp$cas)} cas de paludisme ont été confirmés ",
              "dans {kp$districts} district(s), avec un TPR moyen de {kp$tpr}%. ",
              "{kp$n_alertes} alerte(s) ont été émises."
            )
          ),
          shiny::hr()
        ),

        # Tendances
        if ("tendances" %in% input$sections && !is.null(d) && nrow(d) > 0) shiny::tagList(
          shiny::h4(shiny::icon("chart-line"), " Tendances temporelles"),
          shiny::plotOutput(ns("plot_tendance_preview"), height = "200px"),
          shiny::hr()
        ),

        # Districts
        if ("districts" %in% input$sections && !is.null(d) && nrow(d) > 0) shiny::tagList(
          shiny::h4(shiny::icon("map-marker"), " Analyse par district (Top 10)"),
          shiny::tableOutput(ns("table_districts_preview")),
          shiny::hr()
        ),

        # Alertes
        if ("alertes" %in% input$sections && !is.null(al) && nrow(al) > 0) shiny::tagList(
          shiny::h4(shiny::icon("bell"), " Alertes"),
          shiny::p(paste0(nrow(al), " district(s) en alerte durant la période.")),
          shiny::hr()
        ),

        # Recommandations OMS
        if ("reco" %in% input$sections) shiny::tagList(
          shiny::h4(shiny::icon("heartbeat"), " Recommandations OMS"),
          shiny::tags$ul(
            shiny::tags$li("Maintenir le TPR en dessous du seuil de 5% (cible OMS 2030)."),
            shiny::tags$li("Renforcer la couverture en moustiquaires imprégnées (> 80%)."),
            shiny::tags$li("Assurer l'accès au traitement dans les 24h après diagnostic."),
            shiny::tags$li("Intensifier la surveillance dans les districts à haut risque.")
          )
        ),

        shiny::hr(),
        shiny::p(
          style = "text-align:center; color:#aaa; font-size:11px;",
          glue::glue("Rapport généré par Malaria AI Decision System — {format(Sys.time(), '%d/%m/%Y %H:%M')}")
        )
      )
    })

    # Plot tendance pour l'aperçu
    output$plot_tendance_preview <- shiny::renderPlot({
      d <- df()
      v_cas <- input$col_cas
      shiny::req(!is.null(d), nrow(d) > 0, v_cas %in% names(d))
      date_col <- intersect(c("date_inclusion", "date", "date_visite_1"), names(d))[1]
      shiny::req(!is.na(date_col))
      
      d$dt <- as.Date(d[[date_col]], origin="1970-01-01")
      d |>
        dplyr::group_by(dt) |>
        dplyr::summarise(cas = sum(.data[[v_cas]], na.rm = TRUE), .groups = "drop") |>
        ggplot2::ggplot(ggplot2::aes(x = dt, y = cas)) +
        ggplot2::geom_line(color = "#2980b9", linewidth = 1) +
        ggplot2::geom_area(fill = "#2980b9", alpha = 0.15) +
        ggplot2::labs(x = NULL, y = paste("Somme de", v_cas)) +
        ggplot2::theme_minimal(base_size = 11)
    }, bg = "transparent")

    # Table districts pour l'aperçu
    output$table_districts_preview <- shiny::renderTable({
      d <- df()
      v_cas <- input$col_cas
      v_dec <- input$col_deces
      v_tpr <- input$col_tpr
      v_dist <- input$col_district
      shiny::req(!is.null(d), nrow(d) > 0, v_dist, v_cas, v_tpr, v_dec)
      
      d |>
        dplyr::group_by(district = .data[[v_dist]]) |>
        dplyr::summarise(
          Cas    = sum(.data[[v_cas]], na.rm = TRUE),
          `TPR%` = round(mean(.data[[v_tpr]], na.rm = TRUE) * 100, 1),
          Deces  = sum(.data[[v_dec]], na.rm = TRUE),
          .groups = "drop"
        ) |>
        dplyr::arrange(dplyr::desc(Cas)) |>
        head(10)
    }, striped = TRUE, hover = TRUE, bordered = TRUE)

    # ── Génération du rapport ────────────────────────────────────────────────
    output$btn_generer <- shiny::downloadHandler(
      filename = function() {
        ext <- if (input$format == "docx") ".docx" else ".html"
        paste0("rapport_malaria_", Sys.Date(), ext)
      },
      content = function(file) {
        output$statut <- shiny::renderUI(
          shiny::div(class = "text-info",
            shiny::icon("spinner fa-spin"), " Génération en cours…")
        )
        tryCatch({
          inla_res <- if (!is.null(rv_global)) rv_global$inla_results else NULL
          if (input$format == "docx") {
            generer_word_expert(file, df(), alertes(), kpis(), input,
                                date_debut, date_fin, inla_res)
          } else if (input$format == "pptx") {
            generer_pptx_expert(file, df(), alertes(), kpis(), input,
                                date_debut, date_fin, inla_res)
          } else {
            .generer_html(file, df(), alertes(), kpis(), input, date_debut, date_fin)
          }
          rapports_historique(rbind(rapports_historique(), tibble::tibble(
            Horodatage = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
            Titre = input$titre %||% "Rapport",
            Format = input$format,
            Période = paste(format(date_debut, "%d/%m/%Y"), "-",
                            format(date_fin, "%d/%m/%Y")),
            Fichier = basename(file)
          )))
          output$statut <- shiny::renderUI(
            shiny::div(class = "text-success",
              shiny::icon("check-circle"), " Rapport généré avec succès.")
          )
        }, error = function(e) {
          output$statut <- shiny::renderUI(
            shiny::div(class = "text-danger",
              shiny::icon("times-circle"), " Erreur : ", e$message)
          )
        })
      }
    )
  })
}


# =============================================================================
# Helpers internes
# =============================================================================

.kpi_box <- function(label, value, color) {
  shiny::column(2,
    shiny::div(
      style = glue::glue(
        "border:2px solid {color}; border-radius:8px; padding:10px 8px;",
        "text-align:center; margin-bottom:8px;"
      ),
      shiny::div(style = glue::glue("font-size:20px; font-weight:700; color:{color};"), value),
      shiny::div(style = "font-size:11px; color:#555;", label)
    )
  )
}


#' Générer rapport Word professionnel avec officer
.generer_word <- function(file, d, al, kp, input, date_debut_fn, date_fin_fn) {
  dd  <- tryCatch(date_debut_fn(), error = function(e) Sys.Date() - 365)
  df_ <- tryCatch(date_fin_fn(),   error = function(e) Sys.Date())

  doc <- officer::read_docx()

  # ── Page de titre ─────────────────────────────────────────────────────────
  doc <- doc |>
    officer::body_add_par(input$titre,       style = "heading 1") |>
    officer::body_add_par(input$institution, style = "heading 2") |>
    officer::body_add_par(paste("Auteur :", input$auteur)) |>
    officer::body_add_par(paste("Période :", format(dd, "%d/%m/%Y"),
                                "—", format(df_, "%d/%m/%Y"))) |>
    officer::body_add_par(paste("Généré le :", format(Sys.Date(), "%d/%m/%Y"))) |>
    officer::body_add_break()

  # ── Résumé exécutif ───────────────────────────────────────────────────────
  if ("resume" %in% input$sections) {
    doc <- doc |>
      officer::body_add_par("1. Résumé exécutif", style = "heading 2") |>
      officer::body_add_par(input$intro)
    if (!is.null(kp)) {
      doc <- doc |>
        officer::body_add_par(glue::glue(
          "{scales::comma(kp$cas)} cas confirmés dans {kp$districts} district(s). ",
          "TPR moyen : {kp$tpr}%. Létalité (CFR) : {kp$cfr}%. ",
          "{kp$n_alertes} alerte(s) active(s) sur la période."
        ))
    }
  }

  # ── Indicateurs clés ──────────────────────────────────────────────────────
  if ("kpi" %in% input$sections && !is.null(kp)) {
    doc <- doc |>
      officer::body_add_par("2. Indicateurs clés", style = "heading 2")

    kpi_df <- data.frame(
      Indicateur = c("Cas confirmés", "Décès", "Hospitalisés",
                     "TPR moyen (%)", "Létalité CFR (%)", "Districts touchés", "Alertes"),
      Valeur     = c(
        scales::comma(kp$cas), scales::comma(kp$deces), scales::comma(kp$hosp),
        paste0(kp$tpr, "%"),   paste0(kp$cfr, "%"),
        kp$districts,          kp$n_alertes
      ),
      Seuil_OMS  = c(NA, NA, NA, "< 5%", "< 1%", NA, NA),
      stringsAsFactors = FALSE
    )

    ft <- flextable::flextable(kpi_df) |>
      flextable::set_header_labels(
        Indicateur = "Indicateur",
        Valeur     = "Valeur",
        Seuil_OMS  = "Seuil OMS"
      ) |>
      flextable::bold(part = "header") |>
      flextable::bg(part = "header", bg = "#2c3e50") |>
      flextable::color(part = "header", color = "white") |>
      flextable::autofit() |>
      flextable::theme_vanilla()

    doc <- flextable::body_add_flextable(doc, ft)
  }

  # ── Top 10 districts ──────────────────────────────────────────────────────
  if ("districts" %in% input$sections && !is.null(d) && nrow(d) > 0) {
    doc <- doc |>
      officer::body_add_par("3. Analyse par district", style = "heading 2")

    v_cas <- input$col_cas
    v_dec <- input$col_deces
    v_tpr <- input$col_tpr
    v_dist <- input$col_district

    top10 <- d |>
      dplyr::group_by(District = .data[[v_dist]]) |>
      dplyr::summarise(
        `Cas confirmés`   = sum(.data[[v_cas]], na.rm = TRUE),
        `Décès`           = sum(.data[[v_dec]], na.rm = TRUE),
        `TPR moyen (%)`   = round(mean(.data[[v_tpr]],    na.rm = TRUE) * 100, 1),
        .groups = "drop"
      ) |>
      dplyr::arrange(dplyr::desc(`Cas confirmés`)) |>
      head(10)

    ft2 <- flextable::flextable(as.data.frame(top10)) |>
      flextable::bold(part = "header") |>
      flextable::bg(part = "header", bg = "#2980b9") |>
      flextable::color(part = "header", color = "white") |>
      flextable::autofit() |>
      flextable::theme_vanilla()

    doc <- flextable::body_add_flextable(doc, ft2)
  }

  # ── Recommandations OMS ───────────────────────────────────────────────────
  if ("reco" %in% input$sections) {
    doc <- doc |>
      officer::body_add_par("4. Recommandations OMS", style = "heading 2") |>
      officer::body_add_par("• Maintenir le TPR en dessous de 5% (cible OMS 2030).")     |>
      officer::body_add_par("• Renforcer la couverture en moustiquaires imprégnées (> 80%).") |>
      officer::body_add_par("• Assurer l'accès au traitement dans les 24h après diagnostic.") |>
      officer::body_add_par("• Intensifier la surveillance dans les districts à haut risque.")
  }

  # ── Pied de page ──────────────────────────────────────────────────────────
  doc <- doc |>
    officer::body_add_par(
      glue::glue("Rapport généré par Malaria AI Decision System — {format(Sys.time(), '%d/%m/%Y %H:%M')}")
    )

  print(doc, target = file)
}


#' Générer rapport HTML via rmarkdown
.generer_html <- function(file, d, al, kp, input, date_debut_fn, date_fin_fn) {
  dd  <- tryCatch(date_debut_fn(), error = function(e) Sys.Date() - 365)
  df_ <- tryCatch(date_fin_fn(),   error = function(e) Sys.Date())

  rmd <- tempfile(fileext = ".Rmd")

  kpi_section <- if (!is.null(kp)) glue::glue("
| Indicateur | Valeur | Seuil OMS |
|---|---|---|
| Cas confirmés | {scales::comma(kp$cas)} | — |
| Décès | {scales::comma(kp$deces)} | — |
| TPR moyen | {kp$tpr}% | < 5% |
| Létalité (CFR) | {kp$cfr}% | < 1% |
| Districts touchés | {kp$districts} | — |
| Alertes actives | {kp$n_alertes} | — |
") else ""

  rmd_txt <- glue::glue('---
title: "{input$titre}"
subtitle: "{input$institution}"
author: "{input$auteur}"
date: "{format(Sys.Date(), "%d %B %Y")}"
output:
  html_document:
    toc: true
    toc_float: true
    theme: flatly
    highlight: tango
---

## Période d\'analyse

**Du** {format(dd, "%d/%m/%Y")} **au** {format(df_, "%d/%m/%Y")}

---

## Résumé exécutif

{input$intro}

---

## Indicateurs clés

{kpi_section}

---

## Recommandations OMS

- Maintenir le TPR en dessous de **5%** (cible OMS 2030).
- Renforcer la couverture en moustiquaires imprégnées (**> 80%**).
- Assurer l\'accès au traitement dans les **24h** après diagnostic.
- Intensifier la surveillance dans les districts à haut risque.

---

*Rapport généré par Malaria AI Decision System — {format(Sys.time(), "%d/%m/%Y %H:%M")}*
', .open = "{", .close = "}")

  writeLines(rmd_txt, rmd)
  rmarkdown::render(rmd, output_file = file, quiet = TRUE)
  unlink(rmd)
}
