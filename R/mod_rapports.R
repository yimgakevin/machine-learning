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
          shiny::actionButton(ns("btn_preparer"),
            shiny::tagList(shiny::icon("gears"), " Préparer le rapport"),
            class = "btn-primary btn-block"),
          shiny::br(),
          shiny::downloadButton(ns("btn_telecharger"),
            shiny::tagList(shiny::icon("file-download"), " Télécharger le rapport"),
            class = "btn-success btn-block"
          ),
          shiny::br(),
          shiny::uiOutput(ns("statut")),

          shiny::hr(),
          shiny::strong(shiny::tagList(shiny::icon("envelope"), " Envoi par e-mail")),
          shiny::tags$details(
            style = "margin-bottom:10px;",
            shiny::tags$summary(
              style = "cursor:pointer; color:#0d6efd; font-weight:600;",
              shiny::tagList(shiny::icon("server"), " Configuration SMTP")),
            shiny::textInput(ns("email_smtp_host"), "Serveur SMTP",
                             value = "", placeholder = "smtp.gmail.com"),
            shiny::numericInput(ns("email_smtp_port"), "Port", 587,
                                min = 1, max = 65535),
            shiny::selectInput(
              ns("email_smtp_securite"), "Sécurité",
              choices = c(
                "STARTTLS (port 587)" = "starttls",
                "SSL/TLS (port 465)"  = "ssl",
                "Aucune (relais local)" = "aucune"),
              selected = "starttls"),
            shiny::textInput(ns("email_smtp_user"), "Utilisateur SMTP"),
            shiny::passwordInput(ns("email_smtp_pass"), "Mot de passe"),
            shiny::textInput(ns("email_smtp_from"), "Expéditeur (From)",
                             placeholder = "par défaut : utilisateur SMTP"),
            shiny::uiOutput(ns("email_smtp_etat"))
          ),
          shiny::textAreaInput(
            ns("email_dest"), "Destinataires (un par ligne)",
            rows = 2,
            placeholder = "dr.responsable@sante.gov\ncoordonnateur@pnlp.org"
          ),
          shiny::textInput(ns("email_objet"), "Objet (optionnel)",
                           value = "",
                           placeholder = "par défaut : titre du rapport"),
          shiny::actionButton(
            ns("btn_envoyer_rapport"),
            shiny::tagList(shiny::icon("paper-plane"), " Envoyer le rapport par e-mail"),
            class = "btn-info btn-block"
          ),
          shiny::br(),
          shiny::actionButton(
            ns("btn_envoyer_resultats"),
            shiny::tagList(shiny::icon("chart-bar"), " Envoyer les résultats par e-mail"),
            class = "btn-secondary btn-block"
          ),
          shiny::uiOutput(ns("statut_email"))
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


# Borne la période affichée/générée aux dates réellement couvertes par les
# données : les filtres globaux par défaut (1900-2100) ne doivent pas
# apparaître dans les rapports ni servir de base à la comparaison de périodes.
.bornes_periode_donnees <- function(d, dd, dff) {
  dd <- tryCatch(as.Date(dd), error = function(e) NA)
  dff <- tryCatch(as.Date(dff), error = function(e) NA)
  if (is.data.frame(d) && "date" %in% names(d) && nrow(d) > 0) {
    dts <- tryCatch(as.Date(d$date), error = function(e) NULL)
    dmin <- suppressWarnings(min(dts, na.rm = TRUE))
    dmax <- suppressWarnings(max(dts, na.rm = TRUE))
    if (!is.na(dmin) && !is.na(dmax)) {
      dd <- if (length(dd) != 1 || is.na(dd)) dmin else max(dd, dmin)
      dff <- if (length(dff) != 1 || is.na(dff)) dmax else min(dff, dmax)
      if (dff < dd) {
        dd <- dmin
        dff <- dmax
      }
      return(list(debut = dd, fin = dff))
    }
  }
  list(debut = dd, fin = dff)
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

    # Formatage sûr des KPI : une valeur absente s'affiche « N/D », jamais 0
    fmt_kpi_num <- function(x) {
      if (is.null(x) || length(x) != 1 || is.na(x) || !is.numeric(x)) return("N/D")
      formatC(round(as.numeric(x)), format = "f", big.mark = " ", digits = 0)
    }
    fmt_kpi_pct <- function(x) {
      if (is.null(x) || length(x) != 1 || is.na(x) || !is.numeric(x)) return("N/D")
      paste0(x, "%")
    }

    # Placeholder initial : le handler réel est réassigné au clic sur
    # « Préparer le rapport ». Sans lui, Shiny 1.13 laisse la sortie
    # « statut » dans un état .recalculating permanent.
    output$statut <- shiny::renderUI({ NULL })
    output$statut_email <- shiny::renderUI({ NULL })

    # ── Configuration SMTP : partagée via rv_global, repli env ────────────
    config_smtp_saisie_rapports <- function() {
      list(
        host = trimws(input$email_smtp_host %||% ""),
        port = suppressWarnings(as.integer(input$email_smtp_port %||% 587)),
        user = input$email_smtp_user %||% "",
        pass = input$email_smtp_pass %||% "",
        from = trimws(input$email_smtp_from %||% ""),
        securite = input$email_smtp_securite %||% "starttls",
        source = "rapports"
      )
    }
    cfg0 <- config_smtp_effective(rv_global)
    if (!is.null(cfg0)) {
      shiny::updateTextInput(session, "email_smtp_host", value = cfg0$host)
      shiny::updateNumericInput(session, "email_smtp_port", value = cfg0$port)
      shiny::updateSelectInput(session, "email_smtp_securite",
                               selected = cfg0$securite)
      if (nzchar(cfg0$user)) {
        shiny::updateTextInput(session, "email_smtp_user", value = cfg0$user)
      }
      if (nzchar(cfg0$pass)) {
        shiny::updateTextInput(session, "email_smtp_pass", value = cfg0$pass)
      }
      if (nzchar(cfg0$from)) {
        shiny::updateTextInput(session, "email_smtp_from", value = cfg0$from)
      }
    }
    shiny::observeEvent(input$email_smtp_securite, {
      port <- switch(input$email_smtp_securite %||% "starttls",
                     ssl = 465, aucune = 25, 587)
      shiny::updateNumericInput(session, "email_smtp_port", value = port)
    }, ignoreInit = TRUE)
    shiny::observe({
      cfg <- config_smtp_saisie_rapports()
      if (!is.null(rv_global)) rv_global$smtp_config <- cfg
    })
    output$email_smtp_etat <- shiny::renderUI({
      cfg <- config_smtp_effective(
        list(smtp_config = config_smtp_saisie_rapports()))
      if (is.null(cfg)) {
        return(shiny::span(class = "text-muted", "SMTP non configuré."))
      }
      shiny::span(class = "text-success",
        paste0("SMTP : ", cfg$host, ":", cfg$port, " (", cfg$securite, ")"))
    })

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
      if (is.null(d) || nrow(d) == 0 || !"date" %in% names(d)) return(NULL)
      bornes <- .bornes_periode_donnees(
        d,
        tryCatch(date_debut(), error = function(e) NULL),
        tryCatch(date_fin(), error = function(e) NULL))
      dd0 <- bornes$debut
      date_fin_r <- bornes$fin
      if (is.null(dd0) || length(dd0) != 1 || is.na(dd0)) return(NULL)
      if (is.null(date_fin_r) || length(date_fin_r) != 1 || is.na(date_fin_r))
        return(NULL)
      duree <- as.numeric(date_fin_r - dd0)
      date_debut_prec <- dd0 - duree - 1
      date_fin_prec <- dd0 - 1

      cur <- d |> dplyr::filter(date >= dd0, date <= date_fin_r)
      prec <- d |>
        dplyr::filter(date >= date_debut_prec, date <= date_fin_prec)

      calc <- function(dd) {
        somme_col <- function(nm) {
          if (!nm %in% names(dd)) return(NA_real_)
          v <- suppressWarnings(as.numeric(dd[[nm]]))
          if (length(v) == 0) return(0)         # période sans ligne : 0 enregistrement
          if (all(is.na(v))) return(NA_real_)   # colonne vide : pas de 0 inventé
          sum(v, na.rm = TRUE)
        }
        cas <- somme_col("cas_confirmes")
        dec <- somme_col("deces")
        hop <- somme_col("cas_hospitalises")
        testes <- somme_col("cas_testes")
        tpr <- if (!is.na(cas) && !is.na(testes) && testes > 0)
          round(cas / testes * 100, 1) else NA_real_
        list(cas = cas, deces = dec, hop = hop, tpr = tpr)
      }
      cur_s <- calc(cur)
      prec_s <- calc(prec)
      pct_change <- function(cur_v, prec_v) {
        if (is.null(prec_v) || prec_v == 0 || is.na(prec_v)) return(NA_real_)
        round((cur_v - prec_v) / prec_v * 100, 1)
      }
      list(
        periode_cur = paste(format(dd0, "%d/%m/%Y"), "-",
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
        Format = character(), "Période" = character(), Fichier = character()
      )
    )

    # Comparaison inter-années (3 dernières années)
    inter_annees_data <- shiny::reactive({
      d <- df()
      if (is.null(d) || nrow(d) == 0 ||
          !all(c("date", "cas_confirmes") %in% names(d))) return(NULL)
      annee_courante <- max(lubridate::year(d$date), na.rm = TRUE)
      annees <- (annee_courante - 2):annee_courante
      d |>
        dplyr::filter(lubridate::year(date) %in% annees) |>
        dplyr::mutate(
          annee = lubridate::year(date),
          semaine = lubridate::week(date)
        ) |>
        dplyr::group_by(annee, semaine) |>
        dplyr::summarise(
          cas = if (all(is.na(cas_confirmes))) NA_real_ else sum(cas_confirmes, na.rm = TRUE),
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

      # scales::comma() échoue sur un NA logique (« round_any » sans méthode) :
      # formater défensivement les valeurs manquantes.
      fmt_comma <- function(x) {
        if (is.null(x) || length(x) != 1 || is.na(x) || is.logical(x))
          return("—")
        scales::comma(x)
      }

      kpi_comp <- function(label, cur_v, prec_v, change) {
        shiny::column(3,
          shiny::div(class = "text-center",
            shiny::h5(shiny::strong(label)),
            shiny::h3(shiny::strong(fmt_comma(cur_v))),
            arrow_fn(change), " ",
            shiny::span(class = if (is.na(change) || change == 0) "text-muted"
                        else if (change > 0) "text-danger" else "text-success",
              paste0(if (!is.na(change) && change > 0) "+" else "",
                     if (!is.na(change)) change else "—", "%")),
            shiny::tags$small(class = "text-muted",
              paste0("vs ", fmt_comma(prec_v)))))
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

      dir_cas <- if (is.na(cas_ch)) {
        if (isTRUE(cd$cur$cas > 0)) "en HAUSSE (aucun cas sur la période précédente)"
        else "STABLE"
      } else if (cas_ch > 10) "en HAUSSE SIGNIFICATIVE"
        else if (cas_ch > 0) "en légère hausse"
        else if (cas_ch < -10) "en BAISSE SIGNIFICATIVE"
        else if (cas_ch < 0) "en légère baisse"
        else "STABLE"
      icone_cas <- if ((is.na(cas_ch) && isTRUE(cd$cur$cas > 0)) ||
                       (!is.na(cas_ch) && cas_ch > 0))
        shiny::icon("arrow-trend-up", class = "text-danger")
        else if (!is.na(cas_ch) && cas_ch < 0)
          shiny::icon("arrow-trend-down", class = "text-success")
        else shiny::icon("equals", class = "text-muted")

      variation_txt <- if (!is.na(cas_ch)) {
        paste0(if (cas_ch > 0) "+" else "", cas_ch, "%")
      } else "variation non calculable"
      classe_alerte <- if ((!is.na(cas_ch) && cas_ch > 10) ||
                           (is.na(cas_ch) && isTRUE(cd$cur$cas > 0)))
        "alert alert-danger"
        else if (!is.na(cas_ch) && cas_ch < -10) "alert alert-success"
        else "alert alert-warning"

      shiny::div(class = classe_alerte,
        shiny::h4(shiny::icon("file-alt"), " Résumé exécutif directionnel"),
        shiny::p(
          icone_cas, " Les cas confirmés sont ", shiny::strong(dir_cas),
          shiny::strong(" (", scales::comma(cd$cur$cas), " cas)"),
          " vs ", scales::comma(cd$prec$cas), " cas sur la période précédente",
          " (", variation_txt, ")."),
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

      val_num <- function(v) {
        if (!v %in% names(d)) return(NA_real_)
        x <- suppressWarnings(as.numeric(d[[v]]))
        if (length(x) == 0 || all(is.na(x))) return(NA_real_)
        sum(x, na.rm = TRUE)
      }
      cas_v <- val_num(v_cas)
      dec_v <- val_num(v_dec)
      tpr_raw <- suppressWarnings(as.numeric(d[[v_tpr]]))
      tpr_v <- if (length(tpr_raw) > 0 && any(!is.na(tpr_raw)))
        round(mean(tpr_raw, na.rm = TRUE) * 100, 1) else NA_real_
      hosp_v <- if ("cas_hospitalises" %in% names(d)) val_num("cas_hospitalises") else NA_real_
      cfr_v <- if (!is.na(cas_v) && !is.na(dec_v) && cas_v > 0)
        round(dec_v / cas_v * 100, 2) else NA_real_
      al0 <- tryCatch(alertes(), error = function(e) NULL)

      list(
        cas       = cas_v,
        deces     = dec_v,
        hosp      = hosp_v,
        tpr       = tpr_v,
        cfr       = cfr_v,
        districts = dplyr::n_distinct(d[[v_dist]], na.rm = TRUE),
        n_alertes = if (is.data.frame(al0)) nrow(al0) else NA_integer_
      )
    })

    # ── Aperçu HTML ─────────────────────────────────────────────────────────
    output$apercu <- shiny::renderUI({
      d  <- df()
      kp <- kpis()
      al <- alertes()
      bornes <- .bornes_periode_donnees(
        d,
        tryCatch(date_debut(), error = function(e) Sys.Date() - 365),
        tryCatch(date_fin(), error = function(e) Sys.Date()))
      dd <- bornes$debut
      df_ <- bornes$fin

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
            .kpi_box("Cas confirmés",  fmt_kpi_num(kp$cas),      "blue"),
            .kpi_box("Décès",          fmt_kpi_num(kp$deces),    "red"),
            .kpi_box("TPR moyen",      fmt_kpi_pct(kp$tpr),      "orange"),
            .kpi_box("CFR",            fmt_kpi_pct(kp$cfr),      "purple"),
            .kpi_box("Districts",      fmt_kpi_num(kp$districts), "teal"),
            .kpi_box("Alertes actives",fmt_kpi_num(kp$n_alertes), "darkred")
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
              "Durant la période, {fmt_kpi_num(kp$cas)} cas de paludisme ont été confirmés ",
              "dans {fmt_kpi_num(kp$districts)} district(s), avec un TPR moyen de {fmt_kpi_pct(kp$tpr)}. ",
              "{fmt_kpi_num(kp$n_alertes)} alerte(s) ont été émises."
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
      d$.cas_plot <- suppressWarnings(as.numeric(d[[v_cas]]))
      d |>
        dplyr::group_by(dt) |>
        dplyr::summarise(
          cas = if (all(is.na(.cas_plot))) NA_real_ else sum(.cas_plot, na.rm = TRUE),
          .groups = "drop") |>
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
      
      sum_na <- function(x) {
        x <- suppressWarnings(as.numeric(x))
        if (length(x) == 0 || all(is.na(x))) return(NA_real_)
        sum(x, na.rm = TRUE)
      }
      mean_na <- function(x) {
        x <- suppressWarnings(as.numeric(x))
        if (length(x) == 0 || all(is.na(x))) return(NA_real_)
        mean(x, na.rm = TRUE)
      }
      d |>
        dplyr::group_by(district = .data[[v_dist]]) |>
        dplyr::summarise(
          Cas    = sum_na(.data[[v_cas]]),
          `TPR%` = round(mean_na(.data[[v_tpr]]) * 100, 1),
          Deces  = sum_na(.data[[v_dec]]),
          .groups = "drop"
        ) |>
        dplyr::arrange(dplyr::desc(Cas)) |>
        head(10)
    }, striped = TRUE, hover = TRUE, bordered = TRUE)

    # ── Génération asynchrone (worker) puis téléchargement ─────────────────
    # L'extension du fichier suit le format choisi (docx/pptx/html) et le
    # rendu se fait hors du thread principal : l'interface reste réactive.
    prep_path <- shiny::reactiveVal(NULL)
    prep_nom  <- shiny::reactiveVal(NULL)
    prep_running <- shiny::reactiveVal(FALSE)
    js_btn <- function(id, activer) {
      tryCatch(if (isTRUE(activer)) shinyjs::enable(id) else shinyjs::disable(id),
               error = function(e) NULL)
    }
    js_btn("btn_telecharger", FALSE)
    js_btn("btn_envoyer_rapport", FALSE)

    # Changer de format invalide le rapport préparé
    shiny::observeEvent(input$format, {
      prep_path(NULL)
      prep_nom(NULL)
      js_btn("btn_telecharger", FALSE)
      js_btn("btn_envoyer_rapport", FALSE)
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$btn_preparer, sans_erreur(function() {
      if (isTRUE(prep_running())) return()
      d0 <- df()
      al0 <- alertes()
      if (is.null(d0) || nrow(d0) == 0) {
        shinyWidgets::sendSweetAlert(session, "Aucune donnée",
          "Importez d'abord des données (onglet Import) avant de générer un rapport.",
          "warning")
        return()
      }
      fmt <- input$format %||% "docx"
      ext <- switch(fmt, pptx = ".pptx", html = ".html", ".docx")
      inp <- list(
        titre       = input$titre %||% "Rapport de surveillance du paludisme",
        institution = input$institution %||% "",
        auteur      = input$auteur %||% "",
        intro       = input$intro %||% "",
        sections    = input$sections %||% character(0),
        col_cas     = input$col_cas, col_deces = input$col_deces,
        col_tpr     = input$col_tpr, col_district = input$col_district
      )
      kp0 <- tryCatch(kpis(), error = function(e) NULL)
      bornes0 <- .bornes_periode_donnees(
        d0,
        tryCatch(date_debut(), error = function(e) NULL),
        tryCatch(date_fin(), error = function(e) NULL))
      dd0 <- bornes0$debut
      dff0 <- bornes0$fin
      inla0 <- if (!is.null(rv_global))
        tryCatch(rv_global$inla_results, error = function(e) NULL) else NULL
      fichier_tempo <- tempfile(fileext = ext)
      nom_fichier <- paste0("rapport_malaria_", Sys.Date(), ext)

      prep_running(TRUE)
      prep_path(NULL)
      prep_nom(NULL)
      js_btn("btn_preparer", FALSE)
      js_btn("btn_telecharger", FALSE)
      js_btn("btn_envoyer_rapport", FALSE)
      output$statut <- shiny::renderUI(
        shiny::div(class = "text-info",
          shiny::icon("spinner", class = "fa-spin"), " Génération en cours…"))

      future_promise_isole({
        tryCatch({
          dd_fn <- function() dd0
          df_fn <- function() dff0
          if (identical(fmt, "docx")) {
            generer_word_expert(fichier_tempo, d0, al0, kp0, inp,
                                dd_fn, df_fn, inla0)
          } else if (identical(fmt, "pptx")) {
            generer_pptx_expert(fichier_tempo, d0, al0, kp0, inp,
                                dd_fn, df_fn, inla0)
          } else {
            .generer_html(fichier_tempo, d0, al0, kp0, inp, dd_fn, df_fn)
          }
          list(ok = TRUE, path = fichier_tempo)
        }, error = function(e) list(ok = FALSE, erreur = conditionMessage(e)))
      }, seed = TRUE) |>
        promises::then(
          onFulfilled = promises_sans_risque(function(res) {
            prep_running(FALSE)
            js_btn("btn_preparer", TRUE)
            if (!isTRUE(res$ok)) {
              logger::log_error("[RAPPORTS] génération : {res$erreur}")
              output$statut <- shiny::renderUI(
                shiny::div(class = "text-danger",
                  shiny::icon("times-circle"), " Erreur : ", res$erreur))
              return()
            }
            prep_path(res$path)
            prep_nom(nom_fichier)
            js_btn("btn_telecharger", TRUE)
            js_btn("btn_envoyer_rapport", TRUE)
            rapports_historique(dplyr::bind_rows(rapports_historique(),
              tibble::tibble(
                Horodatage = format(Sys.time(), "%Y-%m-%d %H:%M:%S"),
                Titre = inp$titre, Format = fmt,
                "Période" = paste0(
                  if (!is.null(dd0)) format(dd0, "%d/%m/%Y") else "—",
                  " - ",
                  if (!is.null(dff0)) format(dff0, "%d/%m/%Y") else "—"),
                Fichier = nom_fichier)))
            output$statut <- shiny::renderUI(
              shiny::div(class = "text-success",
                shiny::icon("check-circle"),
                " Rapport prêt — téléchargez-le ou envoyez-le par e-mail."))
          }),
          onRejected = promises_sans_risque(function(e) {
            prep_running(FALSE)
            js_btn("btn_preparer", TRUE)
            logger::log_error("[RAPPORTS] worker génération : {conditionMessage(e)}")
            output$statut <- shiny::renderUI(
              shiny::div(class = "text-danger",
                shiny::icon("times-circle"), " Erreur : ", conditionMessage(e)))
          }))
    }, session, titre = "Préparation du rapport impossible",
      contexte = "[RAPPORTS] génération (async)"))

    output$btn_telecharger <- shiny::downloadHandler(
      filename = function() {
        prep_nom() %||% paste0("rapport_malaria_", Sys.Date(), ".docx")
      },
      content = function(file) {
        shiny::req(!is.null(prep_path()))
        file.copy(prep_path(), file, overwrite = TRUE)
      }
    )

    # ── Envoi par e-mail : rapport (pièce jointe) et résultats (corps) ────
    contexte_envoi_email <- function(avec_rapport) {
      d <- tryCatch(df(), error = function(e) NULL)
      if (is.null(d) || nrow(d) == 0) {
        shinyWidgets::sendSweetAlert(session, "Aucune donnée",
          "Importez d'abord des données avant d'envoyer un e-mail.", "warning")
        return(NULL)
      }
      dest <- tryCatch(valider_destinataires(input$email_dest %||% ""),
        error = function(e) {
          shinyWidgets::sendSweetAlert(session, "Destinataires invalides",
            conditionMessage(e), "warning")
          NULL
        })
      if (is.null(dest)) return(NULL)
      cfg <- config_smtp_effective(
        list(smtp_config = config_smtp_saisie_rapports()))
      if (is.null(cfg)) {
        shinyWidgets::sendSweetAlert(session, "SMTP non configuré",
          paste("Renseignez le serveur SMTP dans « Configuration SMTP » ci-contre",
                "(ou les variables MALARIA_SMTP_HOST / MALARIA_SMTP_USER / MALARIA_SMTP_PASS)."),
          "warning")
        return(NULL)
      }
      if (isTRUE(avec_rapport)) {
        path <- prep_path()
        if (is.null(path) || !file.exists(path)) {
          shinyWidgets::sendSweetAlert(session, "Rapport non prêt",
            "Cliquez d'abord sur « Préparer le rapport » avant l'envoi.", "warning")
          return(NULL)
        }
      }
      list(dest = dest, cfg = cfg, d = d)
    }

    corps_resultats_html <- function(note = NULL) {
      d <- tryCatch(df(), error = function(e) NULL)
      al <- tryCatch(alertes(), error = function(e) NULL)
      kp0 <- tryCatch(kpis(), error = function(e) NULL)
      cd0 <- tryCatch(comparaison_data(), error = function(e) NULL)
      bornes <- .bornes_periode_donnees(
        d,
        tryCatch(date_debut(), error = function(e) NULL),
        tryCatch(date_fin(), error = function(e) NULL))
      .construire_corps_resultats(
        titre = input$titre %||% "Rapport de surveillance du paludisme",
        institution = input$institution %||% "",
        auteur = input$auteur %||% "",
        dd = bornes$debut, df_ = bornes$fin,
        kp = kp0, comparaison = cd0, d = d, al = al,
        col_cas = input$col_cas %||% "cas_confirmes",
        col_dec = input$col_deces %||% "deces",
        col_tpr = input$col_tpr %||% "tpr",
        col_dist = input$col_district %||% "district_nom",
        note = note)
    }

    afficher_statut_email <- function(ok, texte) {
      output$statut_email <- shiny::renderUI(
        shiny::div(class = if (isTRUE(ok)) "text-success" else "text-danger",
          shiny::icon(if (isTRUE(ok)) "check-circle" else "times-circle"),
          " ", texte))
    }

    shiny::observeEvent(input$btn_envoyer_rapport, sans_erreur(function() {
      ctx <- contexte_envoi_email(TRUE)
      if (is.null(ctx)) return()
      titre <- input$titre %||% "Rapport de surveillance du paludisme"
      objet <- trimws(input$email_objet %||% "")
      if (!nzchar(objet)) {
        objet <- paste0(titre, " — ", format(Sys.Date(), "%d/%m/%Y"))
      }
      nom <- prep_nom() %||% basename(prep_path())
      corps <- corps_resultats_html(note = paste0(
        "Le rapport « ", nom, " » est joint à cet e-mail."))
      js_btn("btn_envoyer_rapport", FALSE)
      res <- tryCatch({
        envoyer_email(ctx$dest, objet, corps,
                      ctx$cfg$host, ctx$cfg$port,
                      ctx$cfg$user, ctx$cfg$pass,
                      from = ctx$cfg$from,
                      pieces_jointes = prep_path(),
                      securite = ctx$cfg$securite,
                      timeout = 30000)
        TRUE
      }, error = function(e) conditionMessage(e))
      js_btn("btn_envoyer_rapport", TRUE)
      if (isTRUE(res)) {
        txt <- paste0("Rapport envoyé à ", length(ctx$dest),
                      " destinataire(s) via ", ctx$cfg$host, ":", ctx$cfg$port, ".")
        afficher_statut_email(TRUE, txt)
        shinyWidgets::sendSweetAlert(session, "Rapport envoyé", txt, "success")
      } else {
        logger::log_error("[RAPPORTS] envoi e-mail rapport : {res}")
        afficher_statut_email(FALSE, paste0("Échec de l'envoi : ", res))
        shinyWidgets::sendSweetAlert(session, "Échec de l'envoi",
          as.character(res), "error")
      }
    }, session, titre = "Envoi du rapport impossible",
      contexte = "[RAPPORTS] e-mail rapport"))

    shiny::observeEvent(input$btn_envoyer_resultats, sans_erreur(function() {
      ctx <- contexte_envoi_email(FALSE)
      if (is.null(ctx)) return()
      titre <- input$titre %||% "Rapport de surveillance du paludisme"
      objet <- trimws(input$email_objet %||% "")
      if (!nzchar(objet)) {
        objet <- paste0("Résultats — ", titre, " — ", format(Sys.Date(), "%d/%m/%Y"))
      }
      corps <- corps_resultats_html()
      js_btn("btn_envoyer_resultats", FALSE)
      res <- tryCatch({
        envoyer_email(ctx$dest, objet, corps,
                      ctx$cfg$host, ctx$cfg$port,
                      ctx$cfg$user, ctx$cfg$pass,
                      from = ctx$cfg$from,
                      securite = ctx$cfg$securite,
                      timeout = 30000)
        TRUE
      }, error = function(e) conditionMessage(e))
      js_btn("btn_envoyer_resultats", TRUE)
      if (isTRUE(res)) {
        txt <- paste0("Résultats envoyés à ", length(ctx$dest),
                      " destinataire(s) via ", ctx$cfg$host, ":", ctx$cfg$port, ".")
        afficher_statut_email(TRUE, txt)
        shinyWidgets::sendSweetAlert(session, "Résultats envoyés", txt, "success")
      } else {
        logger::log_error("[RAPPORTS] envoi e-mail résultats : {res}")
        afficher_statut_email(FALSE, paste0("Échec de l'envoi : ", res))
        shinyWidgets::sendSweetAlert(session, "Échec de l'envoi",
          as.character(res), "error")
      }
    }, session, titre = "Envoi des résultats impossible",
      contexte = "[RAPPORTS] e-mail résultats"))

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


#' Générer rapport HTML autonome (écriture directe, sans pandoc)
.generer_html <- function(file, d, al, kp, input, date_debut_fn, date_fin_fn) {
  dd  <- tryCatch(date_debut_fn(), error = function(e) Sys.Date() - 365)
  df_ <- tryCatch(date_fin_fn(),   error = function(e) Sys.Date())
  secs <- input$sections %||% character(0)
  has <- function(s) s %in% secs

  esc <- function(x) {
    x <- as.character(x %||% "")
    x[is.na(x)] <- ""
    gsub("&", "&amp;", gsub("<", "&lt;", gsub(">", "&gt;", x, fixed = TRUE),
         fixed = TRUE), fixed = TRUE)
  }
  fmt_date <- function(x) if (length(x) == 1 && !is.na(x)) format(x, "%d/%m/%Y") else "-"
  fmt_num <- function(x) if (length(x) == 1 && !is.na(x)) scales::comma(x) else "-"
  fmt_pct <- function(x) if (length(x) == 1 && !is.na(x)) paste0(x, "%") else "N/D"

  col_cas  <- input$col_cas %||% "cas_confirmes"
  col_dec  <- input$col_deces %||% "deces"
  col_dist <- input$col_district %||% "district_nom"

  bloc <- character(0)
  bloc <- c(bloc, "<!DOCTYPE html>",
    '<html lang="fr"><head><meta charset="utf-8">',
    paste0("<title>", esc(input$titre), "</title>"),
    "<style>",
    "body{font-family:Segoe UI,Helvetica,Arial,sans-serif;margin:40px auto;max-width:900px;padding:0 20px;color:#222}",
    "h1{color:#173340}h2{color:#2980b9;border-bottom:2px solid #2980b9;padding-bottom:4px}",
    "table{border-collapse:collapse;width:100%;margin:12px 0}",
    "th{background:#173340;color:#fff;padding:8px;text-align:left}",
    "td{border:1px solid #ccc;padding:6px 8px}",
    ".meta{color:#666}.footer{color:#999;font-size:12px;text-align:center;margin-top:30px}",
    "</style></head><body>",
    paste0("<h1>", esc(input$titre), "</h1>"),
    paste0('<p class="meta">', esc(input$institution), " — ", esc(input$auteur), "</p>"),
    paste0('<p class="meta">Période : ', fmt_date(dd), " → ", fmt_date(df_),
           " | Généré le ", format(Sys.time(), "%d/%m/%Y %H:%M"), "</p>"))

  if (has("resume")) {
    bloc <- c(bloc, "<h2>Résumé exécutif</h2>", paste0("<p>", esc(input$intro), "</p>"))
    if (!is.null(kp)) {
      bloc <- c(bloc, paste0(
        "<p>Durant la période, ", fmt_num(kp$cas),
        " cas confirmés ont été notifiés dans ", fmt_num(kp$districts),
        " district(s), avec un TPR moyen de ", fmt_pct(kp$tpr), " et ", fmt_num(kp$n_alertes),
        " alerte(s).</p><ul>"))
      for (ct in rapport_interpretation_auto(kp, d, al, col_cas, col_dec,
                                             input$col_tpr %||% "tpr", col_dist))
        bloc <- c(bloc, paste0("<li>", esc(ct), "</li>"))
      bloc <- c(bloc, "</ul>")
    }
  }

  if (has("kpi") && !is.null(kp)) {
    lignes <- paste0(
      "<tr><td>", esc(c("Cas confirmés", "Décès", "Hospitalisés", "TPR moyen (%)",
                        "Létalité (CFR %)", "Districts touchés", "Alertes actives")),
      "</td><td>", esc(c(fmt_num(kp$cas), fmt_num(kp$deces), fmt_num(kp$hosp),
                         fmt_pct(kp$tpr), fmt_pct(kp$cfr),
                         fmt_num(kp$districts), fmt_num(kp$n_alertes))),
      "</td></tr>")
    bloc <- c(bloc, "<h2>Indicateurs clés</h2>",
      "<table><tr><th>Indicateur</th><th>Valeur</th></tr>",
      lignes, "</table>")
  }

  if (has("districts") && is.data.frame(d) && nrow(d) > 0 &&
      col_dist %in% names(d) && col_cas %in% names(d)) {
    sum_safe <- function(x) {
      x <- suppressWarnings(as.numeric(x))
      if (length(x) == 0 || all(is.na(x))) return(NA_real_)
      sum(x, na.rm = TRUE)
    }
    top <- d |>
      dplyr::group_by(.data[[col_dist]]) |>
      dplyr::summarise(Cas = sum_safe(.data[[col_cas]]),
                       Deces = if (col_dec %in% names(d))
                         sum_safe(.data[[col_dec]]) else NA_real_,
                       .groups = "drop") |>
      dplyr::arrange(dplyr::desc(Cas)) |> head(10)
    lignes <- paste0("<tr><td>", esc(top[[1]]), "</td><td>",
                     vapply(top$Cas, fmt_num, character(1)),
                     "</td><td>",
                     vapply(top$Deces, fmt_num, character(1)), "</td></tr>")
    bloc <- c(bloc, "<h2>Analyse par district (Top 10)</h2>",
      "<table><tr><th>District</th><th>Cas confirmés</th><th>Décès</th></tr>",
      lignes, "</table>")
  }

  if (has("alertes") && is.data.frame(al) && nrow(al) > 0) {
    bloc <- c(bloc, "<h2>Alertes</h2>",
      paste0("<p>", nrow(al), " alerte(s) enregistrée(s) sur la période.</p>"))
  }

  if (has("reco")) {
    bloc <- c(bloc, "<h2>Recommandations OMS</h2><ul>")
    reco <- if (!is.null(kp))
      recommandations_oms_dynamiques(kp, d, al, col_cas,
                                     input$col_tpr %||% "tpr", col_dist)
    else character(0)
    if (!length(reco)) reco <- c(
      "Maintenir le TPR en dessous de 5% (cible OMS 2030).",
      "Renforcer la couverture en moustiquaires imprégnées (> 80%).",
      "Assurer l'accès au traitement dans les 24h après diagnostic.",
      "Intensifier la surveillance dans les districts à haut risque.")
    for (r in reco) bloc <- c(bloc, paste0("<li>", esc(r), "</li>"))
    bloc <- c(bloc, "</ul>")
  }

  bloc <- c(bloc,
    paste0('<p class="footer">Rapport généré par Malaria AI Decision System — ',
           format(Sys.time(), "%d/%m/%Y %H:%M"), "</p></body></html>"))
  writeLines(bloc, file, useBytes = TRUE)
  invisible(NULL)
}
