# =============================================================================
# R/mod_notifications.R
# Module Alertes & Notifications Automatiques — Email · SMS · Webhook
# Malaria AI Decision System
# =============================================================================

# ---------------------------------------------------------------------------
# MOTEUR D'ENVOI
# ---------------------------------------------------------------------------
# envoyer_email() et la configuration SMTP sont définies dans R/utils_email.R

#' Envoyer un SMS via Twilio REST API
envoyer_sms <- function(numero, message,
                         account_sid, auth_token, from_number) {
  url  <- glue::glue(
    "https://api.twilio.com/2010-04-01/Accounts/{account_sid}/Messages.json"
  )
  resp <- httr2::request(url) |>
    httr2::req_auth_basic(account_sid, auth_token) |>
    httr2::req_body_form(To = numero, From = from_number, Body = message) |>
    httr2::req_perform()
  httr2::resp_status(resp) == 201L
}

#' Envoyer un message Slack/Teams via Webhook
envoyer_webhook <- function(webhook_url, message, titre = "Alerte Paludisme") {
  payload <- jsonlite::toJSON(list(
    text        = titre,
    attachments = list(list(text = message, color = "#c0392b"))
  ), auto_unbox = TRUE)

  resp <- httr2::request(webhook_url) |>
    httr2::req_headers(`Content-Type` = "application/json") |>
    httr2::req_body_raw(payload) |>
    httr2::req_perform()
  httr2::resp_status(resp) < 400L
}

#' Construire le corps HTML d'une alerte épidémique
construire_corps_alerte <- function(titre, indicateurs, districts,
                                     recommandations = NULL) {
  glue::glue("
    <html><body style='font-family:Arial,sans-serif;'>
    <div style='background:#c0392b;color:white;padding:20px;'>
      <h2>🦟 {titre}</h2>
      <p>Généré le {format(Sys.time(), '%d/%m/%Y à %H:%M')}</p>
    </div>
    <div style='padding:20px;'>
      <h3>Indicateurs clés</h3>
      <table border='1' cellpadding='8' width='100%'>
        <tr style='background:#f0f0f0;'>
          <th>Indicateur</th><th>Valeur</th><th>Seuil</th>
        </tr>
        {paste(indicateurs, collapse='')}
      </table>
      <h3>Districts concernés</h3>
      <p>{paste(districts, collapse=', ')}</p>
      {if (!is.null(recommandations))
        paste0('<h3>Recommandations</h3><ul>',
               paste0('<li>', recommandations, '</li>', collapse=''),
               '</ul>') else ''}
    </div>
    <div style='background:#ecf0f1;padding:10px;font-size:12px;'>
      Malaria AI Decision System — Système d'alerte automatique
    </div>
    </body></html>
  ")
}


# ===========================================================================
# UI
# ===========================================================================

#' UI du module Notifications
#' @param id Namespace
#' @export
mod_notifications_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::fluidRow(
      # ── Configuration ────────────────────────────────────────────────────
      shiny::column(4,
        bs4Dash::bs4Card(
          title = shiny::tagList(
            shiny::icon("cog"), " Configuration des alertes"),
          status = "primary", solidHeader = TRUE, width = 12,

          bs4Dash::bs4TabCard(
            id = ns("cfg_tabs"), width = 12,

            # ── Email ─────────────────────────────────────────────────────
            shiny::tabPanel(
              title = shiny::tagList(shiny::icon("envelope"), " Email"),
              shiny::textAreaInput(
                ns("email_dest"),
                "Destinataires (un par ligne)",
                rows = 3,
                placeholder = "dr.responsable@sante.gov\ncoordonnateur@pnlp.org"
              ),
              shiny::textInput(ns("smtp_host"), "Serveur SMTP",
                               "smtp.gmail.com"),
              shiny::numericInput(ns("smtp_port"), "Port", 587),
              shiny::selectInput(
                ns("smtp_securite"), "Sécurité",
                choices = c(
                  "STARTTLS (port 587)" = "starttls",
                  "SSL/TLS (port 465)"  = "ssl",
                  "Aucune (relais local)" = "aucune"),
                selected = "starttls"),
              shiny::textInput(ns("smtp_user"), "Utilisateur SMTP"),
              shiny::passwordInput(ns("smtp_pass"), "Mot de passe"),
              shiny::textInput(ns("smtp_from"), "Expéditeur (From)",
                               placeholder = "par défaut : utilisateur SMTP"),
              shiny::actionButton(ns("btn_test_email"),
                "Tester l'email", class = "btn-info btn-sm")
            ),

            # ── SMS / Twilio ───────────────────────────────────────────────
            shiny::tabPanel(
              title = shiny::tagList(shiny::icon("mobile-alt"), " SMS"),
              shiny::textAreaInput(
                ns("sms_numbers"),
                "Numéros (un par ligne, format +XXX...)",
                rows = 3,
                placeholder = "+237690000000\n+237677000000"
              ),
              shiny::textInput(ns("twilio_sid"),   "Twilio Account SID"),
              shiny::passwordInput(ns("twilio_token"), "Auth Token"),
              shiny::textInput(ns("twilio_from"),  "Numéro expéditeur",
                               "+1234567890"),
              shiny::actionButton(ns("btn_test_sms"),
                "Tester SMS", class = "btn-info btn-sm")
            ),

            # ── Webhook ────────────────────────────────────────────────────
            shiny::tabPanel(
              title = shiny::tagList(shiny::icon("link"), " Webhook"),
              shiny::textInput(
                ns("webhook_url"),
                "URL Webhook (Slack/Teams/personnalisé)",
                placeholder = "https://hooks.slack.com/services/..."
              ),
              shiny::actionButton(ns("btn_test_wh"),
                "Tester le webhook", class = "btn-info btn-sm")
            )
          )
        )
      ),

      # ── Seuils d'alerte ───────────────────────────────────────────────────
      shiny::column(4,
        bs4Dash::bs4Card(
          title = shiny::tagList(
            shiny::icon("sliders"), " Seuils déclencheurs"),
          status = "warning", solidHeader = TRUE, width = 12,

          shiny::h6("Seuils épidémiologiques"),
          shiny::numericInput(ns("seuil_tpr"),
            "TPR (%) — alerte si supérieur à :", 25, 0, 100, step = 5),
          shiny::numericInput(ns("seuil_deces"),
            "Décès hebdomadaires — alerte si supérieur à :", 5, 0, 500),
          shiny::hr(),
          shiny::h6("Canaux à activer"),
          shiny::checkboxInput(ns("notif_email"), "Email", TRUE),
          shiny::checkboxInput(ns("notif_sms"),   "SMS",   FALSE),
          shiny::checkboxInput(ns("notif_wh"),    "Webhook", FALSE)
          # Pas de virgule en fin d'appel : argument vide, refusé au rendu de
          # bs4Dash::bs4Card (tout l'onglet Notifications disparaissait).
        )
      ),

      # ── Statut & historique ───────────────────────────────────────────────
      shiny::column(4,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("bell"), " Statut des alertes"),
          status = "danger", solidHeader = TRUE, width = 12,
          shiny::uiOutput(ns("statut_alertes")),
          shiny::hr(),
          shiny::actionButton(
            ns("btn_envoyer_maintenant"),
            shiny::tagList(shiny::icon("paper-plane"),
                           " Envoyer les alertes maintenant"),
            class = "btn-danger btn-block btn-lg"
          )
        )
      )
    ),

    # ── Journal des notifications ──────────────────────────────────────────
    shiny::fluidRow(
      shiny::column(12,
        bs4Dash::bs4Card(
          title = shiny::tagList(
            shiny::icon("history"), " Journal des notifications envoyées"),
          status = "secondary", solidHeader = FALSE, width = 12,
          DT::DTOutput(ns("journal_table"))
        )
      )
    )
  )
}


# ===========================================================================
# SERVER
# ===========================================================================

#' Serveur du module Notifications
#' @param id Namespace
#' @param df Reactive — tibble de cas
#' @param alertes Reactive — tibble des alertes
#' @param rv_global ReactiveValues global
#' @param con Connexion DBI
#' @export
mod_notifications_server <- function(id, df, alertes, rv_global = NULL, con) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── Configuration SMTP : partagée (rv_global) puis variables d'env ────
    config_smtp_saisie <- function() {
      list(
        host = trimws(input$smtp_host %||% ""),
        port = suppressWarnings(as.integer(input$smtp_port %||% 587)),
        user = input$smtp_user %||% "",
        pass = input$smtp_pass %||% "",
        from = trimws(input$smtp_from %||% ""),
        securite = input$smtp_securite %||% "starttls",
        source = "notifications"
      )
    }

    # Pré-remplissage : configuration partagée déjà saisie (Rapports) ou env
    cfg_rv <- if (!is.null(rv_global)) {
      tryCatch(config_smtp_normaliser(rv_global$smtp_config),
               error = function(e) NULL)
    } else NULL
    cfg_init <- cfg_rv %||% config_smtp_env()
    if (nzchar(cfg_init$host)) {
      shiny::updateTextInput(session, "smtp_host", value = cfg_init$host)
      shiny::updateNumericInput(session, "smtp_port", value = cfg_init$port)
      shiny::updateSelectInput(session, "smtp_securite", selected = cfg_init$securite)
      if (nzchar(cfg_init$user)) shiny::updateTextInput(session, "smtp_user", value = cfg_init$user)
      if (nzchar(cfg_init$pass)) shiny::updateTextInput(session, "smtp_pass", value = cfg_init$pass)
      if (nzchar(cfg_init$from)) shiny::updateTextInput(session, "smtp_from", value = cfg_init$from)
    }

    shiny::observeEvent(input$smtp_securite, {
      port <- switch(input$smtp_securite %||% "starttls",
                     ssl = 465, aucune = 25, 587)
      shiny::updateNumericInput(session, "smtp_port", value = port)
    }, ignoreInit = TRUE)

    shiny::observe({
      if (!is.null(rv_global)) {
        rv_global$smtp_config <- config_smtp_saisie()
      }
    })

    # Journal local
    journal <- shiny::reactiveVal(tibble::tibble(
      horodatage = as.POSIXct(character()),
      canal      = character(),
      destinataire = character(),
      sujet      = character(),
      statut     = character()
    ))

    # ── Évaluation automatique des seuils ─────────────────────────────────
    conditions_alerte <- shiny::reactive({
      d <- df()
      if (!is.data.frame(d) || nrow(d) == 0)
        return(list(alerte = FALSE, raisons = character(),
                    indisponibles = "Aucune donnée chargée."))

      raisons <- character()
      indisponibles <- character()
      seuil_tpr_val <- input$seuil_tpr %||% 25
      seuil_dec_val <- input$seuil_deces %||% 5

      # TPR : uniquement si la colonne existe et contient au moins une valeur
      if ("tpr" %in% names(d) && any(!is.na(d$tpr))) {
        tpr_act <- mean(suppressWarnings(as.numeric(d$tpr)), na.rm = TRUE) * 100
        if (is.finite(tpr_act) && tpr_act > seuil_tpr_val)
          raisons <- c(raisons, glue::glue(
            "TPR = {round(tpr_act,1)}% (seuil : {seuil_tpr_val}%)"))
      } else {
        indisponibles <- c(indisponibles,
          "TPR (colonne tpr absente ou vide)")
      }

      # Décès dernière semaine : exige les colonnes date et deces renseignées
      if (!all(c("date", "deces") %in% names(d))) {
        manq <- setdiff(c("date", "deces"), names(d))
        indisponibles <- c(indisponibles, paste0(
          "Décès sur 7 jours (", paste(manq, collapse = ", "), " absent)"))
      } else {
        dates <- suppressWarnings(as.Date(d$date))
        dec <- suppressWarnings(as.numeric(d$deces))
        ok <- !is.na(dates) & !is.na(dec)
        if (!any(ok)) {
          indisponibles <- c(indisponibles,
            "Décès sur 7 jours (date ou deces non renseignés)")
        } else {
          n_dec <- sum(dec[ok & dates >= Sys.Date() - 7], na.rm = TRUE)
          if (n_dec > seuil_dec_val)
            raisons <- c(raisons, glue::glue(
              "{n_dec} décès cette semaine (seuil : {seuil_dec_val})"))
        }
      }

      list(alerte = length(raisons) > 0, raisons = raisons,
           indisponibles = indisponibles)
    })

    # ── Statut visuel ──────────────────────────────────────────────────────
    output$statut_alertes <- shiny::renderUI({
      cond <- conditions_alerte()
      indispo <- cond$indisponibles %||% character(0)
      if (cond$alerte) {
        shiny::tagList(
          shiny::div(
            class = "alert alert-danger",
            shiny::icon("exclamation-triangle"),
            shiny::strong(" ALERTE ACTIVE"),
            shiny::br(),
            lapply(cond$raisons, function(r)
              shiny::div(shiny::icon("arrow-right"), " ", r))
          ),
          if (length(indispo)) {
            shiny::div(class = "alert alert-warning",
              shiny::icon("triangle-exclamation"),
              shiny::strong(" Indicateurs non évaluables : "),
              paste(indispo, collapse = " ; "))
          }
        )
      } else if (length(indispo)) {
        shiny::div(
          class = "alert alert-warning",
          shiny::icon("triangle-exclamation"),
          shiny::strong(" Alerte non évaluable pour : "),
          paste(indispo, collapse = " ; "),
          shiny::br(),
          "Aucune conclusion « sous les seuils » n'est tirée pour ces indicateurs."
        )
      } else {
        shiny::div(
          class = "alert alert-success",
          shiny::icon("check-circle"),
          " Tous les indicateurs mesurables sont sous les seuils"
        )
      }
    })

    # ── Envoi immédiat ────────────────────────────────────────────────────
    shiny::observeEvent(input$btn_envoyer_maintenant, sans_erreur(function() {
      cond <- conditions_alerte()
      d    <- df()

      if (!isTRUE(cond$alerte)) {
        shinyWidgets::sendSweetAlert(
          session, "Aucune alerte",
          "Tous les indicateurs mesurables sont sous les seuils (ou non évaluables) : aucun envoi effectué.",
          "info")
        return()
      }

      districts_alerts <- if (all(c("district_nom", "tpr") %in% names(d))) {
        d |>
          dplyr::group_by(district_nom) |>
          dplyr::summarise(
            tpr = if (all(is.na(tpr))) NA_real_ else mean(tpr, na.rm = TRUE),
            .groups = "drop") |>
          dplyr::filter(!is.na(tpr) & tpr > (input$seuil_tpr %||% 25) / 100) |>
          dplyr::pull(district_nom)
      } else character(0)
      districts_txt <- if (length(districts_alerts) > 0)
        paste(head(districts_alerts, 5), collapse = ", ") else
        "N/D (colonne tpr ou district_nom absente ou aucune valeur au-dessus du seuil)"

      titre <- glue::glue(
        "[ALERTE PALUDISME] {format(Sys.Date(), '%d/%m/%Y')}")
      message_txt <- glue::glue(
        "ALERTE PALUDISME — {format(Sys.Date(), '%d/%m/%Y %H:%M')}\n\n",
        "Raisons : {paste(cond$raisons, collapse = '; ')}\n",
        "Districts : {districts_txt}\n",
        "Source : Malaria AI Decision System"
      )

      # Captures pour le worker (valeurs ordinaires uniquement)
      dests_email <- character(0)
      if (isTRUE(input$notif_email)) {
        dests_email <- parser_destinataires(input$email_dest %||% "")
      }
      cfg_email <- config_smtp_effective(
        list(smtp_config = config_smtp_saisie())) %||%
        config_smtp_saisie()
      tpr_moyen <- if ("tpr" %in% names(d) && any(!is.na(d$tpr)))
        mean(suppressWarnings(as.numeric(d$tpr)), na.rm = TRUE) else NA_real_
      seuil_txt <- input$seuil_tpr %||% 25
      numeros_sms <- character(0)
      if (isTRUE(input$notif_sms) && nzchar(input$twilio_sid %||% "") &&
          nzchar(input$sms_numbers %||% "")) {
        numeros_sms <- trimws(strsplit(input$sms_numbers, "\n")[[1]])
        numeros_sms <- numeros_sms[nzchar(numeros_sms)]
      }
      cfg_sms <- list(sid = input$twilio_sid %||% "", tok = input$twilio_token %||% "",
                      from = input$twilio_from %||% "")
      cfg_wh <- list(actif = isTRUE(input$notif_wh) && nzchar(input$webhook_url %||% ""),
                     url = input$webhook_url %||% "")

      shinyjs::disable("btn_envoyer_maintenant")
      future_promise_isole({
        lignes <- list()
        ajout_ligne <- function(canal, dest, sujet, statut) {
          lignes[[length(lignes) + 1]] <<- tibble::tibble(
            horodatage = Sys.time(), canal = canal, destinataire = dest,
            sujet = sujet, statut = statut)
        }

        # Email
        if (length(dests_email) > 0) {
          ok <- tryCatch({
            if (!requireNamespace("mailR", quietly = TRUE)) {
              # Aucun email n'est parti : statut d'échec explicite (jamais « Envoyé »)
              logger::log_info(paste0(
                "Email non envoyé (package mailR non installé) vers ",
                paste(dests_email, collapse = ",")))
              "Package mailR non installé - email non envoyé"
            } else {
              tpr_html <- if (is.finite(tpr_moyen))
                paste0(round(tpr_moyen * 100, 1), "%") else "N/D"
              indicateurs_html <- paste0(
                "<tr><td>TPR</td><td>", tpr_html,
                "</td><td>", seuil_txt, "%</td></tr>")
              corps <- construire_corps_alerte(
                titre, indicateurs_html, districts_alerts,
                c("Renforcer la distribution MII",
                  "Activer les équipes d'intervention rapide"))
              envoyer_email(dests_email, titre, corps,
                            cfg_email$host, cfg_email$port,
                            cfg_email$user, cfg_email$pass,
                            from = cfg_email$from,
                            securite = cfg_email$securite)
              TRUE
            }
          }, error = function(e) conditionMessage(e))
          ajout_ligne("Email", paste(dests_email, collapse = ", "), titre,
                      if (isTRUE(ok)) "✓ Envoyé" else paste("✗", ok))
        }

        # SMS
        for (num in numeros_sms) {
          ok <- tryCatch(
            envoyer_sms(num, substr(message_txt, 1, 160),
                        cfg_sms$sid, cfg_sms$tok, cfg_sms$from),
            error = function(e) conditionMessage(e)
          )
          ajout_ligne("SMS", num, "Alerte paludisme",
                      if (isTRUE(ok)) "✓ Envoyé" else paste("✗", ok))
        }

        # Webhook
        if (isTRUE(cfg_wh$actif)) {
          ok <- tryCatch(
            envoyer_webhook(cfg_wh$url, message_txt, titre),
            error = function(e) conditionMessage(e)
          )
          ajout_ligne("Webhook", cfg_wh$url, titre,
                      if (isTRUE(ok)) "✓ Envoyé" else paste("✗", ok))
        }

        lignes
      }, seed = TRUE) |>
        promises::then(
          onFulfilled = promises_sans_risque(function(lignes) {
            shinyjs::enable("btn_envoyer_maintenant")
            if (length(lignes)) {
              lignes_df <- dplyr::bind_rows(lignes)
              journal(dplyr::bind_rows(journal(), lignes_df))
              n_ok <- sum(grepl("^✓", lignes_df$statut))
              n_ko <- nrow(lignes_df) - n_ok
              if (n_ok > 0 && n_ko == 0) {
                shinyWidgets::sendSweetAlert(
                  session, "Notifications envoyées",
                  glue::glue("{n_ok} envoi(s) réussi(s) via les canaux configurés."),
                  "success"
                )
              } else if (n_ok > 0) {
                shinyWidgets::sendSweetAlert(
                  session, "Envois partiels",
                  glue::glue("{n_ok} envoi(s) réussi(s), {n_ko} échec(s). Consultez le journal."),
                  "warning"
                )
              } else {
                shinyWidgets::sendSweetAlert(
                  session, "Aucun envoi réussi",
                  glue::glue("{n_ko} échec(s). Consultez le journal pour le détail."),
                  "error"
                )
              }
            } else {
              shinyWidgets::sendSweetAlert(
                session, "Aucune notification envoyée",
                "Aucun canal actif n'est configuré (email, SMS ou webhook).",
                "info"
              )
            }
          }),
          onRejected = promises_sans_risque(function(e) {
            shinyjs::enable("btn_envoyer_maintenant")
            logger::log_error("[NOTIF] worker envoi : {conditionMessage(e)}")
            shiny::showNotification(
              paste("Erreur d'envoi :", conditionMessage(e)), type = "error")
          })
        )
    }, session, titre = "Envoi des notifications impossible",
      contexte = "[NOTIF] envoi (async)"))

    # ── Test réel de la configuration e-mail ──────────────────────────────
    shiny::observeEvent(input$btn_test_email, sans_erreur(function() {
      dest <- tryCatch(valider_destinataires(input$email_dest %||% ""),
        error = function(e) {
          shinyWidgets::sendSweetAlert(session, "Test email impossible",
            conditionMessage(e), "warning")
          NULL
        })
      if (is.null(dest)) return()

      cfg <- config_smtp_effective(list(smtp_config = config_smtp_saisie()))
      if (is.null(cfg)) {
        shinyWidgets::sendSweetAlert(session, "SMTP non configuré",
          paste("Renseignez le serveur SMTP (ou MALARIA_SMTP_HOST / USER / PASS)",
                "avant de tester l'envoi."), "warning")
        return()
      }
      sujet <- "Test de configuration e-mail — Malaria AI Decision System"
      corps <- paste0(
        "<html><body style='font-family:Arial,sans-serif;'>",
        "<h3>Test de configuration SMTP</h3>",
        "<p>Cet e-mail confirme que l'envoi fonctionne depuis Malaria AI Decision System.</p>",
        "<ul><li>Serveur : ", .html_echapper(cfg$host), ":", cfg$port, "</li>",
        "<li>Sécurité : ", .html_echapper(cfg$securite), "</li>",
        "<li>Envoyé le : ", format(Sys.time(), "%d/%m/%Y %H:%M:%S"), "</li></ul>",
        "</body></html>"
      )

      shinyjs::disable("btn_test_email")
      res <- tryCatch({
        envoyer_email(dest, sujet, corps, cfg$host, cfg$port,
                      cfg$user, cfg$pass, from = cfg$from,
                      securite = cfg$securite, timeout = 20000)
        TRUE
      }, error = function(e) conditionMessage(e))
      shinyjs::enable("btn_test_email")

      if (isTRUE(res)) {
        shinyWidgets::sendSweetAlert(
          session, "E-mail de test envoyé",
          paste0("Message envoyé à ", paste(dest, collapse = ", "),
                 " via ", cfg$host, ":", cfg$port, "."),
          "success")
      } else {
        shinyWidgets::sendSweetAlert(session, "Échec de l'envoi",
          as.character(res), "error")
      }
    }, session, titre = "Test email impossible", contexte = "[NOTIF] test email"))

    shiny::observeEvent(input$btn_test_sms, sans_erreur(function() {
      shinyWidgets::sendSweetAlert(
        session, "Test SMS",
        "Nécessite un compte Twilio actif.",
        "info"
      )
    }, session, titre = "Test SMS impossible", contexte = "[NOTIF] test SMS"))

    shiny::observeEvent(input$btn_test_wh, sans_erreur(function() {
      if (!nzchar(input$webhook_url %||% "")) return()
      ok <- tryCatch(
        envoyer_webhook(input$webhook_url,
                        "Test de connexion — Malaria AI Decision System",
                        "Test Webhook"),
        error = function(e) e$message
      )
      shinyWidgets::sendSweetAlert(
        session,
        title = if (isTRUE(ok)) "Webhook OK" else "Erreur",
        text  = if (isTRUE(ok)) "Message envoyé avec succès." else ok,
        type  = if (isTRUE(ok)) "success" else "error"
      )
    }, session, titre = "Test webhook impossible", contexte = "[NOTIF] test webhook"))

    # ── Journal ────────────────────────────────────────────────────────────
    output$journal_table <- DT::renderDT({
      j <- journal()
      if (nrow(j) == 0) {
        return(DT::datatable(
          data.frame(Message = "Aucune notification envoyée."),
          options = list(dom = "t"), rownames = FALSE
        ))
      }
      j <- j |> dplyr::arrange(dplyr::desc(horodatage)) |>
        dplyr::mutate(
          horodatage = format(horodatage, "%d/%m/%Y %H:%M:%S"))
      DT::datatable(j,
                    options = list(pageLength = 15, scrollX = TRUE),
                    rownames = FALSE) |>
        DT::formatStyle(
          "statut",
          color = DT::styleEqual(
            c("✓ Envoyé"), c("#155724")),
          fontWeight = "bold"
        )
    })
  })
}
