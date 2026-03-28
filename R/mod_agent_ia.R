# =============================================================================
# R/mod_agent_ia.R
# Module IA — Interface conversationnelle avec SuperAgentV4
# Malaria AI Decision System
# =============================================================================
# Fonctionnalités :
#   - Saisie de clé API Gemini (stockée en session, jamais persistée)
#   - Chat avec l'agent et contexte des données courantes
#   - Sélection de la profondeur d'analyse
#   - Rendu Markdown de la réponse
#   - Indicateurs de qualité (score, durée, tokens)
#   - Historique des analyses persisté en SQLite
# =============================================================================


# =============================================================================
# UI
# =============================================================================

#' UI du module Agent IA
#' @param id Namespace Shiny
#' @export
mod_agent_ia_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(

    # CSS spécifique au module
    shiny::tags$style(shiny::HTML(sprintf("
      #%s .chat-bubble-user {
        background: #1a5276;
        color: white;
        border-radius: 18px 18px 4px 18px;
        padding: 12px 16px;
        margin: 6px 0;
        max-width: 80%%;
        margin-left: auto;
        word-wrap: break-word;
      }
      #%s .chat-bubble-agent {
        background: #f4f6f7;
        color: #2c3e50;
        border-left: 4px solid #c0392b;
        border-radius: 4px 18px 18px 18px;
        padding: 14px 16px;
        margin: 6px 0;
        max-width: 92%%;
        word-wrap: break-word;
      }
      #%s .chat-meta {
        font-size: 0.78rem;
        color: #95a5a6;
        margin-top: 4px;
        margin-bottom: 12px;
      }
      #%s .chat-container {
        height: 460px;
        overflow-y: auto;
        padding: 10px 6px;
        border: 1px solid #dee2e6;
        border-radius: 8px;
        background: #fff;
      }
      #%s .score-badge {
        display: inline-block;
        padding: 2px 8px;
        border-radius: 12px;
        font-weight: 600;
        font-size: 0.8rem;
      }
    ", ns(""), ns(""), ns(""), ns(""), ns(""))))
    ,

    shiny::fluidRow(

      # ── Panneau de configuration ────────────────────────────────────────
      shiny::column(3,
        bs4Dash::bs4Card(
          title       = shiny::tagList(shiny::icon("robot"), " Configuration IA"),
          status      = "danger",
          solidHeader = TRUE,
          width       = 12,
          collapsible = TRUE,

          shiny::passwordInput(
            ns("api_key"),
            "Clé API Gemini",
            placeholder = "AIza..."
          ),

          shiny::div(
            style = "margin-bottom: 4px; font-size: 0.82rem; color: #7f8c8d;",
            shiny::tags$a(
              href   = "https://aistudio.google.com/apikey",
              target = "_blank",
              shiny::icon("external-link-alt"), " Obtenir une clé gratuite"
            )
          ),

          shiny::hr(),

          shinyWidgets::pickerInput(
            ns("depth"),
            shiny::tagList(shiny::icon("layer-group"), " Profondeur d'analyse"),
            choices = c(
              "Rapide (~15 s)"     = "rapide",
              "Standard (~30 s)"   = "standard",
              "Profonde (~60 s)"   = "profonde",
              "Recherche (~2 min)" = "recherche"
            ),
            selected = "standard",
            options  = shinyWidgets::pickerOptions(style = "btn-outline-danger btn-sm")
          ),

          shiny::hr(),

          shiny::checkboxInput(
            ns("use_data"),
            shiny::tagList(shiny::icon("database"), " Inclure les données actuelles"),
            value = TRUE
          ),

          shiny::hr(),

          shiny::actionButton(
            ns("clear_chat"),
            shiny::tagList(shiny::icon("trash"), " Effacer le chat"),
            class = "btn-outline-secondary btn-sm btn-block"
          ),

          shiny::br(),

          shiny::actionButton(
            ns("show_history"),
            shiny::tagList(shiny::icon("history"), " Voir l'historique"),
            class = "btn-outline-primary btn-sm btn-block"
          )
        ),

        # ── État de connexion ──────────────────────────────────────────────
        bs4Dash::bs4Card(
          title  = shiny::tagList(shiny::icon("info-circle"), " Statut"),
          status = "secondary",
          width  = 12,

          shiny::uiOutput(ns("status_panel"))
        )
      ),

      # ── Fenêtre de chat ─────────────────────────────────────────────────
      shiny::column(9,
        bs4Dash::bs4Card(
          title       = shiny::tagList(
            shiny::icon("comments"), " Assistant IA épidémiologique — Gemini"
          ),
          status      = "primary",
          solidHeader = TRUE,
          width       = 12,

          # Zone de messages
          shiny::div(
            id    = ns("chat_container"),
            class = "chat-container",
            shiny::uiOutput(ns("chat_messages"))
          ),

          shiny::br(),

          # Barre de saisie
          shiny::fluidRow(
            shiny::column(10,
              shiny::textAreaInput(
                ns("user_query"),
                label       = NULL,
                placeholder = paste(
                  "Ex : Quels districts ont un TPR > 15% ce mois ?",
                  "Quelles interventions recommandez-vous ?",
                  sep = "\n"
                ),
                rows  = 3,
                width = "100%"
              )
            ),
            shiny::column(2,
              shiny::br(),
              shiny::actionButton(
                ns("send"),
                shiny::tagList(shiny::icon("paper-plane"), " Envoyer"),
                class = "btn-danger btn-block",
                style = "margin-top: 4px;"
              ),
              shiny::br(),
              shiny::actionButton(
                ns("example_btn"),
                shiny::tagList(shiny::icon("lightbulb"), " Exemple"),
                class = "btn-outline-warning btn-sm btn-block"
              )
            )
          ),

          # Spinner pendant la génération
          waiter::waiterOutput(ns("loading")),

          # Raccourcis de questions suggérées
          shiny::div(
            style = "margin-top: 6px;",
            shiny::p(shiny::strong("Questions suggérées :"), style = "font-size:0.85rem; margin-bottom:4px;"),
            shiny::div(
              style = "display:flex; flex-wrap:wrap; gap:6px;",
              lapply(
                list(
                  list(label = "Situation actuelle",
                       q = "Donne-moi un résumé de la situation épidémiologique actuelle."),
                  list(label = "Hotspots",
                       q = "Quels sont les districts à haut risque et pourquoi ?"),
                  list(label = "Tendances",
                       q = "Analyse les tendances temporelles des cas de paludisme."),
                  list(label = "Recommandations OMS",
                       q = "Quelles interventions recommandes-tu selon les standards OMS ?"),
                  list(label = "Prévisions",
                       q = "Donne une prévision des cas pour les 4 prochaines semaines.")
                ),
                function(item) {
                  shiny::actionButton(
                    ns(paste0("sugg_", gsub(" ", "_", item$label))),
                    item$label,
                    class      = "btn-outline-secondary btn-sm",
                    `data-q`   = item$q,
                    onclick    = sprintf(
                      "document.getElementById('%s').value = '%s';",
                      ns("user_query"),
                      gsub("'", "\\\\'", item$q)
                    )
                  )
                }
              )
            )
          )
        ),

        # ── Résultats détaillés (dernière analyse) ─────────────────────────
        shiny::uiOutput(ns("last_result_details"))
      )
    ),

    # ── Modal historique ──────────────────────────────────────────────────
    shiny::div(
      id    = ns("history_panel"),
      style = "display:none;",
      bs4Dash::bs4Card(
        title  = shiny::tagList(shiny::icon("history"), " Historique des analyses"),
        status = "secondary",
        width  = 12,
        DT::DTOutput(ns("history_table"))
      )
    )
  )
}


# =============================================================================
# SERVER
# =============================================================================

#' Server du module Agent IA
#'
#' @param id     Namespace Shiny
#' @param r_data reactive() renvoyant un data.frame épidémiologique courant
#'               (peut être NULL si aucune donnée n'est chargée)
#' @export
mod_agent_ia_server <- function(id, r_data = shiny::reactive(NULL)) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── État réactif ─────────────────────────────────────────────────────
    rv <- shiny::reactiveValues(
      agent      = NULL,    # instance SuperAgentV4
      messages   = list(),  # historique chat affiché
      last_result = NULL,   # dernière analyse complète
      is_loading = FALSE
    )

    # ── Initialisation de l'agent dès qu'une clé est fournie ─────────────
    shiny::observeEvent(input$api_key, {
      key <- trimws(input$api_key)
      if (nchar(key) < 20) {
        rv$agent <- NULL
        return()
      }
      rv$agent <- tryCatch(
        SuperAgentV4$new(api_key = key),
        error = function(e) {
          shinyWidgets::sendSweetAlert(
            session, title = "Erreur d'initialisation",
            text = conditionMessage(e), type = "error"
          )
          NULL
        }
      )
    }, ignoreInit = TRUE)

    # ── Statut ────────────────────────────────────────────────────────────
    output$status_panel <- shiny::renderUI({
      if (is.null(rv$agent)) {
        shiny::div(
          shiny::span(shiny::icon("times-circle", style = "color:#c0392b;"),
                      " Agent non connecté"),
          shiny::br(),
          shiny::small("Renseignez votre clé API Gemini.", style = "color:#7f8c8d;")
        )
      } else {
        data_ok <- !is.null(r_data()) && nrow(r_data()) > 0
        shiny::tagList(
          shiny::span(shiny::icon("check-circle", style = "color:#27ae60;"),
                      " Agent connecté"),
          shiny::br(),
          shiny::span(
            if (data_ok) shiny::icon("database", style = "color:#2980b9;")
            else         shiny::icon("exclamation-triangle", style = "color:#f39c12;"),
            if (data_ok) paste(" Données :", nrow(r_data()), "observations")
            else         " Aucune donnée chargée"
          )
        )
      }
    })

    # ── Rendu du chat ─────────────────────────────────────────────────────
    output$chat_messages <- shiny::renderUI({
      msgs <- rv$messages
      if (length(msgs) == 0) {
        return(shiny::div(
          style = "text-align:center; padding:40px; color:#95a5a6;",
          shiny::icon("robot", style = "font-size:3rem; color:#dee2e6;"),
          shiny::br(), shiny::br(),
          shiny::p("Posez votre première question à l'agent IA."),
          shiny::small("L'agent analysera les données épidémiologiques disponibles.")
        ))
      }

      shiny::tagList(lapply(msgs, function(m) {
        if (m$role == "user") {
          shiny::div(
            shiny::div(class = "chat-bubble-user", m$content),
            shiny::div(class = "chat-meta", style = "text-align:right;",
                       format(m$time, "%H:%M:%S"))
          )
        } else {
          shiny::div(
            shiny::div(
              class = "chat-bubble-agent",
              shiny::markdown(m$content)
            ),
            shiny::div(
              class = "chat-meta",
              format(m$time, "%H:%M:%S"),
              if (!is.null(m$meta)) shiny::tagList(
                " | ",
                private_score_badge(m$meta$validation$score),
                sprintf(" | %.1f min | %d tokens",
                        m$meta$duration_minutes,
                        m$meta$tokens_total)
              )
            )
          )
        }
      }))
    })

    # ── Envoi d'un message ────────────────────────────────────────────────
    shiny::observeEvent(input$send, {
      query <- trimws(input$user_query)
      if (nchar(query) == 0) return()

      if (is.null(rv$agent)) {
        shinyWidgets::sendSweetAlert(
          session,
          title = "Agent non connecté",
          text  = "Veuillez d'abord entrer votre clé API Gemini.",
          type  = "warning"
        )
        return()
      }

      # Ajout message utilisateur
      rv$messages <- c(rv$messages, list(list(
        role = "user", content = query, time = Sys.time(), meta = NULL
      )))

      # Réinitialise la zone de saisie
      shiny::updateTextAreaInput(session, "user_query", value = "")
      rv$is_loading <- TRUE

      # Scroll vers le bas
      shinyjs_scroll_bottom(session, ns("chat_container"))

      # Données contextuelles
      data_ctx <- if (isTRUE(input$use_data)) r_data() else NULL

      # Appel à l'agent (synchrone — dans un future idéalement)
      result <- tryCatch({
        rv$agent$analyze(
          query = query,
          data  = data_ctx,
          depth = input$depth %||% "standard"
        )
      }, error = function(e) {
        list(
          final            = paste("**Erreur :**", conditionMessage(e)),
          validation       = list(score = 0),
          duration_minutes = 0,
          tokens_total     = 0
        )
      })

      rv$is_loading  <- FALSE
      rv$last_result <- result

      # Ajout réponse agent
      rv$messages <- c(rv$messages, list(list(
        role    = "agent",
        content = result$final,
        time    = Sys.time(),
        meta    = result
      )))

      shinyjs_scroll_bottom(session, ns("chat_container"))
    })

    # ── Exemples de questions ─────────────────────────────────────────────
    shiny::observeEvent(input$example_btn, {
      examples <- c(
        "Quels sont les districts avec le TPR le plus élevé ce mois-ci ?",
        "Y a-t-il une corrélation entre les précipitations et les pics épidémiques ?",
        "Quelles tranches d'âge sont les plus touchées par le paludisme ?",
        "Compare la situation de cette année avec l'année précédente.",
        "Quelles interventions ont eu le plus d'impact sur la réduction des cas ?"
      )
      chosen <- sample(examples, 1)
      shiny::updateTextAreaInput(session, "user_query", value = chosen)
    })

    # ── Effacer le chat ───────────────────────────────────────────────────
    shiny::observeEvent(input$clear_chat, {
      rv$messages    <- list()
      rv$last_result <- NULL
    })

    # ── Historique ────────────────────────────────────────────────────────
    shiny::observeEvent(input$show_history, {
      shinyjs::toggle(id = "history_panel", anim = TRUE)
    })

    output$history_table <- DT::renderDT({
      shiny::req(rv$agent)
      hist <- tryCatch(rv$agent$get_history(), error = function(e) NULL)
      shiny::req(!is.null(hist) && nrow(hist) > 0)

      hist$timestamp <- format(as.POSIXct(hist$timestamp), "%d/%m/%Y %H:%M")
      hist$validation_score <- round(hist$validation_score, 2)
      hist$duration_minutes <- round(hist$duration_minutes, 1)

      DT::datatable(
        hist[, c("timestamp", "query", "task_type", "depth",
                 "validation_score", "tokens_used", "duration_minutes")],
        colnames  = c("Date", "Requête", "Type", "Profondeur",
                      "Score", "Tokens", "Durée (min)"),
        options   = list(pageLength = 10, scrollX = TRUE),
        rownames  = FALSE
      )
    })

    # ── Détails de la dernière analyse ────────────────────────────────────
    output$last_result_details <- shiny::renderUI({
      res <- rv$last_result
      if (is.null(res)) return(NULL)

      val  <- res$validation
      score_color <- dplyr::case_when(
        (val$score %||% 0) >= 0.8 ~ "#27ae60",
        (val$score %||% 0) >= 0.6 ~ "#f39c12",
        TRUE                      ~ "#c0392b"
      )

      bs4Dash::bs4Card(
        title       = shiny::tagList(shiny::icon("microscope"), " Détails — Dernière analyse"),
        status      = "secondary",
        width       = 12,
        collapsible = TRUE,
        collapsed   = TRUE,

        shiny::fluidRow(
          # Score qualité
          shiny::column(3,
            bs4Dash::bs4InfoBox(
              title    = "Score qualité",
              value    = paste0(round((val$score %||% 0) * 100), "%"),
              icon     = "star",
              color    = if ((val$score %||% 0) >= 0.8) "success"
                         else if ((val$score %||% 0) >= 0.6) "warning" else "danger",
              width    = 12
            )
          ),
          shiny::column(3,
            bs4Dash::bs4InfoBox(
              title = "Durée",
              value = paste0(round(res$duration_minutes, 1), " min"),
              icon  = "clock",
              color = "primary",
              width = 12
            )
          ),
          shiny::column(3,
            bs4Dash::bs4InfoBox(
              title = "Tokens utilisés",
              value = format(res$tokens_total, big.mark = " "),
              icon  = "coins",
              color = "info",
              width = 12
            )
          ),
          shiny::column(3,
            bs4Dash::bs4InfoBox(
              title = "Fiabilité",
              value = toupper(val$reliability %||% "—"),
              icon  = "shield-alt",
              color = if ((val$reliability %||% "") == "high") "success"
                      else if ((val$reliability %||% "") == "medium") "warning" else "danger",
              width = 12
            )
          )
        ),

        # Biais et suggestions
        if (length(val$biases %||% character(0)) > 0 ||
            length(val$suggestions %||% character(0)) > 0) {
          shiny::fluidRow(
            shiny::column(6,
              shiny::h6(shiny::icon("exclamation-triangle"), " Biais potentiels"),
              shiny::tags$ul(lapply(val$biases %||% character(0), shiny::tags$li))
            ),
            shiny::column(6,
              shiny::h6(shiny::icon("lightbulb"), " Suggestions d'amélioration"),
              shiny::tags$ul(lapply(val$suggestions %||% character(0), shiny::tags$li))
            )
          )
        },

        # Méta-analyse
        if (!is.null(res$meta)) {
          shiny::tagList(
            shiny::hr(),
            shiny::h6(shiny::icon("brain"), " Méta-analyse"),
            shiny::div(
              class = "chat-bubble-agent",
              shiny::markdown(res$meta)
            )
          )
        }
      )
    })

  })
}


# =============================================================================
# Helpers internes
# =============================================================================

# Badge coloré selon le score de validation
private_score_badge <- function(score) {
  score  <- score %||% 0
  pct    <- round(score * 100)
  color  <- if (score >= 0.8) "#27ae60" else if (score >= 0.6) "#f39c12" else "#c0392b"
  shiny::span(
    class = "score-badge",
    style = sprintf("background:%s20; color:%s; border:1px solid %s;", color, color, color),
    paste0("Score : ", pct, "%")
  )
}

# Scroll automatique vers le bas du chat
shinyjs_scroll_bottom <- function(session, container_id) {
  shiny::insertUI(
    selector = "body",
    where    = "afterEnd",
    ui       = shiny::tags$script(sprintf("
      (function() {
        var el = document.getElementById('%s');
        if (el) el.scrollTop = el.scrollHeight;
      })();
    ", container_id)),
    immediate = TRUE,
    session   = session
  )
}
