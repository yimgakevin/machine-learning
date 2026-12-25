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
          shiny::uiOutput(ns("loading_ui")),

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
mod_agent_ia_server <- function(id, r_data = shiny::reactive(NULL), rv_global = NULL) {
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
    shiny::observeEvent(input$api_key, sans_erreur(function() {
      key <- trimws(input$api_key)
      logger::log_info("[AGENT] clé reçue: {nchar(key)} caractères")
      # Clé vide = re-bind de l'UI (renderUI / navigation) : on NE réinitialise
      # PAS l'agent déjà initialisé, sinon les rafraîchissements d'interface
      # l'effaceraient en permanence.
      if (nchar(key) < 20) {
        if (!is.null(rv$agent)) {
          logger::log_info("[AGENT] clé vide — agent conservé")
        } else {
          logger::log_info("[AGENT] aucune clé — agent non initialisé")
        }
        return()
      }
      usr_mem <- tryCatch(rv_global$user$username %||% "anon",
                          error = function(e) "anon")
      usr_mem <- gsub("[^A-Za-z0-9_-]", "_", usr_mem)
      rv$agent <- tryCatch(
        SuperAgentV4$new(api_key = key,
                         db_path = file.path(
                           "data", paste0("agent_", usr_mem, "_memory.sqlite"))),
        error = function(e) {
          shinyWidgets::sendSweetAlert(
            session, title = "Erreur d'initialisation",
            text = conditionMessage(e), type = "error"
          )
          NULL
        }
      )
    }, session, titre = "Initialisation de l'agent impossible",
      contexte = "[AGENT-IA] clé API"), ignoreInit = TRUE)

    # ── Statut ────────────────────────────────────────────────────────────
    output$status_panel <- shiny::renderUI({
      if (is.null(rv$agent)) {
        shiny::div(
          shiny::span(shiny::icon("times-circle", style = "color:#c0392b;"),
                      " Agent non connecté"),
          shiny::br(),
          shiny::tags$small("Renseignez votre clé API Gemini.", style = "color:#7f8c8d;")
        )
      } else {
        data_ok <- !is.null(r_data()) && nrow(r_data()) > 0
        shiny::tagList(
          shiny::span(shiny::icon("check-circle", style = "color:#1C9950;"),
                      " Agent connecté"),
          shiny::br(),
          shiny::span(
            if (data_ok) shiny::icon("database", style = "color:#2980b9;")
            else         shiny::icon("exclamation-triangle", style = "color:#D37C00;"),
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
          shiny::p("Posez votre première question à l'assistant de code R."),
          shiny::tags$small("Gemini va écrire et exécuter du code R sur le dataframe `d_app`.")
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
          exec <- m$meta$execution
          shiny::div(
            shiny::div(
              class = "chat-bubble-agent",
              shiny::markdown(m$content),
              if (!is.null(exec)) shiny::tagList(
                shiny::hr(),
                shiny::tags$details(
                  shiny::tags$summary(shiny::icon("code"), " Code R exécuté", style="cursor:pointer; font-weight:bold;"),
                  shiny::pre(shiny::code(exec$code))
                ),
                if (nchar(exec$output) > 0) shiny::tags$details(
                  shiny::tags$summary(shiny::icon("terminal"), " Sortie Console", style="cursor:pointer; font-weight:bold;"),
                  shiny::pre(exec$output)
                ),
                if (!is.null(exec$plot)) shiny::img(src = knitr::image_uri(exec$plot), style="max-width:100%; border-radius:5px; margin-top:10px;")
              )
            ),
            shiny::div(
              class = "chat-meta",
              format(m$time, "%H:%M:%S")
            )
          )
        }
      }))
    })

    # ── Envoi d'un message ────────────────────────────────────────────────
    shiny::observeEvent(input$send, sans_erreur(function() {
      if (!is.null(rv_global) && !verifier_droits(rv_global, "agent_ia")) {
        shinyWidgets::sendSweetAlert(session, title = "Accès refusé",
          text = "Ce module n'est pas autorisé pour votre rôle.", type = "error")
        return()
      }
      query <- trimws(input$user_query)
      logger::log_info("[AGENT] envoi cliqué — query: {substr(query, 1, 40)} | agent présent: {!is.null(rv$agent)}")
      if (nchar(query) == 0) {
        logger::log_warn("[AGENT] requête vide — abandon")
        return()
      }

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

      # Appel à l'agent
      result <- tryCatch({
        rv$agent$analyze(
          query = query,
          data  = data_ctx,
          depth = input$depth %||% "code"
        )
      }, error = function(e) {
        list(
          final            = paste("**Erreur :**", conditionMessage(e)),
          duration_minutes = 0,
          tokens_total     = 0
        )
      })

      # ── Exécution locale du code R ──────────────────────────────────────────
      final_text <- result$final
            # Extraction robuste : blocs ```r, ``` génériques et ~~~ — le DERNIER
      # bloc est exécuté (souvent le plus complet après raisonnement du LLM).
      code_blocks <- regmatches(final_text,
        gregexpr("(?s)(```[rR]?[ 	]*|~~~[rR]?[ 	]*)(.*?)(```|~~~)",
                 final_text, perl = TRUE))[[1]]

      execution_result <- NULL
      if (length(code_blocks) > 0) {
        code_raw <- trimws(gsub("```[rR]?|~~~[rR]?|```|~~~", "",
                                code_blocks[length(code_blocks)], perl = TRUE))
        
        # ── Sandbox : environnement restreint pour le code LLM ──
        # parent = baseenv() empêche l'accès aux internes de l'application
        # (con, rv_global, credentials). On expose explicitement un
        # whitelist de fonctions d'analyse et les données `d_app`.
        # Contrôle statique : aucun accès système/fichiers/réseau/eval
        interdit <- .verifier_code_r(code_raw)
        if (!is.null(interdit)) {
          logger::log_warn("[AGENT] code R refusé : {interdit}")
          execution_result <- list(
            code = code_raw,
            output = paste0(
              "Code R non exécuté : fonction non autorisée (", interdit, ")."
            ),
            plot = NULL
          )
        } else {
          # Sandbox : environnement restreint pour le code LLM.
          # parent = baseenv() + leurres (.preparer_env_sandbox) empêchent
          # l'accès aux internes de l'application (con, rv_global, secrets)
          # et aux fonctions système/fichiers. On expose explicitement une
          # liste blanche de packages d'analyse et les données `d_app`.
          exec_env <- new.env(parent = baseenv())
          assign("d_app", data_ctx, envir = exec_env)
          for (pkg in c("dplyr", "ggplot2", "tidyr", "lubridate",
                        "scales", "stats", "utils", "grDevices",
                        "zoo", "survival", "forecast", "classInt",
                        "RColorBrewer", "data.table", "stringr", "purrr")) {
            tryCatch(.exposer_exports_sandbox(exec_env, pkg),
                     error = function(e) NULL)
          }
          .preparer_env_sandbox(exec_env)

          tmp_plot <- tempfile(fileext = ".png")
          grDevices::png(tmp_plot, width = 800, height = 600, res = 120)

          console_out <- tryCatch({
            utils::capture.output({
              eval(parse(text = code_raw), envir = exec_env)
            })
          }, error = function(e) {
            paste("Erreur d'exécution R :", conditionMessage(e))
          })

          grDevices::dev.off()

          has_plot <- file.exists(tmp_plot) && file.info(tmp_plot)$size > 150

          execution_result <- list(
            code = code_raw,
            output = paste(console_out, collapse = "\n"),
            plot = if (has_plot) tmp_plot else NULL
          )
        }
      }
      
      result$execution <- execution_result
      logger::log_info("[AGENT] réponse reçue — {nchar(result$final)} caractères, code exécuté: {!is.null(execution_result)}")
      # ───────────────────────────────────────────────────────────────────────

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
    }, session, titre = "Réponse de l'agent impossible",
      contexte = "[AGENT-IA] envoi"))

    # ── Exemples de questions ─────────────────────────────────────────────
    shiny::observeEvent(input$example_btn, sans_erreur(function() {
      examples <- c(
        "Trace un histogramme de l'âge des patients.",
        "Fais un tableau croisé dynamique entre le Sexe et le Résultat du TDR.",
        "Affiche les 5 districts avec le TPR le plus élevé sous forme de Barplot.",
        "Calcule la moyenne des températures par région.",
        "Affiche un nuage de points entre l'âge et la densité parasitaire."
      )
      chosen <- sample(examples, 1)
      shiny::updateTextAreaInput(session, "user_query", value = chosen)
    }, session, titre = "Exemple impossible", contexte = "[AGENT-IA] exemple"))

    # ── Effacer le chat ───────────────────────────────────────────────────
    shiny::observeEvent(input$clear_chat, sans_erreur(function() {
      rv$messages    <- list()
      rv$last_result <- NULL
    }, contexte = "[AGENT-IA] clear chat"))

    # ── Historique ────────────────────────────────────────────────────────
    shiny::observeEvent(input$show_history, sans_erreur(function() {
      shinyjs::toggle(id = "history_panel", anim = TRUE)
    }, contexte = "[AGENT-IA] historique"))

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

    # ── UI du spinner de chargement ───────────────────────────────────────
    output$loading_ui <- shiny::renderUI({
      if (isTRUE(rv$is_loading)) {
        shiny::div(
          style = "text-align: center; padding: 20px;",
          waiter::spin_loaders(12, color = "#c0392b"),
          shiny::p("Génération en cours...", style = "color: #c0392b; margin-top: 10px;")
        )
      } else {
        NULL
      }
    })

    # ── Détails de la dernière analyse ────────────────────────────────────
    output$last_result_details <- shiny::renderUI({
      res <- rv$last_result
      if (is.null(res)) return(NULL)

      val  <- res$validation
      score_color <- dplyr::case_when(
        (val$score %||% 0) >= 0.8 ~ "#1C9950",
        (val$score %||% 0) >= 0.6 ~ "#D37C00",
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
              icon     = shiny::icon("star"),
              color    = if ((val$score %||% 0) >= 0.8) "success"
                         else if ((val$score %||% 0) >= 0.6) "warning" else "danger",
              width    = 12
            )
          ),
          shiny::column(3,
            bs4Dash::bs4InfoBox(
              title = "Durée",
              value = paste0(round(res$duration_minutes, 1), " min"),
              icon  = shiny::icon("clock"),
              color = "primary",
              width = 12
            )
          ),
          shiny::column(3,
            bs4Dash::bs4InfoBox(
              title = "Tokens utilisés",
              value = format(res$tokens_total, big.mark = " "),
              icon  = shiny::icon("coins"),
              color = "info",
              width = 12
            )
          ),
          shiny::column(3,
            bs4Dash::bs4InfoBox(
              title = "Fiabilité",
              value = toupper(val$reliability %||% "—"),
              icon  = shiny::icon("shield-alt"),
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
  color  <- if (score >= 0.8) "#1C9950" else if (score >= 0.6) "#D37C00" else "#c0392b"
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
