# =============================================================================
# R/v2/app.R
# Assemblage de la présentation v2 : thème, interface, serveur, lancement.
#
# Ce pilote tourne À CÔTÉ de l'application actuelle (app.R) :
#   - aucun fichier existant n'est modifié ; tout le code v2 est dans R/v2 ;
#   - il travaille sur sa PROPRE COPIE de la base (data/malaria_v2.duckdb),
#     jamais sur la base de l'application ;
#   - il écoute sur son propre port (3840 par défaut).
# =============================================================================

.chemin_css_v2 <- "www/tailwind_v2.css"

#' Thème Bootstrap 5 (bslib) aux couleurs de la marque
v2_theme <- function() {
  bslib::bs_theme(
    version = 5,
    bg = "#f8fafc", fg = "#334155",
    primary = "#087f74", secondary = "#334155",
    success = "#059669", info = "#0e7490",
    warning = "#d97706", danger = "#dc2626",
    # La police Inter est chargée par un lien dans v2_app_ui()
    `font-family-sans-serif` = "Inter, system-ui, -apple-system, 'Segoe UI', Roboto, sans-serif",
    `fontsize_root` = "14px",
    # Bootstrap 5.3 hérite le fond des champs du fond de la page : on les
    # veut blancs sur la toile gris clair.
    `input-bg` = "#fff",
    `input-btn-padding-y` = ".5rem",
    `input-btn-padding-x` = ".8rem",
    `input-btn-font-size` = ".875rem",
    `btn-border-radius` = ".625rem",
    `input-border-radius` = ".625rem",
    `border-radius` = ".75rem",
    `btn-font-weight` = "600",
    `form-label-font-weight` = "600",
    `label-margin-bottom` = ".375rem"
  )
}

# Design system v2 (frontend/shiny_v2.css, compilé par `npm run build:v2`).
# Chargé comme dépendance à part, APRÈS le CSS de Bootstrap : bslib compile ce
# dernier avec un compilateur Sass qui ne comprend pas le CSS moderne produit
# par Tailwind (couches, requêtes média par intervalle).
v2_design_dependency <- function() {
  if (!file.exists(.chemin_css_v2)) {
    stop("Design system v2 absent (", .chemin_css_v2, "). ",
         "Lancez `npm run build:v2` dans frontend/.", call. = FALSE)
  }
  htmltools::htmlDependency(
    # La version suit la date du fichier compilé : chaque recompilation a sa
    # propre adresse, le navigateur ne garde jamais une feuille périmée.
    name = "malaria-v2-design",
    version = format(file.mtime(.chemin_css_v2), "%Y.%m.%d.%H%M%OS3"),
    src = normalizePath(dirname(.chemin_css_v2)),
    stylesheet = basename(.chemin_css_v2)
  )
}

#' Interface de la présentation v2
v2_app_ui <- function() {
  ns_auth <- shiny::NS("auth")
  # Écrans de connexion et d'inscription existants, réutilisés tels quels
  # (le troisième élément embarque leurs traductions, le dernier est
  # l'emplacement de l'ancienne interface injectée).
  pages <- mod_authentification_ui("auth")

  page <- bslib::page(
    title = "Malaria AI Decision System",
    theme = v2_theme(),
    lang = "fr",
    # Bibliothèques globales de R/app_ui.R, reprises telles quelles
    shinyjs::useShinyjs(),
    waiter::useWaiter(),
    rintrojs::introjsUI(),
    shinyWidgets::useSweetAlert(),
    shiny::tags$head(
      shiny::tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
      shiny::tags$link(rel = "preconnect", href = "https://fonts.gstatic.com",
                       crossorigin = "anonymous"),
      shiny::tags$link(
        rel = "stylesheet",
        href = "https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700;800&display=swap"
      ),
      # Moteur de traduction FR ↔ EN de l'écran de connexion
      shiny::includeScript("www/i18n_dom.js")
    ),
    # Bannière « connexion perdue » (rendue visible si la base est
    # indisponible, comme dans R/app_server.R)
    shiny::tags$div(
      id = "db-banner", role = "alert",
      shiny::icon("database"), " ",
      "Connexion perdue — veuillez relancer l'application."
    ),
    pages[1:3],
    v2_coquille_ui(ns_auth),
    v2_js()
  )
  htmltools::attachDependencies(page, v2_design_dependency(), append = TRUE)
}

#' Serveur de la présentation v2
v2_server <- function(input, output, session) {
  compteur_incrementer("sessions")

  # ── État global (mêmes champs que R/app_server.R) ─────────────────────────
  rv_global <- shiny::reactiveValues(
    user = NULL,
    date_debut = as.Date("1900-01-01"),
    date_fin = as.Date("2100-12-31"),
    granularite = "month",
    last_refresh = Sys.time(),
    lang = "fr",
    active_tab = .v2_pilote[[1]]$id,
    visited_tabs = character(0)
  )
  # Jeton de mémorisation HttpOnly : lu dans l'en-tête Cookie de la session
  rv_global$remember_cookie_token <- cookie_depuis_requete(
    session$request, .v2_cookie_souvenir)

  # ── Base de données ───────────────────────────────────────────────────────
  # Connexion partagée par les sessions du processus ; fermée à l'arrêt.
  con <- if (exists(".app_con", envir = .GlobalEnv) &&
             !is.null(.app_con) && DBI::dbIsValid(.app_con)) {
    .app_con
  } else {
    tryCatch({
      dir.create(dirname(get_db_path()), showWarnings = FALSE, recursive = TRUE)
      c <- open_db()
      initialize_schema(c)
      # Norme de R/app_server.R : la base démarre vide ; les données de
      # démonstration ne se chargent que si cette variable d'environnement
      # est posée.
      if (identical(Sys.getenv("MALARIA_DEMO_AUTOLOAD"), "1")) {
        precharger_donnees_csv(c)
      }
      .app_con <<- c
      c
    }, error = function(e) {
      logger::log_error("DuckDB : {e$message}")
      NULL
    })
  }

  # Base indisponible : bannière visible (sinon seule la connexion échoue,
  # sans explication)
  if (is.null(con) || !DBI::dbIsValid(con)) {
    shinyjs::runjs(
      "document.getElementById('db-banner').style.display='block';"
    )
    logger::log_warn("Connexion DuckDB NULL — bannière d'erreur affichée")
  }

  # Module d'aide flottant (guide + tour guidé), disponible sur toutes les
  # pages comme dans R/app_server.R
  tryCatch(
    mod_aide_server("aide"),
    error = function(e) logger::log_error("[v2] serveur aide : {conditionMessage(e)}")
  )
  # Infobulles d'aide des champs (shinyhelper), comme dans R/app_server.R
  tryCatch(
    shinyhelper::observe_helpers(withMathJax = FALSE),
    error = function(e) logger::log_warn("[v2] shinyhelper : {conditionMessage(e)}")
  )

  # ── Connexion ─────────────────────────────────────────────────────────────
  auth <- v2_auth_server("auth", rv_global = rv_global, con = con)
  user <- auth$user

  # ── Données réactives (R/app_modules.R), chargées une fois connecté ───────
  trigger_refresh <- shiny::reactiveVal(0L)
  date_debut_r <- shiny::reactive(rv_global$date_debut) |>
    shiny::debounce(400L)
  date_fin_r <- shiny::reactive(rv_global$date_fin) |>
    shiny::debounce(400L)

  df <- shiny::reactive({
    shiny::req(user())
    trigger_refresh()
    if (is.null(con) || !DBI::dbIsValid(con)) return(tibble::tibble())
    tryCatch(
      requeter_cas(con, date_debut_r(), date_fin_r()),
      error = function(e) {
        logger::log_warn(e$message)
        tibble::tibble()
      }
    )
  })

  # ── Serveurs des modules, montés sans modification ────────────────────────
  for (m in .v2_pilote) {
    local({
      m_local <- m
      tryCatch({
        do.call(m_local$serveur, c(
          list(id = m_local$id),
          m_local$arguments(df = df, con = con, rv_global = rv_global)
        ))
      }, error = function(e) {
        logger::log_error("[v2] serveur {m_local$id} : {conditionMessage(e)}")
      })
    })
  }

  # ── Interfaces des modules : leur code d'origine, servi avec les briques v2.
  # Rendues une seule fois par session, coquille masquée y compris : les
  # entrées existent donc déjà quand les modules les renseignent.
  # Même règle que le menu de l'application actuelle : un module n'est
  # proposé qu'aux rôles qui y ont droit.
  module_autorise <- function(id) {
    mods <- rv_global$user$permissions$modules
    isTRUE(id %in% (mods %||% character(0)))
  }
  for (m in .v2_pilote) {
    local({
      m_local <- m
      nom_sortie <- paste0("v2_vue_", m_local$id)
      output[[nom_sortie]] <- shiny::renderUI({
        shiny::req(module_autorise(m_local$id))
        tryCatch(
          v2_interface(m_local$interface, m_local$id),
          error = function(e) {
            logger::log_error("[v2] interface {m_local$id} : {conditionMessage(e)}")
            shiny::tags$div(
              class = "callout callout-danger",
              "Ce module n'a pas pu être affiché : ", conditionMessage(e)
            )
          }
        )
      })
      shiny::outputOptions(output, nom_sortie, suspendWhenHidden = FALSE)
    })
  }

  # ── Navigation ────────────────────────────────────────────────────────────
  shiny::observeEvent(input$v2_view, sans_erreur(function() {
    tab <- input$v2_view
    if (!is.character(tab) || length(tab) != 1L || !nzchar(tab)) return()
    rv_global$active_tab <- tab
    rv_global$visited_tabs <- unique(c(rv_global$visited_tabs, tab))
  }, contexte = "[V2] navigation"))

  # ── Traduction mémorisée (demandée par www/i18n_dom.js) ──────────────────
  shiny::observeEvent(input$need_i18n_dict, sans_erreur(function() {
    lang <- input$need_i18n_dict
    if (!is.character(lang) || length(lang) != 1) lang <- "en"
    tryCatch(i18n_dom_envoyer(session, lang),
             error = function(e) logger::log_warn("i18n DOM : {e$message}"))
  }, contexte = "[V2] i18n dictionnaire"))

  # ── Réponse au signal de présence du client ───────────────────────────────
  shiny::observeEvent(input$keepalive_ts, sans_erreur(function() {
    session$sendCustomMessage("malaria-keepalive",
                              list(ts = input$keepalive_ts %||% 0L))
  }, contexte = "[V2] keepalive"))

  shiny::onSessionEnded(function() {
    compteur_incrementer("sessions_terminees")
    logger::log_info("[SESSION v2] session terminée (websocket fermé)")
  })
}

# Copie de travail du pilote : la base de l'application n'est jamais ouverte
# par le pilote.
v2_preparer_base <- function(rafraichir_copie) {
  chemin <- get_db_path()
  if (grepl("malaria_v2[.]duckdb$", chemin)) return(invisible(chemin))
  cible <- file.path(dirname(chemin), "malaria_v2.duckdb")
  if (rafraichir_copie || !file.exists(cible)) {
    ok <- file.copy(chemin, cible, overwrite = rafraichir_copie)
    wal <- paste0(chemin, ".wal")
    if (file.exists(wal)) {
      ok <- file.copy(wal, paste0(cible, ".wal"), overwrite = TRUE) && ok
    }
    if (!ok) {
      stop("Impossible de créer la copie de travail ", cible, call. = FALSE)
    }
    logger::log_info("Copie de travail du pilote créée : {cible}")
  }
  Sys.setenv(MALARIA_DB_PATH = cible)
  invisible(cible)
}

#' Lance la présentation v2 (pilote)
#' @param port Port d'écoute (l'application actuelle utilise 3839)
#' @param rafraichir_copie Recrée la copie de travail à partir de la base de
#'   l'application — à faire application principale arrêtée
#' @param verifier Compare, au lancement, les identifiants de chaque interface
#'   v2 à ceux de l'interface d'origine
run_app_v2 <- function(port = 3840, rafraichir_copie = FALSE,
                       verifier = TRUE, ...) {
  v2_preparer_base(rafraichir_copie)

  if (file.exists("R/utils_ux.R")) source("R/utils_ux.R", local = FALSE)
  manquants <- Filter(function(f) !exists(f, mode = "function"),
                      c("make_waiter", "notify_ok", "notify_warn", "notify_error"))
  if (length(manquants) > 0) {
    stop("Fonctions manquantes : ", paste(manquants, collapse = ", "),
         call. = FALSE)
  }

  v2_enregistrer_interfaces()
  if (isTRUE(verifier)) {
    for (m in .v2_pilote) {
      conforme <- tryCatch(v2_verifier_interface(m$interface),
                           error = function(e) {
                             logger::log_error("[v2] vérification de {m$interface} : {conditionMessage(e)}")
                             NA
                           })
      if (isTRUE(conforme)) {
        logger::log_info("[v2] {m$interface} : identifiants identiques à l'original")
      } else {
        logger::log_warn("[v2] {m$interface} : conformité non vérifiée")
      }
    }
  }

  # Les calculs longs des modules tournent dans des workers
  future::plan(future::multisession, workers = 2)

  .app_con <<- NULL
  shiny::enableBookmarking(store = "url")
  app <- shiny::shinyApp(
    ui = v2_app_ui,
    server = v2_server,
    onStart = function() {
      options(expressions = 10000, shiny.maxRequestSize = 100 * 1024^2)
      shiny::onStop(function() {
        if (!is.null(.app_con)) close_db(.app_con)
        logger::log_info("Connexion DuckDB du pilote fermée (onStop)")
      })
    },
    options = list(port = port, host = "127.0.0.1", launch.browser = FALSE),
    ...
  )
  wrap_cookie_app(app, .v2_cookie_souvenir)
}
