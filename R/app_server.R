# =============================================================================
# R/app_server.R
# Serveur principal — Malaria AI Decision System
# Structure simplifiée : délégation au module d'authentification
# =============================================================================

#' @export
app_server <- function(input, output, session) {
  compteur_incrementer("sessions")

  # ── 1. État global & Base de données ──────────────────────────────────────
  # Partagé avec tous les modules via le module d'authentification
  
  rv_global <- shiny::reactiveValues(
    user         = NULL,
    # La base démarre vide et l'application accepte les jeux de données
    # historiques comme prospectifs sans les exclure par défaut.
    date_debut   = as.Date("1900-01-01"),
    date_fin     = as.Date("2100-12-31"),
    granularite  = "month",
    last_refresh = Sys.time(),
    lang         = "fr",
    active_tab   = "import",
    visited_tabs = c("import"),
    data_imported = FALSE,
    # Configuration SMTP partagée entre Notifications et Rapports
    smtp_config  = config_smtp_env()
  )
  # Jeton de mémorisation HttpOnly : lu dans l'en-tête Cookie de la session
  rv_global$remember_cookie_token <- cookie_depuis_requete(
    session$request, "mala_remember_sess")

  # ── 2. Connexion DuckDB ────────────────────────────────────────────────────
  # Réutilise la connexion app-level ouverte dans run_app().
  # Si elle n'existe pas (ex: sourçage direct), on en ouvre une de secours.
  con <- if (exists(".app_con", envir = .GlobalEnv) &&
             !is.null(.app_con) &&
             DBI::dbIsValid(.app_con)) {
    .app_con
  } else {
    tryCatch({
      dir.create(
        dirname(get_db_path()), showWarnings = FALSE, recursive = TRUE
      )
      c <- open_db()
      initialize_schema(c)
      # Norme : la base démarre VIDE. Aucun préchargement automatique de
      # données de démonstration — elles se chargent à la demande via
      # Admin > « Charger les données de démonstration » ou par import.
      if (identical(Sys.getenv("MALARIA_DEMO_AUTOLOAD"), "1")) {
        precharger_donnees_csv(c)
      }
      # Stocker pour les sessions suivantes. NE PAS fermer la connexion à
      # la fin d'une session : elle est PARTAGÉE par toutes les sessions du
      # process — une session zombie qui se terminait fermait le handle et
      # bloquait les requêtes des sessions vivantes (cascade de morts).
      # La fermeture est assurée par onStop dans run_app().
      .app_con <<- c
      c
    }, error = function(e) {
      logger::log_error("DuckDB : {e$message}")
      NULL
    })
  }

  # Afficher une bannière si la connexion DB est indisponible
  if (is.null(con) || !DBI::dbIsValid(con)) {
    shinyjs::runjs(
      "document.getElementById('db-banner').style.display='block';"
    )
    logger::log_warn("Connexion DuckDB NULL — bannière d'erreur affichée")
  }

  # ── 3. Module d'authentification ────────────────────────────────────────────
  # Ce module gère :
  #   - La page de login
  #   - Le rendu de l'UI complète après authentification
  #   - L'appel de TOUS les modules serveur
  
  mod_authentification_server("auth", rv_global = rv_global, con = con)

  # ── 3bis. i18n DOM : dictionnaire complet demandé par le client ───────────
  # www/i18n_dom.js envoie need_i18n_dict si une langue mémorisée
  # (localStorage) est autre que le français — permet de traduire aussi
  # l'écran de connexion dès le premier affichage.
  shiny::observeEvent(input$need_i18n_dict, sans_erreur(function() {
    lang <- input$need_i18n_dict
    if (!is.character(lang) || length(lang) != 1) lang <- "en"
    tryCatch(i18n_dom_envoyer(session, lang),
             error = function(e) logger::log_warn("i18n DOM : {e$message}"))
  }, contexte = "[APP] i18n dictionnaire"))

  # ── 4. Module d'aide flottant ──────────────────────────────────────────────
  # Disponible sur toutes les pages
  mod_aide_server("aide")

  # ── Journalisation de fin de session ──────────────────────────────────────
  # Trace les fermetures côté serveur (coupures websocket, arrêt applicatif)
  shiny::onSessionEnded(function() {
    compteur_incrementer("sessions_terminees")
    logger::log_info("[SESSION] session terminée (websocket fermé)")
  })

  # ── Echo keep-alive ────────────────────────────────────────────────────────
  # Le client ping toutes les 15 s (app_ui). Sans réponse du serveur, son
  # watchdog de session décrète la connexion morte et ferme la socket
  # (mort silencieuse observée après ~2-3 min de repos). L'écho maintient
  # le flux serveur→client et l'existence de la session.
  shiny::observeEvent(input$keepalive_ts, sans_erreur(function() {
    session$sendCustomMessage("malaria-keepalive",
                              list(ts = input$keepalive_ts %||% 0L))
  }, contexte = "[APP] keepalive"), ignoreNULL = TRUE)

  # ── 5. Helpers shinyhelper (icônes ? sur les inputs) ──────────────────────
  shinyhelper::observe_helpers(withMathJax = FALSE)
}
