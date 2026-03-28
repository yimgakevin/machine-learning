# =============================================================================
# R/app_server.R
# Serveur principal — Malaria AI Decision System
# =============================================================================

#' @export
app_server <- function(input, output, session) {

  # ── 1. État global ─────────────────────────────────────────────────────────
  rv_global <- shiny::reactiveValues(
    user         = NULL,
    date_debut   = Sys.Date() - 365,
    date_fin     = Sys.Date(),
    granularite  = "month",
    last_refresh = Sys.time()
  )

  # ── 2. Base DuckDB ─────────────────────────────────────────────────────────
  # Réutilise la connexion app-level ouverte dans run_app().
  # Si elle n'existe pas (ex: sourçage direct), on en ouvre une de secours.
  con <- if (exists(".app_con", envir = .GlobalEnv) &&
             !is.null(.app_con) &&
             DBI::dbIsValid(.app_con)) {
    .app_con
  } else {
    tryCatch({
      dir.create(dirname(get_db_path()), showWarnings = FALSE, recursive = TRUE)
      c <- open_db()
      initialize_schema(c)
      # Stocker pour les sessions suivantes et nettoyer à la fin de celle-ci
      .app_con <<- c
      shiny::onSessionEnded(function() close_db(.app_con))
      c
    }, error = function(e) {
      logger::log_error("DuckDB : {e$message}")
      NULL
    })
  }

  # ── 2b. Afficher une bannière si la connexion DB est indisponible ──────────
  if (is.null(con) || !DBI::dbIsValid(con)) {
    shinyjs::runjs("document.getElementById('db-banner').style.display='block';")
    logger::log_warn("Connexion DuckDB NULL — bannière d'erreur affichée")
  }

  # ── 3. Données réactives ───────────────────────────────────────────────────
  trigger_refresh <- shiny::reactiveVal(0L)

  # bindCache évite de ré-interroger DuckDB si les dates n'ont pas changé
  df <- shiny::reactive({
    trigger_refresh()
    if (is.null(con) || !DBI::dbIsValid(con)) return(tibble::tibble())
    tryCatch(
      requeter_cas(con, rv_global$date_debut, rv_global$date_fin),
      error = function(e) { logger::log_warn(e$message); tibble::tibble() }
    )
  }) |> shiny::bindCache(rv_global$date_debut, rv_global$date_fin, trigger_refresh())

  alertes <- shiny::reactive({
    trigger_refresh()
    if (is.null(con) || !DBI::dbIsValid(con)) return(tibble::tibble())
    tryCatch(
      requeter_alertes(con, rv_global$date_debut, rv_global$date_fin),
      error = function(e) tibble::tibble()
    )
  }) |> shiny::bindCache(rv_global$date_debut, rv_global$date_fin, trigger_refresh())

  # Masquer le spinner de démarrage dès que les données sont prêtes
  shiny::observe({
    df()
    waiter::waiter_hide()
  })

  granularite <- shiny::reactive(rv_global$granularite)
  date_debut  <- shiny::reactive(rv_global$date_debut)
  date_fin    <- shiny::reactive(rv_global$date_fin)
  districts   <- shiny::reactive(NULL)

  on_import <- function() {
    trigger_refresh(trigger_refresh() + 1L)
    rv_global$last_refresh <- Sys.time()
  }

  # ── 4. Authentification ────────────────────────────────────────────────────
  mod_authentification_server("auth", rv_global)

  # ── 5. Modules — Dashboard & Analyses ─────────────────────────────────────
  mod_dashboard_server("auth-dashboard",
    df = df, alertes = alertes, rv_global = rv_global)

  mod_tendances_server("auth-tendances",
    df = df, granularite = granularite)

  mod_stats_descriptives_server("auth-stats", df = df)
  mod_tests_statistiques_server("auth-tests", df = df)

  # ── 6. Cartographie ────────────────────────────────────────────────────────
  mod_carte_interactive_server("auth-carte_interactive", df = df, con = con)
  mod_carte_statique_server("auth-carte_statique",       df = df, con = con)
  mod_hotspots_server("auth-hotspots",                   df = df, con = con)

  # ── 7. IA & Prédictions ────────────────────────────────────────────────────
  mod_predictions_server("auth-predictions", df = df)
  mod_risque_server("auth-risque",           df = df)
  mod_anomalies_server("auth-anomalies",     df = df)

  # ── 8. Analyses avancées ──────────────────────────────────────────────────
  mod_survie_server("auth-survie",       df = df)
  mod_cox_server("auth-cox",             df = df)
  mod_climat_server("auth-climat", con = con,
    date_debut = date_debut, date_fin = date_fin, districts = districts)
  mod_simulation_server("auth-simulation", df = df, con = con)

  # ── 9. NOUVEAUX MODULES ÉPIDÉMIOLOGIQUES ───────────────────────────────────
  mod_epidemio_server("auth-epidemio",
    df = df, rv_global = rv_global)

  mod_forecast_server("auth-forecast",
    df = df, rv_global = rv_global)

  mod_indicateurs_oms_server("auth-indicateurs_oms",
    df = df, rv_global = rv_global)

  # ── 10. Alertes & Notifications ────────────────────────────────────────────
  mod_alertes_server("auth-alertes",
    alertes = alertes, df = df, rv_global = rv_global)

  mod_notifications_server("auth-notifications",
    df = df, alertes = alertes, rv_global = rv_global, con = con)

  # ── 11. Données ────────────────────────────────────────────────────────────
  mod_import_server("auth-import",   con = con, on_import = on_import)
  mod_qualite_server("auth-qualite", con = con, df = df)
  mod_audit_server("auth-audit",     con = con)

  mod_dhis2_export_server("auth-dhis2_export", df = df)

  # ── 12. Rapports ───────────────────────────────────────────────────────────
  mod_rapports_server("auth-rapports",
    df = df, alertes = alertes,
    date_debut = date_debut, date_fin = date_fin)

  # ── 13. Administration ─────────────────────────────────────────────────────
  mod_admin_server("auth-admin", rv_global = rv_global, con = con)

  # ── 14. Guide contextuel ───────────────────────────────────────────────────
  mod_aide_server("aide")

  # ── 15. Helpers shinyhelper (icônes ? sur les inputs) ─────────────────────
  shinyhelper::observe_helpers(withMathJax = FALSE)
}
