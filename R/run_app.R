# =============================================================================
# R/run_app.R
# Point d'entrée de l'application Shiny
# Malaria AI Decision System
# =============================================================================

#' Lance l'application Malaria AI Decision System
#'
#' @param ... Arguments supplémentaires passés à \code{shiny::shinyApp()}
#' @return Un objet shinyApp
#' @export
run_app <- function(...) {

  # -- Plan async : workers séparés pour les calculs ML non-bloquants ----------
  # workers = 2 : un pour les prédictions, un de secours (ajuster selon RAM)
  future::plan(future::multisession, workers = 2)
  logger::log_info("Plan async : multisession ({future::nbrOfWorkers()} workers)")

  # -- Nettoyer tout verrou DuckDB résiduel d'une session précédente ----------
  db_path <- tryCatch(get_db_path(), error = function(e) NULL)
  if (!is.null(db_path)) {
    lock_file <- paste0(db_path, ".lock")
    if (file.exists(lock_file)) {
      logger::log_warn("Verrou DuckDB résiduel détecté — suppression avant démarrage")
      file.remove(lock_file)
    }
    # Force-release toute connexion encore ouverte sur ce fichier
    tryCatch({
      tmp <- DBI::dbConnect(duckdb::duckdb(), dbdir = db_path, read_only = FALSE)
      DBI::dbDisconnect(tmp, shutdown = TRUE)
    }, error = function(e) NULL)
  }

  # -- Connexion globale partagée par toutes les sessions ----------------------
  .app_con <<- tryCatch({
    c <- open_db()
    initialize_schema(c)
    logger::log_info("Connexion DuckDB app-level ouverte")
    c
  }, error = function(e) {
    logger::log_error("Impossible d'ouvrir DuckDB : {e$message}")
    NULL
  })

  app <- shiny::shinyApp(
    ui     = app_ui,
    server = app_server,
    onStart = function() {
      # Fermeture propre quand l'app s'arrête (bouton Stop inclus)
      shiny::onStop(function() {
        close_db(.app_con)
        logger::log_info("Connexion DuckDB app-level fermée (onStop)")
      })
    },
    ...
  )

  app
}
