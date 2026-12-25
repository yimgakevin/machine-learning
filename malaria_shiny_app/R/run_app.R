# =============================================================================
# R/run_app.R
# Point d'entrée de l'application Shiny - VERSION CORRIGÉE
# Malaria AI Decision System
# =============================================================================

#' Lance l'application Malaria AI Decision System
#'
#' @param ... Arguments supplémentaires passés à \code{shiny::shinyApp()}
#' @return Un objet shinyApp
#' @export
run_app <- function(...) {

  # Support direct calls from RStudio where app.R has not been sourced yet.
  app_ready <- exists("app_ui", mode = "function", inherits = TRUE) &&
    exists("app_server", mode = "function", inherits = TRUE)
  if (!app_ready) {
    r_dir <- file.path(getwd(), "R")
    if (!dir.exists(r_dir)) {
      stop(
        "Impossible de trouver le dossier R/. Ouvrez malaria_shiny.Rproj puis relancez.",
        call. = FALSE
      )
    }
    source_global <- function(file_name) {
      source(file.path(r_dir, file_name), local = FALSE)
    }
    if (!exists("app_sys", mode = "function", inherits = TRUE)) source_global("utils.R")
    if (!exists("get_config", mode = "function", inherits = TRUE)) source_global("app_config.R")
    skip_files <- c(
      "00_startup.R", "utils.R", "app_config.R", "app_server.R", "app_ui.R",
      "run_app.R", "diagnostic_app.R", "fix_rapide.R",
      "RVALIDATION_MODULES_EPIDEMIO.R"
    )
    for (file_name in sort(setdiff(
      list.files(r_dir, pattern = "\\.R$", full.names = FALSE), skip_files
    ))) source_global(file_name)
    source_global("app_ui.R")
    source_global("app_server.R")
  }

  # ── 0. Chargement des fonctions utilitaires CRITIQUES ───────────────────────
  # Ces fonctions sont nécessaires pour le bon fonctionnement des modules
  # Le fichier utils_ux.R contient: notify_*, make_waiter
  
  if (file.exists("R/utils_ux.R")) {
    source("R/utils_ux.R", local = FALSE)
    logger::log_info("Fichier utils_ux.R chargé avec succès")
  } else {
    logger::log_warn("Fichier utils_ux.R non trouvé - définitions de secours")
  }
  
  # Définitions de secours si utils_ux.R n'a pas été chargé
  if (!exists("make_waiter")) {
    make_waiter <- function(id, msg = NULL) {
      html <- if (!is.null(msg)) {
        shiny::tagList(
          waiter::spin_loaders(12, color = "#3498db"),
          shiny::br(),
          shiny::p(msg, style = "color:#555; font-size:13px; margin-top:8px;")
        )
      } else {
        waiter::spin_loaders(12, color = "#3498db")
      }
      waiter::Waiter$new(
        id     = id,
        html   = html,
        color  = "rgba(255,255,255,0.85)"
      )
    }
    assign("make_waiter", make_waiter, envir = .GlobalEnv)
  }
  
  if (!exists("notify_ok")) {
    notify_ok <- function(msg, duration = 4) {
      shiny::showNotification(
        shiny::tagList(shiny::icon("check-circle"), " ", msg),
        type = "message", duration = duration
      )
    }
    assign("notify_ok", notify_ok, envir = .GlobalEnv)
  }
  
  if (!exists("notify_warn")) {
    notify_warn <- function(msg, duration = 6) {
      shiny::showNotification(
        shiny::tagList(shiny::icon("exclamation-triangle"), " ", msg),
        type = "warning", duration = duration
      )
    }
    assign("notify_warn", notify_warn, envir = .GlobalEnv)
  }
  
  if (!exists("notify_error")) {
    notify_error <- function(msg, duration = 8) {
      shiny::showNotification(
        shiny::tagList(shiny::icon("times-circle"), " ", msg),
        type = "error", duration = duration
      )
    }
    assign("notify_error", notify_error, envir = .GlobalEnv)
  }
  
  if (!exists("%||%")) {
    `%||%` <- function(x, y) if (is.null(x)) y else x
    assign("%||%", `%||%`, envir = .GlobalEnv)
  }
  
  logger::log_info("Fonctions utilitaires initialisées")

  # Workers asynchrones : les calculs lourds (future_promise_isole dans les
  # modules) tournent dans des daemons mirai et ne bloquent plus le thread
  # principal. On évite future::plan(multisession) : sur Windows, son
  # interrogation `future::resolved()` passe par base::socketSelect() qui
  # bloque le thread principal ~200 ms à chaque poll, ce qui fige l'interface.
  # 2 daemons suffisent (Auto-ML + ML dynamique) sur un poste standard.
  if (!mirai::daemons_set()) {
    mirai::daemons(2L)
  }
  logger::log_info("Workers async initialises via mirai (2 daemons)")

  # -- Nettoyer tout verrou DuckDB résiduel d'une session précédente ----------
  db_path <- tryCatch(get_db_path(), error = function(e) NULL)
  if (!is.null(db_path)) {
    lock_file <- paste0(db_path, ".lock")
    if (file.exists(lock_file)) {
      logger::log_warn("Verrou DuckDB résiduel détecté — suppression avant démarrage")
      file.remove(lock_file)
    }
  }

  # The database is opened when a Shiny session starts. This keeps application
  # construction fast and avoids a file lock before the server is listening.
  .app_con <<- NULL

  shiny::enableBookmarking(store = "url")
  app <- shiny::shinyApp(
    ui     = app_ui,
    server = app_server,
    onStart = function() {
      options(expressions = 10000, shiny.maxRequestSize = 100 * 1024^2)
      # Fermeture propre quand l'app s'arrête (bouton Stop inclus)
      shiny::onStop(function() {
        if (!is.null(.app_con)) close_db(.app_con)
        logger::log_info("Connexion DuckDB app-level fermée (onStop)")
        tryCatch({
          if (mirai::daemons_set()) mirai::daemons(0)
        }, error = function(e) NULL)
      })
    },
    ...
  )

  wrap_cookie_app(app, "mala_remember_sess")
}

