# =============================================================================
# R/00_startup.R
# Fichier de démarrage - Charge toutes les dépendances et fonctions utilitaires
# Malaria AI Decision System - CORRECTIONS
# =============================================================================

# ── 1. Chargement des packages requis ─────────────────────────────────────────
packages_requis <- c(
  "shiny", "shinyjs", "shinyWidgets", "shinyhelper", "rintrojs",
  "bs4Dash", "waiter", "DT", "plotly", "leaflet",
  "dplyr", "tidyr", "ggplot2", "lubridate", "tibble",
  "DBI", "duckdb", "digest", "logger", "glue",
  "future", "promises", "cachem", "scales", "RColorBrewer"
)

for (pkg in packages_requis) {
  if (!requireNamespace(pkg, quietly = TRUE)) {
    message(paste0("Package '", pkg, "' non installé. Installation en cours..."))
    install.packages(pkg, dependencies = TRUE)
  }
  suppressPackageStartupMessages(
    library(pkg, character.only = TRUE, quietly = TRUE)
  )
}

# ── 2. Chargement des fichiers utilitaires ────────────────────────────────────
# Ordre important : les utils de base d'abord, puis les spécialisés

fichiers_utils <- c(
  "utils.R",              # %||% et fonctions de base
  "utils_ux.R",           # notify_*, make_waiter (FICHIER CRITIQUE!)
  "utils_performance.R",  # Cache, benchmarking
  "utils_notifications.R" # Fonctions de notification supplémentaires
)

for (f in fichiers_utils) {
  chemin <- file.path("R", f)
  if (file.exists(chemin)) {
    source(chemin, encoding = "UTF-8", local = FALSE)
    logger::log_info("Utils chargé: {f}")
  } else {
    logger::log_warn("Fichier utils manquant: {f}")
  }
}

# ── 3. Définition de secours si utils_ux.R n'existe pas ───────────────────────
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

# ── 4. Chargement des modules ─────────────────────────────────────────────────
charger_modules <- function(dossier = "R") {
  fichiers <- list.files(
    path = dossier,
    pattern = "^mod_.*\\.R$",
    full.names = TRUE
  )
  # Exclure les modules déjà chargés manuellement si besoin
  for (f in fichiers) {
    tryCatch({
      source(f, encoding = "UTF-8", local = FALSE)
      logger::log_info("Module chargé: {basename(f)}")
    }, error = function(e) {
      logger::log_error("Erreur chargement {basename(f)}: {e$message}")
    })
  }
  invisible(NULL)
}

# ── 5. Initialisation du logger ───────────────────────────────────────────────
logger::log_threshold(logger::INFO)
logger::log_info("=== Malaria AI Decision System - Démarrage ===")
logger::log_info("Fonctions utilitaires chargées avec succès")

# ── 6. Vérification des fonctions critiques ───────────────────────────────────
fonctions_critiques <- c("make_waiter", "notify_ok", "notify_warn", "notify_error", "%||%")
for (fn in fonctions_critiques) {
  if (exists(fn)) {
    logger::log_info("✓ Fonction disponible: {fn}")
  } else {
    logger::log_error("✗ Fonction MANQUANTE: {fn}")
  }
}