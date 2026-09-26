# =============================================================================
# dev_run.R — Script de démarrage développement
# Utilisation : source("dev_run.R")  ou  Ctrl+Shift+Enter depuis ce fichier
# =============================================================================

cat("── Étape 1/4 : Nettoyage des connexions ─────────────────────────────\n")

# Fermer explicitement les connexions connues par leur nom
.conn_names <- c("con_test", "con_diag", "con", ".app_con", "tmp")
for (.cn in .conn_names) {
  tryCatch({
    if (exists(.cn)) {
      .obj <- base::get(.cn)
      if (!is.null(.obj) && DBI::dbIsValid(.obj)) {
        DBI::dbDisconnect(.obj, shutdown = TRUE)
        cat("  Connexion fermée :", .cn, "\n")
      }
    }
  }, error   = function(e) NULL,
     warning = function(w) NULL)
}

# Supprimer le fichier de verrou DuckDB si présent
.lock <- "C:/Users/Yimga kevin/Documents/malaria_shiny/data/malaria.duckdb.lock"
if (file.exists(.lock)) { file.remove(.lock); cat("  Verrou DuckDB supprimé\n") }

# Nettoyer les variables temporaires
rm(list = ls()[startsWith(ls(), ".")], envir = environment())

cat("── Étape 2/4 : Chargement des packages ──────────────────────────────\n")

.pkgs <- c(
  "shiny", "bs4Dash", "shinyWidgets", "shinyjs", "DBI", "duckdb", "RSQLite",
  "dplyr", "tidyr", "tibble", "ggplot2", "plotly", "leaflet", "leaflet.extras",
  "logger", "config", "digest", "glue", "lubridate", "scales", "stringr",
  "purrr", "readr", "readxl", "R6", "DT", "survival", "zoo",
  "dbscan", "xgboost", "waiter", "httr2", "jsonlite", "vroom",
  "RColorBrewer", "haven", "arrow", "officer", "flextable",
  "rintrojs", "shinyhelper"
)

.ok <- sapply(.pkgs, function(p) {
  tryCatch({
    suppressPackageStartupMessages(library(p, character.only = TRUE))
    TRUE
  }, error = function(e) { cat("  ✗ Manquant :", p, "\n"); FALSE })
})

cat(sprintf("  %d/%d packages chargés\n", sum(.ok), length(.pkgs)))

# Packages optionnels
for (.p in c("ranger", "rmarkdown", "openxlsx", "forecast", "sf",
             "spdep", "survminer", "fresh")) {
  tryCatch(
    suppressPackageStartupMessages(library(.p, character.only = TRUE)),
    error = function(e) NULL
  )
}

cat("── Étape 3/4 : Chargement des fichiers R ────────────────────────────\n")

.r_dir <- "C:/Users/Yimga kevin/Documents/malaria_shiny/R"

.ordre <- c(
  "app_config.R", "utils.R", "utils_ux.R",
  "db_utils.R", "data_dictionary.R", "agent_v4.R",
  "mod_authentification.R", "mod_dashboard.R",
  "mod_tendances.R", "mod_stats_descriptives.R", "mod_tests_statistiques.R",
  "mod_carte_interactive.R", "mod_carte_statique.R", "mod_hotspots.R",
  "mod_predictions.R", "mod_cas_temoin.R", "mod_longitudinales.R", "mod_transversales.R", "mod_risque.R", "mod_anomalies.R",
  "mod_survie.R", "mod_cox.R", "mod_climat.R", "mod_simulation.R",
  "mod_epidemio.R", "mod_forecast.R", "mod_indicateurs_oms.R",
  "mod_alertes.R", "mod_notifications.R", "mod_admin.R",
  "mod_import.R", "mod_qualite.R",
  "mod_rapports.R", "mod_dhis2_export.R", "mod_aide.R",
  "app_ui.R", "app_server.R", "run_app.R"
  
)

# Fichiers existants dans l'ordre voulu + les restants
.all_files  <- basename(list.files(.r_dir, pattern = "\\.R$", full.names = FALSE))
.restants   <- setdiff(.all_files, .ordre)
.final_list <- c(.ordre[.ordre %in% .all_files], .restants)

.sourced <- character(0)
.errors  <- character(0)

for (.f in .final_list) {
  .path <- file.path(.r_dir, .f)
  if (!file.exists(.path)) next
  tryCatch({
    source(.path, local = FALSE)
    .sourced <- c(.sourced, .f)
  }, error = function(e) {
    msg <- paste0(.f, " : ", conditionMessage(e))
    .errors <<- c(.errors, msg)
    cat("  ✗ ", msg, "\n")
  })
}

cat(sprintf("  %d fichiers chargés\n", length(.sourced)))

if (length(.errors) > 0) {
  cat(sprintf("\n  ⚠  %d erreur(s) de chargement :\n", length(.errors)))
  cat(paste0("     • ", .errors, "\n"))
  cat("\n  Corrigez les erreurs avant de continuer.\n")
  stop("Chargement incomplet — voir les erreurs ci-dessus.")
}

cat("── Étape 4/4 : Lancement de l'application ───────────────────────────\n\n")
shiny::runApp(
  run_app(),
  host           = getOption("shiny.host", "127.0.0.1"),
  launch.browser = TRUE
)
