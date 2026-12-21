# LANCER_APPLICATION.R
# Script de lancement complet de l'application avec données réelles

cat("\n")
cat(paste0("╔", strrep("═", 64), "╗\n"))
cat("║     MALARIA AI DECISION SYSTEM - Application Complète          ║\n")
cat("║     Chargement avec données réelles (10,965 cas)               ║\n")
cat(paste0("╚", strrep("═", 64), "╝\n"))
cat("\n")

# NETTOYAGE ET PRÉPARATION
cat(paste0("┌─ Étape 1/5 : Nettoyage des connexions ", strrep("─", 30), "┐\n"))

.conn_names <- c("con_test", "con_diag", "con", ".app_con", "tmp")
for (.cn in .conn_names) {
  tryCatch({
    if (exists(.cn)) {
      .obj <- base::get(.cn)
      if (!is.null(.obj) && DBI::dbIsValid(.obj)) {
        DBI::dbDisconnect(.obj, shutdown = TRUE)
        cat(sprintf("  ✓ Connexion fermée : %s\n", .cn))
      }
    }
  }, error = function(e) NULL)
}

.lock_files <- list.files("data", pattern = "\\.lock$", full.names = TRUE)
if (length(.lock_files) > 0) {
  for (.lf in .lock_files) {
    tryCatch({
      file.remove(.lf)
      cat(sprintf("  ✓ Verrou supprimé : %s\n", basename(.lf)))
    }, error = function(e) NULL)
  }
}

rm(list = ls()[startsWith(ls(), ".")], envir = environment())
cat(paste0("└", strrep("─", 67), "┘\n\n"))

# CHARGEMENT DES PACKAGES
cat(paste0("┌─ Étape 2/5 : Chargement des packages ", strrep("─", 31), "┐\n"))

.required_packages <- c(
  "shiny", "shinydashboard", "bs4Dash", "bslib", "shinyWidgets",
  "shinyjs", "waiter", "DBI", "duckdb", "RSQLite", "dplyr", "tidyr",
  "tibble", "purrr", "stringr", "ggplot2", "plotly", "leaflet",
  "leaflet.extras", "RColorBrewer", "scales", "sf", "forecast",
  "lubridate", "zoo", "xgboost", "ranger", "survival", "survminer",
  "dbscan", "readr", "readxl", "vroom", "haven", "arrow", "DT",
  "officer", "flextable", "openxlsx", "rmarkdown", "logger",
  "config", "digest", "glue", "httr2", "jsonlite", "R6", "rintrojs",
  "shinyhelper"
)

.ok <- sapply(.required_packages, function(p) {
  tryCatch({
    suppressPackageStartupMessages(library(p, character.only = TRUE))
    TRUE
  }, error = function(e) FALSE)
})

cat(sprintf("  ✓ %d/%d packages chargés\n", sum(.ok), length(.ok)))
cat(paste0("└", strrep("─", 67), "┘\n\n"))

# CHARGEMENT DES MODULES R
cat(paste0("┌─ Étape 3/5 : Chargement des modules R ", strrep("─", 32), "┐\n"))

.r_dir <- "R"
.ordre <- c(
  "globals.R", "app_config.R", "utils.R", "utils_ux.R",
  "db_utils.R", "data_dictionary.R", "config_logging.R",
  "agent_v4.R", "utils_metrics.R", "utils_performance.R",
  "utils_surveillance.R", "utils_tes_advanced.R", "utils_ts_analysis.R",
  "utils_data_adapter.R", "utils_wcag.R", "mod_predictions.R",
  "mod_risque.R", "mod_anomalies.R", "mod_survie.R", "mod_cox.R",
  "mod_climat.R", "mod_simulation.R", "mod_epidemio.R",
  "mod_forecast.R", "mod_indicateurs_oms.R", "mod_tes.R",
  "mod_tes_kpis_avances.R", "mod_tendances.R",
  "mod_stats_descriptives.R", "mod_tests_statistiques.R",
  "mod_carte_interactive.R", "mod_carte_statique.R",
  "mod_hotspots.R", "mod_alertes.R", "mod_notifications.R",
  "mod_admin.R", "mod_import.R", "mod_qualite.R", "mod_audit.R",
  "mod_accessibilite.R", "mod_agent_ia.R", "mod_rapports.R",
  "mod_dhis2_export.R", "mod_aide.R", "mod_authentification.R",
  "mod_dashboard.R", "app_ui.R", "app_server.R", "run_app.R"
)

for (.f in .ordre) {
  .path <- file.path(.r_dir, .f)
  if (file.exists(.path)) {
    source(.path, local = FALSE)
    cat(sprintf("  ✓ %s\n", .f))
  }
}
cat(paste0("└", strrep("─", 67), "┘\n\n"))

# VÉRIFICATION DE LA BASE DE DONNÉES
cat(paste0("┌─ Étape 4/5 : Vérification de la BDD ", strrep("─", 33), "┐\n"))

.db_path <- file.path("data", "malaria.duckdb")
if (!file.exists(.db_path)) {
  stop("Base de données manquante")
}

cat(sprintf("  ✓ Base trouvée : %s\n", .db_path))
cat(paste0("└", strrep("─", 67), "┘\n\n"))

# LANCEMENT DE L'APPLICATION
cat("  Démarrage de Shiny (http://127.0.0.1:5898)...\n\n")

tryCatch({
  shiny::runApp(
    run_app(),
    host = "127.0.0.1",
    port = 5898,
    launch.browser = TRUE
  )
}, error = function(e) {
  cat(sprintf("\nErreur au démarrage : %s\n", e$message))
})
