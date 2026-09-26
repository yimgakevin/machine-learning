# LANCER_SIMPLE.R
# Script de lancement simplifié

cat("\n")
cat(paste0("╔", strrep("═", 64), "╗\n"))
cat("║     MALARIA AI DECISION SYSTEM - Mode simplifié                ║\n")
cat(paste0("╚", strrep("═", 64), "╝\n\n"))

if (requireNamespace("rstudioapi", quietly = TRUE)) {
  try(setwd(dirname(rstudioapi::getSourceEditorContext()$path)), silent = TRUE)
}

library(shiny)
library(dplyr)
library(duckdb)
library(DBI)

# Configuration de base
source("R/app_config.R", local = FALSE)
source("R/utils.R", local = FALSE)
source("R/db_utils.R", local = FALSE)

# Chargement séquentiel optimisé
.r_dir <- "R"
.ordre <- c(
  "globals.R", "app_config.R", "utils.R", "utils_ux.R", "db_utils.R",
  "data_dictionary.R", "config_logging.R", "agent_v4.R", "utils_metrics.R",
  "utils_performance.R", "utils_surveillance.R", "utils_tes_advanced.R",
  "utils_ts_analysis.R", "utils_data_adapter.R", "utils_wcag.R",
  "mod_predictions.R", "mod_risque.R", "mod_anomalies.R", "mod_survie.R",
  "mod_cox.R", "mod_climat.R", "mod_simulation.R", "mod_epidemio.R",
  "mod_forecast.R", "mod_indicateurs_oms.R", "mod_tes.R", "mod_alertes.R",
  "mod_notifications.R", "mod_admin.R", "mod_import.R", "mod_qualite.R",
  "mod_audit.R", "mod_accessibilite.R", "mod_agent_ia.R", "mod_rapports.R",
  "mod_dhis2_export.R", "mod_aide.R", "mod_authentification.R",
  "mod_dashboard.R", "app_ui.R", "app_server.R", "run_app.R"
)

for (.f in .ordre) {
  .p <- file.path(.r_dir, .f)
  if (file.exists(.p)) {
    source(.p, local = FALSE)
    cat(sprintf("  ✓ %s\n", .f))
  }
}

cat("\n🚀 DÉMARRAGE DE L'APPLICATION (http://127.0.0.1:5898)\n")

shiny::runApp(
  run_app(),
  host = "127.0.0.1",
  port = 5898,
  launch.browser = TRUE
)
