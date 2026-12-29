# =============================================================================
# R/00_startup.R
# Fichier de démarrage — charge toutes les dépendances dans le bon ordre
# Malaria AI Decision System
# =============================================================================

# ── 1. Packages requis ────────────────────────────────────────────────────────
# Ce fichier est exécuté à chaque lancement par shiny::runApp("app.R") (Shiny
# source automatiquement R/) et au chargement du package : jamais
# d'installation ici, un package manquant arrête avec la marche à suivre.
packages_requis <- c(
  # UI / Shiny
  "shiny", "shinyjs", "shinyWidgets", "shinyhelper", "rintrojs",
  "bs4Dash", "waiter", "DT", "plotly", "leaflet", "shinyAce", "fontawesome",
  # Données
  "dplyr", "tidyr", "ggplot2", "lubridate", "tibble", "purrr",
  "readr", "haven", "arrow", "jsonlite", "readxl", "zoo",
  # Base de données
  "DBI", "duckdb",
  # Utilitaires
  "digest", "logger", "glue", "scales", "RColorBrewer",
  "cachem", "rlang",
  # Asynchrone
  "future", "promises",
  # Statistiques / ML (optionnels mais utilisés)
  "survival", "forecast"
)

manquants <- packages_requis[!vapply(packages_requis, requireNamespace, logical(1),
                                      quietly = TRUE)]
if (length(manquants) > 0L) {
  stop(
    "Packages R manquants : ", paste(manquants, collapse = ", "),
    ". Executez renv::restore() depuis la racine du projet, puis relancez.",
    call. = FALSE
  )
}

for (pkg in packages_requis) {
  suppressPackageStartupMessages(
    library(pkg, character.only = TRUE, quietly = TRUE)
  )
}

# ── 2. Initialisation du logger ───────────────────────────────────────────────
logger::log_threshold(logger::INFO)
logger::log_info("=== Malaria AI Decision System — Démarrage ===")

# ── 3. Chargement des utils dans l'ordre correct ──────────────────────────────
#
# ORDRE IMPÉRATIF :
#   a) utils.R           → %||%, fmt_*, stats_desc, etc.  (aucune dépendance)
#   b) utils_ux.R        → make_waiter, notify_*, validate_data
#   c) utils_performance.R → cache, bench_log, calculer_kpis
#   d) utils_metrics.R   → métriques ML (appelle calculer_metriques défini plus bas)
#   e) utils_ts_analysis.R → fonctions TS (ACF, STL, diagnostics résidus...)
#   f) utils_surveillance.R → Farrington, CUSUM, canal OMS, GLM Poisson/NB...
#   g) utils_missing_functions.R → validate_data, calculer_metriques, get_config_module_defaut
#   h) utils_etudes.R    → fonctions épidémiologiques (ic_wilson, OR, McNemar...)
#   i) utils_data_adapter.R → adapter_donnees, harmoniser_colonnes...
#   j) utils_tes_advanced.R → KPIs TES avancés
#   k) utils_wcag.R      → accessibilité
#   l) utils_notifications.R → fonctions notification complémentaires
#   m) validation_module.R → mod_validation_status_ui/server
#   n) data_dictionary.R → normaliser_noms_colonnes, detecter_type_donnees...
#   o) data_profiler.R   → profiler_dataset, mod_data_profiler_*
#   p) db_utils.R        -> open_db, initialize_schema, requeter_cas...
#   q) agent_v4.R        -> SuperAgentV4 (Gemini)

fichiers_utils <- c(
  # ── Fondations ────────────────────────────────────────────────────────────
  "utils.R",
  "utils_ux.R",
  "utils_performance.R",
  # ── Métriques & analyses ─────────────────────────────────────────────────
  "utils_metrics.R",
  "utils_ts_analysis.R",
  "utils_surveillance.R",
  # ── CRITIQUE : définit validate_data, calculer_metriques, get_config_module_defaut
  "utils_missing_functions.R",
  # ── Épidémiologie & études ───────────────────────────────────────────────
  "utils_etudes.R",
  "dictionnaire_donnees.R",
  "utils_data_adapter.R",
  "utils_tes_advanced.R",
  "utils_wcag.R",
  "utils_notifications.R",
  # ── Modules infrastructure ───────────────────────────────────────────────
  "validation_module.R",
  "data_dictionary.R",
  "data_profiler.R",
  # ── Base de données & config ─────────────────────────────────────────────
  "db_utils.R",
  "dashboard_fns.R",
  "utils_carto.R",
  "profil_regional_fns.R",
  "profil_regional_figure.R",
  # ── Agent IA ─────────────────────────────────────────────────────────────
  "agent_v4.R",
  # ── Globals (déclarations linter) ────────────────────────────────────────
  "globals.R"
)

for (f in fichiers_utils) {
  chemin <- file.path("R", f)
  if (file.exists(chemin)) {
    tryCatch(
      source(chemin, encoding = "UTF-8", local = FALSE),
      error = function(e) logger::log_error("Erreur chargement {f}: {e$message}")
    )
    logger::log_info("✓ Chargé : {f}")
  } else {
    logger::log_warn("✗ Fichier absent : {f}")
  }
}

# ── 4. Chargement des modules Shiny ───────────────────────────────────────────
charger_modules <- function(dossier = "R") {
  fichiers <- list.files(
    path       = dossier,
    pattern    = "^mod_.*\\.R$",
    full.names = TRUE
  )
  for (f in fichiers) {
    tryCatch(
      source(f, encoding = "UTF-8", local = FALSE),
      error = function(e) logger::log_error("Erreur module {basename(f)}: {e$message}")
    )
    logger::log_info("✓ Module : {basename(f)}")
  }
  invisible(NULL)
}

# ── 5. Vérification post-chargement ──────────────────────────────────────────
fonctions_critiques <- c(
  # UX
  "make_waiter", "notify_ok", "notify_warn", "notify_error",
  "%||%", "validate_data",
  # Métriques
  "calculer_metriques", "calculer_metriques_classification",
  # Cache
  "vider_cache", "with_cache",
  # DB
  "open_db", "initialize_schema", "requeter_cas",
  # Validation modules
  "get_config_module_defaut", "mod_validation_status_ui",
  # TS
  "ts_acf_df", "calculer_metriques",
  # Surveillance
  "detecter_farrington", "canal_epidemique_oms"
)

manquantes <- character(0)
for (fn in fonctions_critiques) {
  if (exists(fn, mode = "function")) {
    logger::log_debug("✓ {fn}")
  } else {
    logger::log_error("✗ MANQUANTE : {fn}")
    manquantes <- c(manquantes, fn)
  }
}

if (length(manquantes) == 0) {
  logger::log_info("=== Toutes les fonctions critiques sont disponibles ===")
} else {
  logger::log_error(
    "=== {length(manquantes)} fonction(s) critique(s) manquante(s) : {paste(manquantes, collapse=', ')} ==="
  )
}
