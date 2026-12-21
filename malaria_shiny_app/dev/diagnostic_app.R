# =============================================================================
# diagnostic_app.R
# Script de diagnostic pour Malaria AI Decision System
# =============================================================================
# Exécutez ce script pour identifier les problèmes de chargement
# =============================================================================

cat("\n========================================\n")
cat("DIAGNOSTIC Malaria AI Decision System\n")
cat("========================================\n\n")

# ── 1. Vérification des packages ─────────────────────────────────────────────
cat("1. VÉRIFICATION DES PACKAGES\n")
cat("------------------------------\n")

packages_requis <- c(
  "shiny", "shinyjs", "shinyWidgets", "shinyhelper", "rintrojs",
  "bs4Dash", "waiter", "DT", "plotly", "leaflet",
  "dplyr", "tidyr", "ggplot2", "lubridate", "tibble",
  "DBI", "duckdb", "digest", "logger", "glue",
  "future", "promises", "cachem", "scales", "RColorBrewer"
)

packages_manquants <- c()
for (pkg in packages_requis) {
  if (requireNamespace(pkg, quietly = TRUE)) {
    cat("  ✓", pkg, "\n")
  } else {
    cat("  ✗", pkg, "(MANQUANT)\n")
    packages_manquants <- c(packages_manquants, pkg)
  }
}

if (length(packages_manquants) > 0) {
  cat("\n⚠️  Packages manquants à installer:\n")
  cat("install.packages(c(", paste0("'", packages_manquants, "'", collapse = ", "), "))\n")
}

# ── 2. Vérification des fonctions waiter ─────────────────────────────────────
cat("\n2. VÉRIFICATION DES FONCTIONS WAITER\n")
cat("-------------------------------------\n")

if (requireNamespace("waiter", quietly = TRUE)) {
  fonctions_waiter <- c("useWaiter", "waiter_show", "waiter_hide", 
                        "spin_loaders", "waiterShowOnLoad")
  
  for (fn in fonctions_waiter) {
    if (exists(fn, where = asNamespace("waiter"))) {
      cat("  ✓ waiter::", fn, "\n", sep = "")
    } else {
      cat("  ✗ waiter::", fn, " (NON TROUVÉE)\n", sep = "")
    }
  }
  
  # Vérifier si waiterOutput existe (ne devrait pas exister)
  if (exists("waiterOutput", where = asNamespace("waiter"))) {
    cat("\n⚠️  waiter::waiterOutput existe (inattendu)\n")
  } else {
    cat("\n  ℹ️  waiter::waiterOutput n'existe pas (normal - c'est le bug à corriger)\n")
  }
}

# ── 3. Vérification des fonctions utilitaires ────────────────────────────────
cat("\n3. VÉRIFICATION DES FONCTIONS UTILITAIRES\n")
cat("------------------------------------------\n")

fonctions_utils <- c("%||%", "notify_ok", "notify_warn", "notify_error", 
                     "notify_info", "make_waiter", "make_waiter_page")

for (fn in fonctions_utils) {
  if (exists(fn)) {
    cat("  ✓", fn, "\n")
  } else {
    cat("  ✗", fn, "(NON DÉFINIE - voir utils_notifications.R)\n")
  }
}

# ── 4. Vérification des modules ──────────────────────────────────────────────
cat("\n4. VÉRIFICATION DES MODULES\n")
cat("----------------------------\n")

modules <- c(
  "mod_predictions", "mod_anomalies", "mod_survie", "mod_cox",
  "mod_climat", "mod_simulation", "mod_forecast", "mod_agent_ia",
  "mod_authentification", "mod_dashboard", "mod_tendances",
  "mod_stats_descriptives", "mod_tests_statistiques", "mod_regression_expert",
  "mod_carte_interactive", "mod_carte_statique", "mod_hotspots",
  "mod_risque", "mod_epidemio", "mod_indicateurs_oms", "mod_tes",
  "mod_alertes", "mod_notifications", "mod_qualite", "mod_audit",
  "mod_dhis2_export", "mod_rapports", "mod_admin", "mod_import",
  "mod_cas_temoin", "mod_longitudinales", "mod_transversales",
  "mod_accessibilite", "mod_aide"
)

modules_ok <- 0
modules_ko <- 0

for (m in modules) {
  ui_fn <- paste0(m, "_ui")
  server_fn <- paste0(m, "_server")
  
  has_ui <- exists(ui_fn)
  has_server <- exists(server_fn)
  
  if (has_ui && has_server) {
    cat("  ✓", m, "(UI + Server)\n")
    modules_ok <- modules_ok + 1
  } else if (has_ui) {
    cat("  ⚠️ ", m, "(UI uniquement)\n")
    modules_ko <- modules_ko + 1
  } else if (has_server) {
    cat("  ⚠️ ", m, "(Server uniquement)\n")
    modules_ko <- modules_ko + 1
  } else {
    cat("  ✗", m, "(NON CHARGÉ)\n")
    modules_ko <- modules_ko + 1
  }
}

cat("\n  Modules OK:", modules_ok, "/", length(modules), "\n")
if (modules_ko > 0) {
  cat("  Modules avec problèmes:", modules_ko, "\n")
}

# ── 5. Vérification des fichiers sources ─────────────────────────────────────
cat("\n5. VÉRIFICATION DES FICHIERS SOURCES\n")
cat("-------------------------------------\n")

fichiers_essentiels <- c(
  "run_app.R", "app_ui.R", "app_server.R", "globals.R",
  "mod_authentification.R", "mod_agent_ia.R", "mod_predictions.R"
)

for (f in fichiers_essentiels) {
  if (file.exists(file.path("R", f))) {
    cat("  ✓ R/", f, "\n", sep = "")
  } else if (file.exists(f)) {
    cat("  ✓ ", f, " (dossier racine)\n", sep = "")
  } else {
    cat("  ✗ ", f, " (NON TROUVÉ)\n", sep = "")
  }
}

# ── 6. Recherche de problèmes connus ─────────────────────────────────────────
cat("\n6. RECHERCHE DE PROBLÈMES CONNUS\n")
cat("---------------------------------\n")

# Vérifier waiterOutput dans les fichiers
if (file.exists("R/mod_agent_ia.R")) {
  content <- readLines("R/mod_agent_ia.R", encoding = "UTF-8")
  if (any(grepl("waiterOutput", content))) {
    cat("  ✗ waiter::waiterOutput trouvé dans mod_agent_ia.R (BUG - à corriger)\n")
  } else {
    cat("  ✓ waiter::waiterOutput corrigé dans mod_agent_ia.R\n")
  }
}

# Vérifier base::get dans mod_authentification.R
if (file.exists("R/mod_authentification.R")) {
  content <- readLines("R/mod_authentification.R", encoding = "UTF-8")
  if (any(grepl("base::get", content))) {
    cat("  ✗ base::get() trouvé dans mod_authentification.R (BUG - à corriger)\n")
  } else {
    cat("  ✓ base::get() corrigé dans mod_authentification.R\n")
  }
}

# ── 7. Recommandations ───────────────────────────────────────────────────────
cat("\n7. RECOMMANDATIONS\n")
cat("------------------\n")

if (length(packages_manquants) > 0) {
  cat("• Installez les packages manquants\n")
}

if (!exists("make_waiter")) {
  cat("• Sourcez le fichier utils_notifications.R\n")
}

cat("• Assurez-vous que tous les modules sont chargés avec source()\n")
cat("• Vérifiez que les fonctions de module sont bien exportées\n")

cat("\n========================================\n")
cat("Diagnostic terminé\n")
cat("========================================\n")
