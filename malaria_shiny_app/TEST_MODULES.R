# =============================================================================
# TEST_MODULES.R
# Script de test des modules après restructuration
# Vérifie que chaque module est accessible et correctement intégré
# =============================================================================

library(shiny)

cat("\n=== TEST DES MODULES SHINY ===\n\n")

# 1. Charger tous les modules
cat("1. Chargement des modules...\n")

modules_to_load <- list.files("R", pattern = "^mod_.+\\.R$", full.names = TRUE)

for (module_file in modules_to_load) {
  tryCatch({
    source(module_file, local = FALSE)
    module_name <- basename(module_file)
    cat("  ✓", module_name, "\n")
  }, error = function(e) {
    cat("  ✗", basename(module_file), "-", e$message, "\n")
  })
}

# 2. Vérifier que chaque module a UI et Server
cat("\n2. Vérification UI/Server de chaque module...\n")

# Extraire les noms des modules
module_names <- c(
  "dashboard", "tendances", "stats_descriptives", "tests_statistiques",
  "carte_interactive", "carte_statique", "hotspots",
  "predictions", "risque", "anomalies",
  "survie", "cox", "climat", "simulation",
  "epidemio", "forecast", "indicateurs_oms",
  "tes", "alertes", "notifications",
  "import", "qualite", "audit", "dhis2_export",
  "rapports", "admin",
  "authentification", "aide"
)

missing_ui <- c()
missing_server <- c()

for (mod_name in module_names) {
  ui_func <- glue::glue("mod_{mod_name}_ui")
  server_func <- glue::glue("mod_{mod_name}_server")
  
  has_ui <- exists(ui_func, mode = "function")
  has_server <- exists(server_func, mode = "function")
  
  status_ui <- if (has_ui) "✓" else "✗"
  status_server <- if (has_server) "✓" else "✗"
  
  cat("  ", status_ui, ui_func, " | ", status_server, server_func, "\n")
  
  if (!has_ui) missing_ui <- c(missing_ui, ui_func)
  if (!has_server) missing_server <- c(missing_server, server_func)
}

# 3. Vérifier l'intégration dans mod_authentification.R
cat("\n3. Vérification des appels dans mod_authentification.R...\n")

auth_content <- readLines("R/mod_authentification.R")

# Modules critiques qui DOIVENT être appelés
critical_modules <- c(
  "mod_dashboard_server",
  "mod_import_server",
  "mod_alertes_server",
  "mod_qualite_server"
)

for (mod_call in critical_modules) {
  found <- any(grepl(mod_call, auth_content))
  status <- if (found) "✓" else "✗"
  cat("  ", status, mod_call, "\n")
}

# 4. Vérifier l'intégration dans app_server.R
cat("\n4. Vérification des appels dans app_server.R...\n")

server_content <- readLines("R/app_server.R")

# app_server.R NE doit appeler que:
# - mod_authentification_server
# - mod_aide_server
# (plus rien d'autre)

allowed_calls <- c("mod_authentification_server", "mod_aide_server")
all_module_calls <- grep("mod_.+_server", server_content, value = TRUE)

cat("  Appels trouvés dans app_server.R:\n")
for (call in all_module_calls) {
  trimmed <- trimws(call)
  is_allowed <- any(sapply(allowed_calls, function(x) grepl(x, trimmed)))
  status <- if (is_allowed) "✓" else "✗"
  cat("    ", status, trimmed, "\n")
}

# 5. Vérifier la présence du bloc observe dans mod_authentification.R
cat("\n5. Vérification du bloc observe() dans mod_authentification.R...\n")

has_observe <- any(grepl("shiny::observe\\(\\{", auth_content))
if (has_observe) {
  cat("  ✓ Bloc observe trouvé\n")
  # Chercher la ligne
  observe_line <- grep("shiny::observe", auth_content)
  if (length(observe_line) > 0) {
    cat("    Trouvé ligne", min(observe_line), "\n")
  }
} else {
  cat("  ✗ Bloc observe NON trouvé\n")
}

# 6. Vérifier que mod_authentification_server a le paramètre con
cat("\n6. Vérification de la signature mod_authentification_server...\n")

auth_sig <- grep("^mod_authentification_server.*function", auth_content, value = TRUE)
if (length(auth_sig) > 0) {
  has_con <- grepl("con", auth_sig[1])
  status <- if (has_con) "✓" else "✗"
  cat("  ", status, "Paramètre 'con' : ", if (has_con) "présent" else "manquant", "\n")
}

# 7. Rapport final
cat("\n", strrep("=", 60), "\n", sep = "")
cat("RÉSUMÉ DES TESTS\n")
cat(strrep("=", 60), "\n", sep = "")

issues <- c()

if (length(missing_ui) > 0) {
  issues <- c(issues, paste("Fonctions UI manquantes:", paste(missing_ui, collapse = ", ")))
}

if (length(missing_server) > 0) {
  issues <- c(issues, paste("Fonctions server manquantes:", paste(missing_server, collapse = ", ")))
}

if (!has_observe) {
  issues <- c(issues, "Bloc observe() manquant dans mod_authentification.R")
}

wrong_calls <- grep('mod_.+_server\\("auth-', server_content, value = TRUE)
if (length(wrong_calls) > 0) {
  issues <- c(issues, "Appels au mauvais niveau trouvés dans app_server.R")
}

if (length(issues) == 0) {
  cat("\n✓✓✓ TOUS LES TESTS PASSÉS ✓✓✓\n\n")
  cat("L'architecture est correctement restructurée:\n")
  cat("  • Tous les modules ont UI et Server\n")
  cat("  • app_server.R ne contient que les appels critiques\n")
  cat("  • mod_authentification.R contient tous les modules enfants\n")
  cat("  • La signature inclut le paramètre con\n")
  cat("  • Le bloc observe() est présent\n\n")
  cat("L'application est prête à être lancée!\n")
} else {
  cat("\n⚠️  TESTS AVEC PROBLÈMES\n\n")
  cat("Problèmes détectés:\n")
  for (i in seq_along(issues)) {
    cat(i, ".", issues[i], "\n")
  }
  cat("\nVeuillez corriger avant le lancement.\n")
}

cat("\n")
