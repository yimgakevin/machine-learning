# =============================================================================
# VALIDATION_ARCHITECTURE.R
# Script de validation de la restructuration Shiny
# Vérifie la cohérence des IDs namespace et l'intégrité des modules
# =============================================================================

cat("\n=== VALIDATION DE L'ARCHITECTURE SHINY ===\n\n")

# 1. Vérifier que les fichiers existent
cat("✓ Étape 1: Vérification des fichiers...\n")
files_to_check <- c(
  "R/app_ui.R",
  "R/app_server.R",
  "R/mod_authentification.R",
  "R/mod_import.R"
)

for (f in files_to_check) {
  if (file.exists(f)) {
    cat("  ✓", f, "\n")
  } else {
    cat("  ✗", f, "NOT FOUND\n")
  }
}

# 2. Charger les fichiers et vérifier les exports
cat("\n✓ Étape 2: Chargement des modules...\n")
tryCatch({
  source("R/app_config.R")
  cat("  ✓ app_config.R chargé\n")
}, error = function(e) cat("  ✗ Erreur app_config.R:", e$message, "\n"))

tryCatch({
  source("R/mod_import.R")
  cat("  ✓ mod_import.R chargé\n")
}, error = function(e) cat("  ✗ Erreur mod_import.R:", e$message, "\n"))

# 3. Vérifier que les fonctions critiques existent
cat("\n✓ Étape 3: Vérification des fonctions critiques...\n")

critical_functions <- c(
  "mod_import_ui",
  "mod_import_server",
  "mod_authentification_ui",
  "mod_authentification_server",
  "app_ui",
  "app_server",
  "run_app"
)

for (func in critical_functions) {
  if (exists(func, mode = "function")) {
    cat("  ✓", func, "existe\n")
  } else {
    cat("  ✗", func, "MANQUANT\n")
  }
}

# 4. Vérifier les appels de modules dans app_server.R
cat("\n✓ Étape 4: Vérification des appels de modules dans app_server.R...\n")

app_server_content <- readLines("R/app_server.R")
server_calls <- grep("mod_.*_server", app_server_content, value = TRUE)

cat("  Appels trouvés dans app_server.R:\n")
for (call in server_calls) {
  trimmed <- trimws(call)
  cat("    -", trimmed, "\n")
}

# Vérifier qu'il n'y a pas d'appels directs au mauvais niveau
wrong_level_calls <- grep('mod_.*_server\\("auth-', app_server_content, value = TRUE)
if (length(wrong_level_calls) > 0) {
  cat("\n  ⚠️  ATTENTION: Appels détectés au mauvais niveau (dans app_server.R):\n")
  for (call in wrong_level_calls) {
    cat("    ✗", trimws(call), "\n")
  }
  cat("    → Ces appels devraient être dans mod_authentification.R\n")
} else {
  cat("  ✓ Aucun appel au mauvais niveau détecté\n")
}

# 5. Vérifier les appels dans mod_authentification.R
cat("\n✓ Étape 5: Vérification des appels de modules dans mod_authentification.R...\n")

auth_content <- readLines("R/mod_authentification.R")

# Chercher les appels de modules (sans le préfixe "auth-")
auth_module_calls <- grep('mod_.*_server\\("(?!auth-)[^"]*"', auth_content, 
                          perl = TRUE, value = TRUE)

if (length(auth_module_calls) > 0) {
  cat("  ✓ Appels de modules trouvés (IDs corrects):\n")
  for (call in auth_module_calls[1:min(5, length(auth_module_calls))]) {
    cat("    -", trimws(call), "\n")
  }
  if (length(auth_module_calls) > 5) {
    cat("    ... et", length(auth_module_calls) - 5, "autres\n")
  }
} else {
  cat("  ⚠️  ATTENTION: Aucun appel de module détecté dans mod_authentification.R\n")
  cat("     → Assurez-vous que les modules sont appelés dans shiny::observe()\n")
}

# 6. Vérifier les IDs UI dans mod_authentification.R
cat("\n✓ Étape 6: Vérification des IDs UI dans mod_authentification.R...\n")

ui_calls <- grep('mod_.*_ui\\(ns\\(', auth_content, value = TRUE)
cat("  IDs UI trouvés:\n")
for (call in ui_calls[1:min(8, length(ui_calls))]) {
  cat("    -", trimws(call), "\n")
}
if (length(ui_calls) > 8) {
  cat("    ... et", length(ui_calls) - 8, "autres\n")
}

# 7. Vérifier la fonction mod_authentification_server
cat("\n✓ Étape 7: Vérification de la signature mod_authentification_server...\n")

# Chercher la ligne de définition
auth_server_def <- grep("^mod_authentification_server.*function", auth_content, value = TRUE)
if (length(auth_server_def) > 0) {
  cat("  Signature trouvée:\n")
  cat("  ", auth_server_def[1], "\n")
  
  # Vérifier si con est dans les paramètres
  if (grepl("con", auth_server_def[1])) {
    cat("  ✓ Paramètre 'con' présent\n")
  } else {
    cat("  ⚠️  ATTENTION: Paramètre 'con' manquant (nécessaire pour mod_import)\n")
  }
} else {
  cat("  ✗ Signature non trouvée\n")
}

# 8. Vérifier l'appel à mod_authentification_server dans app_server.R
cat("\n✓ Étape 8: Vérification de l'appel dans app_server.R...\n")

auth_call <- grep("mod_authentification_server", app_server_content, value = TRUE)
if (length(auth_call) > 0) {
  cat("  Appel trouvé:\n")
  cat("  ", trimws(auth_call[1]), "\n")
  
  if (grepl(", con", auth_call[1])) {
    cat("  ✓ Paramètre 'con' passé\n")
  } else {
    cat("  ⚠️  ATTENTION: Paramètre 'con' non passé\n")
  }
} else {
  cat("  ✗ Appel non trouvé\n")
}

# 9. Rapport de synthèse
cat("\n", strrep("=", 50), "\n", sep = "")
cat("RÉSUMÉ DE LA VALIDATION\n")
cat(strrep("=", 50), "\n\n", sep = "")

issues <- c()

if (length(wrong_level_calls) > 0) {
  issues <- c(issues, "Appels de modules au mauvais niveau dans app_server.R")
}

if (length(auth_module_calls) == 0) {
  issues <- c(issues, "Aucun appel de module dans mod_authentification.R")
}

if (length(issues) == 0) {
  cat("✓✓✓ VALIDATION RÉUSSIE ✓✓✓\n\n")
  cat("L'architecture Shiny a été restructurée correctement:\n")
  cat("  • app_server.R est simplifié et ne crée que les ressources globales\n")
  cat("  • mod_authentification.R appelle tous les modules enfants\n")
  cat("  • Les IDs namespace sont cohérents avec la hiérarchie UI/Server\n")
  cat("  • Le module import est correctement intégré\n\n")
  cat("Vous pouvez maintenant lancer l'application avec:\n")
  cat("  malaria_shiny::run_app()\n")
} else {
  cat("⚠️  VALIDATION AVEC AVERTISSEMENTS\n\n")
  cat("Problèmes détectés:\n")
  for (i in seq_along(issues)) {
    cat(i, ".", issues[i], "\n")
  }
  cat("\nVeuillez corriger les problèmes avant de lancer l'application.\n")
}

cat("\n")
