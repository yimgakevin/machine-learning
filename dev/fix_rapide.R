# =============================================================================
# fix_rapide.R
# Correction rapide pour Malaria AI Decision System
# =============================================================================
# À SOURCER depuis la racine du projet avant de lancer l'application:
# source("dev/fix_rapide.R")
# =============================================================================

cat("\n========================================\n")
cat("CORRECTION RAPIDE - Malaria AI System\n")
cat("========================================\n\n")

# ── 1. Charger utils_ux.R (FICHIER CRITIQUE!) ────────────────────────────────
if (file.exists("R/utils_ux.R")) {
  source("R/utils_ux.R", encoding = "UTF-8", local = FALSE)
  cat("✓ utils_ux.R chargé avec succès\n")
} else if (file.exists("utils_ux.R")) {
  source("utils_ux.R", encoding = "UTF-8", local = FALSE)
  cat("✓ utils_ux.R chargé (dossier courant)\n")
} else {
  cat("⚠️  utils_ux.R non trouvé - création des fonctions de secours...\n")
  
  # Créer les fonctions de secours
  make_waiter <<- function(id, msg = NULL) {
    html <- if (!is.null(msg)) {
      shiny::tagList(
        waiter::spin_loaders(12, color = "#3498db"),
        shiny::br(),
        shiny::p(msg, style = "color:#555; font-size:13px; margin-top:8px;")
      )
    } else {
      waiter::spin_loaders(12, color = "#3498db")
    }
    waiter::Waiter$new(id = id, html = html, color = "rgba(255,255,255,0.85)")
  }
  
  notify_ok <<- function(msg, duration = 4) {
    shiny::showNotification(
      shiny::tagList(shiny::icon("check-circle"), " ", msg),
      type = "message", duration = duration
    )
  }
  
  notify_warn <<- function(msg, duration = 6) {
    shiny::showNotification(
      shiny::tagList(shiny::icon("exclamation-triangle"), " ", msg),
      type = "warning", duration = duration
    )
  }
  
  notify_error <<- function(msg, duration = 8) {
    shiny::showNotification(
      shiny::tagList(shiny::icon("times-circle"), " ", msg),
      type = "error", duration = duration
    )
  }
  
  `%||%` <<- function(x, y) if (is.null(x)) y else x
  
  cat("✓ Fonctions de secours créées\n")
}

# ── 2. Vérification des fonctions ────────────────────────────────────────────
cat("\nVérification des fonctions:\n")
fonctions <- c("make_waiter", "notify_ok", "notify_warn", "notify_error", "%||%")
all_ok <- TRUE
for (fn in fonctions) {
  if (exists(fn)) {
    cat("  ✓", fn, "\n")
  } else {
    cat("  ✗", fn, "(PROBLÈME)\n")
    all_ok <- FALSE
  }
}

# ── 3. Message final ─────────────────────────────────────────────────────────
cat("\n========================================\n")
if (all_ok) {
  cat("✅ CORRECTION APPLIQUÉE AVEC SUCCÈS!\n")
  cat("\nVous pouvez maintenant lancer l'application:\n")
  cat("  run_app()\n")
} else {
  cat("⚠️  CERTAINES FONCTIONS SONT MANQUANTES\n")
  cat("Vérifiez que vous êtes dans le bon dossier.\n")
}
cat("========================================\n")
