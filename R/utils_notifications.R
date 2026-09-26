# =============================================================================
# R/utils_notifications.R
# Fonctions utilitaires pour les notifications et les spinners waiter
# Malaria AI Decision System - CORRECTIONS
# =============================================================================
# 
# NOTE IMPORTANTE: Ce fichier est un SUPPLÉMENT à utils_ux.R qui contient
# déjà les fonctions notify_* et make_waiter. Ce fichier n'est nécessaire
# que si utils_ux.R n'est pas chargé ou si vous voulez des alternatives.
#
# Pour corriger l'application, assurez-vous que utils_ux.R est chargé dans
# run_app.R ou app_server.R
# =============================================================================

# ── Opérateur de coalescence NULL ─────────────────────────────────────────────
if (!exists("%||%")) {
  #' Opérateur de coalescence NULL
  #' @param x Valeur principale
  #' @param y Valeur de remplacement si x est NULL
  #' @return x si non-NULL, sinon y
  #' @export
  `%||%` <- function(x, y) {
    if (is.null(x)) y else x
  }
}

# ── Fonctions de notification toast ───────────────────────────────────────────
# Ces fonctions utilisent shiny::showNotification (notifications discrètes)
# plutôt que SweetAlert (modaux bloquants)

if (!exists("notify_ok")) {
  #' Affiche une notification de succès
  #' @param msg Message à afficher
  #' @param duration Durée en secondes (défaut: 4)
  #' @export
  notify_ok <- function(msg, duration = 4) {
    shiny::showNotification(
      shiny::tagList(shiny::icon("check-circle"), " ", msg),
      type = "message",
      duration = duration
    )
  }
}

if (!exists("notify_warn")) {
  #' Affiche une notification d'avertissement
  #' @param msg Message à afficher
  #' @param duration Durée en secondes (défaut: 6)
  #' @export
  notify_warn <- function(msg, duration = 6) {
    shiny::showNotification(
      shiny::tagList(shiny::icon("exclamation-triangle"), " ", msg),
      type = "warning",
      duration = duration
    )
  }
}

if (!exists("notify_error")) {
  #' Affiche une notification d'erreur
  #' @param msg Message à afficher
  #' @param duration Durée en secondes (défaut: 8, NULL = persistant)
  #' @export
  notify_error <- function(msg, duration = 8) {
    shiny::showNotification(
      shiny::tagList(shiny::icon("times-circle"), " ", msg),
      type = "error",
      duration = duration
    )
  }
}

if (!exists("notify_info")) {
  #' Affiche une notification d'information
  #' @param msg Message à afficher
  #' @param duration Durée en secondes (défaut: 4)
  #' @export
  notify_info <- function(msg, duration = 4) {
    shiny::showNotification(
      shiny::tagList(shiny::icon("info-circle"), " ", msg),
      type = "default",
      duration = duration
    )
  }
}

# ── Fonctions waiter simplifiées ─────────────────────────────────────────────

if (!exists("make_waiter")) {
  #' Crée un objet waiter pour un élément spécifique
  #'
  #' Cette fonction crée un spinner de chargement qui peut être
  #' affiché/masqué sur un élément UI spécifique.
  #'
  #' @param id ID de l'élément cible (avec namespace si dans un module)
  #' @param msg Message à afficher (optionnel)
  #' @return Objet Waiter avec les méthodes show() et hide()
  #' @export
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
}

if (!exists("make_waiter_page")) {
  #' Crée un waiter pour la page entière
  #'
  #' @param msg Message à afficher
  #' @param color Couleur de fond (défaut: "#2c3e50")
  #' @return Objet Waiter avec les méthodes show() et hide()
  #' @export
  make_waiter_page <- function(msg = "Chargement...", color = "#2c3e50") {
    waiter::Waiter$new(
      html = shiny::tagList(
        waiter::spin_loaders(12, color = "#ffffff"),
        shiny::br(),
        shiny::p(msg, style = "color:#fff; margin-top:10px;")
      ),
      color = color
    )
  }
}

# ── Helper pour exécuter avec spinner ─────────────────────────────────────────

if (!exists("with_waiter")) {
  #' Exécuter un bloc de code avec spinner sur un output
  #'
  #' Affiche le spinner avant l'exécution, le cache à la fin (succès ou erreur).
  #'
  #' @param waiter Objet Waiter créé par make_waiter()
  #' @param expr Expression à exécuter
  #' @param session Session Shiny (pour les notifications d'erreur)
  #' @export
  with_waiter <- function(waiter, expr, session = shiny::getDefaultReactiveDomain()) {
    waiter$show()
    on.exit(waiter$hide(), add = TRUE)
    tryCatch(
      expr,
      error = function(e) {
        notify_error(conditionMessage(e))
        NULL
      }
    )
  }
}
