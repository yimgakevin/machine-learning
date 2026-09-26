# =============================================================================
# R/utils_ux.R
# Fonctions utilitaires UX — Notifications et Waiters
# Malaria AI Decision System
# =============================================================================

#' Crée un objet Waiter pour un élément UI
#'
#' @param id ID de l'élément UI à masquer
#' @param msg Message à afficher (optionnel)
#' @return Objet Waiter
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

#' Affiche une notification de succès
#'
#' @param msg Message à afficher
#' @param duration Durée d'affichage en secondes
#' @export
notify_ok <- function(msg, duration = 4) {
  shiny::showNotification(
    shiny::tagList(shiny::icon("check-circle"), " ", msg),
    type = "message", duration = duration
  )
}

#' Affiche une notification d'avertissement
#'
#' @param msg Message à afficher
#' @param duration Durée d'affichage en secondes
#' @export
notify_warn <- function(msg, duration = 6) {
  shiny::showNotification(
    shiny::tagList(shiny::icon("exclamation-triangle"), " ", msg),
    type = "warning", duration = duration
  )
}

#' Affiche une notification d'erreur
#'
#' @param msg Message à afficher
#' @param duration Durée d'affichage en secondes
#' @export
notify_error <- function(msg, duration = 8) {
  shiny::showNotification(
    shiny::tagList(shiny::icon("times-circle"), " ", msg),
    type = "error", duration = duration
  )
}

#' Opérateur de coalescence NULL
#'
#' @param x Valeur à tester
#' @param y Valeur de remplacement si x est NULL
#' @return x si non-NULL, sinon y
#' @export
`%||%` <- function(x, y) if (is.null(x)) y else x
