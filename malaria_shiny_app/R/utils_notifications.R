# =============================================================================
# R/utils_notifications.R
# Complement aux notifications et waiters definis dans R/utils_ux.R
# (notify_info, page waiter, execution encadree par un spinner)
# Malaria AI Decision System
# =============================================================================

#' Affiche une notification d'information
#'
#' @param msg Message a afficher
#' @param duration Duree d'affichage en secondes (NULL = persistant)
#' @return Invisible NULL
#' @export
notify_info <- function(msg, duration = 4) {
  shiny::showNotification(
    shiny::tagList(shiny::icon("info-circle"), " ", msg),
    type = "default", duration = duration
  )
}

#' Cree un waiter pour la page entiere
#'
#' @param msg Message a afficher
#' @param color Couleur de fond CSS
#' @return Objet Waiter avec les methodes show() et hide()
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

#' Execute une expression en affichant un waiter, puis le masque
#'
#' @param waiter Objet Waiter cree par make_waiter()
#' @param expr Expression a evaluer
#' @return Resultat de l'expression, ou NULL en cas d'erreur
#' @export
with_waiter <- function(waiter, expr) {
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
