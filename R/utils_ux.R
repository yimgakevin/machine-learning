# =============================================================================
# R/utils_ux.R
# Helpers UX — spinners, notifications, validation
# Malaria AI Decision System
# =============================================================================


# ── Notifications ──────────────────────────────────────────────────────────────

#' Notification d'erreur visible
#' @param msg Message à afficher
#' @param duration Durée en secondes (NULL = persistant)
#' @export
notify_error <- function(msg, duration = 8) {
  shiny::showNotification(
    shiny::tagList(shiny::icon("times-circle"), " ", msg),
    type     = "error",
    duration = duration
  )
}

#' Notification d'avertissement
#' @export
notify_warn <- function(msg, duration = 6) {
  shiny::showNotification(
    shiny::tagList(shiny::icon("exclamation-triangle"), " ", msg),
    type     = "warning",
    duration = duration
  )
}

#' Notification de succès
#' @export
notify_ok <- function(msg, duration = 4) {
  shiny::showNotification(
    shiny::tagList(shiny::icon("check-circle"), " ", msg),
    type     = "message",
    duration = duration
  )
}

#' Alerte modale d'erreur (SweetAlert)
#' @param session Session Shiny
#' @param titre Titre de la boîte
#' @param msg   Texte du message
#' @export
alert_error <- function(session, titre = "Erreur", msg) {
  shinyWidgets::sendSweetAlert(
    session = session,
    title   = titre,
    text    = msg,
    type    = "error"
  )
}


# ── Validation des données ────────────────────────────────────────────────────

#' Valider qu'un dataframe est non vide avant un rendu
#'
#' Utilise \code{shiny::validate()} pour afficher un message clair
#' plutôt qu'un rendu vide ou une erreur technique.
#'
#' @param df    Dataframe à tester
#' @param msg   Message affiché si vide
#' @param min_n Nombre minimum de lignes requis (défaut 1)
#' @export
validate_data <- function(df, msg = "Aucune donnée disponible pour la période sélectionnée.",
                          min_n = 1L) {
  shiny::validate(
    shiny::need(
      !is.null(df) && nrow(df) >= min_n,
      msg
    )
  )
}

#' Valider qu'une colonne est présente et non entièrement NA
#' @export
validate_col <- function(df, col, msg = NULL) {
  if (is.null(msg)) msg <- glue::glue("La variable '{col}' est absente ou vide.")
  shiny::validate(
    shiny::need(col %in% names(df) && !all(is.na(df[[col]])), msg)
  )
}


# ── Spinners waiter ───────────────────────────────────────────────────────────

#' Créer un waiter pour un output spécifique
#'
#' @param id  ID de l'output (après \code{ns()})
#' @param msg Message optionnel sous le spinner
#' @return Objet \code{waiter::Waiter}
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

#' Exécuter un bloc de code avec spinner sur un output
#'
#' Affiche le spinner avant l'exécution, le cache à la fin (succès ou erreur).
#'
#' @param waiter Objet Waiter créé par \code{make_waiter()}
#' @param expr   Expression à exécuter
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


# ── Message d'état vide (rendu HTML) ─────────────────────────────────────────

#' UI d'un état vide avec icône et message
#' @param msg    Message principal
#' @param icon   Nom de l'icône Font Awesome
#' @param color  Couleur du texte (classe Bootstrap)
#' @export
empty_state <- function(msg = "Aucune donnée à afficher.",
                        icon = "database",
                        color = "text-muted") {
  shiny::div(
    class = paste("text-center py-5", color),
    style = "min-height: 120px; display:flex; flex-direction:column;
             align-items:center; justify-content:center;",
    shiny::icon(icon, style = "font-size:2.5rem; margin-bottom:12px; opacity:.5;"),
    shiny::p(msg, style = "font-size:14px; margin:0;")
  )
}
