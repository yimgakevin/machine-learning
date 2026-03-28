# =============================================================================
# R/app_ui.R
# Interface utilisateur racine de l'application
# Malaria AI Decision System
# =============================================================================

#' UI racine de l'application
#'
#' @param request Objet de requête Shiny (pour bookmarking)
#' @return tagList de l'interface
#' @export
app_ui <- function(request) {
  shiny::tagList(
    # Activation de shinyjs + waiter + rintrojs
    shinyjs::useShinyjs(),
    waiter::useWaiter(),
    rintrojs::introjsUI(),
    waiter::waiterShowOnLoad(
      html  = shiny::tagList(
        waiter::spin_loaders(12, color = "#ffffff"),
        shiny::br(),
        shiny::p("Chargement de l'application…",
                 style = "color:#fff; font-size:15px; margin-top:10px;")
      ),
      color = "#2c3e50"
    ),

    # CSS global
    shiny::tags$head(
      shiny::tags$style(shiny::HTML("
        body { font-family: 'Segoe UI', Tahoma, Geneva, Verdana, sans-serif; }
        .login-page { position: fixed; top: 0; left: 0; width: 100%; z-index: 9999; }
        #db-banner { display:none; position:fixed; bottom:0; left:0; right:0;
                     background:#c0392b; color:#fff; text-align:center;
                     padding:10px; z-index:9998; font-weight:600; }
      "))
    ),

    # Bannière connexion DB perdue (affichée par app_server si con = NULL)
    shiny::tags$div(
      id = "db-banner",
      shiny::icon("database"), " ",
      "Connexion à la base de données perdue — veuillez relancer l'application."
    ),

    # Module d'authentification (contient toute l'application après login)
    mod_authentification_ui("auth"),

    # Bouton d'aide flottant — visible sur toutes les pages
    mod_aide_ui("aide")
  )
}
