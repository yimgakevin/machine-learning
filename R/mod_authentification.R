# =============================================================================
# R/mod_authentification.R
# Orchestrateur mince — délègue vers auth_pages.R (UI), auth_server.R
# (observers), app_main_ui.R (dashboard), app_modules.R (38 serveurs)
# Chaque sous-fichier est sourcé avec local=TRUE DANS le moduleServer :
# il hérite de input, output, session, ns, rv_global, con et de toutes
# les variables partagées définies ci-dessous.
# =============================================================================

# La UI (mod_authentification_ui) est définie dans R/auth_pages.R

#' Serveur du module Authentification
#' @param id Namespace
#' @param rv_global ReactiveValues global
#' @param con Connexion DuckDB
#' @export
mod_authentification_server <- function(id, rv_global, con = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    username <- password <- actif <- NULL

    # ── État partagé (hérité par tous les sous-fichiers sourcés) ──────────
    # Aucun compte codé en dur : la base d'utilisateurs (table `utilisateurs`,
    # hachage salé) est la seule source — voir verifier_utilisateur_db().

    login_attempts <- shiny::reactiveVal(0)
    locked_until <- shiny::reactiveVal(NULL)
    # remember_token / auto_logue : definis dans auth_server.Rfrag
    # trigger_refresh / date_debut_r / date_fin_r : definis dans app_data.Rfrag

    rv <- shiny::reactiveValues(data = NULL)

    # ── Initialisation différée des modules ───────────────────────────────
    # Les 38 modules serveur (app_modules.Rfrag) et les données réactives
    # partagées (app_data.Rfrag) ne sont enregistrés qu'après authentification
    # réussie : l'écran de connexion répond immédiatement (au lieu de subir
    # l'enregistrement Shiny de tous les outputs/observers avant même de
    # traiter le clic) et aucune session non authentifiée n'instancie les
    # modules.
    .env_module <- environment()
    .modules_initialises <- FALSE
    .initialiser_modules <- function() {
      if (isTRUE(.modules_initialises)) return(invisible(FALSE))
      .modules_initialises <<- TRUE
      source(file.path("R", "app_data.Rfrag"), local = .env_module)
      source(file.path("R", "app_modules.Rfrag"), local = .env_module)
      invisible(TRUE)
    }

    # ── Sourcer les sous-fichiers DANS le scope du moduleServer ───────────
    # auth_server.Rfrag : observers login/inscription/tokens/déconnexion
    # app_main_ui.Rfrag : .render_main_app + output$main_app_ui
    # app_data.Rfrag    : données réactives partagées (df, df_individuel…)
    # app_modules.Rfrag : 38 appels mod_*_server
    # (.Rfrag : fragments sourcés en local=TRUE dans ce scope, jamais
    #  parsés au lazy-loading du package — voir R CMD INSTALL)
    source(file.path("R", "auth_server.Rfrag"), local = TRUE)
    source(file.path("R", "app_main_ui.Rfrag"), local = TRUE)

    invisible(NULL)
  })
}
