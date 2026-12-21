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

    remember_token <- shiny::reactiveVal(NULL)
    auto_logue <- shiny::reactiveVal(FALSE)
    login_attempts <- shiny::reactiveVal(0)
    locked_until <- shiny::reactiveVal(NULL)
    trigger_refresh <- shiny::reactiveVal(0L)

    date_debut_r <- shiny::reactive(rv_global$date_debut) |>
      shiny::debounce(400L)
    date_fin_r <- shiny::reactive(rv_global$date_fin) |>
      shiny::debounce(400L)

    rv <- shiny::reactiveValues(data = NULL)

    # ── Sourcer les sous-fichiers DANS le scope du moduleServer ───────────
    # auth_server.Rfrag : observers login/inscription/tokens/déconnexion
    # app_main_ui.Rfrag : .render_main_app + output$main_app_ui
    # app_data.Rfrag    : données réactives partagées (df, df_individuel…)
    # app_modules.Rfrag : 38 appels mod_*_server
    # (.Rfrag : fragments sourcés en local=TRUE dans ce scope, jamais
    #  parsés au lazy-loading du package — voir R CMD INSTALL)
    source(file.path("R", "auth_server.Rfrag"), local = TRUE)
    source(file.path("R", "app_main_ui.Rfrag"), local = TRUE)
    source(file.path("R", "app_data.Rfrag"), local = TRUE)
    source(file.path("R", "app_modules.Rfrag"), local = TRUE)

    invisible(NULL)
  })
}
