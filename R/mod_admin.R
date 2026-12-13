# Module Administration & Gestion Système
# Malaria AI Decision System
# =============================================================================

#' UI du module Administration
#' @param id Namespace Shiny
#' @export
mod_admin_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    # ── Chargement des données de démonstration (à la demande) ──
    if (identical(Sys.getenv("MALARIA_ENABLE_DEMO"), "1")) shiny::fluidRow(
      shiny::column(12,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("database"), " Données de démonstration"),
          status = "info", solidHeader = TRUE, width = 12,
          shiny::p("La base démarre vide. Ce bouton charge le jeu de ",
                   "démonstration (CSV standard) dans la base — à utiliser ",
                   "une seule fois. Vous pouvez aussi importer vos propres ",
                   "données via le module Import."),
          shiny::actionButton(ns("btn_demo"),
            shiny::tagList(shiny::icon("download"), " Charger les données de démonstration"),
            class = "btn-info btn-sm")
        )
      )
    ),

    shiny::fluidRow(
      shiny::column(12,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("heart-pulse"), " Santé des sessions"),
          status = "info", solidHeader = TRUE, width = 12,
          shiny::p(class = "text-muted small",
            "Compteurs du processus (onglet rechargé à chaque visite) : sessions, ",
            "erreurs interceptées par sans_erreur(), workers asynchrones."),
          shiny::uiOutput(ns("sante"))
        )
      )
    ),

    shiny::fluidRow(
      shiny::column(3,
        bs4Dash::bs4Card(
          title = "Gestion Utilisateurs", status = "primary", width = 12,
          shiny::actionButton(
            ns("btn_new_user"), "Nouvel Utilisateur",
            icon = shiny::icon("user-plus"), class = "btn-primary btn-block"
          ),
          shiny::hr(),
          shiny::p("Tous les comptes authentifies disposent du meme acces.")
        )
      ),
      shiny::column(9,
        bs4Dash::bs4Card(
          title = "Logs Système & Audits",
          status = "gray", solidHeader = TRUE, width = 12,
          DT::DTOutput(ns("table_logs"))
        )
      )
    )
  )
}

# =============================================================================
# SERVEUR
# =============================================================================

#' Serveur du module Administration
#' @param id Namespace
#' @param rv_global ReactiveValues global
#' @param con Connexion DuckDB
#' @export
mod_admin_server <- function(id, rv_global, con) {
  shiny::moduleServer(id, function(input, output, session) {

    # Chargement des données de démonstration à la demande
    shiny::observeEvent(input$btn_demo, sans_erreur(function() {
      if (!identical(Sys.getenv("MALARIA_ENABLE_DEMO"), "1")) return()
      if (!verifier_droits(rv_global, "admin", "can_manage_users")) {
        shinyWidgets::sendSweetAlert(session, title = "Accès refusé",
          text = "Rôle insuffisant pour charger les données de démonstration.",
          type = "error")
        return()
      }
      shiny::withProgress(message = "Chargement de la démonstration…", {
        n <- tryCatch(precharger_donnees_csv(con), error = function(e) NULL)
      })
      n_rows <- tryCatch(
        DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM cas_individuels")$n,
        error = function(e) 0)
      if (n_rows > 0) {
        rv_global$data_imported <- TRUE
        shinyWidgets::sendSweetAlert(session, title = "Données chargées",
          text = paste(n_rows, "enregistrements de démonstration disponibles.",
                       "Les modules sont déverrouillés pour cette session."),
          type = "success")
      } else {
        shinyWidgets::sendSweetAlert(session, title = "Échec",
          text = "Le chargement n'a rien ajouté — vérifiez le CSV de démonstration.",
          type = "error")
      }
    }, session, titre = "Chargement de démonstration impossible",
      contexte = "[ADMIN] démo"))

    output$sante <- shiny::renderUI({
      cp <- compteurs_snapshot()
      err_ctx <- cp[grepl("^err_", names(cp))]
      shiny::tagList(
        shiny::p(paste0("Sessions démarrées : ", cp$sessions %||% 0L,
                        " — terminées : ", cp$sessions_terminees %||% 0L)),
        shiny::p(paste0("Erreurs interceptées (sans_erreur) : ",
                        cp$erreurs %||% 0L,
                        " — workers asynchrones actifs : ",
                        cp$workers_actifs %||% 0L,
                        " / total lancés : ", cp$workers_total %||% 0L)),
        if (length(err_ctx)) shiny::p(
          class = "text-muted small",
          paste0("Erreurs par contexte : ",
                 paste0(sub("^err_", "", names(err_ctx)), "=", err_ctx,
                        collapse = " ; ")))
      )
    })

    output$table_logs <- DT::renderDT({
      # Logs fictifs pour l'interface
      logs <- data.frame(
        Horodatage = Sys.time() - (4:1) * 3600,
        Utilisateur = c("admin", "analyste", "admin", "viewer"),
        Action = c("Connexion", "Export PDF", "Update DB", "Lecture"),
        Niveau = c("INFO", "INFO", "WARN", "INFO")
      )
      DT::datatable(logs, options = list(pageLength = 5))
    })
  })
}
