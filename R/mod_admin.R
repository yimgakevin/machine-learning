# =============================================================================
# R/mod_admin.R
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
          shiny::p(class = "small",
            "Rôles : admin, analyste, supervisor (accès complet) ; ",
            "viewer et standard (lecture seule)."),
          shiny::p(class = "small text-muted",
            "La création de compte exige le droit ",
            shiny::code("can_manage_users"), " et est journalisée.")
        )
      ),
      shiny::column(9,
        bs4Dash::bs4Card(
          title = "Comptes & Journal de sécurité", status = "gray",
          solidHeader = TRUE, width = 12,
          shiny::h5(shiny::icon("users"), " Comptes utilisateurs"),
          DT::DTOutput(ns("table_users")),
          shiny::hr(),
          shiny::h5(shiny::icon("list-check"), " Journal de sécurité ",
            shiny::tags$small(class = "text-muted",
              "(en mémoire du processus, non persisté)")),
          shiny::actionButton(ns("btn_refresh_logs"), "Actualiser",
            icon = shiny::icon("rotate-right"), class = "btn-xs btn-default"),
          shiny::br(), shiny::br(),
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
    # Les entrées de la modale « Nouvel Utilisateur » sont créées côté serveur :
    # sans cette ligne, ns() est introuvable et le formulaire ne s'ouvre pas.
    ns <- session$ns
    refresh_users <- shiny::reactiveVal(0L)
    refresh_logs  <- shiny::reactiveVal(0L)
    utilisateur_courant <- function() {
      tryCatch(rv_global$user$username %||% "?", error = function(e) "?")
    }
    acces_refuse <- function(contexte) {
      journaliser_securite(con, utilisateur_courant(), "acces_refuse", contexte)
      shinyWidgets::sendSweetAlert(session, title = "Accès refusé",
        text = "Votre rôle ne permet pas cette opération d'administration.",
        type = "error")
    }

    # Chargement des données de démonstration à la demande
    shiny::observeEvent(input$btn_demo, sans_erreur(function() {
      if (!identical(Sys.getenv("MALARIA_ENABLE_DEMO"), "1")) return()
      if (!verifier_droits(rv_global, "admin", "can_manage_users")) {
        acces_refuse("chargement_demo")
        return()
      }
      shiny::withProgress(message = "Chargement de la démonstration…", {
        tryCatch(precharger_donnees_csv(con), error = function(e) NULL)
      })
      n_rows <- tryCatch(
        DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM cas_individuels")$n,
        error = function(e) 0)
      if (n_rows > 0) {
        rv_global$data_imported <- TRUE
        journaliser_securite(con, utilisateur_courant(), "chargement_demo",
                             paste(n_rows, "enregistrements"))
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

    # ── Création de compte (modale) ──────────────────────────────────────────
    shiny::observeEvent(input$btn_new_user, sans_erreur(function() {
      if (!verifier_droits(rv_global, "admin", "can_manage_users")) {
        acces_refuse("creation_compte (ouverture formulaire)")
        return()
      }
      shiny::showModal(shiny::modalDialog(
        title = "Créer un compte utilisateur",
        shiny::textInput(ns("nu_identifiant"), "Identifiant"),
        shiny::textInput(ns("nu_email"), "Adresse e-mail"),
        shiny::textInput(ns("nu_nom"), "Nom complet"),
        shiny::passwordInput(ns("nu_mdp"),
          "Mot de passe (8+ caractères, lettres et chiffres)"),
        shiny::selectInput(ns("nu_role"), "Rôle",
          choices = c("standard (lecture seule)" = "standard",
                      "viewer (lecture seule)" = "viewer",
                      "analyste (accès complet)" = "analyste",
                      "supervisor (accès complet)" = "supervisor",
                      "admin (accès complet)" = "admin"),
          selected = "standard"),
        footer = shiny::tagList(
          shiny::modalButton("Annuler"),
          shiny::actionButton(ns("btn_creer_user"), "Créer le compte",
                              class = "btn-primary")
        ),
        easyClose = TRUE
      ))
    }, session, titre = "Ouverture du formulaire impossible",
      contexte = "[ADMIN] création compte (modale)"))

    shiny::observeEvent(input$btn_creer_user, sans_erreur(function() {
      if (!verifier_droits(rv_global, "admin", "can_manage_users")) {
        acces_refuse("creation_compte")
        return()
      }
      ident <- trimws(input$nu_identifiant %||% "")
      email <- trimws(input$nu_email %||% "")
      nom   <- trimws(input$nu_nom %||% "")
      mdp   <- input$nu_mdp %||% ""
      role  <- input$nu_role %||% "standard"
      if (!nzchar(ident) || !nzchar(email) || !nzchar(nom) || !nzchar(mdp)) {
        shinyWidgets::sendSweetAlert(session, "Champs incomplets",
          "Identifiant, e-mail, nom et mot de passe sont requis.", "warning")
        return()
      }
      res <- creer_utilisateur(con, ident, email, mdp, nom,
                               reglementaire_ok = TRUE, role = role)
      if (isTRUE(res$ok)) {
        journaliser_securite(con, utilisateur_courant(), "creation_compte",
                             paste0(ident, " role=", role))
        shiny::removeModal()
        refresh_users(refresh_users() + 1L)
        refresh_logs(refresh_logs() + 1L)
        shinyWidgets::sendSweetAlert(session, "Compte créé",
          paste0("Le compte « ", ident, " » (", role, ") est actif."), "success")
      } else {
        shinyWidgets::sendSweetAlert(session, "Création refusée",
          res$message %||% "Erreur inconnue.", "error")
      }
    }, session, titre = "Création de compte impossible",
      contexte = "[ADMIN] création compte"))

    # ── Santé du processus (compteurs réels) ─────────────────────────────────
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

    # ── Comptes réels (base) ─────────────────────────────────────────────────
    output$table_users <- DT::renderDT({
      refresh_users()
      DT::datatable(lister_utilisateurs(con), rownames = FALSE,
                    options = list(pageLength = 10, scrollX = TRUE))
    })

    # ── Journal de sécurité réel (mémoire du processus) ──────────────────────
    shiny::observeEvent(input$btn_refresh_logs, refresh_logs(refresh_logs() + 1L))
    output$table_logs <- DT::renderDT({
      refresh_logs()
      j <- journal_securite_snapshot()
      DT::datatable(j, rownames = FALSE,
                    options = list(pageLength = 10,
                                   order = list(list(0, "desc"))))
    })
  })
}
