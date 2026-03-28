# =============================================================================
# R/mod_authentification.R
# Module Authentification & Gestion des Rôles
# Niveau Enterprise - Malaria AI Decision System
# =============================================================================

#' UI du module Authentification
#' @param id Namespace Shiny
#' @export
mod_authentification_ui <- function(id) {
  ns <- shiny::NS(id)
  
  shiny::tagList(
    shiny::div(
      id = ns("login_page"),
      class = "login-page",
      style = "
        background: linear-gradient(135deg, #1a5276 0%, #2c3e50 100%);
        min-height: 100vh;
        display: flex;
        align-items: center;
        justify-content: center;
      ",
      
      shiny::div(
        class = "login-box",
        style = "
          background: white;
          padding: 40px;
          border-radius: 15px;
          box-shadow: 0 20px 60px rgba(0,0,0,0.3);
          width: 100%;
          max-width: 450px;
        ",
        
        shiny::div(
          style = "text-align: center; margin-bottom: 30px;",
          shiny::icon("shield", style = "font-size: 60px; color: #c0392b;"),
          shiny::h2("Malaria AI Decision System", style = "color: #2c3e50; margin-top: 15px;"),
          shiny::p("Système décisionnel IA - Surveillance du paludisme", 
                   style = "color: #7f8c8d;")
        ),
        
        shiny::textInput(
          ns("username"),
          shiny::tagList(shiny::icon("user"), " Nom d'utilisateur"),
          placeholder = "Entrez votre identifiant"
        ),
        
        shiny::passwordInput(
          ns("password"),
          shiny::tagList(shiny::icon("lock"), " Mot de passe"),
          placeholder = "Entrez votre mot de passe"
        ),
        
        shiny::div(
          style = "margin-bottom: 20px;",
          shinyWidgets::materialSwitch(
            ns("remember_me"),
            "Se souvenir de moi",
            value = FALSE,
            status = "primary"
          )
        ),
        
        shiny::actionButton(
          ns("btn_login"),
          shiny::tagList(shiny::icon("right-to-bracket"), " Connexion"),
          class = "btn btn-primary btn-lg btn-block",
          style = "background: #c0392b; border: none;"
        ),
        
        shiny::hr(),
        
        shiny::div(
          style = "text-align: center;",
          shiny::actionLink(
            ns("link_forgot"),
            shiny::tagList(shiny::icon("key"), " Mot de passe oublié ?")
          ),
          shiny::br(),
          shiny::actionLink(
            ns("link_register"),
            shiny::tagList(shiny::icon("user-plus"), " Demander un accès")
          )
        ),
        
        shiny::div(
          style = "margin-top: 30px; padding: 15px; background: #ecf0f1; border-radius: 8px;",
          shiny::p(
            shiny::icon("info-circle"), " ",
            shiny::strong("Comptes de démonstration :"),
            shiny::br(),
            "admin / admin123 (Administrateur)",
            shiny::br(),
            "analyste / analyste123 (Analyste)",
            shiny::br(),
            "viewer / viewer123 (Lecture seule)"
          )
        )
      )
    ),
    
    shiny::uiOutput(ns("main_app_ui"))
  )
}

#' Serveur du module Authentification
#' @param id Namespace
#' @param rv_global ReactiveValues global
#' @export
mod_authentification_server <- function(id, rv_global) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # Base de données utilisateurs (en production: base sécurisée)
    users_db <- shiny::reactive({
      data.frame(
        username = c("admin", "analyste", "viewer", "supervisor"),
        password = c(
          digest::digest("admin123", algo = "sha256"),
          digest::digest("analyste123", algo = "sha256"),
          digest::digest("viewer123", algo = "sha256"),
          digest::digest("supervisor123", algo = "sha256")
        ),
        role = c("admin", "analyste", "viewer", "supervisor"),
        nom_complet = c("Administrateur", "Analyste Épidémiologiste", 
                        "Observateur", "Superviseur Régional"),
        region = c("Toutes", "Nord", "Sud", "Est"),
        derniere_connexion = as.POSIXct(NA),
        actif = TRUE,
        stringsAsFactors = FALSE
      )
    })
    
    # Permissions par rôle
    permissions <- list(
      admin = list(
        modules = c("dashboard", "tendances", "stats", "cartes", "predictions",
                    "risque", "anomalies", "survie", "climat", "simulation",
                    "alertes", "import", "qualite", "audit", "rapports",
                    "admin"),
        can_export = TRUE,
        can_import = TRUE,
        can_delete = TRUE,
        can_manage_users = TRUE
      ),
      analyste = list(
        modules = c("dashboard", "tendances", "stats", "cartes", "predictions",
                    "risque", "anomalies", "survie", "climat", "simulation",
                    "alertes", "rapports"),
        can_export = TRUE,
        can_import = TRUE,
        can_delete = FALSE,
        can_manage_users = FALSE
      ),
      viewer = list(
        modules = c("dashboard", "tendances", "cartes", "rapports"),
        can_export = FALSE,
        can_import = FALSE,
        can_delete = FALSE,
        can_manage_users = FALSE
      ),
      supervisor = list(
        modules = c("dashboard", "tendances", "stats", "cartes", "predictions",
                    "risque", "alertes", "rapports", "audit"),
        can_export = TRUE,
        can_import = FALSE,
        can_delete = FALSE,
        can_manage_users = FALSE
      )
    )
    
    # Tentatives de connexion (anti-bruteforce)
    login_attempts <- shiny::reactiveVal(0)
    locked_until <- shiny::reactiveVal(NULL)
    
    # Connexion
    shiny::observeEvent(input$btn_login, {
      # Vérifier si compte verrouillé
      if (!is.null(locked_until()) && Sys.time() < locked_until()) {
        shinyWidgets::sendSweetAlert(
          session = session,
          title = "Compte temporairement verrouillé",
          text = paste("Veuillez réessayer dans", 
                      round(difftime(locked_until(), Sys.time(), units = "mins")), 
                      "minutes"),
          type = "error"
        )
        return()
      }
      
      # Vérifier credentials
      users <- users_db()
      hashed_pwd <- digest::digest(input$password, algo = "sha256")
      
      user_match <- users |>
        dplyr::filter(
          username == input$username,
          password == hashed_pwd,
          actif == TRUE
        )
      
      if (nrow(user_match) == 1) {
        # Connexion réussie
        login_attempts(0)
        locked_until(NULL)
        
        # Mettre à jour l'utilisateur global
        rv_global$user <- list(
          username = user_match$username,
          role = user_match$role,
          nom_complet = user_match$nom_complet,
          region = user_match$region,
          permissions = permissions[[user_match$role]],
          connexion_time = Sys.time()
        )
        
        # Log
        logger::log_info("Connexion réussie: {user_match$username} ({user_match$role})")
        
        # Masquer login, afficher app
        shinyjs::hide("login_page")
        
      } else {
        # Échec
        attempts <- login_attempts() + 1
        login_attempts(attempts)
        
        if (attempts >= 5) {
          locked_until(Sys.time() + 15 * 60)  # 15 minutes
          shinyWidgets::sendSweetAlert(
            session = session,
            title = "Trop de tentatives",
            text = "Compte verrouillé pendant 15 minutes pour sécurité",
            type = "error"
          )
        } else {
          shinyWidgets::sendSweetAlert(
            session = session,
            title = "Échec de connexion",
            text = paste("Identifiants incorrects. Tentative", attempts, "/ 5"),
            type = "error"
          )
        }
        
        logger::log_warn("Échec connexion: {input$username} (tentative {attempts})")
      }
    })
    
    # UI principale (affichée après connexion)
    output$main_app_ui <- shiny::renderUI({
      shiny::req(rv_global$user)
      
      user <- rv_global$user
      perms <- user$permissions
      
      bs4Dash::dashboardPage(
        title = "Malaria AI Decision System",
        
        header = bs4Dash::dashboardHeader(
          title = bs4Dash::dashboardBrand(
            title = "Malaria AI",
            color = "danger",
            image = "https://adminlte.io/themes/v3/dist/img/AdminLTELogo.png"
          ),
          
          # Menu utilisateur
          shiny::div(
            class = "dropdown",
            shiny::tags$a(
              class = "nav-link dropdown-toggle",
              `data-toggle` = "dropdown",
              href = "#",
              shiny::icon("circle-user"),
              user$nom_complet,
              shiny::tags$span(class = "badge badge-danger", user$role)
            ),
            shiny::tags$div(
              class = "dropdown-menu dropdown-menu-right",
              shiny::tags$a(class = "dropdown-item", href = "#", 
                           shiny::icon("user"), " Profil"),
              shiny::tags$a(class = "dropdown-item", href = "#",
                           shiny::icon("cog"), " Paramètres"),
              shiny::tags$div(class = "dropdown-divider"),
              shiny::actionLink(
                ns("btn_logout"),
                class = "dropdown-item text-danger",
                shiny::icon("right-from-bracket"), " Déconnexion"
              )
            )
          )
        ),
        
        sidebar = bs4Dash::dashboardSidebar(
          skin = "light",
          bs4Dash::sidebarMenu(
            id = ns("sidebar_menu"),
            
            bs4Dash::menuItem("Dashboard", tabName = "dashboard", 
                             icon = shiny::icon("gauge")),
            
            bs4Dash::menuItem("Analyses", icon = shiny::icon("chart-line"),
              bs4Dash::menuSubItem("Tendances", tabName = "tendances"),
              bs4Dash::menuSubItem("Statistiques", tabName = "stats"),
              bs4Dash::menuSubItem("Tests statistiques", tabName = "tests")
            ),
            
            bs4Dash::menuItem("Cartographie", icon = shiny::icon("map"),
              bs4Dash::menuSubItem("Carte interactive", tabName = "carte_interactive"),
              bs4Dash::menuSubItem("Carte statique", tabName = "carte_statique"),
              bs4Dash::menuSubItem("Hotspots", tabName = "hotspots")
            ),
            
            if ("predictions" %in% perms$modules) {
              bs4Dash::menuItem("Intelligence Artificielle", icon = shiny::icon("brain"),
                bs4Dash::menuSubItem("Prédictions", tabName = "predictions"),
                bs4Dash::menuSubItem("Score de risque", tabName = "risque"),
                bs4Dash::menuSubItem("Anomalies", tabName = "anomalies")
              )
            },
            
            if ("survie" %in% perms$modules) {
              bs4Dash::menuItem("Analyses avancées", icon = shiny::icon("microscope"),
                bs4Dash::menuSubItem("Survie", tabName = "survie"),
                bs4Dash::menuSubItem("Modèle de Cox", tabName = "cox"),
                bs4Dash::menuSubItem("Climat", tabName = "climat"),
                bs4Dash::menuSubItem("Simulation", tabName = "simulation")
              )
            },
            
            # ── Épidémiologie avancée (nouveaux modules) ──────────────
            bs4Dash::menuItem(
              "Épidémiologie", icon = shiny::icon("disease"),
              bs4Dash::menuSubItem("Courbe & Rt", tabName = "epidemio"),
              bs4Dash::menuSubItem("Prévisions",  tabName = "forecast"),
              bs4Dash::menuSubItem("Indicateurs OMS", tabName = "indicateurs_oms")
            ),

            bs4Dash::menuItem("Alertes", tabName = "alertes",
                             icon = shiny::icon("exclamation-triangle"),
                             badgeLabel = "!", badgeColor = "danger"),

            bs4Dash::menuItem("Notifications", tabName = "notifications",
                             icon = shiny::icon("bell")),

            if ("import" %in% perms$modules) {
              bs4Dash::menuItem("Données", icon = shiny::icon("database"),
                bs4Dash::menuSubItem("Import multi-sources", tabName = "import"),
                bs4Dash::menuSubItem("Qualité",             tabName = "qualite"),
                bs4Dash::menuSubItem("Export / DHIS2",      tabName = "dhis2_export"),
                bs4Dash::menuSubItem("Audit",               tabName = "audit")
              )
            },

            bs4Dash::menuItem("Rapports", tabName = "rapports",
                             icon = shiny::icon("file-lines")),

            if ("admin" %in% perms$modules) {
              bs4Dash::menuItem("Administration", tabName = "admin",
                               icon = shiny::icon("gears"))
            }
          )
        ),
        
        body = bs4Dash::dashboardBody(
          # Notification de rôle
          shiny::div(
            class = "alert alert-info alert-dismissible fade show",
            shiny::icon("info-circle"), " ",
            shiny::strong("Connecté en tant que :"), user$nom_complet,
            " (", shiny::span(class = "badge badge-primary", user$role), ")",
            shiny::tags$button(type = "button", class = "close", `data-dismiss` = "alert",
                              shiny::HTML("&times;"))
          ),
          
          bs4Dash::tabItems(
            bs4Dash::tabItem(tabName = "dashboard", 
                            mod_dashboard_ui(ns("dashboard"))),
            bs4Dash::tabItem(tabName = "tendances",
                            mod_tendances_ui(ns("tendances"))),
            bs4Dash::tabItem(tabName = "stats",
                            mod_stats_descriptives_ui(ns("stats"))),
            bs4Dash::tabItem(tabName = "tests",
                            mod_tests_statistiques_ui(ns("tests"))),
            bs4Dash::tabItem(tabName = "carte_interactive",
                            mod_carte_interactive_ui(ns("carte_interactive"))),
            bs4Dash::tabItem(tabName = "carte_statique",
                            mod_carte_statique_ui(ns("carte_statique"))),
            bs4Dash::tabItem(tabName = "hotspots",
                            mod_hotspots_ui(ns("hotspots"))),
            bs4Dash::tabItem(tabName = "predictions",
                            mod_predictions_ui(ns("predictions"))),
            bs4Dash::tabItem(tabName = "risque",
                            mod_risque_ui(ns("risque"))),
            bs4Dash::tabItem(tabName = "anomalies",
                            mod_anomalies_ui(ns("anomalies"))),
            bs4Dash::tabItem(tabName = "survie",
                            mod_survie_ui(ns("survie"))),
            bs4Dash::tabItem(tabName = "cox",
                            mod_cox_ui(ns("cox"))),
            bs4Dash::tabItem(tabName = "climat",
                            mod_climat_ui(ns("climat"))),
            bs4Dash::tabItem(tabName = "simulation",
                            mod_simulation_ui(ns("simulation"))),
            # ── Nouveaux modules épidémiologiques ─────────────────────
            bs4Dash::tabItem(tabName = "epidemio",
                            mod_epidemio_ui(ns("epidemio"))),
            bs4Dash::tabItem(tabName = "forecast",
                            mod_forecast_ui(ns("forecast"))),
            bs4Dash::tabItem(tabName = "indicateurs_oms",
                            mod_indicateurs_oms_ui(ns("indicateurs_oms"))),
            bs4Dash::tabItem(tabName = "notifications",
                            mod_notifications_ui(ns("notifications"))),
            bs4Dash::tabItem(tabName = "dhis2_export",
                            mod_dhis2_export_ui(ns("dhis2_export"))),
            bs4Dash::tabItem(tabName = "admin",
                            mod_admin_ui(ns("admin"))),
            # ── Modules existants ─────────────────────────────────────
            bs4Dash::tabItem(tabName = "alertes",
                            mod_alertes_ui(ns("alertes"))),
            bs4Dash::tabItem(tabName = "import",
                            mod_import_ui(ns("import"))),
            bs4Dash::tabItem(tabName = "qualite",
                            mod_qualite_ui(ns("qualite"))),
            bs4Dash::tabItem(tabName = "audit",
                            mod_audit_ui(ns("audit"))),
            bs4Dash::tabItem(tabName = "rapports",
                            mod_rapports_ui(ns("rapports")))
          )
        )
      )
    })
    
    # Déconnexion
    shiny::observeEvent(input$btn_logout, {
      rv_global$user <- NULL
      shinyjs::show("login_page")
      logger::log_info("Déconnexion utilisateur")
    })
    
    # rv_global est passé par référence — pas besoin de retour
    invisible(NULL)
  })
}
