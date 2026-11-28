# =============================================================================
# R/app_main_ui.R
# Construction du dashboard principal (sidebar 46 items, 39 tabItems)
# SOURCÉ avec local=TRUE DANS mod_authentification_server (hérite du scope)
# Nécessite : input, output, session, ns, rv_global, trigger_refresh
# =============================================================================


    # ── Construction de l'UI principale (extraite pour lisibilité) ──────────
    # Chaque menuItem utilise .list = Filter(Negate(is.null), ...) : un dot
    # NULL ou manquant (virgule finale, condition FALSE) fait planter
    # bs4Dash::menuItem avec « argument manquant » en session Shiny réelle.
    # Helper : encapsule chaque module UI dans tryCatch — si un module
    # échoue, les autres continuent de fonctionner (dégradation gracieuse)
    .safe_mod_ui <- function(tab_name, ui_expr) {
      tryCatch(ui_expr, error = function(e) {
        logger::log_error("[UI] module {tab_name} : {e$message}")
        logger::log_error("[UI] module {tab_name} — appel fautif : {paste(deparse(e$call), collapse = ' | ')}")
        shiny::div(class = "alert alert-danger",
          shiny::icon("triangle-exclamation"),
          paste("Module", tab_name, ": erreur de chargement —", e$message))
      })
    }

    .render_main_app <- function(user, perms, mods, ns) {
      bs4Dash::dashboardPage(
        title = "Malaria AI Decision System",

        # ── HEADER ──────────────────────────────────────────────────────────
        header = bs4Dash::dashboardHeader(
          title = bs4Dash::dashboardBrand(
            title = "Malaria AI", color = "danger",
            image = "https://adminlte.io/themes/v3/dist/img/AdminLTELogo.png"
          ),
          shiny::div(
            class = "dropdown",
            shiny::tags$a(
              class = "nav-link dropdown-toggle",
              `data-toggle` = "dropdown", href = "#",
              shiny::icon("circle-user"), user$nom_complet,
              shiny::tags$span(class = "badge badge-danger", user$role)
            ),
            shiny::tags$div(
              class = "dropdown-menu dropdown-menu-right",
              shiny::tags$a(
                class = "dropdown-item", href = "#",
                shiny::icon("user"), " Profil"
              ),
              shiny::tags$a(
                class = "dropdown-item", href = "#",
                shiny::icon("cog"), " Paramètres"
              ),
              shiny::tags$div(class = "dropdown-divider"),
              shiny::actionLink(
                ns("btn_logout"),
                class = "dropdown-item text-danger",
                shiny::icon("right-from-bracket"), " Déconnexion"
              )
            )
          )
        ),

        # ── SIDEBAR ────────────────────────────────────────────────────────
        sidebar = bs4Dash::dashboardSidebar(
          skin = "light",
          bs4Dash::sidebarMenu(
            id = ns("sidebar_menu"),

            # ── Import ─────────────────────────────────────────────────────
            bs4Dash::menuItem(
              "Import", tabName = "import",
              icon = shiny::icon("file-import"), selected = TRUE
            ),

            # ── Dashboard ──────────────────────────────────────────────────
            if ("dashboard" %in% mods) bs4Dash::menuItem(
              "Dashboard", tabName = "dashboard",
              icon = shiny::icon("gauge")
            ),

            # ── Manipulation R (nouveau) ───────────────────────────────────
            if ("manipulation_r" %in% mods) bs4Dash::menuItem(
              "Console R", tabName = "manipulation_r",
              icon = shiny::icon("code")
            ),

            # ── Analyses ───────────────────────────────────────────────────
            bs4Dash::menuItem(
              "Analyses", icon = shiny::icon("chart-line"),
              .list = Filter(Negate(is.null), list(
                if ("tendances" %in% mods) bs4Dash::menuSubItem(
                  "Tendances", tabName = "tendances"
                ),
                if ("stats" %in% mods) bs4Dash::menuSubItem(
                  "Statistiques", tabName = "stats"
                ),
                if ("regression" %in% mods) bs4Dash::menuSubItem(
                  "Régression", tabName = "regression",
                  icon = shiny::icon("calculator")
                ),
                if ("tests" %in% mods) bs4Dash::menuSubItem(
                  "Tests", tabName = "tests"
                ),
                if ("multivariee" %in% mods) bs4Dash::menuSubItem(
                  "Multivariée", tabName = "multivariee"
                )
              ))
            ),

            # ── Cartographie ───────────────────────────────────────────────
            # NOTE : .list = Filter(...) élimine les NULL — un dot NULL ou
            # manquant fait planter bs4Dash::menuItem (« argument manquant »)
            bs4Dash::menuItem(
              "Cartographie", icon = shiny::icon("map"),
              .list = Filter(Negate(is.null), list(
                if ("carte_interactive" %in% mods) bs4Dash::menuSubItem(
                  "Interactive", tabName = "carte_interactive"
                ),
                if ("carte_statique" %in% mods) bs4Dash::menuSubItem(
                  "Statique", tabName = "carte_statique"
                ),
                if ("hotspots" %in% mods) bs4Dash::menuSubItem(
                  "Hotspots", tabName = "hotspots"
                ),
                if ("carte_interactive" %in% mods) bs4Dash::menuSubItem(
                  "Modélisation spatiale (INLA)", tabName = "carto_inla"
                ),
                if ("carte_interactive" %in% mods) bs4Dash::menuSubItem(
                  "Decisionnel", tabName = "map_decisionnel"
                )
              ))
            ),

            # ── IA & Prédictions ───────────────────────────────────────────
            if (any(c("predictions", "agent_ia", "ml_predictions") %in% mods))
              bs4Dash::menuItem(
                "IA & Prédictions", icon = shiny::icon("brain"),
                .list = Filter(Negate(is.null), list(
                  if ("agent_ia" %in% mods) bs4Dash::menuSubItem(
                    "Assistant Chat", tabName = "agent_ia"
                  ),
                  if ("predictions" %in% mods) bs4Dash::menuSubItem(
                    "Prédictions", tabName = "predictions"
                  ),
                  if ("ml_predictions" %in% mods) bs4Dash::menuSubItem(
                    "ML Dynamique", tabName = "ml_predictions"
                  ),
                  if ("risque" %in% mods) bs4Dash::menuSubItem(
                    "Risque", tabName = "risque"
                  ),
                  if ("anomalies" %in% mods) bs4Dash::menuSubItem(
                    "Anomalies", tabName = "anomalies"
                  )
                ))
              ),

            # ── Avancé (Survie, Cox, Climat, Simulation) ───────────────────
            if (any(c("survie", "cox", "climat", "simulation") %in% mods))
              bs4Dash::menuItem(
                "Avancé", icon = shiny::icon("microscope"),
                .list = Filter(Negate(is.null), list(
                  if ("survie" %in% mods) bs4Dash::menuSubItem(
                    "Survie", tabName = "survie"
                  ),
                  if ("cox" %in% mods) bs4Dash::menuSubItem(
                    "Cox", tabName = "cox"
                  ),
                  if ("climat" %in% mods) bs4Dash::menuSubItem(
                    "Climat", tabName = "climat"
                  ),
                  if ("simulation" %in% mods) bs4Dash::menuSubItem(
                    "Simulation", tabName = "simulation"
                  )
                ))
              ),

            # ── Épidémiologie ──────────────────────────────────────────────
            if (any(c("epidemio", "forecast", "ts_forecast",
                       "indicateurs_oms") %in% mods))
              bs4Dash::menuItem(
                "Épidémiologie", icon = shiny::icon("disease"),
                .list = Filter(Negate(is.null), list(
                  if ("epidemio" %in% mods) bs4Dash::menuSubItem(
                    "Rt", tabName = "epidemio"
                  ),
                  if ("forecast" %in% mods) bs4Dash::menuSubItem(
                    "Forecast", tabName = "forecast"
                  ),
                  if ("ts_forecast" %in% mods) bs4Dash::menuSubItem(
                    "TS Forecast", tabName = "ts_forecast"
                  ),
                  if ("indicateurs_oms" %in% mods) bs4Dash::menuSubItem(
                    "OMS", tabName = "indicateurs_oms"
                  )
                ))
              ),

            # ── Études (TES) ──────────────────────────────────────────────
            if (any(c("tes", "tes_kpis", "cas_temoin",
                       "longitudinales", "transversales") %in% mods))
              bs4Dash::menuItem(
                "Études", icon = shiny::icon("pills"),
                .list = Filter(Negate(is.null), list(
                  if ("tes" %in% mods) bs4Dash::menuSubItem(
                    "TES", tabName = "tes"
                  ),
                  if ("tes_kpis" %in% mods) bs4Dash::menuSubItem(
                    "KPIs Avancés", tabName = "tes_kpis"
                  ),
                  if ("cas_temoin" %in% mods) bs4Dash::menuSubItem(
                    "Cas-Témoin", tabName = "cas_temoin"
                  ),
                  if ("longitudinales" %in% mods) bs4Dash::menuSubItem(
                    "Longitudinales", tabName = "longitudinales"
                  ),
                  if ("transversales" %in% mods) bs4Dash::menuSubItem(
                    "Transversales", tabName = "transversales"
                  )
                ))
              ),

            # ── Alertes & Notifications ────────────────────────────────────
            if ("alertes" %in% mods) bs4Dash::menuItem(
              "Alertes", tabName = "alertes",
              icon = shiny::icon("exclamation-triangle"),
              badgeLabel = "!", badgeColor = "danger"
            ),

            if ("notifications" %in% mods) bs4Dash::menuItem(
              "Notifications", tabName = "notifications",
              icon = shiny::icon("bell")
            ),

            # ── Données ───────────────────────────────────────────────────
            bs4Dash::menuItem(
              "Données", icon = shiny::icon("database"),
              .list = Filter(Negate(is.null), list(
                if ("qualite" %in% mods) bs4Dash::menuSubItem(
                  "Qualité", tabName = "qualite"
                ),
                if ("audit" %in% mods) bs4Dash::menuSubItem(
                  "Audit", tabName = "audit"
                ),
                if ("dhis2_export" %in% mods) bs4Dash::menuSubItem(
                  "DHIS2", tabName = "dhis2_export"
                )
              ))
            ),

            # ── Rapports ──────────────────────────────────────────────────
            if ("rapports" %in% mods) bs4Dash::menuItem(
              "Rapports", tabName = "rapports",
              icon = shiny::icon("file-lines")
            ),

            # ── Accessibilité ─────────────────────────────────────────────
            if ("accessibilite" %in% mods) bs4Dash::menuItem(
              "Accessibilité", tabName = "accessibilite",
              icon = shiny::icon("universal-access")
            ),

            # ── Admin ─────────────────────────────────────────────────────
            if ("admin" %in% mods) bs4Dash::menuItem(
              "Admin", tabName = "admin", icon = shiny::icon("gears")
            )
          )
        ),

        # ── BODY ──────────────────────────────────────────────────────────
        body = bs4Dash::dashboardBody(
          # CSS pour forcer l'affichage correct des tabItems
          shiny::tags$head(shiny::tags$style(shiny::HTML("
            .content-wrapper .tab-pane { display: none; }
            .content-wrapper .tab-pane.active { display: block; }
          "))),

          shiny::div(
            class = "alert alert-info alert-dismissible fade show",
            shiny::icon("info-circle"), " ",
            shiny::strong(
              i18n_tr("commun.connecte", shiny::isolate(rv_global$lang %||% "fr"))
            ),
            user$nom_complet,
            " (", shiny::span(class = "badge badge-primary", user$role), ")",
            shiny::tags$button(
              type = "button", class = "close",
              `data-dismiss` = "alert", shiny::HTML("&times;")
            )
          ),

          bs4Dash::tabItems(

            # ── Import ─────────────────────────────────────────────────────
            bs4Dash::tabItem(
              tabName = "import", .safe_mod_ui("import", mod_import_ui(ns("import")))
            ),

            # ── Dashboard ──────────────────────────────────────────────────
            bs4Dash::tabItem(
              tabName = "dashboard", .safe_mod_ui("dashboard", mod_dashboard_ui(ns("dashboard")))
            ),

            # ── Console R (nouveau) ────────────────────────────────────────
            bs4Dash::tabItem(
              tabName = "manipulation_r",
              .safe_mod_ui("manipulation_r", mod_manipulation_r_ui(ns("manipulation_r")))
            ),

            # ── Analyses ───────────────────────────────────────────────────
            bs4Dash::tabItem(
              tabName = "tendances", .safe_mod_ui("tendances", mod_tendances_ui(ns("tendances")))
            ),
            bs4Dash::tabItem(
              tabName = "stats", .safe_mod_ui("stats", mod_stats_descriptives_ui(ns("stats")))
            ),
            bs4Dash::tabItem(
              tabName = "regression",
              .safe_mod_ui("regression", mod_regression_expert_ui(ns("regression")))
            ),
            bs4Dash::tabItem(
              tabName = "tests", .safe_mod_ui("tests", mod_tests_statistiques_ui(ns("tests")))
            ),

            # ── Cartographie ───────────────────────────────────────────────
            bs4Dash::tabItem(
              tabName = "carte_interactive",
              .safe_mod_ui("carte_interactive", mod_carte_interactive_ui(ns("carte_interactive")))
            ),
            bs4Dash::tabItem(
              tabName = "carte_statique",
              .safe_mod_ui("carte_statique", mod_carte_statique_ui(ns("carte_statique")))
            ),
            bs4Dash::tabItem(
              tabName = "hotspots", .safe_mod_ui("hotspots", mod_hotspots_ui(ns("hotspots")))
            ),
            bs4Dash::tabItem(
              tabName = "carto_inla", .safe_mod_ui("carto_inla", mod_carto_inla_ui(ns("carto_inla")))
            ),
            bs4Dash::tabItem(
              tabName = "multivariee",
              .safe_mod_ui("multivariee", mod_multivariee_ui(ns("multivariee")))
            ),
            bs4Dash::tabItem(
              tabName = "map_decisionnel",
              .safe_mod_ui("map_decisionnel", mod_map_decisionnel_ui(ns("map_decisionnel")))
            ),

            # ── IA & Prédictions ───────────────────────────────────────────
            bs4Dash::tabItem(
              tabName = "agent_ia", .safe_mod_ui("agent_ia", mod_agent_ia_ui(ns("agent_ia")))
            ),
            bs4Dash::tabItem(
              tabName = "predictions", .safe_mod_ui("predictions", mod_predictions_ui(ns("predictions")))
            ),
            bs4Dash::tabItem(
              tabName = "ml_predictions",
              .safe_mod_ui("ml_predictions", mod_ml_predictions_ui(ns("ml_predictions")))
            ),
            bs4Dash::tabItem(
              tabName = "risque", .safe_mod_ui("risque", mod_risque_ui(ns("risque")))
            ),
            bs4Dash::tabItem(
              tabName = "anomalies", .safe_mod_ui("anomalies", mod_anomalies_ui(ns("anomalies")))
            ),

            # ── Avancé ─────────────────────────────────────────────────────
            bs4Dash::tabItem(
              tabName = "survie", .safe_mod_ui("survie", mod_survie_ui(ns("survie")))
            ),
            bs4Dash::tabItem(
              tabName = "cox", .safe_mod_ui("cox", mod_cox_ui(ns("cox")))
            ),
            bs4Dash::tabItem(
              tabName = "climat", .safe_mod_ui("climat", mod_climat_ui(ns("climat")))
            ),
            bs4Dash::tabItem(
              tabName = "simulation", .safe_mod_ui("simulation", mod_simulation_ui(ns("simulation")))
            ),

            # ── Épidémiologie ──────────────────────────────────────────────
            bs4Dash::tabItem(
              tabName = "epidemio", .safe_mod_ui("epidemio", mod_epidemio_ui(ns("epidemio")))
            ),
            bs4Dash::tabItem(
              tabName = "forecast", .safe_mod_ui("forecast", mod_forecast_ui(ns("forecast")))
            ),
            bs4Dash::tabItem(
              tabName = "ts_forecast",
              .safe_mod_ui("ts_forecast", mod_ts_forecast_ui(ns("ts_forecast")))
            ),
            bs4Dash::tabItem(
              tabName = "indicateurs_oms",
              .safe_mod_ui("indicateurs_oms", mod_indicateurs_oms_ui(ns("indicateurs_oms")))
            ),

            # ── Études ─────────────────────────────────────────────────────
            bs4Dash::tabItem(
              tabName = "tes", .safe_mod_ui("tes", mod_tes_ui(ns("tes")))
            ),
            bs4Dash::tabItem(
              tabName = "tes_kpis",
              .safe_mod_ui("tes_kpis", mod_tes_kpis_avances_ui(ns("tes_kpis")))
            ),
            bs4Dash::tabItem(
              tabName = "cas_temoin", .safe_mod_ui("cas_temoin", mod_cas_temoin_ui(ns("cas_temoin")))
            ),
            bs4Dash::tabItem(
              tabName = "longitudinales",
              .safe_mod_ui("longitudinales", mod_longitudinales_ui(ns("longitudinales")))
            ),
            bs4Dash::tabItem(
              tabName = "transversales",
              .safe_mod_ui("transversales", mod_transversales_ui(ns("transversales")))
            ),

            # ── Alertes & Notifications ────────────────────────────────────
            bs4Dash::tabItem(
              tabName = "alertes", .safe_mod_ui("alertes", mod_alertes_ui(ns("alertes")))
            ),
            bs4Dash::tabItem(
              tabName = "notifications",
              .safe_mod_ui("notifications", mod_notifications_ui(ns("notifications")))
            ),

            # ── Données ────────────────────────────────────────────────────
            bs4Dash::tabItem(
              tabName = "qualite", .safe_mod_ui("qualite", mod_qualite_ui(ns("qualite")))
            ),
            bs4Dash::tabItem(
              tabName = "audit", .safe_mod_ui("audit", mod_audit_ui(ns("audit")))
            ),
            bs4Dash::tabItem(
              tabName = "dhis2_export",
              mod_dhis2_export_ui(ns("dhis2_export"))
            ),

            # ── Rapports ──────────────────────────────────────────────────
            bs4Dash::tabItem(
              tabName = "rapports", .safe_mod_ui("rapports", mod_rapports_ui(ns("rapports")))
            ),

            # ── Accessibilité ─────────────────────────────────────────────
            bs4Dash::tabItem(
              tabName = "accessibilite",
              .safe_mod_ui("accessibilite", mod_accessibilite_ui(ns("accessibilite")))
            ),

            # ── Admin ─────────────────────────────────────────────────────
            bs4Dash::tabItem(
              tabName = "admin", .safe_mod_ui("admin", mod_admin_ui(ns("admin")))
            )
          )
        )
      )
    }  # fin .render_main_app
