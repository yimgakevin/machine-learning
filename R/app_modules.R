# =============================================================================
# R/app_modules.R
# Données réactives partagées + enregistrement des 38 modules serveur
# SOURCÉ avec local=TRUE DANS mod_authentification_server (hérite du scope)
# Nécessite : input, output, session, ns, rv_global, con, trigger_refresh
# =============================================================================


    # ── Données réactives partagées ──────────────────────────────────────────
    trigger_refresh <- shiny::reactiveVal(0L)
    date_debut_r <- shiny::reactive(rv_global$date_debut) |>
      shiny::debounce(400L)
    date_fin_r <- shiny::reactive(rv_global$date_fin) |>
      shiny::debounce(400L)

    df <- shiny::reactive({
      trigger_refresh()
      if (is.null(con) || !DBI::dbIsValid(con)) return(tibble::tibble())
      tryCatch(
        requeter_cas(con, date_debut_r(), date_fin_r()),
        error = function(e) {
          logger::log_warn(e$message)
          tibble::tibble()
        }
      )
    })

    df_individuel <- shiny::reactive({
      trigger_refresh()
      if (is.null(con) || !DBI::dbIsValid(con)) return(tibble::tibble())
      tryCatch(
        # Limite interactive : au-delà, la sérialisation vers le navigateur
        # et les recalculs rendent l'application inutilisable. Les analyses
        # portent sur les observations les plus récentes.
        requeter_cas_individuels(con, date_debut_r(), date_fin_r(), limite = 30000L),
        error = function(e) {
          logger::log_warn(e$message)
          tibble::tibble()
        }
      )
    })

    alertes <- shiny::reactive({
      trigger_refresh()
      if (is.null(con) || !DBI::dbIsValid(con)) return(tibble::tibble())
      tryCatch(
        requeter_alertes(con, date_debut_r(), date_fin_r()),
        error = function(e) tibble::tibble()
      )
    })

    shiny::observe(sans_erreur(function() {
      df()
      waiter::waiter_hide()
    }, contexte = "[APP] waiter"))

    # ── Reactive metadata pour les modules dynamiques ────────────────────────
    metadata_r <- shiny::reactive({
      d <- df_individuel()
      if (nrow(d) == 0) d <- df()
      if (nrow(d) == 0) return(list(nrow = 0, ncol = 0, names = character(0)))
      # Structure complète du profileur : le composant de sélection de
      # variables (ML Dynamique) attend noms_variables, variables_numeriques,
      # variables_categorielles, variables_binaires... — construits ici à
      # partir du profil par variable.
      prof <- tryCatch(profiler_dataset(d), error = function(e) NULL)
      if (is.null(prof) || is.null(prof$variables)) {
        return(list(nrow = nrow(d), ncol = ncol(d), names = names(d),
                    types = sapply(d, function(x) class(x)[1])))
      }
      vars <- names(prof$variables)
      type_de <- vapply(prof$variables, function(v)
        v$type[1] %||% "inconnu", character(1))
      prof$noms_variables <- vars
      prof$variables_numeriques <- vars[type_de == "numerique"]
      prof$variables_categorielles <- vars[type_de == "categoriel"]
      prof$variables_binaires <- vars[type_de == "binaire"]
      prof$variables_date <- vars[type_de == "date"]
      prof$variables_identifiant <- vars[type_de == "identifiant"]
      prof
    })

    # ── Appels des modules serveur ───────────────────────────────────────────

    # Import
    mod_import_server("import", con = con, on_import = function() {
      trigger_refresh(trigger_refresh() + 1L)
    })

    # Dashboard
    mod_dashboard_server(
      "dashboard",
      df = shiny::reactive({
        if (nrow(df_individuel()) > 0) df_individuel() else df()
      }),
      alertes = alertes, rv_global = rv_global, con = con
    )

    # Console R (nouveau)
    mod_manipulation_r_server(
      "manipulation_r",
      df = shiny::reactive({
        if (nrow(df_individuel()) > 0) df_individuel() else df()
      })
    )

    # Analyses
    mod_tendances_server(
      "tendances", df = df,
      granularite = shiny::reactive(rv_global$granularite)
    )
    mod_stats_descriptives_server(
      "stats", df = df, df_individuel = df_individuel
    )
    mod_tests_statistiques_server("tests", df = df)
    mod_regression_expert_server("regression", df = df_individuel)

    # Cartographie
    # Les modules de cartographie utilisent les POINTS individuels (la
    # jointure spatiale point-dans-polygone a besoin de coordonnées par
    # observation ; l'agrégat mensuel n'a pas de coordonnées fiables)
    df_carto <- shiny::reactive({
      if (nrow(df_individuel()) > 0) df_individuel() else df()
    })
    mod_carte_interactive_server("carte_interactive", df = df_carto, con = con,
                                 rv_global = rv_global)
    mod_carte_statique_server("carte_statique", df = df_carto, con = con,
                              rv_global = rv_global)
    mod_hotspots_server("hotspots", df = df_carto, con = con)
    mod_carto_inla_server("carto_inla", df = df, con = con, rv_global = rv_global)
    mod_multivariee_server("multivariee", df = df_carto)
    mod_map_decisionnel_server("map_decisionnel", df = df, rv_global = rv_global)

    # IA & Prédictions
    mod_agent_ia_server("agent_ia", r_data = df)
    mod_predictions_server("predictions", df = df)
    mod_ml_predictions_server(
      "ml_predictions",
      data_r = shiny::reactive({
        if (nrow(df_individuel()) > 0) df_individuel() else df()
      }),
      metadata_r = metadata_r
    )
    mod_risque_server("risque", df = df)
    mod_anomalies_server("anomalies", df = df)

    # Avancé
    mod_survie_server("survie", df = df, df_individuel = df_individuel)
    mod_cox_server("cox", df = df, df_individuel = df_individuel)
    mod_climat_server(
      "climat", con = con, date_debut = date_debut_r, date_fin = date_fin_r
    )
    mod_simulation_server("simulation", df = df, con = con)

    # Épidémiologie
    mod_epidemio_server("epidemio", df = df, rv_global = rv_global)
    mod_forecast_server("forecast", df = df, rv_global = rv_global)
    mod_ts_forecast_server(
    "ts_forecast",
    data_r = shiny::reactive({
    if (nrow(df_individuel()) > 0) df_individuel() else df()
    }),
    metadata_r = metadata_r,
    rv_global = rv_global
    )
    mod_indicateurs_oms_server(
    "indicateurs_oms", df = df, rv_global = rv_global
    )

    # Études
    mod_tes_server("tes", df = df, con = con)
    mod_tes_kpis_avances_server(
      "tes_kpis",
      reactive_data = shiny::reactive({
        if (nrow(df_individuel()) > 0) df_individuel() else df()
      })
    )
    mod_cas_temoin_server("cas_temoin", df = df, con = con)
    mod_longitudinales_server("longitudinales", df = df)
    mod_transversales_server("transversales", df = df)

    # Alertes & Notifications
    mod_alertes_server(
      "alertes", alertes = alertes, df = df, rv_global = rv_global
    )
    mod_notifications_server(
      "notifications", df = df, alertes = alertes, con = con
    )

    # Données
    mod_qualite_server("qualite", con = con, df = df)
    mod_audit_server("audit", con = con)
    mod_dhis2_export_server("dhis2_export", df = df)

    # Rapports
    mod_rapports_server(
      "rapports", df = df, alertes = alertes,
      date_debut = date_debut_r, date_fin = date_fin_r
    , rv_global = rv_global)

    # Accessibilité
    mod_accessibilite_server("accessibilite")

    # Admin
    mod_admin_server("admin", rv_global = rv_global, con = con)
