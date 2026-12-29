# Déclarations des variables globales
# Déclaration des variables globales pour supprimer les avertissements lintr

if (getRversion() >= "2.15.1") {
  utils::globalVariables(
    c(
      # Pronoms rlang et tidyselect
      ".data", "where",

      # Colonnes communes (dplyr/ggplot2/leaflet)
      "niveau", "statut", "date_detection", "district_nom", "tpr",
      "cas_confirmes", "cas_semaine", "deces", "Date", "TPR", "n",
      "district_id", "latitude", "longitude", "lat", "lng",
      "username", "password", "actif", "role_nom", "permissions",
      "nom_complet", "region", "roles", "md5", "odbc_escape",
      "Lieu", "join_key",

      # Colonnes spécifiques TES et Audit
      "classification", "jour_classification", "bras_traitement", "action",
      "n_acpr", "n_total", "ci", "efficacite", "ic_low", "ic_high",
      "tdr_positif", "parasitemie", "n_pos", "n_etf", "n_lcf", "n_lpf",
      "age_mois", "sexe", "motif", "event", "time", "date_inclusion",
      "n_acpr_bras", "n_total_bras",

      # Colonnes spécifiques Prédictions
      "semaine", "mois", "trimestre", "annee", "lag1", "lag2", "lag4",
      "roll_mean4", "feature", "shap_value", "metrics_df", "roc_df",
      "feature_value",

      # Fonctions de modules (pour appels entre modules)
      "mod_predictions_ui", "mod_predictions_server",
      "mod_risque_ui", "mod_risque_server",
      "mod_anomalies_ui", "mod_anomalies_server",
      "mod_survie_ui", "mod_survie_server",
      "mod_cox_ui", "mod_cox_server",
      "mod_climat_ui", "mod_climat_server",
      "mod_simulation_ui", "mod_simulation_server",
      "mod_epidemio_ui", "mod_epidemio_server",
      "mod_forecast_ui", "mod_forecast_server",
      "mod_indicateurs_oms_ui", "mod_indicateurs_oms_server",
      "mod_tes_ui", "mod_tes_server",
      "mod_cas_temoin_ui", "mod_cas_temoin_server",
      "mod_longitudinales_ui", "mod_longitudinales_server",
      "mod_transversales_ui", "mod_transversales_server",
      "mod_alertes_ui", "mod_alertes_server",
      "mod_notifications_ui", "mod_notifications_server",
      "mod_qualite_ui", "mod_qualite_server",
      "mod_audit_ui", "mod_audit_server",
      "mod_admin_ui", "mod_admin_server",
      "mod_import_ui", "mod_import_server",
      "mod_rapports_ui", "mod_rapports_server",
      "mod_dhis2_export_ui", "mod_dhis2_export_server",
      "mod_aide_ui", "mod_aide_server",
      "mod_dashboard_ui", "mod_dashboard_server",
      "mod_tendances_ui", "mod_tendances_server",
      "mod_tests_statistiques_ui", "mod_tests_statistiques_server",
      "mod_regression_expert_ui", "mod_regression_expert_server",
      "mod_carte_interactive_ui", "mod_carte_interactive_server",
      "mod_carte_statique_ui", "mod_carte_statique_server",
      "mod_profil_regional_ui", "mod_profil_regional_server",
      "mod_hotspots_ui", "mod_hotspots_server",
      "mod_stats_descriptives_ui", "mod_stats_descriptives_server",

      # Variables graphiques et techniques
      "val_vec", "color_vec", "radius_vec", "popup_vec",
      # Fonctions épidémiologiques
      "ic_wilson", "calculate_prevalence", "calculate_odds_ratio",
      "calculate_or_multivariate", "calculate_mcnemar", "compute_roc_auc",
      "fisher_exact", "calculate_evalue", "calculate_par", "calculate_nnt",
      "simulate_cas_temoin", "simulate_transversale", "simulate_longitudinale",
      "calculate_incidence_rate_poisson", "calculate_biomarker_trajectory",
      "fit_mixed_model", "cochran_armitage_test", "fit_negative_binomial",
      "standardize_prevalence", "mantel_haenszel", "analyze_risk_factors",
      "calculate_prevalence_ratio",
      
      # Variables temporaires calculs épidémio
      ".cas", ".expo", ".y", ".c", ".t", "or", "OR", "IRR", "rp", "RR",
      "prevalence", "prevalence_std", "lower", "upper", "lower_std", "upper_std",
      "taux", "person_time", "n_events", "moy", "se", "groupe", "temps",
      "couleur", "label", "variable", "strate", "or_strate", "n_total", "n_cas"
    )
  )
}
