# =============================================================================
# EXEMPLE D'INTÉGRATION — KPIs Avancés dans mod_tes.R
# =============================================================================
# Ce fichier montre comment modifier R/mod_tes.R pour inclure les nouveaux KPIs
# =============================================================================

# ─────────────────────────────────────────────────────────────────────────
# 1. ÉTAPE : Modifier mod_tes_ui()
# ─────────────────────────────────────────────────────────────────────────
# AVANT : La structure était : Onglet 1 (Enregistrement), Onglet 2 (Suivi), etc.
# APRÈS : Ajouter un nouvel onglet pour les KPIs Avancés

# Code à AJOUTER dans mod_tes_ui(), APRÈS les onglets existants dans bs4TabCard :

# --- Ajouter cet onglet après le dernier shiny::tabPanel existant ---

shiny::tabPanel(
  shiny::tagList(
    shiny::icon("chart-bar"),
    " KPIs Avancés"
  ),
  shiny::div(
    style = "padding: 20px;",
    shiny::p(
      "Tableau de bord avancé avec KPIs d'efficacité, observance, et attrition."
    ),
    mod_tes_kpis_avances_ui(ns("kpis_avances"))
  )
)

# ─────────────────────────────────────────────────────────────────────────
# 2. ÉTAPE : Modifier mod_tes_server()
# ─────────────────────────────────────────────────────────────────────────

# AVANT : function(id, ...)
# APRÈS : Appeler le module serveur des KPIs

mod_tes_server <- function(id, db_conn) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # --- Données réactives TES ---
    # (Supposé déjà exister)
    reactive_tes_data <- reactive({
      # Récupérer depuis DB avec filtres
      if (is.null(db_conn)) return(NULL)

      # Filtrer par dates si nécessaire
      query <- glue::glue(
        "SELECT * FROM tes_patients
         WHERE date_inclusion >= ?1 AND date_inclusion <= ?2
         AND bras_traitement IN ({paste0('?', 3:6, collapse=',')})
         ORDER BY date_inclusion DESC"
      )

      tryCatch({
        DBI::dbGetQuery(
          db_conn,
          query,
          params = list(
            input$dates_inclusion[1],
            input$dates_inclusion[2],
            input$filtre_bras
          )
        )
      }, error = function(e) {
        shiny::showNotification(
          paste("Erreur DB :", e$message),
          type = "error"
        )
        NULL
      })
    })

    # --- AJOUTER : Appel du module KPIs Avancés ---
    mod_tes_kpis_avances_server(
      id = "kpis_avances",
      reactive_data = reactive_tes_data
    )

    # --- Reste du serveur (existant) ---
    # ... Onglet enregistrement, suivi, etc.
  })
}


# ─────────────────────────────────────────────────────────────────────────
# 3. ÉTAPE : Charger les utilitaires dans app_server.R
# ─────────────────────────────────────────────────────────────────────────

# Ajouter au début de R/app_server.R ou R/run_app.R :

source("R/utils_tes_advanced.R")  # Charger les fonctions utilitaires

# Vérifier dependencies
required_packages <- c(
  "shiny", "bs4Dash", "plotly", "dplyr", "tidyr", "survival", "lubridate"
)

for (pkg in required_packages) {
  if (!require(pkg, quietly = TRUE, character.only = TRUE)) {
    message(glue::glue("⚠️  Package manquant : {pkg}. Installation recommandée."))
  }
}

# ─────────────────────────────────────────────────────────────────────────
# 4. ÉTAPE : Préparer les données TES pour les calculs
# ─────────────────────────────────────────────────────────────────────────

# Si vous chargez depuis CSV ou DB, assurer que les colonnes sont :

required_columns <- c(
  # Obligatoires
  "bras_traitement",      # AL, ASAQ, DHP, Placebo
  "site",                 # Site/Centre de santé
  "sexe",                 # M, F
  "premier_episode",      # 0/1 booléen
  "mois_suivi",           # Durée suivi (mois)
  "statut_final"          # ACPR, ETF, LCF, LPF, LTFU, Retrait
)

optional_columns <- c(
  "parasitemie_j0",       # J0
  "hemoglobine_j0",       # J0
  "hemoglobine_m12",      # M12
  "doses_administrees",   # 0-28
  "visites_effectuees",   # 0-9
  "delai_premier_episode",# Jours
  "raison_sortie",        # Catégorie sortie
  "nombre_ae",            # AE totaux
  "nombre_sae"            # SAE totaux
)

# Fonction utile : valider les données avant traitement
validate_tes_data <- function(data) {
  missing_cols <- setdiff(required_columns, names(data))

  if (length(missing_cols) > 0) {
    stop(glue::glue(
      "Colonnes manquantes : {paste(missing_cols, collapse=', ')}\n",
      "Colonnes attendues : {paste(required_columns, collapse=', ')}"
    ))
  }

  # Vérifications supplémentaires
  if (any(is.na(data$bras_traitement))) {
    warning("Des bras de traitement sont NA")
  }

  if (any(!(data$premier_episode %in% c(0, 1, NA)))) {
    stop("premier_episode doit être 0/1")
  }

  if (any(!(data$sexe %in% c("M", "F", NA)))) {
    stop("sexe doit être M ou F")
  }

  invisible(data)  # Return data si valide
}


# ─────────────────────────────────────────────────────────────────────────
# 5. EXEMPLE : Création de données de test pour développement
# ─────────────────────────────────────────────────────────────────────────

generate_test_tes_data <- function(n_patients = 200, n_sites = 3) {
  set.seed(2026)

  arms <- c("AL", "ASAQ", "DHP", "Placebo")
  sites <- paste0("Site ", LETTERS[1:n_sites])

  data <- data.frame(
    # Identifiants & allocation
    patient_id = 1:n_patients,
    bras_traitement = rep(arms, each = n_patients / length(arms)),
    site = sample(sites, n_patients, replace = TRUE),
    date_inclusion = seq(Sys.Date() - 365, Sys.Date(), length.out = n_patients),

    # Démographie
    sexe = sample(c("M", "F"), n_patients, replace = TRUE, prob = c(0.52, 0.48)),
    age_mois = rnorm(n_patients, mean = 30, sd = 15),

    # Suivi
    mois_suivi = rnorm(n_patients, mean = 11.5, sd = 1.5) %>% pmax(1) %>% pmin(12),
    statut_final = sample(
      c("ACPR", "ETF", "LCF", "LPF", "LTFU", "Retrait"),
      n_patients,
      replace = TRUE,
      prob = c(0.65, 0.15, 0.08, 0.05, 0.05, 0.02)
    ),

    # Efficacité
    premier_episode = sample(
      c(0, 1),
      n_patients,
      replace = TRUE,
      prob = c(0.55, 0.45)
    ),
    delai_premier_episode = runif(n_patients, 10, 350),

    # Baseline biologie
    parasitemie_j0 = rlnorm(n_patients, meanlog = 10.5, sdlog = 1.0),
    hemoglobine_j0 = rnorm(n_patients, mean = 9.5, sd = 1.2),
    hemoglobine_m12 = rnorm(n_patients, mean = 11.5, sd = 1.0),

    # Observance
    doses_administrees = sample(15:28, n_patients, replace = TRUE),
    visites_effectuees = sample(6:9, n_patients, replace = TRUE),

    # Sécurité
    nombre_ae = rpois(n_patients, lambda = 2),
    nombre_sae = rbinom(n_patients, size = 1, prob = 0.05),

    # Raison sortie
    raison_sortie = sample(
      c("Complétude", "Échec thérapeutique", "LTFU", "Retrait consentement", NA),
      n_patients,
      replace = TRUE
    )
  )

  # Effectuer validations
  validate_tes_data(data)

  data
}

# Utilisation :
# test_data <- generate_test_tes_data(n_patients = 200)


# ─────────────────────────────────────────────────────────────────────────
# 6. EXEMPLE D'UTILISATION DIRECTE DES UTILITAIRES
# ─────────────────────────────────────────────────────────────────────────

example_analysis <- function() {
  # Générer données test
  data <- generate_test_tes_data(n_patients = 200)

  # ═════════════════════════════════════════════════════════════════════
  # ONGLET 1 : Inclusion & Baseline
  # ═════════════════════════════════════════════════════════════════════
  cat("\n═══ ONGLET 1 : INCLUSION & BASELINE ═══\n")

  balance <- check_arm_balance(data, tolerance = 0.2)
  cat("\n✓ Équilibre des bras :\n")
  print(balance$distribution)
  cat("  → Ratio :", balance$ratio_text, "\n")
  cat("  → CV :", round(balance$cv, 3), "→ Statut :", 
      if(balance$balanced) "✓ Équilibré" else "✗ Déséquilibré", "\n")

  severity <- calculate_baseline_severity(data)
  cat("\n✓ Gravité baseline (Parasitémie, Hb J0) :\n")
  print(severity)

  geo <- calculate_geographic_coverage(data)
  cat("\n✓ Couverture géographique :\n")
  print(geo)

  # ═════════════════════════════════════════════════════════════════════
  # ONGLET 2 : Efficacité
  # ═════════════════════════════════════════════════════════════════════
  cat("\n═══ ONGLET 2 : EFFICACITÉ ═══\n")

  incidence <- calculate_incidence_density(data)
  cat("\n✓ Densité d'incidence :\n")
  print(incidence)

  rrr <- calculate_rrr(data, placebo_arm = "Placebo")
  cat("\n✓ Réduction du risque relatif vs Placebo :\n")
  print(rrr)

  # ═════════════════════════════════════════════════════════════════════
  # ONGLET 3 : Observance
  # ═════════════════════════════════════════════════════════════════════
  cat("\n═══ ONGLET 3 : OBSERVANCE & SÉCURITÉ ═══\n")

  tct <- calculate_treatment_completion(data)
  cat("\n✓ Taux complétude traitement :\n")
  print(tct)

  surveillance <- calculate_surveillance_density(data)
  cat("\n✓ Densité surveillance :\n")
  print(surveillance)

  # ═════════════════════════════════════════════════════════════════════
  # ONGLET 4 : Attrition
  # ═════════════════════════════════════════════════════════════════════
  cat("\n═══ ONGLET 4 : ATTRITION ═══\n")

  retention <- calculate_retention(data)
  cat("\n✓ Rétention :\n")
  print(retention)

  censure <- analyze_differential_censoring(data)
  cat("\n✓ Censure différentielle :\n")
  cat("  → p-value χ² :", round(censure$p_value, 4), "\n")
  cat("  → Interprétation :", censure$interpretation, "\n")

  # ═════════════════════════════════════════════════════════════════════
  # ONGLET 5 : Paramètres cliniques
  # ═════════════════════════════════════════════════════════════════════
  cat("\n═══ ONGLET 5 : PARAMÈTRES CLINIQUES ═══\n")

  hb_gain <- calculate_hemoglobin_gain(data)
  cat("\n✓ Gain d'hémoglobine :\n")
  print(hb_gain)

  # ═════════════════════════════════════════════════════════════════════
  # RÉSUMÉ COMPLET
  # ═════════════════════════════════════════════════════════════════════
  cat("\n═══ RÉSUMÉ COMPLET DE L'ÉTUDE ═══\n")

  summary <- summarize_tes_study(data)

  cat("\nEtude TES complétée avec succès !")
  cat("\nPoints clés :")
  cat("\n  - ", nrow(data), "patients inclus")
  cat("\n  - ", summary$baseline$balance$ratio_text, "ratio d'allocation")
  cat("\n  - Densité incidence :", 
      round(summary$efficacy$incidence$incidence_per_100pm[1], 2), "cas/100PM")
  cat("\n  - RRR moyen :", round(mean(summary$efficacy$rrr$rrr, na.rm=TRUE), 1), "%")
  cat("\n  - Rétention :", 
      round(mean(summary$attrition$retention$retention_pct), 1), "%")
  cat("\n")

  invisible(summary)
}

# Exécuter : example_analysis()


# ─────────────────────────────────────────────────────────────────────────
# 7. INTÉGRATION AVEC QUARTO POUR RAPPORT PDF AUTOMATISÉ
# ─────────────────────────────────────────────────────────────────────────

# Fichier : vignettes/rapport_tes_auto.Rmd

# ```{r}
# source("R/utils_tes_advanced.R")
# 
# # Charger données
# tes_data <- read.csv("data/tes_study.csv")
# 
# # Valider
# validate_tes_data(tes_data)
# 
# # Générer résumé
# summary <- summarize_tes_study(tes_data)
# ```
# 
# # Rapport TES Automatisé
# ## Période : `r format(Sys.Date(), "%d %b %Y")`
# 
# ### Baseline
# - Patients inclus : `r nrow(tes_data)`
# - Ratio allocation : `r summary$baseline$balance$ratio_text`
# - Équilibre : `r if(summary$baseline$balance$balanced) "✓" else "✗"`
# 
# ...

# ─────────────────────────────────────────────────────────────────────────
# 8. TESTS UNITAIRES (facultatif)
# ─────────────────────────────────────────────────────────────────────────

# Fichier : tests/test_utils_tes_advanced.R

# test_that("check_arm_balance fonctionne", {
#   data <- generate_test_tes_data(n_patients = 200)
#   balance <- check_arm_balance(data)
#   
#   expect_is(balance, "list")
#   expect_true("distribution" %in% names(balance))
#   expect_equal(sum(balance$distribution$n), nrow(data))
# })
# 
# test_that("calculate_incidence_density ne s'écrase pas avec NA", {
#   data <- generate_test_tes_data(n_patients = 200)
#   data$mois_suivi[1:10] <- NA
#   
#   incidence <- calculate_incidence_density(data)
#   expect_is(incidence, "data.frame")
#   expect_true(all(!is.na(incidence$incidence_per_100pm)))
# })

print("╔════════════════════════════════════════════════════════════════════╗")
print("║ INTÉGRATION COMPLÈTE DES KPIs AVANCÉS TES                         ║")
print("║                                                                    ║")
print("║ ✓ mod_tes_kpis_avances.R (UI + Server)                           ║")
print("║ ✓ utils_tes_advanced.R (Calculs statistiques)                     ║")
print("║ ✓ Guide d'intégration + exemples                                 ║")
print("║                                                                    ║")
print("║ Suivre les étapes 1-7 ci-dessus pour mise en production           ║")
print("╚════════════════════════════════════════════════════════════════════╝")
