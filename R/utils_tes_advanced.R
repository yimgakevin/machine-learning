# =============================================================================
# R/utils_tes_advanced.R
# Utilitaires pour calculs KPIs avancés TES
# Densité d'incidence, RRR, Kaplan-Meier, analyses de cohorte
# =============================================================================

# =============================================================================
# 1. CALCULS D'ÉQUILIBRE & BASELINE
# =============================================================================

#' Vérifier l'équilibre des bras
#'
#' @param data Data frame avec colonne `bras_traitement`
#' @param tolerance Coefficient de variation acceptable (défaut 0.2)
#'
#' @return List avec statut équilibre et détails par bras
#' @export
check_arm_balance <- function(data, tolerance = 0.2) {
  stopifnot("bras_traitement" %in% names(data))

  by_arm <- table(data$bras_traitement)
  n_by_arm <- as.numeric(by_arm)
  arm_names <- names(by_arm)

  # Calculer coefficient de variation
  cv <- sd(n_by_arm) / mean(n_by_arm)

  list(
    balanced = cv < tolerance,
    cv = cv,
    tolerance = tolerance,
    distribution = data.frame(
      bras = arm_names,
      n = as.numeric(by_arm),
      pct = round(100 * as.numeric(by_arm) / sum(by_arm), 1)
    ),
    ratio_text = paste(n_by_arm, collapse = ":")
  )
}


#' Calculer score de gravité à l'inclusion
#'
#' @param data Data frame avec colonnes parasitemie_j0, hemoglobine_j0, bras_traitement
#'
#' @return Data frame récapitulatif par bras
#' @export
calculate_baseline_severity <- function(data) {
  stopifnot(c("bras_traitement", "parasitemie_j0") %in% names(data))

  result <- data |>
    dplyr::group_by(bras_traitement) |>
    dplyr::summarise(
      n = n(),
      parasitemie_mean = mean(parasitemie_j0, na.rm = TRUE),
      parasitemie_sd = sd(parasitemie_j0, na.rm = TRUE),
      parasitemie_median = median(parasitemie_j0, na.rm = TRUE),
      hemoglobine_mean = if ("hemoglobine_j0" %in% names(data)) {
        mean(hemoglobine_j0, na.rm = TRUE)
      } else NA,
      hemoglobine_sd = if ("hemoglobine_j0" %in% names(data)) {
        sd(hemoglobine_j0, na.rm = TRUE)
      } else NA,
      .groups = "drop"
    )

  result
}


#' Couverture géographique
#'
#' @param data Data frame avec colonnes site, bras_traitement
#'
#' @return Data frame répartition par site
#' @export
calculate_geographic_coverage <- function(data) {
  stopifnot("site" %in% names(data))

  data |>
    dplyr::group_by(site) |>
    dplyr::summarise(
      n_patients = n(),
      pct_total = round(100 * n() / nrow(data), 1),
      n_arms = n_distinct(bras_traitement, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::arrange(desc(n_patients))
}


# =============================================================================
# 2. CALCULS D'EFFICACITÉ & INCIDENCE
# =============================================================================

#' Densité d'incidence par personne-temps
#'
#' @param data Data frame avec:
#'   - bras_traitement : Bras traitement
#'   - mois_suivi : Durée suivi en mois
#'   - premier_episode : Indicateur événement (1/0)
#'   - delai_episode : Délai avant événement (en mois)
#'
#' @return Data frame densités d'incidence par bras
#' @export
calculate_incidence_density <- function(data) {
  stopifnot(
    c("bras_traitement", "mois_suivi", "premier_episode") %in% names(data)
  )

  result <- data |>
    dplyr::group_by(bras_traitement) |>
    dplyr::summarise(
      n_participants = n(),
      n_cases = sum(premier_episode == 1, na.rm = TRUE),
      person_months = sum(mois_suivi, na.rm = TRUE),
      person_years = sum(mois_suivi, na.rm = TRUE) / 12,
      # Incidence pour 1000 personne-mois
      incidence_per_1000pm = round(
        1000 * sum(premier_episode == 1, na.rm = TRUE) / sum(mois_suivi, na.rm = TRUE),
        2
      ),
      incidence_per_100pm = round(
        100 * sum(premier_episode == 1, na.rm = TRUE) / sum(mois_suivi, na.rm = TRUE),
        4
      ),
      incidence_per_100py = round(
        100 * sum(premier_episode == 1, na.rm = TRUE) / (sum(mois_suivi, na.rm = TRUE) / 12),
        2
      ),
      .groups = "drop"
    )

  result
}


#' Calcul de la Réduction du Risque Relatif (RRR)
#'
#' @param data Data frame avec bras_traitement, premier_episode
#' @param placebo_arm Nom du bras placebo (défaut "Placebo")
#'
#' @return Data frame avec RRR et IC 95% par bras
#' @export
calculate_rrr <- function(data, placebo_arm = "Placebo") {
  stopifnot(c("bras_traitement", "premier_episode") %in% names(data))

  # Calculer l'incidence pour chaque bras
  incidence_by_arm <- data |>
    dplyr::group_by(bras_traitement) |>
    dplyr::summarise(
      n_cases = sum(premier_episode == 1, na.rm = TRUE),
      n_total = n(),
      incidence = sum(premier_episode == 1, na.rm = TRUE) / n(),
      .groups = "drop"
    )

  # Bras de référence : celui demandé s'il existe, sinon le premier bras
  # présent dans les données (aucun traitement codé en dur).
  placebo_idx <- which(incidence_by_arm$bras_traitement == placebo_arm)
  if (length(placebo_idx) == 0) {
    placebo_arm <- sort(unique(as.character(incidence_by_arm$bras_traitement)))[1]
    placebo_idx <- which(incidence_by_arm$bras_traitement == placebo_arm)
  }

  inc_placebo <- incidence_by_arm$incidence[placebo_idx]

  # Calculer RRR pour chaque bras (vectorisé : ifelse, pas if)
  result <- incidence_by_arm |>
    dplyr::mutate(
      rrr = ifelse(bras_traitement == placebo_arm, NA_real_,
                   round(100 * (inc_placebo - incidence) / inc_placebo, 1)),
      # IC 95% approximé (binomial)
      se_rrr = ifelse(bras_traitement == placebo_arm, NA_real_,
                      sqrt((incidence * (1 - incidence) / n_total) +
                           (inc_placebo * (1 - inc_placebo) /
                            incidence_by_arm$n_total[placebo_idx]))),
      ic_lower = ifelse(bras_traitement == placebo_arm, NA_real_,
                        round(100 * (inc_placebo - incidence) / inc_placebo -
                              1.96 * se_rrr, 1)),
      ic_upper = ifelse(bras_traitement == placebo_arm, NA_real_,
                        round(100 * (inc_placebo - incidence) / inc_placebo +
                              1.96 * se_rrr, 1))
    ) |>
    dplyr::select(
      bras_traitement, incidence, rrr, ic_lower, ic_upper
    )

  result
}


#' Kaplan-Meier survival estimator
#'
#' @param data Data frame avec:
#'   - bras_traitement : Bras traitement
#'   - delai_premier_episode : Temps jusqu'à événement ou censure (jours)
#'   - premier_episode : Événement survenu (1/0)
#'
#' @return Data frame avec temps, n.risk, n.event, survival par bras
#' @export
calculate_kaplan_meier <- function(data) {
  stopifnot(
    c("bras_traitement", "premier_episode") %in% names(data),
    "delai_premier_episode" %in% names(data) || "mois_suivi" %in% names(data)
  )

  # Si pas de delai, utiliser mois_suivi
  if (!("delai_premier_episode" %in% names(data))) {
    data$delai_premier_episode <- data$mois_suivi * 30  # Convertir en jours
  }

  # Utiliser survfit de survival
  if (!require("survival", quietly = TRUE)) {
    warning("Package 'survival' requis pour Kaplan-Meier")
    return(NULL)
  }

  formula <- survival::Surv(delai_premier_episode, premier_episode) ~ bras_traitement
  fit <- survival::survfit(formula, data = data)

  # Extraire les données de la courbe
  km_data <- data.frame(
    time = fit$time,
    n.risk = fit$n.risk,
    n.event = fit$n.event,
    surv = fit$surv,
    strata = rep(
      names(fit$strata),
      times = fit$strata
    )
  )

  km_data$strata <- gsub("bras_traitement=", "", km_data$strata)

  km_data
}


# =============================================================================
# 3. CALCULS D'OBSERVANCE
# =============================================================================

#' Taux de Complétude du Traitement (TCT)
#'
#' @param data Data frame avec doses_administrees, doses_prévues
#'
#' @return Data frame TCT par bras
#' @export
calculate_treatment_completion <- function(data) {
  stopifnot(
    c("bras_traitement", "doses_administrees") %in% names(data)
  )

  # Par défaut 28 jours = 28 doses
  if (!("doses_prevues" %in% names(data))) {
    data$doses_prevues <- 28
  }

  result <- data |>
    dplyr::group_by(bras_traitement) |>
    dplyr::summarise(
      n_patients = n(),
      doses_admin_total = sum(doses_administrees, na.rm = TRUE),
      doses_prev_total = sum(doses_prevues, na.rm = TRUE),
      tct_pct = round(
        100 * sum(doses_administrees, na.rm = TRUE) /
        sum(doses_prevues, na.rm = TRUE),
        1
      ),
      tct_mean = round(
        100 * mean(doses_administrees / doses_prevues, na.rm = TRUE),
        1
      ),
      tct_sd = round(
        sd(100 * doses_administrees / doses_prevues, na.rm = TRUE),
        1
      ),
      .groups = "drop"
    )

  result
}


#' Indice de Densité de Surveillance
#'
#' @param data Data frame avec visites_effectuees, visites_prevues
#'
#' @return Data frame indice par bras
#' @export
calculate_surveillance_density <- function(data) {
  stopifnot(
    c("bras_traitement", "visites_effectuees") %in% names(data)
  )

  if (!("visites_prevues" %in% names(data))) {
    data$visites_prevues <- 9  # J0, J1, J2, J3, J7, J14, J21, J28, J42
  }

  result <- data |>
    dplyr::group_by(bras_traitement) |>
    dplyr::summarise(
      n_patients = n(),
      visites_eff_total = sum(visites_effectuees, na.rm = TRUE),
      visites_prev_total = sum(visites_prevues, na.rm = TRUE),
      indice_pct = round(
        100 * sum(visites_effectuees, na.rm = TRUE) /
        sum(visites_prevues, na.rm = TRUE),
        1
      ),
      indice_mean = round(
        100 * mean(visites_effectuees / visites_prevues, na.rm = TRUE),
        1
      ),
      indice_sd = round(
        sd(100 * visites_effectuees / visites_prevues, na.rm = TRUE),
        1
      ),
      .groups = "drop"
    )

  result
}


# =============================================================================
# 4. CALCULS D'ATTRITION & SUIVI DE COHORTE
# =============================================================================

#' Taux de rétention
#'
#' @param data Data frame avec statut_final
#' @param retained_status Vecteur des statuts considérés comme retenus
#'
#' @return Data frame rétention par bras
#' @export
calculate_retention <- function(data, retained_status = c("ACPR", "ETF", "LCF", "LPF")) {
  stopifnot(c("bras_traitement", "statut_final") %in% names(data))

  result <- data |>
    dplyr::group_by(bras_traitement) |>
    dplyr::summarise(
      n_initial = n(),
      n_retained = sum(statut_final %in% retained_status, na.rm = TRUE),
      n_dropout = sum(!statut_final %in% retained_status, na.rm = TRUE),
      retention_pct = round(100 * sum(statut_final %in% retained_status, na.rm = TRUE) / n(), 1),
      dropout_pct = round(100 * sum(!statut_final %in% retained_status, na.rm = TRUE) / n(), 1),
      .groups = "drop"
    )

  result
}


#' Analyse des sorties (dropouts) par catégorie
#'
#' @param data Data frame avec bras_traitement, raison_sortie
#'
#' @return Data frame répartition par bras et catégorie
#' @export
analyze_dropout_types <- function(data) {
  stopifnot(c("bras_traitement", "raison_sortie") %in% names(data))

  dropout_data <- data |>
    dplyr::filter(!is.na(raison_sortie))

  if (nrow(dropout_data) == 0) return(NULL)

  result <- dropout_data |>
    dplyr::group_by(bras_traitement, raison_sortie) |>
    dplyr::summarise(
      n = n(),
      .groups = "drop"
    ) |>
    tidyr::pivot_wider(
      names_from = raison_sortie,
      values_from = n,
      values_fill = 0
    )

  result
}


#' Attrition mensuelle par bras
#'
#' @param data Data frame avec bras_traitement, date_sortie (ou mois_sortie)
#'
#' @return Data frame attrition mensuelle
#' @export
calculate_monthly_churn <- function(data) {
  stopifnot("bras_traitement" %in% names(data))

  # Si pas de date_sortie, utiliser un placeholder
  if (!("date_sortie" %in% names(data)) && !("mois_sortie" %in% names(data))) {
    warning("Pas de colonne date_sortie ou mois_sortie")
    return(NULL)
  }

  if ("date_sortie" %in% names(data)) {
    data$mois_sortie <- lubridate::floor_date(data$date_sortie, "month")
  }

  result <- data |>
    dplyr::group_by(bras_traitement, mois_sortie) |>
    dplyr::summarise(
      n_sorties = n(),
      .groups = "drop"
    ) |>
    tidyr::complete(
      bras_traitement,
      mois_sortie,
      fill = list(n_sorties = 0)
    )

  result
}


#' Analyse de la censure différentielle
#'
#' @param data Data frame
#'
#' @return List avec test statistique et résumé
#' @export
analyze_differential_censoring <- function(data) {
  stopifnot(c("bras_traitement", "statut_final") %in% names(data))

  dropout_by_arm <- data |>
    dplyr::group_by(bras_traitement) |>
    dplyr::summarise(
      n = n(),
      n_dropout = sum(statut_final %in% c("LTFU", "Retrait"), na.rm = TRUE),
      dropout_pct = round(100 * sum(statut_final %in% c("LTFU", "Retrait"), na.rm = TRUE) / n(), 1),
      .groups = "drop"
    )

  # Test chi-carré d'homogénéité
  dropout_table <- xtabs(
    n_dropout ~ bras_traitement,
    data = dropout_by_arm
  )
  retained_table <- xtabs(
    (n - n_dropout) ~ bras_traitement,
    data = dropout_by_arm
  )
  contingency_table <- rbind(dropout_table, retained_table)

  chi_test <- chisq.test(contingency_table)

  list(
    dropout_by_arm = dropout_by_arm,
    chi_square_stat = chi_test$statistic,
    p_value = chi_test$p.value,
    differential = chi_test$p.value < 0.05,
    interpretation = if (chi_test$p.value < 0.05) {
      "Censure DIFFÉRENTIELLE détectée (p < 0.05)"
    } else {
      "Censure équilibrée entre bras"
    }
  )
}


# =============================================================================
# 5. CALCULS BIOLOGIQUES
# =============================================================================

#' Évolution de la parasitémie longitudinale
#'
#' @param data Data frame avec colonnes parasitemie_* pour différents timepoints
#'
#' @return Data frame résumé longitudinal par bras
#' @export
calculate_parasitemia_trajectory <- function(data) {
  stopifnot("bras_traitement" %in% names(data))

  # Identifier les colonnes parasitémie
  para_cols <- grep("^parasitemie_", names(data), value = TRUE)

  if (length(para_cols) == 0) {
    warning("Pas de colonnes parasitemia_* trouvées")
    return(NULL)
  }

  result <- data |>
    dplyr::group_by(bras_traitement) |>
    dplyr::summarise(
      dplyr::across(
        all_of(para_cols),
        list(
          mean = ~ mean(., na.rm = TRUE),
          sd = ~ sd(., na.rm = TRUE),
          median = ~ median(., na.rm = TRUE)
        ),
        .names = "{col}_{fn}"
      ),
      .groups = "drop"
    )

  result
}


#' Gain d'hémoglobine (M12 - J0)
#'
#' @param data Data frame avec hemoglobine_j0, hemoglobine_m12
#'
#' @return Data frame gain Hb par bras
#' @export
calculate_hemoglobin_gain <- function(data) {
  stopifnot(
    c("bras_traitement", "hemoglobine_j0", "hemoglobine_m12") %in% names(data)
  )

  result <- data |>
    dplyr::mutate(
      hb_gain = hemoglobine_m12 - hemoglobine_j0
    ) |>
    dplyr::group_by(bras_traitement) |>
    dplyr::summarise(
      n_patients = n(),
      hb_j0_mean = round(mean(hemoglobine_j0, na.rm = TRUE), 2),
      hb_m12_mean = round(mean(hemoglobine_m12, na.rm = TRUE), 2),
      hb_gain_mean = round(mean(hb_gain, na.rm = TRUE), 2),
      hb_gain_sd = round(sd(hb_gain, na.rm = TRUE), 2),
      hb_gain_median = round(median(hb_gain, na.rm = TRUE), 2),
      .groups = "drop"
    )

  result
}


# =============================================================================
# 6. UTILITAIRES POUR RAPPORTS
# =============================================================================

#' Résumé complet d'une étude TES
#'
#' @param data Data frame complète de l'étude
#'
#' @return List avec tous les résumés et tableaux
#' @export
summarize_tes_study <- function(data) {
  list(
    baseline = list(
      balance = check_arm_balance(data),
      severity = calculate_baseline_severity(data),
      geography = calculate_geographic_coverage(data)
    ),
    efficacy = list(
      incidence = calculate_incidence_density(data),
      rrr = calculate_rrr(data),
      km = calculate_kaplan_meier(data)
    ),
    compliance = list(
      tct = calculate_treatment_completion(data),
      surveillance = calculate_surveillance_density(data)
    ),
    attrition = list(
      retention = calculate_retention(data),
      dropouts = analyze_dropout_types(data),
      differential_censoring = analyze_differential_censoring(data)
    ),
    clinical = list(
      parasitemia = calculate_parasitemia_trajectory(data),
      hemoglobin = calculate_hemoglobin_gain(data)
    )
  )
}
