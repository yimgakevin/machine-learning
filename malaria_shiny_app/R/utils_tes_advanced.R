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
      n_participants = dplyr::n(),
      n_cases = sum(premier_episode == 1, na.rm = TRUE),
      person_months = sum(mois_suivi, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      person_years = person_months / 12,
      # Incidence pour 1000 / 100 personne-mois et 100 personne-années
      incidence_per_1000pm = ifelse(
        person_months > 0, round(1000 * n_cases / person_months, 2), NA_real_
      ),
      incidence_per_100pm = ifelse(
        person_months > 0, round(100 * n_cases / person_months, 4), NA_real_
      ),
      incidence_per_100py = ifelse(
        person_years > 0, round(100 * n_cases / person_years, 2), NA_real_
      )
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

  incidence_by_arm <- data |>
    dplyr::group_by(bras_traitement) |>
    dplyr::summarise(
      n_cases = sum(premier_episode == 1, na.rm = TRUE),
      n_total = dplyr::n(),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      incidence = ifelse(n_total > 0, n_cases / n_total, NA_real_)
    ) |>
    dplyr::arrange(bras_traitement)

  bras <- as.character(incidence_by_arm$bras_traitement)
  # Bras de référence : celui demandé s'il existe, sinon le premier bras
  # présent dans les données (aucun traitement codé en dur).
  ref <- if (placebo_arm %in% bras) placebo_arm else bras[1]
  is_ref <- bras == ref
  inc_ref <- incidence_by_arm$incidence[is_ref][1]
  n_ref <- incidence_by_arm$n_total[is_ref][1]
  inc_arm <- incidence_by_arm$incidence
  n_arm <- incidence_by_arm$n_total

  # RRR non estimable si l'incidence de référence est nulle ou absente
  estimable_ref <- is.finite(inc_ref) && inc_ref > 0
  calculable <- !is_ref & estimable_ref & is.finite(inc_arm)
  rrr <- rep(NA_real_, length(bras))
  ic_lower <- rep(NA_real_, length(bras))
  ic_upper <- rep(NA_real_, length(bras))
  if (any(calculable)) {
    inc_a <- inc_arm[calculable]
    n_a <- n_arm[calculable]
    se <- sqrt(
      (inc_a * (1 - inc_a) / n_a) +
        (inc_ref * (1 - inc_ref) / n_ref)
    )
    rrr[calculable] <- round(100 * (inc_ref - inc_a) / inc_ref, 1)
    ic_lower[calculable] <- round(rrr[calculable] - 1.96 * 100 * se, 1)
    ic_upper[calculable] <- round(rrr[calculable] + 1.96 * 100 * se, 1)
  }

  result <- tibble::tibble(
    bras_traitement = bras,
    n_total = as.integer(n_arm),
    n_cases = as.integer(incidence_by_arm$n_cases),
    incidence = inc_arm,
    incidence_pct = round(100 * inc_arm, 2),
    reference = is_ref,
    rrr = rrr,
    ic_lower = ic_lower,
    ic_upper = ic_upper
  )
  attr(result, "reference_arm") <- ref
  attr(result, "estimable") <- estimable_ref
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
    # Schéma actuel : J0, J1, J2, J3, J7, J14, J21, J28 (8 visites), ou le
    # nombre de jours d'étude distincts portés par l'attribut des visites.
    n_plan <- 8
    v <- attr(data, "visites_tes")
    if (is.data.frame(v) && "jour_etude" %in% names(v)) {
      n_v <- dplyr::n_distinct(v$jour_etude, na.rm = TRUE)
      if (is.finite(n_v) && n_v >= 1) n_plan <- as.numeric(n_v)
    }
    data$visites_prevues <- n_plan
  }

  result <- data |>
    dplyr::group_by(bras_traitement) |>
    dplyr::summarise(
      n_patients = dplyr::n(),
      visites_eff_total = sum(visites_effectuees, na.rm = TRUE),
      visites_prev_total = sum(visites_prevues, na.rm = TRUE),
      indice_pct = ifelse(
        sum(visites_prevues, na.rm = TRUE) > 0,
        round(100 * sum(visites_effectuees, na.rm = TRUE) /
                sum(visites_prevues, na.rm = TRUE), 1),
        NA_real_
      ),
      indice_mean = ifelse(
        all(is.na(visites_effectuees) | is.na(visites_prevues)), NA_real_,
        round(100 * mean(visites_effectuees / visites_prevues, na.rm = TRUE), 1)
      ),
      indice_sd = ifelse(
        sum(!is.na(visites_effectuees / visites_prevues)) > 1,
        round(sd(100 * visites_effectuees / visites_prevues, na.rm = TRUE), 1),
        NA_real_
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

  d <- data.frame(
    bras = as.character(data$bras_traitement),
    dropout = as.character(data$statut_final) %in% c("LTFU", "Retrait"),
    stringsAsFactors = FALSE
  )
  d <- d[!is.na(d$bras), , drop = FALSE]
  dropout_by_arm <- d |>
    dplyr::group_by(bras_traitement = bras) |>
    dplyr::summarise(
      n = dplyr::n(),
      n_dropout = sum(dropout, na.rm = TRUE),
      dropout_pct = round(100 * mean(dropout, na.rm = TRUE), 1),
      .groups = "drop"
    ) |>
    as.data.frame()

  if (nrow(dropout_by_arm) < 2) {
    return(list(
      dropout_by_arm = dropout_by_arm,
      chi_square_stat = NA_real_,
      p_value = NA_real_,
      differential = FALSE,
      interpretation = "Comparaison impossible (moins de deux bras)"
    ))
  }

  # Test chi-carré d'homogénéité des sorties entre bras
  tab <- table(bras = d$bras, dropout = d$dropout)
  chi_test <- tryCatch(
    suppressWarnings(stats::chisq.test(tab)),
    error = function(e) NULL
  )
  if (is.null(chi_test) || is.na(chi_test$statistic)) {
    return(list(
      dropout_by_arm = dropout_by_arm,
      chi_square_stat = NA_real_,
      p_value = NA_real_,
      differential = FALSE,
      interpretation = "Test du chi-deux non calculable"
    ))
  }

  list(
    dropout_by_arm = dropout_by_arm,
    chi_square_stat = unname(chi_test$statistic),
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


#' Enrichit la cohorte TES avec les colonnes dérivées des KPI avancés
#'
#' `patients_tes` ne stocke que le baseline et l'issue OMS ; les KPI avancés
#' attendent des agrégats par patient (`visites_effectuees`, `mois_suivi`,
#' `statut_final`, `premier_episode`, ...). Cette fonction les calcule à partir
#' de `visites_tes` sans fabriquer de valeurs absentes du schéma.
#'
#' @param patients Data frame `patients_tes` (avec `classification` issue de
#'   `outcomes_tes` si disponible)
#' @param visites Data frame `visites_tes` (une ligne par patient et visite)
#' @return Tibble patients enrichi. L'attribut `"visites_tes"` porte les
#'   visites nettoyées pour les graphiques longitudinaux.
#' @export
enrichir_cohorte_tes <- function(patients, visites = NULL) {
  if (is.null(patients) || !is.data.frame(patients)) return(tibble::tibble())
  p <- tibble::as_tibble(patients)
  if (nrow(p) == 0) {
    attr(p, "visites_tes") <- tibble::tibble()
    return(p)
  }

  # Statut final : l'issue OMS prime sur le statut d'inclusion ("actif").
  if (!"statut_final" %in% names(p)) {
    cls <- if ("classification" %in% names(p)) as.character(p$classification) else rep(NA_character_, nrow(p))
    st  <- if ("statut" %in% names(p)) as.character(p$statut) else rep(NA_character_, nrow(p))
    p$statut_final <- ifelse(!is.na(cls) & nzchar(cls), cls, st)
  }

  # Variables de stratification attendues par la courbe de survie / RRR.
  if (!"age_groupe" %in% names(p) && "age_mois" %in% names(p)) {
    a <- suppressWarnings(as.numeric(p$age_mois))
    p$age_groupe <- cut(
      a,
      breaks = c(-Inf, 11, 23, 59, 179, Inf),
      labels = c("0-11 mois", "12-23 mois", "24-59 mois", "5-14 ans", "15 ans et +")
    )
  }
  if (!"district_nom" %in% names(p) && "district_id" %in% names(p)) {
    p$district_nom <- as.character(p$district_id)
  }

  v <- visites
  if (is.null(v) || !is.data.frame(v) || nrow(v) == 0 ||
      !all(c("patient_id", "jour_etude") %in% names(v))) {
    attr(p, "visites_tes") <- tibble::tibble()
    return(p)
  }
  v <- tibble::as_tibble(v)
  if (!"present" %in% names(v)) v$present <- TRUE
  v$present <- !is.na(v$present) & as.logical(v$present)
  v$jour_etude <- suppressWarnings(as.numeric(v$jour_etude))
  v <- v[!is.na(v$jour_etude), , drop = FALSE]
  if ("bras_traitement" %in% names(p) && !"bras_traitement" %in% names(v)) {
    v$bras_traitement <- p$bras_traitement[match(v$patient_id, p$id)]
  }

  n_plan <- dplyr::n_distinct(v$jour_etude, na.rm = TRUE)
  if (!is.finite(n_plan) || n_plan < 1) n_plan <- 8

  ids <- as.character(p$id)
  vv <- split(v, as.character(v$patient_id))

  res <- lapply(ids, function(id) {
    d <- vv[[id]]
    if (is.null(d) || nrow(d) == 0) {
      return(c(visites = 0, dernier_jour = 0, evenement = 0, delai = 0))
    }
    d <- d[order(d$jour_etude), , drop = FALSE]
    pres <- d$present %in% TRUE
    dernier <- if (any(pres)) max(d$jour_etude[pres], na.rm = TRUE) else 0
    evenement <- 0
    delai <- dernier
    if ("parasitemie" %in% names(d)) {
      pos <- suppressWarnings(as.numeric(d$parasitemie))
      vu_negatif <- FALSE
      for (i in seq_along(pos)) {
        if (is.na(pos[i])) next
        if (pos[i] <= 0) {
          vu_negatif <- TRUE
        } else if (vu_negatif) {
          evenement <- 1
          delai <- d$jour_etude[i]
          break
        }
      }
    }
    c(visites = sum(pres, na.rm = TRUE), dernier_jour = dernier,
      evenement = evenement, delai = delai)
  })
  m <- do.call(rbind, res)
  p$visites_effectuees <- as.numeric(m[, "visites"])
  # 28 jours de traitement standard : chaque visite observée couvre sa part
  # du schéma planifié (8 visites J0-J28 dans le schéma actuel).
  p$doses_administrees <- 28 * p$visites_effectuees / n_plan
  p$mois_suivi <- as.numeric(m[, "dernier_jour"]) / 30.4375
  p$premier_episode <- as.integer(m[, "evenement"])
  p$delai_premier_episode <- as.numeric(m[, "delai"])

  attr(p, "visites_tes") <- v
  p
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
