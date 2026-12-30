# =============================================================================
# R/utils_tes_advanced.R
# Utilitaires pour calculs KPIs avancés TES
# Densité d'incidence, RRR, Kaplan-Meier, analyses de cohorte
# =============================================================================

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
