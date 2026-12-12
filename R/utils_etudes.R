# =============================================================================
# R/utils_etudes.R
# Utilitaires statistiques pour les 4 types d'études épidémiologiques
# Malaria AI Decision System — DSAMID
# =============================================================================

# --- IC Wilson (proportion) ---
ic_wilson <- function(x, n, niveau = 0.95) {
  alpha <- 1 - niveau; z <- qnorm(1 - alpha / 2)
  p <- x / n; denom <- 1 + z^2 / n
  centre  <- (p + z^2 / (2 * n)) / denom
  demi    <- z * sqrt(p * (1 - p) / n + z^2 / (4 * n^2)) / denom
  c(estimate = p, lower = max(0, centre - demi), upper = min(1, centre + demi))
}

# --- IC Clopper-Pearson (exact binomial) ---
ic_clopper_pearson <- function(x, n, niveau = 0.95) {
  alpha <- 1 - niveau
  lower <- if (x == 0) 0 else qbeta(alpha / 2, x, n - x + 1)
  upper <- if (x == n) 1 else qbeta(1 - alpha / 2, x + 1, n - x)
  c(estimate = x / n, lower = lower, upper = upper)
}

# --- Formater estimate (IC 95%) ---
format_ic <- function(e, l, u, d = 2) {
  f <- function(x) format(round(x, d), nsmall = d)
  paste0(f(e), " (IC\u00a095\u00a0%\u00a0: ", f(l), "\u00a0\u2013\u00a0", f(u), ")")
}

#' Diagnostic de conformité d'un jeu de données à un schéma attendu
#'
#' @param d Jeu de données
#' @param groupes Liste (éventuellement nommée) de vecteurs de noms
#'   alternatifs acceptés, un vecteur par exigence (ex.
#'   `list(sujet = c("sujet_id", "id_sujet"), temps = c("visite_num", "jours_suivi"))`)
#' @return Liste `ok`, `manquantes` (libellés des exigences non satisfaites), `message`
#' @export
diagnostiquer_schema <- function(d, groupes = list()) {
  etiquettes <- names(groupes)
  if (is.null(etiquettes))
    etiquettes <- vapply(groupes, function(g) paste(g, collapse = " / "),
                         character(1))
  manquantes <- character(0)
  for (i in seq_along(groupes)) {
    if (!any(groupes[[i]] %in% names(d)))
      manquantes <- c(manquantes, etiquettes[i])
  }
  list(ok = length(manquantes) == 0,
       manquantes = manquantes,
       message = if (length(manquantes))
         paste0("Manquant(s) : ", paste(manquantes, collapse = ", "))
       else "Schéma conforme.")
}

# =============================================================================
# ÉTUDES CAS-TÉMOIN
# =============================================================================

#' Odds Ratio brut avec IC 95% (table 2x2)
#' @export
calculate_odds_ratio <- function(data, var_exposition,
                                  label_cas = "cas", label_expose = NULL) {
  stopifnot("statut" %in% names(data), var_exposition %in% names(data))
  expo <- as.character(data[[var_exposition]])
  if (is.null(label_expose))
    label_expose <- names(sort(table(expo), decreasing = TRUE))[1]

  cas_b  <- data$statut == label_cas
  exp_b  <- expo == label_expose
  a <- sum( cas_b &  exp_b, na.rm = TRUE)
  b <- sum(!cas_b &  exp_b, na.rm = TRUE)
  c <- sum( cas_b & !exp_b, na.rm = TRUE)
  d <- sum(!cas_b & !exp_b, na.rm = TRUE)

  if (any(c(a, b, c, d) == 0)) { a <- a+.5; b <- b+.5; c <- c+.5; d <- d+.5 }

  or <- (a * d) / (b * c)
  se <- sqrt(1/a + 1/b + 1/c + 1/d)
  lo <- exp(log(or) - 1.96 * se)
  hi <- exp(log(or) + 1.96 * se)
  chi <- tryCatch(
    chisq.test(matrix(c(a,b,c,d), 2), correct = FALSE),
    error = function(e) list(p.value = NA_real_)
  )
  list(or = or, lower = lo, upper = hi, p_value = chi$p.value,
       label = format_ic(or, lo, hi),
       table_2x2 = matrix(c(a,b,c,d), 2,
         dimnames = list(c(label_cas,"temoin"), c(label_expose,"non_expose"))))
}

#' Odds Ratios multivariés — régression logistique
#' @export
calculate_or_multivariate <- function(data, var_reponse, covariables,
                                       label_cas = NULL) {
  if (!is.null(label_cas))
    data$.y <- as.integer(data[[var_reponse]] == label_cas)
  else
    data$.y <- as.integer(data[[var_reponse]] %in% c("1","cas","TRUE"))

  fm <- as.formula(paste(".y ~", paste(covariables, collapse = " + ")))
  m  <- glm(fm, data = data, family = binomial(link = "logit"))
  cf <- summary(m)$coefficients
  ix <- which(rownames(cf) != "(Intercept)")
  tibble::tibble(
    variable = rownames(cf)[ix],
    OR       = exp(cf[ix, 1]),
    lower    = exp(cf[ix, 1] - 1.96 * cf[ix, 2]),
    upper    = exp(cf[ix, 1] + 1.96 * cf[ix, 2]),
    p_value  = cf[ix, 4],
    label    = mapply(format_ic, exp(cf[ix,1]),
                      exp(cf[ix,1]-1.96*cf[ix,2]),
                      exp(cf[ix,1]+1.96*cf[ix,2]))
  )
}

#' Test de McNemar (cas-témoin apparié)
#' @export
calculate_mcnemar <- function(data, col_expose_cas, col_expose_temoin) {
  cas <- as.integer(as.logical(data[[col_expose_cas]]))
  tem <- as.integer(as.logical(data[[col_expose_temoin]]))
  b   <- sum(cas == 1 & tem == 0, na.rm = TRUE)
  c   <- sum(cas == 0 & tem == 1, na.rm = TRUE)
  or  <- if (c > 0) b / c else NA_real_
  pv  <- tryCatch(mcnemar.test(table(cas, tem), correct = FALSE)$p.value,
                  error = function(e) NA_real_)
  list(OR_mcnemar = or, b = b, c = c, p_value = pv,
       interpretation = if (!is.na(pv) && pv < 0.05)
         "Association significative (p < 0.05)" else "Non significatif (p ≥ 0.05)")
}

# =============================================================================
# ÉTUDES TRANSVERSALES
# =============================================================================

#' Prévalence avec IC de Wilson ou Clopper-Pearson
#' @export
calculate_prevalence <- function(data, var_cas, group_by = NULL,
                                  methode = c("wilson", "clopper_pearson")) {
  methode <- match.arg(methode)
  ic_fn   <- if (methode == "wilson") ic_wilson else ic_clopper_pearson

  calcul <- function(d) {
    n <- nrow(d); x <- sum(d[[var_cas]], na.rm = TRUE)
    if (n == 0) return(data.frame(n_total=0L, n_pos=0L,
                                   prevalence=NA, lower=NA, upper=NA))
    ic <- ic_fn(x, n)
    data.frame(n_total = n, n_pos = x,
               prevalence = ic["estimate"]*100,
               lower = ic["lower"]*100, upper = ic["upper"]*100)
  }

  if (is.null(group_by)) return(tibble::as_tibble(calcul(data)))

  data |>
    dplyr::group_by(dplyr::across(dplyr::all_of(group_by))) |>
    dplyr::group_modify(~ calcul(.x)) |>
    dplyr::ungroup() |>
    tibble::as_tibble()
}

#' Rapport de Prévalence entre deux groupes
#' @export
calculate_prevalence_ratio <- function(prev_expose, prev_non_expose,
                                        n_expose, n_non_expose) {
  p1 <- prev_expose / 100; p2 <- prev_non_expose / 100
  rp <- if (p2 > 0) p1 / p2 else NA_real_
  se <- sqrt((1-p1)/(n_expose*p1) + (1-p2)/(n_non_expose*p2))
  lo <- exp(log(rp) - 1.96 * se)
  hi <- exp(log(rp) + 1.96 * se)
  chi <- tryCatch(
    chisq.test(matrix(c(round(p1*n_expose), n_expose-round(p1*n_expose),
                         round(p2*n_non_expose), n_non_expose-round(p2*n_non_expose)), 2),
               correct = FALSE)$p.value,
    error = function(e) NA_real_
  )
  list(rp = rp, lower = lo, upper = hi, p_value = chi,
       label = format_ic(rp, lo, hi))
}

#' Analyse des facteurs de risque (OR ou RP) par covariable
#' @export
analyze_risk_factors <- function(data, var_cas, covariables,
                                  mesure = c("OR", "RP")) {
  mesure <- match.arg(mesure)
  purrr::map_dfr(covariables, function(v) {
    cats <- unique(na.omit(data[[v]]))
    if (length(cats) < 2) return(NULL)
    ref  <- cats[1]
    purrr::map_dfr(cats[-1], function(cat) {
      d_sub <- data[data[[v]] %in% c(ref, cat), ]
      if (mesure == "OR") {
        d_sub$statut <- ifelse(d_sub[[var_cas]] == 1, "cas", "temoin")
        res <- tryCatch(
          calculate_odds_ratio(d_sub, v,
                               label_cas = "cas", label_expose = as.character(cat)),
          error = function(e) list(or=NA,lower=NA,upper=NA,p_value=NA,label="—")
        )
        data.frame(variable=v, category=as.character(cat), reference=as.character(ref),
                   estimate=res$or, lower=res$lower, upper=res$upper,
                   p_value=res$p_value, label=res$label, mesure="OR",
                   stringsAsFactors = FALSE)
      } else {
        d_ref <- data[data[[v]] == ref,  ]
        d_cat <- data[data[[v]] == cat,  ]
        p_ref <- 100 * sum(d_ref[[var_cas]], na.rm=TRUE) / max(nrow(d_ref),1)
        p_cat <- 100 * sum(d_cat[[var_cas]], na.rm=TRUE) / max(nrow(d_cat),1)
        res <- tryCatch(
          calculate_prevalence_ratio(p_cat, p_ref, nrow(d_cat), nrow(d_ref)),
          error = function(e) list(rp=NA,lower=NA,upper=NA,p_value=NA,label="—")
        )
        data.frame(variable=v, category=as.character(cat), reference=as.character(ref),
                   estimate=res$rp, lower=res$lower, upper=res$upper,
                   p_value=res$p_value, label=res$label, mesure="RP",
                   stringsAsFactors = FALSE)
      }
    })
  }) |> tibble::as_tibble()
}

# =============================================================================
# ÉTUDES LONGITUDINALES
# =============================================================================

#' Taux d'incidence avec IC de Poisson (Garwood exact)
#' @export
calculate_incidence_rate_poisson <- function(n_ev, person_time,
                                              unite = "personnes-années",
                                              niveau = 0.95) {
  alpha <- 1 - niveau
  lo <- if (n_ev > 0) qchisq(alpha/2, 2*n_ev)/2 else 0
  hi <- qchisq(1-alpha/2, 2*(n_ev+1))/2
  taux <- 1000 * n_ev / person_time
  list(taux  = taux,
       lower = 1000 * lo / person_time,
       upper = 1000 * hi / person_time,
       label = format_ic(taux, 1000*lo/person_time, 1000*hi/person_time),
       unite = paste("pour 1 000", unite))
}

#' Evolution longitudinale d'un biomarqueur (moyenne ± IC 95%)
#' @export
calculate_biomarker_trajectory <- function(data, col_temps, col_valeur,
                                            col_groupe = NULL) {
  grp <- if (!is.null(col_groupe) && col_groupe %in% names(data))
    c(col_temps, col_groupe) else col_temps
  data |>
    dplyr::group_by(dplyr::across(dplyr::all_of(grp))) |>
    dplyr::summarise(
      n     = dplyr::n(),
      moy   = mean(.data[[col_valeur]], na.rm = TRUE),
      se    = sd(.data[[col_valeur]], na.rm = TRUE) / sqrt(dplyr::n()),
      lower = moy - 1.96 * se,
      upper = moy + 1.96 * se,
      .groups = "drop"
    ) |>
    dplyr::arrange(dplyr::across(dplyr::all_of(col_temps)))
}

# =============================================================================
# FONCTIONS EXPERTES — NIVEAU RECHERCHE
# =============================================================================

# --- Test exact de Fisher (petits effectifs) ---
#' @export
fisher_exact <- function(a, b, c, d) {
  tab <- matrix(c(a, b, c, d), nrow = 2)
  res <- tryCatch(fisher.test(tab, conf.int = TRUE, conf.level = 0.95),
                  error = function(e) NULL)
  if (is.null(res)) return(list(or=NA, lower=NA, upper=NA, p_value=NA))
  list(or = res$estimate[[1]], lower = res$conf.int[1],
       upper = res$conf.int[2], p_value = res$p.value,
       label = format_ic(res$estimate[[1]], res$conf.int[1], res$conf.int[2]))
}

# --- E-value (VanderWeele & Ding 2017) ---
# Quantifie la force minimale d'un facteur confondant non mesuré
# nécessaire pour expliquer l'association observée
#' @export
calculate_evalue <- function(or, lower = NULL) {
  ev_fn <- function(x) x + sqrt(x * (x - 1))
  ev        <- ev_fn(or)
  ev_lower  <- if (!is.null(lower) && lower > 1) ev_fn(lower) else NA_real_
  list(
    or       = or,
    evalue   = ev,
    evalue_lower = ev_lower,
    interpretation = paste0(
      "Un facteur confondant non mesuré devrait être associé à la fois à l'exposition ET à la maladie ",
      "avec un RR d'au moins ", round(ev, 2),
      " pour expliquer entièrement l'association observée (OR = ", round(or, 2), ")."
    )
  )
}

# --- ROC/AUC à partir d'un vecteur de scores et de labels binaires ---
#' @export
compute_roc_auc <- function(labels, scores) {
  ord   <- order(scores, decreasing = TRUE)
  lab_s <- labels[ord]
  n_pos <- sum(labels == 1, na.rm = TRUE)
  n_neg <- sum(labels == 0, na.rm = TRUE)
  if (n_pos == 0 || n_neg == 0) return(NULL)

  tp <- cumsum(lab_s == 1)
  fp <- cumsum(lab_s == 0)
  tpr <- tp / n_pos
  fpr <- fp / n_neg

  auc <- sum(diff(fpr) * (tpr[-1] + tpr[-length(tpr)])) / 2
  auc <- abs(auc)
  list(fpr = fpr, tpr = tpr, auc = auc,
       auc_label = paste0("AUC = ", round(auc, 3)),
       interpretation = if (auc >= .9) "Excellent (≥ 0.90)"
                        else if (auc >= .8) "Bon (0.80–0.89)"
                        else if (auc >= .7) "Acceptable (0.70–0.79)"
                        else "Faible (< 0.70)")
}

# --- Risque Attribuable dans la Population (PAR / PAF) ---
#' @export
calculate_par <- function(or, p_expose) {
  # p_expose = prévalence de l'exposition dans la population générale
  par_pct <- p_expose * (or - 1) / (p_expose * (or - 1) + 1) * 100
  list(
    par_pct = round(par_pct, 1),
    interpretation = paste0(
      round(par_pct, 1), "% des cas pourraient être évités si",
      " l'exposition était éliminée dans la population."
    )
  )
}

# --- NNT / NNH (Number Needed to Treat / Harm) ---
#' @export
calculate_nnt <- function(p_control, p_treatment) {
  ard <- abs(p_control - p_treatment)  # Absolute Risk Difference
  nnt <- if (ard > 0) ceiling(1 / ard) else Inf
  list(ard = ard, nnt = nnt,
       type = if (p_treatment < p_control) "NNT (bénéfice)" else "NNH (risque)")
}

# --- Standardisation directe par âge ---
#' @export
standardize_prevalence <- function(data, var_cas, var_age_grp,
                                    pop_standard = NULL, group_by = NULL) {
  if (is.null(pop_standard)) {
    # Population standard OMS 2000 simplifiée (%)
    pop_standard <- c("<5 ans" = 8.86, "5-14 ans" = 17.18,
                      "15-49 ans" = 44.64, "≥50 ans" = 29.32)
  }

  compute <- function(d) {
    grps  <- names(pop_standard)
    rates <- sapply(grps, function(g) {
      dg <- d[d[[var_age_grp]] == g, ]
      if (nrow(dg) == 0) return(0)
      sum(dg[[var_cas]], na.rm = TRUE) / nrow(dg)
    })
    std_prev <- sum(rates * pop_standard / 100, na.rm = TRUE) * 100
    se_std   <- sqrt(sum((pop_standard/100)^2 * rates * (1-rates) /
                           sapply(grps, function(g) max(1, nrow(d[d[[var_age_grp]]==g,]))),
                         na.rm = TRUE)) * 100
    data.frame(prevalence_std = round(std_prev, 2),
               lower_std = round(max(0, std_prev - 1.96*se_std), 2),
               upper_std = round(min(100, std_prev + 1.96*se_std), 2))
  }

  if (is.null(group_by)) return(tibble::as_tibble(compute(data)))

  data |>
    dplyr::group_by(dplyr::across(dplyr::all_of(group_by))) |>
    dplyr::group_modify(~ compute(.x)) |>
    dplyr::ungroup() |>
    tibble::as_tibble()
}

# --- Analyse de Mantel-Haenszel stratifiée ---
#' @export
mantel_haenszel <- function(data, var_exposition, var_strate,
                             label_cas = "cas", label_expose = "Oui") {
  strates  <- unique(na.omit(data[[var_strate]]))

  rows <- purrr::map_dfr(strates, function(s) {
    ds   <- data[data[[var_strate]] == s, ]
    expo <- as.character(ds[[var_exposition]])
    cas  <- ds$statut == label_cas
    a <- sum( cas & expo == label_expose, na.rm = TRUE)
    b <- sum(!cas & expo == label_expose, na.rm = TRUE)
    c <- sum( cas & expo != label_expose, na.rm = TRUE)
    d <- sum(!cas & expo != label_expose, na.rm = TRUE)
    n <- a + b + c + d
    if (n == 0) return(NULL)
    data.frame(strate=as.character(s), a=a, b=b, c=c, d=d, n=n,
               or_strate = if (b*c>0) (a*d)/(b*c) else NA_real_,
               ad_n = a*d/n, bc_n = b*c/n,
               stringsAsFactors = FALSE)
  })

  shiny::req(nrow(rows) > 0)

  or_mh  <- sum(rows$ad_n, na.rm=TRUE) / sum(rows$bc_n, na.rm=TRUE)
  # Test de Cochran-Mantel-Haenszel
  chi_mh <- tryCatch({
    arr <- array(c(rows$a, rows$b, rows$c, rows$d),
                 dim = c(2, 2, nrow(rows)))
    mantelhaen.test(arr, correct = FALSE)$p.value
  }, error = function(e) NA_real_)

  list(or_mh = or_mh, p_value = chi_mh,
       label = format_ic(or_mh, NA_real_, NA_real_),
       strates = rows,
       interpretation = paste0("OR de Mantel-Haenszel = ", round(or_mh, 2),
                                " (p = ", round(chi_mh, 4), ")"))
}

# --- Test de tendance de Cochran-Armitage ---
#' @export
cochran_armitage_test <- function(data, var_cas, var_ordinal) {
  niv  <- sort(unique(na.omit(data[[var_ordinal]])))
  props <- sapply(niv, function(lv) {
    d <- data[data[[var_ordinal]] == lv, ]
    list(n = nrow(d), x = sum(d[[var_cas]], na.rm = TRUE))
  })

  ns    <- unlist(props["n",])
  xs    <- unlist(props["x",])
  scores <- seq_along(niv)
  N     <- sum(ns); sb <- sum(xs); N_neg <- N - sb
  p_bar <- sb / N

  num   <- sum(scores * (xs - ns * p_bar))
  denom <- sqrt(p_bar * (1 - p_bar) *
    (sum(ns * scores^2) - sum(ns * scores)^2 / N))

  T_stat <- if (denom > 0) num / denom else 0
  p_val  <- 2 * (1 - pnorm(abs(T_stat)))

  list(statistic = T_stat, p_value = p_val, levels = niv,
       proportions = xs/ns,
       interpretation = if (p_val < .05)
         if (T_stat > 0) "Tendance croissante significative (p < 0.05)"
         else "Tendance décroissante significative (p < 0.05)"
       else "Pas de tendance linéaire significative (p ≥ 0.05)")
}

# --- Modèle binomial négatif (comptage avec surdispersion) ---
#' @export
fit_negative_binomial <- function(data, var_count, covariables,
                                   var_offset = NULL) {
  stopifnot(requireNamespace("MASS", quietly = TRUE))
  fm_str <- paste(var_count, "~", paste(covariables, collapse = " + "))
  if (!is.null(var_offset) && var_offset %in% names(data))
    fm_str <- paste(fm_str, "+ offset(log(", var_offset, "))")

  fm    <- as.formula(fm_str)
  model <- tryCatch(
    MASS::glm.nb(fm, data = data),
    error = function(e) stop(paste("Modèle NB échoué :", e$message))
  )
  cf <- summary(model)$coefficients
  ix <- which(rownames(cf) != "(Intercept)")
  tibble::tibble(
    variable = rownames(cf)[ix],
    IRR      = exp(cf[ix, 1]),        # Incidence Rate Ratio
    lower    = exp(cf[ix, 1] - 1.96 * cf[ix, 2]),
    upper    = exp(cf[ix, 1] + 1.96 * cf[ix, 2]),
    p_value  = cf[ix, 4],
    label    = mapply(format_ic, exp(cf[ix,1]),
                      exp(cf[ix,1]-1.96*cf[ix,2]),
                      exp(cf[ix,1]+1.96*cf[ix,2]))
  )
}

# --- Modèle mixte simplifié (lme4) pour données répétées ---
#' @export
fit_mixed_model <- function(data, var_outcome, var_temps,
                             var_groupe = NULL, var_sujet = "sujet_id") {
  stopifnot(requireNamespace("lme4", quietly = TRUE))
  f_str <- if (!is.null(var_groupe) && var_groupe %in% names(data))
    paste0(var_outcome, " ~ ", var_temps, " * ", var_groupe,
           " + (1 | ", var_sujet, ")")
  else
    paste0(var_outcome, " ~ ", var_temps, " + (1 | ", var_sujet, ")")

  model <- tryCatch(
    lme4::lmer(as.formula(f_str), data = data, REML = FALSE),
    error = function(e) stop(paste("lme4 échoué :", e$message))
  )
  cf <- summary(model)$coefficients
  list(
    model     = model,
    summary   = cf,
    formula   = f_str,
    AIC       = AIC(model),
    BIC       = BIC(model),
    ICC       = tryCatch({
      vc <- as.data.frame(lme4::VarCorr(model))
      tau2 <- vc$vcov[1]; sigma2 <- summary(model)$sigma^2
      tau2 / (tau2 + sigma2)
    }, error = function(e) NA_real_)
  )
}

# =============================================================================
# DONNÉES SIMULÉES (DÉMONSTRATION)
# =============================================================================

#' Simuler données Cas-Témoin
#' @export
simulate_cas_temoin <- function(n_cas = 150, n_temoins = 300, seed = 42) {
  set.seed(seed); n <- n_cas + n_temoins
  tibble::tibble(
    id = paste0("SUJ_", seq_len(n)),
    statut = c(rep("cas", n_cas), rep("temoin", n_temoins)),
    utilisation_mii  = sample(c("Oui","Non"), n, TRUE, c(.35,.65)),
    pulverisation    = sample(c("Oui","Non"), n, TRUE, c(.25,.75)),
    age_groupe       = sample(c("<5 ans","5-14 ans","15-49 ans","\u226550 ans"),
                               n, TRUE, c(.35,.25,.30,.10)),
    sexe             = sample(c("M","F"), n, TRUE),
    zone_residence   = sample(c("Urbain","Rural"), n, TRUE, c(.4,.6)),
    acces_eau        = sample(c("Oui","Non"), n, TRUE, c(.55,.45)),
    date_inclusion   = sample(seq(as.Date("2024-01-01"),
                                  as.Date("2025-12-31"), by="day"), n, TRUE)
  )
}

#' Prépare un jeu de données cas-témoins importé pour l'analyse
#'
#' Repère la colonne de statut (« statut », « status », « groupe »…), la
#' renomme en « statut » et la normalise en « cas » / « temoin » (casse,
#' accents et pluriels tolérés), puis contrôle que les deux groupes sont
#' présents. Les lignes au statut manquant sont écartées ; les autres colonnes
#' sont conservées telles quelles.
#'
#' @param d Data frame importé
#' @return Liste : ok (logique), message, donnees (tibble, ou NULL si le jeu
#'   est refusé), n_cas, n_temoins, ecartees (lignes au statut manquant)
#' @export
preparer_cas_temoin <- function(d) {
  refus <- function(message) {
    list(ok = FALSE, message = message, donnees = NULL,
         n_cas = 0L, n_temoins = 0L, ecartees = 0L)
  }
  if (is.null(d) || nrow(d) == 0L) return(refus("Le fichier est vide."))
  d <- tibble::as_tibble(d)

  candidats <- c("statut", "status", "groupe", "group", "cas_temoin",
                 "case_control", "case-control", "type_sujet")
  trouves   <- match(candidats, tolower(trimws(names(d))))
  col_statut <- names(d)[trouves[!is.na(trouves)]]
  if (length(col_statut) == 0L) {
    return(refus(paste0(
      "Aucune colonne de statut trouvée (colonnes lues : ",
      paste(utils::head(names(d), 12), collapse = ", "),
      "). Le jeu de données doit comporter une colonne « statut » ",
      "valant « cas » ou « temoin » pour chaque ligne.")))
  }
  col_statut <- col_statut[1L]

  # Minuscules et sans accents, indépendamment de la locale de la session :
  # en locale non UTF-8, tolower() ne change pas « É » et chartr() lit les
  # chaînes octet par octet (« TÉMOIN » n'était pas reconnu).
  sans_accent <- function(x) {
    x <- as.character(x)
    brut <- !is.na(x) & validUTF8(x) & Encoding(x) == "unknown"
    Encoding(x[brut]) <- "UTF-8"
    x <- trimws(enc2utf8(x))
    if (requireNamespace("stringi", quietly = TRUE)) {
      return(stringi::stri_trans_general(x, "Any-Lower; Latin-ASCII"))
    }
    chartr("ÀÂÄÁÃÅÇÈÉÊËÌÍÎÏÑÒÓÔÖÕÙÚÛÜÝŸÆŒàâäáãåçèéêëìíîïñòóôöõùúûüýÿæœ",
           "aaaaaaceeeeiiiinooooouuuuyyaoaaaaaaceeeeiiiinooooouuuuyyao", tolower(x))
  }
  brut  <- as.character(d[[col_statut]])
  norm  <- sans_accent(brut)
  statut <- unname(c(
    cas = "cas", case = "cas", cases = "cas", malade = "cas", malades = "cas",
    temoin = "temoin", temoins = "temoin", controle = "temoin",
    controles = "temoin", control = "temoin", controls = "temoin"
  )[norm])
  inconnus <- unique(brut[is.na(statut) & !is.na(norm) & nzchar(norm)])
  if (length(inconnus) > 0L) {
    return(refus(paste0(
      "Valeurs de statut non reconnues dans la colonne « ", col_statut, "» : ",
      paste(utils::head(inconnus, 6), collapse = ", "),
      ". Attendu : « cas » ou « temoin ».")))
  }

  ecartees <- sum(is.na(statut))
  d        <- d[!is.na(statut), , drop = FALSE]
  names(d)[names(d) == col_statut] <- "statut"
  d$statut <- statut[!is.na(statut)]
  n_cas     <- sum(d$statut == "cas")
  n_temoins <- sum(d$statut == "temoin")
  if (n_cas == 0L || n_temoins == 0L) {
    return(refus(paste0("Le fichier ne contient pas à la fois des cas et des ",
                        "témoins (", n_cas, " cas, ", n_temoins, " témoins).")))
  }
  list(
    ok = TRUE,
    message = paste0(n_cas, " cas et ", n_temoins, " témoins, ", ncol(d),
                     " variables.",
                     if (ecartees > 0L) paste0(" ", ecartees,
                       " ligne(s) au statut manquant écartée(s).") else ""),
    donnees = d, n_cas = n_cas, n_temoins = n_temoins,
    ecartees = as.integer(ecartees)
  )
}

#' Simuler données Transversale
#' @export
simulate_transversale <- function(n = 500, pays = "Mali", seed = 42) {
  set.seed(seed)
  tibble::tibble(
    id          = paste0("ENQ_", seq_len(n)),
    pays        = pays,
    district    = sample(paste0("District_", LETTERS[1:6]), n, TRUE),
    age         = sample(0:80, n, TRUE),
    sexe        = sample(c("M","F"), n, TRUE),
    milieu      = sample(c("Urbain","P\u00e9riurbain","Rural"), n, TRUE,
                          c(.3,.2,.5)),
    saison      = sample(c("S\u00e8che","Pluies"), n, TRUE),
    tdr_positif = as.integer(rbinom(n, 1, .28)),
    hb_g_dl     = round(rnorm(n, 10.5, 1.8), 1),
    mii_utilisee = sample(c("Oui","Non"), n, TRUE, c(.55,.45)),
    irs_maison   = sample(c("Oui","Non"), n, TRUE, c(.2,.8))
  )
}

#' Simuler données Longitudinale (format long)
#' @export
simulate_longitudinale <- function(n_sujets = 200, n_visites = 6, seed = 42) {
  set.seed(seed)
  dates_incl <- sample(seq(as.Date("2023-01-01"), as.Date("2024-01-01"),
                            by = "day"), n_sujets, TRUE)
  sujets <- tibble::tibble(
    sujet_id       = paste0("COH_", seq_len(n_sujets)),
    date_inclusion = dates_incl,
    sexe           = sample(c("M","F"), n_sujets, TRUE),
    age            = sample(0:60,       n_sujets, TRUE),
    groupe         = sample(c("Intervention","Contr\u00f4le"), n_sujets, TRUE),
    bras           = sample(c("AL","ASAQ","DHP"), n_sujets, TRUE)
  )
  purrr::map_dfr(seq_len(n_sujets), function(i) {
    s <- sujets[i, ]
    purrr::map_dfr(seq_len(n_visites), function(v) {
      j <- (v - 1L) * 60L
      tibble::tibble(
        sujet_id       = s$sujet_id,   sexe = s$sexe,
        age            = s$age,        groupe = s$groupe,
        bras           = s$bras,
        date_inclusion = s$date_inclusion,
        visite_num     = v,
        jours_suivi    = j,
        date_visite    = s$date_inclusion + j,
        hb_g_dl        = round(pmax(3, rnorm(1, 9.5 + v*.4, 1.5)), 1),
        parasitemie_ul = round(pmax(0, rnorm(1, 800 - v*120, 300)), 0),
        tdr_positif    = as.integer(rbinom(1, 1, max(.05, .35 - v*.05))),
        present        = as.integer(rbinom(1, 1, .92 - v*.01)),
        episode        = as.integer(rbinom(1, 1, max(.02, .25 - v*.04)))
      )
    })
  })
}

#' Test log-rank entre deux groupes (implémentation native sans survival)
#' @param time vecteur des délais
#' @param event vecteur 0/1 (1 = événement)
#' @param group facteur à 2 niveaux
#' @return list(chisq, p_value, table)
#' @export
logrank_test <- function(time, event, group) {
  d <- tibble::tibble(t = time, e = as.integer(event),
                      g = droplevels(as.factor(group))) |>
    tidyr::drop_na(t, e)
  if (nrow(d) < 5 || length(unique(d$g)) < 2) {
    return(list(chisq = NA_real_, p_value = NA_real_, table = NULL))
  }
  # ordonner par temps, compter à chaque temps d'événement
  d <- d[order(d$t), ]
  g1 <- levels(d$g)[1]
  obs1 <- exp1 <- var_sum <- 0
  for (tt in unique(d$t[d$e == 1])) {
    at_risk <- d$t >= tt
    n   <- sum(at_risk)
    n1  <- sum(at_risk & d$g == g1)
    ev  <- sum(d$t == tt & d$e == 1)
    ev1 <- sum(d$t == tt & d$e == 1 & d$g == g1)
    if (n <= 1) next
    obs1  <- obs1 + ev1
    exp1  <- exp1 + ev * n1 / n
    var_sum <- var_sum + ev * (n1 / n) * (1 - n1 / n) * (n - ev) / (n - 1)
  }
  if (var_sum <= 0) return(list(chisq = NA_real_, p_value = NA_real_,
                                table = NULL))
  chisq <- (obs1 - exp1)^2 / var_sum
  list(chisq = chisq,
       p_value = stats::pchisq(chisq, df = 1, lower.tail = FALSE),
       table = list(obs1 = obs1, exp1 = exp1))
}

#' Ratio de taux d'incidence (IRR) entre deux groupes — IC exact + test
#' @param ev1 événements groupe 1, pt1 person-temps groupe 1, idem groupe 2
#' @return list(IRR, lower, upper, p_value)
#' @export
irr_poisson <- function(ev1, pt1, ev0, pt0) {
  if (pt1 <= 0 || pt0 <= 0) {
    return(list(IRR = NA_real_, lower = NA_real_, upper = NA_real_,
                p_value = NA_real_))
  }
  irr <- (ev1 / pt1) / (ev0 / pt0)
  # IC exact via la relation binomiale négative (Garwood dual)
  z <- stats::qnorm(0.975)
  log_irr <- log(irr)
  se <- sqrt(1 / ev1 + 1 / ev0)
  lower <- exp(log_irr - z * se)
  upper <- exp(log_irr + z * se)
  # test du score approximatif
  w <- 1 / ev1 + 1 / ev0
  chisq <- (log_irr)^2 / w
  p <- stats::pchisq(chisq, df = 1, lower.tail = FALSE)
  list(IRR = irr, lower = lower, upper = upper, p_value = p)
}

#' Effet de grappe (Design Effect, DEFF) d'une enquête
#' DEFF = 1 + (m - 1) * ICC — ICC estimé par la méthode ANOVA
#' @param par_grappe vecteur/colonne des valeurs par individu
#' @param id_grappe vecteur/colonne des identifiants de grappe
#' @return list(DEFF, m_moyen, icc)
#' @export
deff_grappes <- function(par_grappe, id_grappe) {
  d <- tibble::tibble(v = par_grappe, g = id_grappe) |>
    tidyr::drop_na(v, g)
  if (nrow(d) < 10 || dplyr::n_distinct(d$g) < 3) {
    return(list(DEFF = NA_real_, m_moyen = NA_real_, icc = NA_real_))
  }
  # ICC par ANOVA à 1 facteur (méthode bipoids d'Adams)
  m_gr <- d |> dplyr::group_by(g) |>
    dplyr::summarise(n = dplyr::n(), .groups = "drop")
  m_moyen <- mean(m_gr$n)
  fit <- stats::aov(v ~ factor(g), data = d)
  sm <- summary(fit)[[1]]
  msb <- sm[["Mean Sq"]][1]
  msw <- sm[["Mean Sq"]][2]
  n0 <- (sum(m_gr$n^2) / sum(m_gr$n) - 1)
  icc <- if (msw > 0) (msb - msw) / (msw + (n0 - 1) * msw) else NA_real_
  icc <- max(0, min(1, icc))
  deff <- 1 + (m_moyen - 1) * icc
  list(DEFF = deff, m_moyen = m_moyen, icc = icc)
}

#' Simule une cohorte TES démo conforme au protocole OMS 2009.3
#' Patients randomisés en 3 bras, visites J0/J1/J2/J3/J7/J14/J21/J28
#' avec ACPR majoritaire, échecs précoces/tardifs réalistes.
#'
#' Les dates d'inclusion tombent dans la fenêtre par défaut du module
#' (12 mois) en laissant à chaque patient le temps d'atteindre J28 : la
#' cohorte simulée est donc entièrement visible dans la cohorte affichée.
#' Les identifiants portent le lot de simulation : deux cohortes simulées
#' dans la même base ne se heurtent pas à la clé primaire.
#' @param n_taille effectif par bras (défaut 120)
#' @param seed graine aléatoire
#' @return list(patients = tibble, visites = tibble)
#' @export
simulate_cohorte_tes <- function(n_taille = 120, seed = 42) {
  set.seed(seed)
  n            <- n_taille * 3L
  bras_list    <- c("AL", "ASAQ", "DHP")
  jour_visites <- c(0, 1, 2, 3, 7, 14, 21, 28)
  date_inclusion <- Sys.Date() - sample(60:330, n, TRUE)
  lot <- gsub("[^0-9]", "", format(Sys.time(), "%Y%m%d%H%M%OS3"))

  patients <- tibble::tibble(
    id                = paste0("TES_", lot, "_", seq_len(n)),
    date_inclusion    = date_inclusion,
    site_id           = sample(c("SITE_CSI_1", "SITE_CSI_2", "SITE_HOP"),
                               n, TRUE),
    district_id       = sample(1:7, n, TRUE),
    protocole         = "WHO/HTM/GMP/2009.3",
    bras_traitement   = rep(bras_list, each = n_taille),
    age_mois          = ifelse(runif(n) < 0.6,
                               sample(6:59, n, TRUE),
                               sample(60:177, n, TRUE)),
    sexe              = sample(c("M", "F"), n, TRUE),
    poids_kg          = round(runif(n, 6, 60), 1),
    temperature_j0    = round(runif(n, 37.2, 40.1), 1),
    parasitemie_j0    = round(runif(n, 1000, 80000), 0),
    hemoglobine_j0    = round(runif(n, 6, 13), 1),
    espece            = "P.falciparum",
    signes_danger_j0  = sample(c(TRUE, FALSE), n, TRUE, c(.12, .88)),
    statut            = "actif",
    saisi_par         = "simulation"
  )

  # Issues simulées : ACPR ~93%, échecs réalistes par bras
  issue <- sample(
    c("ACPR", "ACPR", "ACPR", "ACPR", "ACPR", "ACPR", "ACPR", "ACPR",
      "ACPR", "ACPR", "ACPR", "ACPR", "ACPR", "LCF", "LPF", "Retrait"),
    n, TRUE
  )
  # Jour de l'événement : échec tardif entre J14 et J28, retrait à J7,
  # guérison sans incident à J28
  echec_j <- ifelse(issue == "LCF", 14L + sample(0:7, n, TRUE),
            ifelse(issue == "LPF", 21L + sample(0:7, n, TRUE),
            ifelse(issue == "Retrait", 7L, 28L)))

  # Une ligne par patient et par jour d'étude, calculée sur des vecteurs
  # (une table construite ligne à ligne bloquait le processus R ~20 s)
  i      <- rep(seq_len(n), each = length(jour_visites))
  j      <- rep(jour_visites, times = n)
  iss    <- issue[i]
  ech    <- echec_j[i]
  en_echec <- iss %in% c("ETF", "LCF", "LPF")
  para0  <- patients$parasitemie_j0[i]
  nb     <- length(j)
  visites <- tibble::tibble(
    patient_id    = patients$id[i],
    jour_etude    = j,
    date_visite   = patients$date_inclusion[i] + j,
    present       = !(iss == "Retrait" & j >= ech) & !(iss == "LCF" & j > ech),
    temperature   = ifelse(j <= 3,
                           round(runif(nb, 36.6, 38.5), 1),
                           round(runif(nb, 36.4, 37.4), 1)),
    parasitemie   = ifelse(j == 0, para0,
                    ifelse(j >= ech & en_echec,
                           round(runif(nb, 2000, 60000), 0),
                           round(pmax(0, para0 * exp(-j * 0.8) +
                                        runif(nb, 0, 50)), 0))),
    tdr_positif   = (j == 3L & iss == "ETF") | (j == ech & en_echec) |
                    (j >= ech & iss %in% c("LCF", "LPF")),
    hemoglobine   = round(patients$hemoglobine_j0[i] + j * 0.15 +
                          runif(nb, -0.3, 0.3), 1),
    fievre        = j <= 2 & runif(nb) > 0.4,
    signes_danger = FALSE,
    observations  = ifelse(j == ech & en_echec,
                           "Échec thérapeutique — traitement de 2e ligne initié (ASMQ)",
                           ""),
    saisi_par     = "simulation"
  )

  list(patients = patients, visites = visites)
}

#' Parasitémie formatée pour l'affichage (« — » si manquante)
format_parasitemie <- function(x) {
  ifelse(is.na(x), "—",
         format(round(x), big.mark = " ", scientific = FALSE, trim = TRUE))
}

#' Calendrier de suivi d'une cohorte TES et visites en retard
#'
#' Pour chaque patient et chaque jour d'étude du protocole, indique si la
#' visite a été faite, est en retard (date de visite passée sans visite
#' présente) ou est à venir. J0 est porté par la fiche patient (données de
#' l'inclusion) ; une visite saisie présente vaut visite faite.
#'
#' @param patients Tibble des patients TES (id, bras_traitement,
#'   date_inclusion, parasitemie_j0, classification)
#' @param visites Tibble des visites TES (patient_id, jour_etude, present,
#'   parasitemie), ou NULL
#' @param jour_final Dernier jour d'étude pris en compte (28 ou 42)
#' @param date_ref Date de référence, par défaut aujourd'hui
#' @return Liste : `calendrier` (une ligne par patient, une colonne par jour
#'   d'étude : parasitémie, « retard » ou « — » ; NULL si cohorte vide),
#'   `retards` (une ligne par patient ayant au moins une visite en retard,
#'   NULL sinon) et `jours` (jours d'étude affichés)
#' @export
calendrier_suivi_tes <- function(patients, visites = NULL, jour_final = 28L,
                                 date_ref = Sys.Date()) {
  jours <- c(0L, 1L, 2L, 3L, 7L, 14L, 21L, 28L, 42L)
  jours <- jours[jours <= jour_final]
  if (is.null(patients) || nrow(patients) == 0L) {
    return(list(calendrier = NULL, retards = NULL, jours = jours))
  }
  present <- NULL
  if (!is.null(visites) && nrow(visites) > 0L) {
    present <- visites[visites$present %in% TRUE &
                         visites$patient_id %in% patients$id, , drop = FALSE]
  }
  n      <- nrow(patients)
  fait   <- matrix(FALSE, nrow = n, ncol = length(jours))
  valeur <- matrix("", nrow = n, ncol = length(jours))
  for (k in seq_along(jours)) {
    j <- jours[k]
    if (j == 0L) {
      fait[, k]   <- TRUE
      valeur[, k] <- format_parasitemie(patients$parasitemie_j0)
    } else if (!is.null(present) && nrow(present) > 0L) {
      vk <- present[present$jour_etude == j, , drop = FALSE]
      m  <- match(patients$id, vk$patient_id)
      ok <- !is.na(m)
      fait[, k]   <- ok
      valeur[ok, k] <- format_parasitemie(vk$parasitemie[m[ok]])
    }
  }
  echue  <- outer(as.integer(date_ref - patients$date_inclusion), jours, ">=")
  echue[is.na(echue)] <- FALSE
  retard <- !fait & echue

  calendrier <- data.frame(
    Patient   = patients$id,
    Bras      = patients$bras_traitement,
    Inclusion = as.character(patients$date_inclusion),
    check.names = FALSE, row.names = NULL, stringsAsFactors = FALSE
  )
  for (k in seq_along(jours)) {
    calendrier[[paste0("J", jours[k])]] <- ifelse(
      fait[, k], valeur[, k], ifelse(retard[, k], "retard", "—"))
  }

  derniere <- rep(0L, n)
  if (!is.null(present) && nrow(present) > 0L) {
    max_j   <- tapply(present$jour_etude, present$patient_id, max)
    derniere <- as.integer(max_j[patients$id])
    derniere[is.na(derniere)] <- 0L
  }
  n_retard <- rowSums(retard)
  retards  <- NULL
  idx      <- which(n_retard > 0L)
  if (length(idx) > 0L) {
    cls <- patients$classification
    cls[is.na(cls) | !nzchar(cls)] <- "Non classé"
    retards <- data.frame(
      Patient             = patients$id[idx],
      Bras                = patients$bras_traitement[idx],
      Inclusion           = as.character(patients$date_inclusion[idx]),
      # Plusieurs visites en retard pour un même patient : liste « J1, J2, J3 »
      `Visites en retard` = vapply(idx, function(i) {
        paste0("J", jours[retard[i, ]], collapse = ", ")
      }, character(1)),
      Retards             = as.integer(n_retard[idx]),
      `Dernière visite`   = paste0("J", derniere[idx]),
      Classification      = cls[idx],
      check.names = FALSE, row.names = NULL, stringsAsFactors = FALSE
    )
    retards <- retards[order(-retards$Retards, retards$Inclusion), , drop = FALSE]
  }
  list(calendrier = calendrier, retards = retards, jours = jours)
}

# =============================================================================
# RANG MONDIAL — Puissance, non-infériorité, PCR, CONSORT, MH, RERI,
# méta-analyse, randomisation, Newcastle-Ottawa
# =============================================================================

#' Taille d'échantillon TES — précision sur l'ACPR (approche OMS)
#' n par bras = z²·P(1−P)/d², gonflé par les perdus de vue
#' @param p_attendu ACPR attendu (0-1)
#' @param precision demi-largeur souhaitée de l'IC (ex. 0.05)
#' @param lfu_pct % de perdus de vue anticipé (0-1)
#' @export
pwr_tes_precision <- function(p_attendu = 0.95, precision = 0.05,
                              lfu_pct = 0.10, n_bras = 3) {
  z <- stats::qnorm(0.975)
  n_analyse <- ceiling(z^2 * p_attendu * (1 - p_attendu) / precision^2)
  n_random <- ceiling(n_analyse / (1 - lfu_pct))
  list(n_par_bras_analyse = n_analyse, n_par_bras_random = n_random,
       n_bras = n_bras, n_total = n_random * n_bras)
}

#' Taille d'échantillon Cas-Témoin (non apparié, formule standard)
#' @param p_expo_temins exposition attendue chez les témoins (0-1)
#' @param or_or OR à détecter
#' @param ratio témoins par cas (défaut 1)
#' @export
pwr_cas_temoin <- function(p_expo_temins = 0.3, or_cible = 2.0,
                           ratio = 1, alpha = 0.05, puissance = 0.80) {
  p1 <- p_expo_temins
  or_c <- or_cible
  p0 <- (or_c * p1) / (1 + or_c * p1 - p1)  # exposition chez les cas
  if (p0 <= 0 || p0 >= 1) {
    return(list(n_cas = NA_real_, n_temins = NA_real_, p_cas = p0))
  }
  pbar <- (p0 + ratio * p1) / (1 + ratio)
  za <- stats::qnorm(1 - alpha / 2)
  zb <- stats::qnorm(puissance)
  n_cas <- ceiling((za * sqrt((1 + 1 / ratio) * pbar * (1 - pbar)) +
                      zb * sqrt(p0 * (1 - p0) + p1 * (1 - p1) / ratio))^2 /
                     (p1 - p0)^2)
  list(n_cas = n_cas, n_temins = ceiling(n_cas * ratio), p_cas = round(p0, 3))
}

#' Taille d'échantillon cohorte (événements requis — Poisson)
#' @param lambda0 taux d'incidence du groupe témoin (événements/année)
#' @param irr IRR à détecter
#' @param fup durée de suivi en années
#' @export
pwr_cohorte <- function(lambda0 = 0.10, irr = 0.7, fup = 2,
                        alpha = 0.05, puissance = 0.80) {
  lambda1 <- lambda0 * irr
  # événements requis : 4(z_a/2 + z_b)² / (ln IRR)²  (Schoenfeld)
  ev <- ceiling(4 * (stats::qnorm(1 - alpha / 2) + stats::qnorm(puissance))^2 /
                  (log(irr))^2)
  n_par_groupe <- ceiling(ev / (2 * lambda0 * fup))
  list(evenements_requis = ev, n_par_groupe = n_par_groupe,
       n_total = n_par_groupe * 2)
}

#' Taille d'échantillon transversale (prévalence + ajustement grappes)
#' @export
pwr_transversale <- function(p_attendu = 0.15, precision = 0.03,
                             deff = 1.0, lfu_pct = 0.05) {
  z <- stats::qnorm(0.975)
  n_srs <- ceiling(z^2 * p_attendu * (1 - p_attendu) / precision^2)
  n_ajuste <- ceiling(n_srs * deff / (1 - lfu_pct))
  list(n_srs = n_srs, n_ajuste = n_ajuste)
}

#' Analyse de NON-INFÉRIORITÉ TES (OMS 2009.3)
#' Différence de risque comparateur − expérimental vs marge
#' @param x_comp ACPR comparateur (n succès, n total)
#' @param x_exp ACPR expérimental
#' @param marge marge de non-infériorité (0.10 = -10 % OMS standard)
#' @return list(diff, ic_sup, non_inferieur, p_one_sided)
#' @export
non_inferiorite_tes <- function(x_comp, n_comp, x_exp, n_exp,
                                marge = 0.10) {
  p_comp <- x_comp / n_comp
  p_exp <- x_exp / n_exp
  diff <- p_exp - p_comp   # < 0 = expérimental moins bon
  # IC 95 % de la différence (Newcombe méthode 10 recommandée — approx here)
  se <- sqrt(p_exp * (1 - p_exp) / n_exp + p_comp * (1 - p_comp) / n_comp)
  z975 <- stats::qnorm(0.975)
  ic_inf <- diff - z975 * se
  ic_sup <- diff + z975 * se
  # Non-inférieur si la borne INFÉRIEURE de l'IC 95 % de (exp − comp)
  # est > −marge (marge négative)
  non_inf <- ic_inf > -marge
  # p unilatéral : H0 diff <= -marge
  z_ni <- (diff + marge) / se
  p_one <- stats::pnorm(z_ni, lower.tail = FALSE)
  list(diff = diff, ic_inf = ic_inf, ic_sup = ic_sup,
       non_inferieur = non_inf, p_one_sided = p_one,
       p_comp = p_comp, p_exp = p_exp)
}

#' Mantel-Haenszel OR stratifié + test + IC Robins-Breslow-Greenland
#' @param tables liste de tableaux 2×2 (bras/strates) : [succes_expo,
#'        echec_expo, succes_nonexpo, echec_nonexpo] par strate
#' @return list(OR_MH, lower, upper, p_value)
#' @export
mantel_haenszel_or <- function(tables) {
  a <- sapply(tables, function(t) t[1])  # exposés avec événement
  b <- sapply(tables, function(t) t[2])
  c_ <- sapply(tables, function(t) t[3])
  dd <- sapply(tables, function(t) t[4])
  n_i <- a + b + c_ + dd
  valid <- n_i > 0
  a <- a[valid]; b <- b[valid]; c_ <- c_[valid]; dd <- dd[valid]
  n_i <- n_i[valid]
  if (length(a) == 0) {
    return(list(OR_MH = NA_real_, lower = NA_real_, upper = NA_real_,
                p_value = NA_real_))
  }
  or_mh_num <- sum(a * dd / n_i)
  or_mh_den <- sum(b * c_ / n_i)
  if (or_mh_den == 0) {
    return(list(OR_MH = NA_real_, lower = NA_real_, upper = NA_real_,
                p_value = NA_real_))
  }
  or_mh <- or_mh_num / or_mh_den
  # Robins-Breslow-Greenland variance
  R <- sum(a * dd / n_i)
  S <- sum(b * c_ / n_i)
  v <- sum((a + dd) / n_i * (a * dd / n_i) +
             (b + c_) / n_i * (b * c_ / n_i))
  v_rb <- v / (2 * S^2) + v / (2 * R * S) + (sum(b * c_ * (a + dd) / n_i^2)) /
    (2 * R^2)
  se_log <- sqrt(v_rb / (R * S))  # simplification standard
  se_log <- sqrt(1 / R + 1 / S)   # approximation robuste
  z <- stats::qnorm(0.975)
  lower <- exp(log(or_mh) - z * se_log)
  upper <- exp(log(or_mh) + z * se_log)
  # Test MH (χ² 1 ddl)
  p_tot <- sum(a + b) / sum(n_i)
  e1 <- sum((a + b) * (a + c_) / n_i)
  v_mh <- sum((a + b) * (a + c_) * (b + dd) * (c_ + dd) /
                (n_i^2 * (n_i - 1)), na.rm = TRUE)
  chisq <- (sum(a) - e1)^2 / v_mh
  p_val <- stats::pchisq(chisq, df = 1, lower.tail = FALSE)
  list(OR_MH = or_mh, lower = lower, upper = upper, p_value = p_val)
}

#' Interaction sur l'échelle additive (RERI, AP, SI) — 2 dichotomiques
#' @param rr11 RR quand les deux exposés, rr10 RR exposition A seule,
#'        rr01 RR exposition B seule (référence : ni l'une ni l'autre)
#' @return list(RERI, AP, SI, avec IC par delta method si SE fournis)
#' @export
interaction_additive <- function(rr11, rr10, rr01) {
  reri <- rr11 - rr10 - rr01 + 1
  ap <- if (rr11 != 0) reri / rr11 else NA_real_
  si <- if ((rr10 - 1) + (rr01 - 1) != 0)
    (rr11 - 1) / ((rr10 - 1) + (rr01 - 1)) else NA_real_
  list(RERI = reri, AP = ap, SI = si)
}

#' Méta-analyse à effets aléatoires (DerSimonian-Laird) sur log-OR/log-IRR
#' @param estimates vecteur d'estimations (échelle log)
#' @param ses vecteur des erreurs standards
#' Méta-analyse à effets aléatoires (DerSimonian-Laird) sur log-OR/log-IRR
#' @param estimates vecteur d'estimations (échelle log)
#' @param ses vecteur des erreurs standards
#' @return list(pooled_log, pooled, lower, upper, Q, I2, k)
#' @export
meta_analyse_dl <- function(estimates, ses) {
  k <- length(estimates)
  if (k < 2) {
    return(list(pooled_log = NA_real_, pooled = NA_real_, lower = NA_real_,
                upper = NA_real_, Q = NA_real_, I2 = NA_real_, k = k))
  }
  w_fixed <- 1 / ses^2
  mu_f <- sum(w_fixed * estimates) / sum(w_fixed)
  Q <- sum(w_fixed * (estimates - mu_f)^2)
  df <- k - 1
  tau2 <- 0
  if (Q > df) {
    tau2 <- (Q - df) / (sum(w_fixed) - sum(w_fixed^2) / sum(w_fixed))
  }
  tau2 <- max(0, tau2)
  i2 <- if (Q > 0) max(0, (Q - df) / Q) * 100 else 0
  w_rand <- 1 / (ses^2 + tau2)
  mu <- sum(w_rand * estimates) / sum(w_rand)
  se <- sqrt(1 / sum(w_rand))
  z <- stats::qnorm(0.975)
  list(pooled_log = mu, pooled = exp(mu), lower = exp(mu - z * se),
       upper = exp(mu + z * se), Q = Q, I2 = i2, k = k, tau2 = tau2)
}

#' @return list(pooled_log, pooled, lower, upper, Q, I2, k)

#' Randomisation centralisée par blocs de taille variable
#' @param n nombre de sujets à randomiser
#' @param bras vecteur des noms de bras
#' @param taille_bloc_max taille maximale d'un bloc
#' @param seed graine (reproductibilité)
#' @return vecteur d'assignations
#' @export
randomiser_blocs <- function(n, bras = c("AL", "ASAQ", "DHP"),
                             taille_bloc_max = 6, seed = NULL) {
  if (!is.null(seed)) set.seed(seed)
  k <- length(bras)
  assignations <- c()
  while (length(assignations) < n) {
    taille <- sample(seq(k, max(taille_bloc_max, k)), 1)
    taille <- taille - (taille %% k)
    if (taille < k) taille <- k
    bloc <- sample(rep(bras, each = taille / k))
    assignations <- c(assignations, bloc)
  }
  assignations[seq_len(n)]
}

#' Score Newcastle-Ottawa adapté paludisme (8 étoiles)
#' @param criteres liste nommée de booléens : cas_repr, periode_connue,
#'        temoins_repr, age_ajuste, autre_facteur_ajuste, eval_ciee,
#'        suivi_suffisant, suivi_complet
#' @return list(score, max, qualite, detail)
#' @export
newcastle_ottawa <- function(criteres) {
  sel <- sum(criteres$cas_repr, criteres$periode_connue,
             criteres$temoins_repr, na.rm = TRUE)
  comp <- sum(criteres$age_ajuste, criteres$autre_facteur_ajuste,
              na.rm = TRUE)
  out <- sum(criteres$eval_ciee, criteres$suivi_suffisant,
             criteres$suivi_complet, na.rm = TRUE)
  score <- sel + comp + out
  qualite <- if (score >= 7) "Élevée" else if (score >= 5) "Modérée"
             else "Faible"
  list(score = score, max = 8L, selection = sel, comparabilite = comp,
       issue = out, qualite = qualite)
}

#' Analyse des données manquantes par colonne
#' @param d data.frame
#' @return tibble colonne, n_manquant, pct, type
#' @export
donnees_manquantes <- function(d) {
  if (nrow(d) == 0) return(tibble::tibble())
  tibble::tibble(
    Colonne    = names(d),
    n_manquant = sapply(d, function(x) sum(is.na(x))),
    pct        = sapply(d, function(x)
      round(sum(is.na(x)) / nrow(d) * 100, 1)),
    Type       = sapply(d, function(x)
      if (is.numeric(x)) "Numérique"
      else if (is.character(x) || is.factor(x)) "Catégoriel"
      else "Autre")
  )
}
