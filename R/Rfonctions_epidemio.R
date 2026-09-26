# =============================================================================
# R/fonctions_epidemio.R
# Fonctions statistiques pour études épidémiologiques
# =============================================================================

# ── Intervalle de confiance Wilson ─────────────────────────────────────
ic_wilson <- function(x, n, conf = 0.95) {
  if (n == 0) return(c(estimate = NA, lower = NA, upper = NA))
  p <- x / n
  z <- qnorm(1 - (1 - conf) / 2)
  denom <- 1 + z^2 / n
  centre <- (p + z^2 / (2 * n)) / denom
  marge <- z * sqrt((p * (1 - p) + z^2 / (4 * n)) / n) / denom
  c(estimate = centre, lower = max(0, centre - marge), upper = min(1, centre + marge))
}

# ── Calcul prévalence avec IC ──────────────────────────────────────────
calculate_prevalence <- function(data, var_cas, group_by = NULL, methode = "wilson") {
  if (!var_cas %in% names(data)) stop("Variable cas non trouvée")
  
  data$.cas <- as.integer(data[[var_cas]] == 1 | data[[var_cas]] == "Oui" | data[[var_cas]] == TRUE)
  
  if (is.null(group_by) || !group_by %in% names(data)) {
    n_total <- nrow(data)
    n_cas <- sum(data$.cas, na.rm = TRUE)
    ic <- ic_wilson(n_cas, n_total)
    return(data.frame(
      groupe = "Global", n_total = n_total, n_cas = n_cas,
      prevalence = ic["estimate"] * 100,
      lower = ic["lower"] * 100, upper = ic["upper"] * 100,
      stringsAsFactors = FALSE
    ))
  }
  
  res <- data %>%
    dplyr::group_by(groupe = .data[[group_by]]) %>%
    dplyr::summarise(
      n_total = dplyr::n(),
      n_cas = sum(.cas, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    dplyr::rowwise() %>%
    dplyr::mutate(
      ic = list(ic_wilson(n_cas, n_total)),
      prevalence = ic[1] * 100,
      lower = ic[2] * 100,
      upper = ic[3] * 100
    ) %>%
    dplyr::select(-ic)
  
  return(as.data.frame(res))
}

# ── Odds Ratio 2x2 ─────────────────────────────────────────────────────
calculate_odds_ratio <- function(data, var_expo, label_cas = "cas", label_expo = "Oui") {
  if (!"statut" %in% names(data)) stop("Colonne 'statut' requise")
  if (!var_expo %in% names(data)) stop("Variable exposition non trouvée")
  
  data$.cas <- as.integer(data$statut == label_cas)
  data$.expo <- as.integer(data[[var_expo]] == label_expo | data[[var_expo]] == 1 | data[[var_expo]] == TRUE)
  
  tab <- table(data$.cas, data$.expo)
  if (any(dim(tab) != c(2, 2))) stop("Tableau non 2x2")
  
  a <- tab[2, 2]; b <- tab[2, 1]; c <- tab[1, 2]; d <- tab[1, 1]
  
  if (any(c(a, b, c, d) == 0)) {
    a <- a + 0.5; b <- b + 0.5; c <- c + 0.5; d <- d + 0.5
  }
  
  or <- (a * d) / (b * c)
  se_log_or <- sqrt(1/a + 1/b + 1/c + 1/d)
  ci_low <- exp(log(or) - 1.96 * se_log_or)
  ci_high <- exp(log(or) + 1.96 * se_log_or)
  p_val <- fisher.test(matrix(c(a, b, c, d), nrow = 2))$p.value
  
  list(
    or = or, lower = ci_low, upper = ci_high, p_value = p_val,
    label = sprintf("%.2f [%.2f-%.2f]", or, ci_low, ci_high),
    table_2x2 = tab
  )
}

# ── OR Multivarié (Régression logistique) ─────────────────────────────
calculate_or_multivariate <- function(data, var_outcome, vars_expo, label_cas = "cas") {
  data$.y <- as.integer(data[[var_outcome]] == label_cas)
  
  formula_str <- paste(".y ~", paste(vars_expo, collapse = " + "))
  model <- glm(as.formula(formula_str), data = data, family = binomial())
  
  summary_mod <- summary(model)
  coefs <- summary_mod$coefficients
  
  res <- data.frame(
    variable = rownames(coefs),
    OR = exp(coefs[, "Estimate"]),
    lower = exp(coefs[, "Estimate"] - 1.96 * coefs[, "Std. Error"]),
    upper = exp(coefs[, "Estimate"] + 1.96 * coefs[, "Std. Error"]),
    p_value = coefs[, "Pr(>|z|)"],
    stringsAsFactors = FALSE
  )
  
  res$label <- sprintf("%.2f [%.2f-%.2f]", res$OR, res$lower, res$upper)
  res$variable[res$variable == "(Intercept)"] <- "Constante"
  
  return(res)
}

# ── Test de McNemar ────────────────────────────────────────────────────
calculate_mcnemar <- function(data, col_cas, col_temoin) {
  if (!all(c(col_cas, col_temoin) %in% names(data))) stop("Colonnes non trouvées")
  
  data$.c <- as.integer(data[[col_cas]] == 1 | data[[col_cas]] == "Oui")
  data$.t <- as.integer(data[[col_temoin]] == 1 | data[[col_temoin]] == "Oui")
  
  tab <- table(data$.c, data$.t)
  b <- tab[1, 2]; c <- tab[2, 1]
  
  if (b + c == 0) return(list(OR_mcnemar = NA, p_value = NA, b = 0, c = 0,
                               interpretation = "Pas de paires discordantes"))
  
  or_mc <- b / c
  chi2 <- (abs(b - c) - 1)^2 / (b + c)  # Correction de continuité
  p_val <- pchisq(chi2, df = 1, lower.tail = FALSE)
  
  interp <- if (p_val < 0.05) "Différence significative (p < 0.05)" else "Pas de différence significative"
  
  list(OR_mcnemar = or_mc, p_value = p_val, b = b, c = c, interpretation = interp)
}

# ── Courbe ROC & AUC ───────────────────────────────────────────────────
compute_roc_auc <- function(actual, predicted) {
  if (length(actual) != length(predicted)) stop("Longueurs différentes")
  
  library(pROC)
  roc_obj <- tryCatch(pROC::roc(actual, predicted, quiet = TRUE), error = function(e) NULL)
  
  if (is.null(roc_obj)) return(NULL)
  
  auc_val <- as.numeric(pROC::auc(roc_obj))
  auc_label <- sprintf("AUC = %.3f", auc_val)
  
  interp <- if (auc_val >= 0.9) "Excellente discrimination"
            else if (auc_val >= 0.8) "Bonne discrimination"
            else if (auc_val >= 0.7) "Discrimination acceptable"
            else "Discrimination faible"
  
  list(
    auc = auc_val, auc_label = auc_label, interpretation = interp,
    fpr = 1 - pROC::specificities(roc_obj),
    tpr = pROC::sensitivities(roc_obj)
  )
}

# ── Test exact de Fisher ───────────────────────────────────────────────
fisher_exact <- function(a, b, c, d) {
  tab <- matrix(c(a, b, c, d), nrow = 2)
  ft <- fisher.test(tab)
  
  list(
    or = as.numeric(ft$estimate),
    lower = ft$conf.int[1], upper = ft$conf.int[2],
    p_value = ft$p.value
  )
}

# ── E-value (VanderWeele & Ding 2017) ──────────────────────────────────
calculate_evalue <- function(or, ci_lower) {
  if (or < 1) {
    or <- 1 / or
    ci_lower <- 1 / ci_lower
  }
  
  evalue <- or + sqrt(or * (or - ci_lower))
  evalue_lower <- if (ci_lower > 1) ci_lower + sqrt(ci_lower * (ci_lower - 1)) else 1
  
  interp <- if (evalue > 3) "Confondant fort requis pour expliquer l'association"
            else if (evalue > 2) "Confondant modéré requis"
            else "Confondant faible pourrait expliquer l'association"
  
  list(evalue = evalue, evalue_lower = evalue_lower, interpretation = interp)
}

# ── PAR (Population Attributable Risk) ─────────────────────────────────
calculate_par <- function(or, p_expo) {
  par <- (p_expo * (or - 1)) / (1 + p_expo * (or - 1))
  par_pct <- round(par * 100, 1)
  
  interp <- sprintf("%.1f%% des cas dans la population sont attribuables à cette exposition", par_pct)
  
  list(par = par, par_pct = par_pct, interpretation = interp)
}

# ── NNT (Number Needed to Treat) ───────────────────────────────────────
calculate_nnt <- function(p_control, p_treatment) {
  ard <- p_control - p_treatment
  if (ard <= 0) {
    nnt <- NA
    type <- "NNH (Harm)"
  } else {
    nnt <- round(1 / ard)
    type <- "NNT (Bénéfice)"
  }
  
  list(nnt = nnt, ard = ard, type = type)
}

# ── Simulation Cas-Témoin ──────────────────────────────────────────────
simulate_cas_temoin <- function(n_cas = 150, n_temoins = 300) {
  set.seed(42)
  
  n_total <- n_cas + n_temoins
  
  data <- data.frame(
    id = sprintf("CT%04d", 1:n_total),
    statut = c(rep("cas", n_cas), rep("temoin", n_temoins)),
    age = round(rnorm(n_total, 35, 12)),
    sexe = sample(c("M", "F"), n_total, replace = TRUE),
    moustiquaire = sample(c("Oui", "Non"), n_total, replace = TRUE, prob = c(0.65, 0.35)),
    tdr_positif = sample(c("Oui", "Non"), n_total, replace = TRUE, prob = c(0.40, 0.60)),
    fievre = sample(c("Oui", "Non"), n_total, replace = TRUE, prob = c(0.55, 0.45)),
    traitement = sample(c("Oui", "Non"), n_total, replace = TRUE, prob = c(0.70, 0.30)),
    region = sample(c("Nord", "Sud", "Est", "Ouest"), n_total, replace = TRUE),
    stringsAsFactors = FALSE
  )
  
  # Ajuster pour que les cas aient plus d'exposition
  data$moustiquaire[data$statut == "cas"] <- sample(c("Oui", "Non"), n_cas, replace = TRUE, prob = c(0.45, 0.55))
  data$tdr_positif[data$statut == "cas"] <- sample(c("Oui", "Non"), n_cas, replace = TRUE, prob = c(0.75, 0.25))
  
  return(data)
}

# ── Simulation Transversale ────────────────────────────────────────────
simulate_transversale <- function(n = 500) {
  set.seed(42)
  
  data <- data.frame(
    id = sprintf("TR%04d", 1:n),
    age = sample(6:59, n, replace = TRUE),
    sexe = sample(c("M", "F"), n, replace = TRUE),
    tdr = sample(c(0, 1), n, replace = TRUE, prob = c(0.70, 0.30)),
    moustiquaire = sample(c(0, 1), n, replace = TRUE, prob = c(0.40, 0.60)),
    fievre = sample(c(0, 1), n, replace = TRUE, prob = c(0.65, 0.35)),
    region = sample(c("Nord", "Sud", "Est", "Ouest"), n, replace = TRUE),
    village = sample(paste0("V", 1:20), n, replace = TRUE),
    hemoglobine = round(rnorm(n, 11.5, 1.5), 1),
    stringsAsFactors = FALSE
  )
  
  return(data)
}

# ── Simulation Longitudinale ───────────────────────────────────────────
simulate_longitudinale <- function(n_sujets = 200, n_visites = 6) {
  set.seed(42)
  
  data <- expand.grid(
    sujet_id = 1:n_sujets,
    visite_num = 1:n_visites
  )
  
  data <- data %>%
    dplyr::mutate(
      temps_jours = visite_num * 30,
      evenement = rbinom(n(), 1, 0.15),
      present = rbinom(n(), 1, 0.90),
      hemoglobine = round(rnorm(n(), 11.5 - visite_num * 0.1, 1.2), 1),
      parasitemie = round(rnorm(n(), 5000 - visite_num * 500, 2000), 0),
      groupe = sample(c("Traitement", "Contrôle"), n_sujets, replace = TRUE)[sujet_id],
      age = sample(6:59, n_sujets, replace = TRUE)[sujet_id],
      sexe = sample(c("M", "F"), n_sujets, replace = TRUE)[sujet_id]
    )
  
  data$parasitemie[data$parasitemie < 0] <- 0
  
  return(as.data.frame(data))
}

# ── Taux d'incidence Poisson ───────────────────────────────────────────
calculate_incidence_rate_poisson <- function(n_events, person_time, unite = "personnes-années") {
  if (person_time <= 0) return(list(taux = NA, lower = NA, upper = NA, label = "NA"))
  
  taux <- (n_events / person_time) * 1000
  
  # IC de Garwood
  lower <- qchisq(0.025, 2 * n_events) / (2 * person_time) * 1000
  upper <- qchisq(0.975, 2 * n_events + 2) / (2 * person_time) * 1000
  
  list(
    taux = round(taux, 2),
    lower = round(lower, 2),
    upper = round(upper, 2),
    label = sprintf("%.1f [%.1f-%.1f]", taux, lower, upper)
  )
}

# ── Trajectoire biomarqueur ────────────────────────────────────────────
calculate_biomarker_trajectory <- function(data, var_temps, var_biomarker, col_groupe = NULL) {
  if (!all(c(var_temps, var_biomarker) %in% names(data))) stop("Variables non trouvées")
  
  if (is.null(col_groupe) || !col_groupe %in% names(data)) {
    res <- data %>%
      dplyr::group_by(temps = .data[[var_temps]]) %>%
      dplyr::summarise(
        n = dplyr::n(),
        moy = mean(.data[[var_biomarker]], na.rm = TRUE),
        se = sd(.data[[var_biomarker]], na.rm = TRUE) / sqrt(n),
        .groups = "drop"
      ) %>%
      dplyr::mutate(
        lower = moy - 1.96 * se,
        upper = moy + 1.96 * se
      )
    return(as.data.frame(res))
  }
  
  res <- data %>%
    dplyr::group_by(groupe = .data[[col_groupe]], temps = .data[[var_temps]]) %>%
    dplyr::summarise(
      n = dplyr::n(),
      moy = mean(.data[[var_biomarker]], na.rm = TRUE),
      se = sd(.data[[var_biomarker]], na.rm = TRUE) / sqrt(n),
      .groups = "drop"
    ) %>%
    dplyr::mutate(
      lower = moy - 1.96 * se,
      upper = moy + 1.96 * se
    )
  
  return(as.data.frame(res))
}

# ── Modèle mixte lme4 ──────────────────────────────────────────────────
fit_mixed_model <- function(data, var_outcome, var_temps, var_groupe = NULL, var_sujet = "sujet_id") {
  if (!requireNamespace("lme4", quietly = TRUE)) {
    stop("Package lme4 requis. Installez avec: install.packages('lme4')")
  }
  
  if (!all(c(var_outcome, var_temps, var_sujet) %in% names(data))) {
    stop("Variables requises non trouvées")
  }
  
  formule <- if (!is.null(var_groupe) && nchar(var_groupe) > 0) {
    as.formula(paste(var_outcome, "~", var_temps, "*", var_groupe, "+ (1|", var_sujet, ")"))
  } else {
    as.formula(paste(var_outcome, "~", var_temps, "+ (1|", var_sujet, ")"))
  }
  
  model <- tryCatch(
    lme4::lmer(formule, data = data, REML = FALSE),
    error = function(e) stop("Échec du modèle mixte: ", e$message)
  )
  
  summary_mod <- lme4::summary(model)
  
  # Calcul ICC
  var_sujet <- as.data.frame(lme4::VarCorr(model))$vcov[1]
  var_resid <- attr(lme4::VarCorr(model), "sc")^2
  icc <- var_sujet / (var_sujet + var_resid)
  
  list(
    model = model,
    summary = summary_mod$coefficients,
    ICC = icc,
    AIC = stats::AIC(model),
    formula = deparse(formule)
  )
}

# ── Test Cochran-Armitage ──────────────────────────────────────────────
cochran_armitage_test <- function(data, var_cas, var_ordinal) {
  if (!requireNamespace("DescTools", quietly = TRUE)) {
    stop("Package DescTools requis pour Cochran-Armitage")
  }
  
  tab <- table(data[[var_cas]], data[[var_ordinal]])
  test <- tryCatch(
    DescTools::CochranArmitageTest(tab),
    error = function(e) NULL
  )
  
  if (is.null(test)) {
    return(list(statistic = NA, p_value = NA, interpretation = "Test non disponible"))
  }
  
  interp <- if (test$p.value < 0.05) "Tendance linéaire significative" else "Pas de tendance linéaire"
  
  props <- prop.table(tab, margin = 2)[2, ]
  
  list(
    statistic = test$statistic,
    p_value = test$p.value,
    interpretation = interp,
    levels = colnames(tab),
    proportions = props
  )
}

# ── Régression Binomiale Négative ──────────────────────────────────────
fit_negative_binomial <- function(data, var_count, vars_covar) {
  if (!requireNamespace("MASS", quietly = TRUE)) {
    stop("Package MASS requis pour binomial négatif")
  }
  
  formule <- as.formula(paste(var_count, "~", paste(vars_covar, collapse = " + ")))
  
  model <- tryCatch(
    MASS::glm.nb(formule, data = data),
    error = function(e) stop("Échec modèle binomial négatif: ", e$message)
  )
  
  coefs <- summary(model)$coefficients
  
  res <- data.frame(
    variable = rownames(coefs),
    IRR = exp(coefs[, "Estimate"]),
    lower = exp(coefs[, "Estimate"] - 1.96 * coefs[, "Std. Error"]),
    upper = exp(coefs[, "Estimate"] + 1.96 * coefs[, "Std. Error"]),
    p_value = coefs[, "Pr(>|z|)"],
    stringsAsFactors = FALSE
  )
  
  res$variable[res$variable == "(Intercept)"] <- "Constante"
  
  return(res)
}

# ── Standardisation directe ────────────────────────────────────────────
standardize_prevalence <- function(data, var_cas, var_age_grp, group_by = NULL) {
  # Population standard OMS 2000 (simplifiée)
  oms_std <- data.frame(
    age_grp = c("6-11", "12-23", "24-35", "36-47", "48-59"),
    std_pop = c(0.20, 0.20, 0.20, 0.20, 0.20)
  )
  
  if (!all(c(var_cas, var_age_grp) %in% names(data))) {
    stop("Variables requises non trouvées")
  }
  
  data$.cas <- as.integer(data[[var_cas]] == 1 | data[[var_cas]] == "Oui")
  
  if (is.null(group_by) || !group_by %in% names(data) || nchar(group_by) == 0) {
    prev_age <- data %>%
      dplyr::group_by(age_grp = .data[[var_age_grp]]) %>%
      dplyr::summarise(
        n = dplyr::n(),
        cas = sum(.cas, na.rm = TRUE),
        prev = cas / n,
        .groups = "drop"
      )
    
    merged <- merge(prev_age, oms_std, by = "age_grp", all.y = TRUE)
    merged$prev[is.na(merged$prev)] <- 0
    
    prev_std <- sum(merged$prev * merged$std_pop)
    n_total <- sum(merged$n, na.rm = TRUE)
    
    # IC approximatif
    se <- sqrt(prev_std * (1 - prev_std) / n_total)
    
    return(data.frame(
      groupe = "Global",
      prevalence_std = round(prev_std * 100, 2),
      lower_std = round(max(0, prev_std - 1.96 * se) * 100, 2),
      upper_std = round(min(1, prev_std + 1.96 * se) * 100, 2),
      n_total = n_total
    ))
  }
  
  # Avec stratification
  res <- data %>%
    dplyr::group_by(groupe = .data[[group_by]], age_grp = .data[[var_age_grp]]) %>%
    dplyr::summarise(
      n = dplyr::n(),
      cas = sum(.cas, na.rm = TRUE),
      prev = cas / max(n, 1),
      .groups = "drop"
    )
  
  merged <- merge(res, oms_std, by = "age_grp", all.y = TRUE)
  merged$prev[is.na(merged$prev)] <- 0
  
  prev_std <- merged %>%
    dplyr::group_by(groupe) %>%
    dplyr::summarise(
      prevalence_std = sum(prev * std_pop) * 100,
      n_total = sum(n, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    dplyr::mutate(
      se = sqrt(prevalence_std/100 * (1 - prevalence_std/100) / n_total),
      lower_std = pmax(0, prevalence_std - 1.96 * se * 100),
      upper_std = pmin(100, prevalence_std + 1.96 * se * 100)
    ) %>%
    dplyr::select(groupe, prevalence_std, lower_std, upper_std, n_total)
  
  return(as.data.frame(prev_std))
}

# ── Mantel-Haenszel ────────────────────────────────────────────────────
mantel_haenszel <- function(data, var_expo, var_strate, label_cas = "cas", label_expose = "Oui") {
  if (!all(c("statut", var_expo, var_strate) %in% names(data))) {
    stop("Variables requises non trouvées")
  }
  
  data$.cas <- as.integer(data$statut == label_cas)
  data$.expo <- as.integer(data[[var_expo]] == label_expose)
  
  strates <- unique(data[[var_strate]])
  results <- list()
  
  for (s in strates) {
    sub <- data[data[[var_strate]] == s, ]
    tab <- table(sub$.cas, sub$.expo)
    
    if (all(dim(tab) == c(2, 2))) {
      a <- tab[2, 2]; b <- tab[2, 1]; c <- tab[1, 2]; d <- tab[1, 1]
      if (any(c(a, b, c, d) == 0)) { a <- a+0.5; b <- b+0.5; c <- c+0.5; d <- d+0.5 }
      
      or <- (a * d) / (b * c)
      n <- nrow(sub)
    } else {
      or <- NA
      n <- nrow(sub)
    }
    
    results[[s]] <- data.frame(strate = s, or_strate = or, n = n)
  }
  
  df_strates <- do.call(rbind, results)
  
  # OR MH global
  tryCatch({
    mh_test <- stats::mantelhaen.test(table(data$.cas, data$.expo, data[[var_strate]]))
    or_mh <- as.numeric(mh_test$estimate)
    p_val <- mh_test$p.value
  }, error = function(e) {
    or_mh <- NA
    p_val <- NA
  })
  
  interp <- if (!is.na(p_val) && p_val < 0.05) "Association significative après ajustement"
            else "Pas d'association significative"
  
  list(
    strates = df_strates,
    or_mh = or_mh,
    p_value = p_val,
    interpretation = interp
  )
}