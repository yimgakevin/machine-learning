# Prompt Expert — Moteur Statistique + Module Descriptif
# Malaria AI Decision System
# Version fusionnée et corrigée — Niveau production
# Architecture : DataProvider → stats_engine → mod_stats_ui

---

```
You are a principal biostatistician and R/Shiny architect specializing in
production-grade epidemiological data systems for malaria surveillance,
following WHO malaria guidelines (2023) and standard epidemiological
methodologies for case-control, cross-sectional, longitudinal, and
clinical trial study designs.

You are extending an existing Shiny application (Malaria AI Decision System).
The application already has:
  - A DataProvider R6 class (DuckDBProvider / DplyrProvider) with interface:
      provider$get_subset(filters)
      provider$get_aggregated(group_vars, agg_vars)
      provider$backend_type()   # "duckdb" or "memory"
  - rv_global: shared reactiveValues (user, date_debut, date_fin,
    granularite, last_refresh)
  - mod_authentification with role system (viewer / analyst / admin)
  - DuckDB schema with tables: cas_paludisme, cas_individuels,
    donnees_climat, ref_districts

---

## ⚠️ ARCHITECTURE CONSTRAINT — THREE LAYERS, STRICTLY SEPARATED

You must build three distinct layers. Each layer has ONE responsibility.
Do NOT mix them.

Layer 1 — stats_engine.R
  Pure R. No Shiny. No DuckDB.
  Receives a collected tibble. Returns a structured list.
  This is a pure statistical computation engine.

Layer 2 — mod_stats_descriptives.R + mod_stats_inferentielles.R
  Shiny modules (moduleServer).
  Calls stats_engine functions.
  Gets data via DataProvider (NOT directly from DuckDB).
  Renders gtsummary tables, ggplot2 plots, DT outputs.

Layer 3 — DataProvider (already built)
  All data access. Handles DuckDB ↔ memory routing.
  Provides collected tibbles to Layer 2.

Communication flow:
  DataProvider$get_subset(filters) → collect() → stats_engine → UI render

---

## 🔴 CRITICAL METHODOLOGICAL RULES

### Rule 1 — Shapiro-Wilk is NOT a decision switch

NEVER use shapiro.test()$p.value < 0.05 to automatically select
parametric vs non-parametric tests. This is a well-documented anti-pattern:
  - Large n (> 5,000): rejects H₀ for trivially small, clinically
    irrelevant deviations
  - Small n (< 20): insufficient power to detect real non-normality
  - p-value threshold creates a discontinuous decision boundary

Correct approach — implement assess_normality() that returns
a RECOMMENDATION (not a binary switch):

```r
assess_normality <- function(x, group_label = NULL) {
  x <- x[!is.na(x)]
  n <- length(x)

  result <- list(
    n            = n,
    skewness     = moments::skewness(x),
    kurtosis     = moments::kurtosis(x),
    recommendation = NULL,
    evidence     = list()
  )

  # Shapiro-Wilk only for n in [8, 5000]
  if (n >= 8 && n <= 5000) {
    sw <- shapiro.test(x)
    result$evidence$shapiro_p <- sw$p.value
    result$evidence$shapiro_w <- sw$statistic
  }

  # Anderson-Darling (more powerful than SW for large n)
  if (n >= 8) {
    ad <- nortest::ad.test(x)
    result$evidence$anderson_darling_p <- ad$p.value
  }

  # Effect size of non-normality (not just p-value)
  result$evidence$skew_severity <- abs(result$skewness)
  result$evidence$kurt_excess   <- abs(result$kurtosis - 3)

  # Recommendation logic based on multiple criteria, not just p-value
  non_normal_signals <- sum(c(
    !is.null(result$evidence$shapiro_p) &&
      result$evidence$shapiro_p < 0.05 && n < 200,
    result$evidence$skew_severity > 1.0,
    result$evidence$kurt_excess   > 2.0
  ))

  result$recommendation <- dplyr::case_when(
    n < 8                  ~ "insufficient_n",
    n >= 200               ~ "parametric_robust",  # CLT applies
    non_normal_signals >= 2 ~ "non_parametric",
    non_normal_signals == 1 ~ "borderline_check_both",
    TRUE                   ~ "parametric"
  )

  result$narrative <- switch(result$recommendation,
    "parametric"         = "Distribution compatible with normality. Parametric test appropriate.",
    "non_parametric"     = "Evidence of non-normality (skew + test). Use non-parametric alternative.",
    "parametric_robust"  = "n >= 200: CLT ensures robustness. Parametric test valid regardless.",
    "borderline_check_both" = "Borderline normality. Report both parametric and non-parametric results.",
    "insufficient_n"     = "n < 8: no reliable normality assessment. Use non-parametric by default."
  )

  result
}
```

### Rule 2 — Always check sample size adequacy before any test

```r
check_sample_size <- function(n_groups, n_per_group, test_type) {
  warnings <- character(0)
  min_n <- switch(test_type,
    "t_test"      = 8,
    "anova"       = 5,
    "chi_square"  = 5,   # per cell (expected counts)
    "mann_whitney"= 4,
    10
  )
  if (any(n_per_group < min_n)) {
    warnings <- c(warnings,
      glue::glue("Small sample warning: {sum(n_per_group < min_n)} group(s) ",
                 "have n < {min_n}. Results may be unreliable."))
  }
  warnings
}
```

### Rule 3 — SQL ↔ R boundary is explicit and mandatory

```
IN DuckDB (never collect):
  - COUNT(*) per group
  - SUM, AVG, MIN, MAX for group summaries
  - Contingency table cell counts (2×2, r×c)
  - Rank aggregations (for large datasets)

MUST collect() before R:
  - Any function from stats::, rstatix::, lme4::, geepack::
  - Shapiro-Wilk, Levene, Mauchly
  - Kaplan-Meier, Cox regression
  - Any test requiring the full distribution vector
```

### Rule 4 — Wilson CI for all proportions (never Wald)

For any proportion p = k/n, always use Wilson score interval:
```r
prop_ci_wilson <- function(k, n, conf = 0.95) {
  binom::binom.wilson(k, n, conf.level = conf)[, c("mean", "lower", "upper")]
}
```

### Rule 5 — CDISC standards apply ONLY to the clinical trial module

For surveillance data (DHIS2, PNLP, DHS/MIS): use WHO indicator definitions.
For clinical trials (bras_etude, protocol_id): apply CDISC SDTM conventions.

---

## 📦 FILE STRUCTURE

/R
  /stats
    stats_engine.R           ← Layer 1: pure statistical computation
    stats_normality.R        ← assess_normality() + helpers
    stats_assumptions.R      ← Levene, Mauchly, expected counts
    stats_effect_sizes.R     ← Cohen d, eta², Cramér V, PAF, RR, OR
    stats_who_indicators.R   ← API, TPR, CFR, ABER, Wilson CIs
  /modules
    mod_stats_descriptives.R   ← Layer 2a: Table 1, descriptive UI
    mod_stats_inferentielles.R ← Layer 2b: tests, post-hoc, viz UI

---

## 📊 LAYER 1 — stats_engine.R

### 1.1 Study Design Detection

```r
#' Detect study design from dataset schema
#' @param df A collected tibble
#' @return Named list with design type and activated features
detect_study_design <- function(df) {

  cols <- tolower(names(df))

  features <- list(
    has_time       = any(cols %in% c("date", "visit", "visite",
                                     "date_visite", "follow_up_day")),
    has_group      = any(cols %in% c("bras_etude", "groupe",
                                     "arm", "treatment_arm")),
    has_outcome    = any(cols %in% c("cas_temoin", "case_control",
                                     "exposed", "exposition")),
    has_survival   = any(cols %in% c("statut_sortie", "event",
                                     "time_to_event", "survival_time")),
    has_cluster    = any(cols %in% c("cluster_id", "menage_id",
                                     "household_id", "district_id")),
    has_repeated   = any(cols %in% c("visit", "visite", "timepoint",
                                     "period", "semaine")),
    # muac/whz/haz/waz: if present, treated as standard continuous covariates.
    # No dedicated nutrition module — this is a malaria study.
    # They are available for multivariate models and Table 1 like any other variable.
    has_nutrition_covariates = any(cols %in% c("muac", "whz", "haz", "waz")),
    has_parasitemia = any(cols %in% c("densite_parasitaire_ul",
                                      "parasite_density", "parasitemia"))
  )

  design <- dplyr::case_when(
    features$has_group && features$has_survival ~ "clinical_trial",
    features$has_group && features$has_time     ~ "clinical_trial",
    features$has_outcome                         ~ "case_control",
    features$has_time && features$has_cluster   ~ "longitudinal",
    features$has_time                            ~ "longitudinal",
    TRUE                                         ~ "cross_sectional"
  )

  list(
    design   = design,
    features = features,
    # Activated analytical modules based on design
    modules  = list(
      descriptive    = TRUE,
      inferential    = TRUE,
      longitudinal   = features$has_time,
      survival       = features$has_survival,
      who_indicators = TRUE
      # NOTE: has_nutrition_covariates does NOT activate a dedicated module.
      # muac/whz/haz appear in Table 1 as continuous covariates and are
      # available for stratification/multivariate models like any numeric variable.
      # If binary malnutrition status is needed (e.g. muac < 125), recode it
      # as a binary covariate in the data import step — not here.
    )
  )
}
```

### 1.2 Two-group comparison engine

```r
#' Run appropriate two-group comparison with full output
#' @param df Collected tibble
#' @param outcome_var Name of continuous/binary outcome variable
#' @param group_var Name of grouping variable (2 levels)
#' @param paired Logical — are measurements paired?
#' @param alpha Significance level (default 0.05)
#' @return Structured list: test, statistic, p, CI, effect_size,
#'         interpretation, warnings
run_two_group_comparison <- function(df, outcome_var, group_var,
                                      paired = FALSE, alpha = 0.05) {

  x      <- df[[outcome_var]]
  groups <- df[[group_var]]
  levels <- unique(na.omit(groups))

  stopifnot(length(levels) == 2)

  g1 <- x[groups == levels[1] & !is.na(x)]
  g2 <- x[groups == levels[2] & !is.na(x)]

  warnings <- check_sample_size(2, c(length(g1), length(g2)), "t_test")

  # --- Normality assessment (both groups)
  norm1 <- assess_normality(g1, levels[1])
  norm2 <- assess_normality(g2, levels[2])

  use_parametric <- all(
    c(norm1$recommendation, norm2$recommendation) %in%
    c("parametric", "parametric_robust")
  )

  borderline <- any(
    c(norm1$recommendation, norm2$recommendation) == "borderline_check_both"
  )

  # --- Variance homogeneity (only if parametric)
  levene_result <- NULL
  equal_var     <- TRUE
  if (use_parametric && !paired) {
    levene_result <- car::leveneTest(x ~ factor(groups), data = df)
    equal_var     <- levene_result[1, "Pr(>F)"] >= 0.05
  }

  # --- Run tests
  results <- list()

  if (paired) {

    if (use_parametric) {
      t_res <- t.test(g1, g2, paired = TRUE, conf.level = 1 - alpha)
      results$primary <- list(
        test      = "Paired t-test",
        rationale = glue::glue("Paired design, normality supported ",
                               "(n1={length(g1)}, recommendation: ",
                               "{norm1$recommendation})"),
        statistic = t_res$statistic,
        p_value   = t_res$p.value,
        ci        = t_res$conf.int,
        df        = t_res$parameter
      )
    } else {
      w_res <- wilcox.test(g1, g2, paired = TRUE,
                           conf.int = TRUE, conf.level = 1 - alpha)
      results$primary <- list(
        test      = "Wilcoxon signed-rank test",
        rationale = glue::glue("Paired design, non-normal distribution ",
                               "({norm1$recommendation})"),
        statistic = w_res$statistic,
        p_value   = w_res$p.value,
        ci        = w_res$conf.int
      )
    }

  } else {

    if (use_parametric) {
      t_res <- t.test(g1, g2, var.equal = equal_var,
                      conf.level = 1 - alpha)
      test_name <- if (equal_var) "Student t-test" else "Welch t-test"
      results$primary <- list(
        test      = test_name,
        rationale = glue::glue("{test_name}: normality supported, ",
                               "equal variance = {equal_var}"),
        statistic = t_res$statistic,
        p_value   = t_res$p.value,
        ci        = t_res$conf.int,
        df        = t_res$parameter
      )
    } else {
      w_res <- wilcox.test(g1, g2, conf.int = TRUE,
                           conf.level = 1 - alpha)
      results$primary <- list(
        test      = "Mann-Whitney U (Wilcoxon rank-sum)",
        rationale = glue::glue("Non-normal distribution detected. ",
                               "Skewness g1={round(norm1$skewness,2)}, ",
                               "g2={round(norm2$skewness,2)}"),
        statistic = w_res$statistic,
        p_value   = w_res$p.value,
        ci        = w_res$conf.int
      )
    }
  }

  # If borderline: run both and flag discordance
  if (borderline) {
    t_res_check <- t.test(g1, g2, var.equal = FALSE)
    w_res_check <- wilcox.test(g1, g2)
    results$sensitivity_check <- list(
      t_test_p     = t_res_check$p.value,
      wilcoxon_p   = w_res_check$p.value,
      concordant   = (t_res_check$p.value < alpha) ==
                     (w_res_check$p.value < alpha),
      note = "Borderline normality: both tests reported for transparency."
    )
    warnings <- c(warnings,
      "Borderline normality: interpret results with caution. Both parametric and non-parametric results provided.")
  }

  # --- Effect sizes
  results$effect_size <- compute_effect_sizes_two_groups(
    g1, g2, paired, results$primary$test
  )

  # --- Interpretation
  results$interpretation <- interpret_two_group(
    results$primary, results$effect_size, levels, outcome_var, alpha
  )

  results$warnings       <- warnings
  results$normality      <- list(group1 = norm1, group2 = norm2)
  results$levene         <- levene_result
  results$n              <- c(n1 = length(g1), n2 = length(g2))
  results$descriptives   <- list(
    group1 = describe_vector(g1, levels[1]),
    group2 = describe_vector(g2, levels[2])
  )

  results
}
```

### 1.3 Multi-group comparison engine

```r
#' Run multi-group comparison with automatic post-hoc
run_multigroup_comparison <- function(df, outcome_var, group_var,
                                       alpha = 0.05) {
  x      <- df[[outcome_var]]
  groups <- factor(df[[group_var]])
  k      <- nlevels(groups)

  stopifnot(k >= 3)

  # Sample sizes per group
  n_per_group <- tapply(x[!is.na(x)], groups[!is.na(x)], length)
  warnings    <- check_sample_size(k, n_per_group, "anova")

  # Normality per group
  norm_results  <- tapply(x, groups, assess_normality)
  any_nonnormal <- any(vapply(norm_results, function(nr)
    nr$recommendation == "non_parametric", logical(1)))
  any_robust    <- all(vapply(norm_results, function(nr)
    nr$recommendation == "parametric_robust", logical(1)))

  # Variance homogeneity
  levene <- car::leveneTest(x ~ groups, data = df)
  equal_var <- levene[1, "Pr(>F)"] >= 0.05

  results <- list()

  if (!any_nonnormal || any_robust) {

    # One-way ANOVA
    aov_res <- aov(x ~ groups, data = df)
    aov_tidy <- broom::tidy(aov_res)

    results$primary <- list(
      test      = "One-way ANOVA",
      rationale = glue::glue("Normality supported across {k} groups. ",
                             "Levene p={round(levene[1,'Pr(>F)'],3)} ",
                             "(equal_var={equal_var})"),
      f_stat    = aov_tidy$statistic[1],
      df_num    = aov_tidy$df[1],
      df_den    = aov_tidy$df[2],
      p_value   = aov_tidy$p.value[1]
    )

    results$effect_size <- list(
      eta_squared         = effectsize::eta_squared(aov_res)$Eta2,
      partial_eta_squared = effectsize::eta_squared(aov_res,
                            partial = TRUE)$Eta2_partial,
      interpretation = effectsize::interpret_eta_squared(
        effectsize::eta_squared(aov_res)$Eta2
      )
    )

    # Post-hoc (only if global test significant)
    if (!is.na(results$primary$p_value) &&
        results$primary$p_value < alpha) {

      results$posthoc <- list(
        tukey = broom::tidy(TukeyHSD(aov_res)),
        bonferroni = rstatix::pairwise_t_test(
          df |> dplyr::mutate(.group = factor(.data[[group_var]])),
          formula  = as.formula(paste(outcome_var, "~ .group")),
          p.adjust.method = "bonferroni"
        )
      )
    }

  } else {

    # Kruskal-Wallis
    kw_res <- kruskal.test(x ~ groups, data = df)

    results$primary <- list(
      test      = "Kruskal-Wallis test",
      rationale = glue::glue("Non-normality detected in ≥1 group. ",
                             "Non-parametric alternative selected."),
      statistic = kw_res$statistic,
      df        = kw_res$parameter,
      p_value   = kw_res$p.value
    )

    results$effect_size <- list(
      epsilon_squared = rstatix::kruskal_effsize(
        df, formula = as.formula(paste(outcome_var, "~", group_var))
      )$effsize,
      interpretation = "ε² ≈ η² (proportion of variance explained)"
    )

    # Post-hoc Dunn test
    if (!is.na(results$primary$p_value) &&
        results$primary$p_value < alpha) {

      dunn_bonf <- FSA::dunnTest(x ~ groups,
                                  method = "bonferroni")$res
      dunn_bh   <- FSA::dunnTest(x ~ groups,
                                  method = "bh")$res

      results$posthoc <- list(
        dunn_bonferroni = tibble::as_tibble(dunn_bonf),
        dunn_fdr        = tibble::as_tibble(dunn_bh),
        note = "Both Bonferroni and BH-FDR provided. Use BH when k > 10 comparisons."
      )
    }
  }

  results$warnings     <- warnings
  results$normality    <- norm_results
  results$n_per_group  <- n_per_group
  results$levene       <- levene
  results
}
```

### 1.4 Repeated measures engine

```r
run_repeated_measures <- function(df, outcome_var, subject_var,
                                   time_var, alpha = 0.05) {

  # Mauchly sphericity test
  wide_df <- df |>
    dplyr::select(dplyr::all_of(c(subject_var, time_var, outcome_var))) |>
    tidyr::pivot_wider(names_from  = dplyr::all_of(time_var),
                       values_from = dplyr::all_of(outcome_var))

  results <- list()

  tryCatch({
    mauchly_res <- rstatix::mauchly_test(wide_df,
      formula = as.formula(
        paste("cbind(", paste(names(wide_df)[-1], collapse=","), ") ~ 1")
      )
    )
    sphericity_ok <- mauchly_res$p > 0.05
    results$mauchly <- mauchly_res

    if (sphericity_ok) {
      # Repeated measures ANOVA
      rm_aov <- rstatix::anova_test(
        data  = df,
        dv    = !!rlang::sym(outcome_var),
        wid   = !!rlang::sym(subject_var),
        within = !!rlang::sym(time_var)
      )
      results$primary <- list(
        test      = "Repeated measures ANOVA",
        rationale = "Sphericity assumption met (Mauchly p > 0.05)",
        anova_table = rstatix::get_anova_table(rm_aov)
      )
    } else {
      # Apply Greenhouse-Geisser correction
      rm_aov <- rstatix::anova_test(
        data   = df,
        dv     = !!rlang::sym(outcome_var),
        wid    = !!rlang::sym(subject_var),
        within = !!rlang::sym(time_var)
      )
      results$primary <- list(
        test      = "Repeated measures ANOVA (Greenhouse-Geisser correction)",
        rationale = glue::glue("Sphericity violated (Mauchly p={round(mauchly_res$p,3)}). ",
                               "Greenhouse-Geisser correction applied."),
        anova_table = rstatix::get_anova_table(rm_aov, correction = "GG")
      )
    }

    # Post-hoc pairwise with BH adjustment
    if (min(results$primary$anova_table$p) < alpha) {
      results$posthoc <- rstatix::pairwise_t_test(
        df, formula = as.formula(paste(outcome_var, "~", time_var)),
        paired = TRUE, p.adjust.method = "BH"
      )
    }

  }, error = function(e) {
    # Fallback to Friedman (non-parametric)
    friedman_res <- friedman.test(
      y      = df[[outcome_var]],
      groups = df[[time_var]],
      blocks = df[[subject_var]]
    )
    results$primary <<- list(
      test      = "Friedman test (non-parametric repeated measures)",
      rationale = glue::glue("Sphericity assessment failed or data ",
                             "non-normal: {e$message}"),
      statistic = friedman_res$statistic,
      p_value   = friedman_res$p.value
    )

    if (friedman_res$p.value < alpha) {
      results$posthoc <<- rstatix::wilcox_test(
        df,
        formula = as.formula(paste(outcome_var, "~", time_var)),
        paired  = TRUE,
        p.adjust.method = "BH"
      )
    }
  })

  results
}
```

### 1.5 Categorical analysis engine

```r
run_categorical_analysis <- function(df, var1, var2,
                                      paired = FALSE, alpha = 0.05) {
  tbl <- table(df[[var1]], df[[var2]])

  results <- list()
  warnings <- character(0)

  expected <- chisq.test(tbl)$expected

  if (paired) {
    # McNemar (2×2) or Cochran Q (k binary measures)
    if (nrow(tbl) == 2 && ncol(tbl) == 2) {
      mc <- mcnemar.test(tbl)
      results$primary <- list(
        test      = "McNemar test",
        rationale = "Paired binary categorical data",
        statistic = mc$statistic,
        p_value   = mc$p.value
      )
    }

  } else if (any(expected < 5)) {
    # Fisher exact (small expected counts)
    fish <- fisher.test(tbl, simulate.p.value = nrow(tbl) > 2)
    results$primary <- list(
      test      = "Fisher's exact test",
      rationale = glue::glue("Expected cell count < 5 in ",
                             "{sum(expected < 5)} cell(s). ",
                             "Chi-square approximation invalid."),
      p_value   = fish$p.value,
      odds_ratio = if (!is.null(fish$estimate)) fish$estimate else NA,
      ci         = if (!is.null(fish$conf.int)) fish$conf.int else NA
    )
    warnings <- c(warnings,
      glue::glue("{sum(expected < 5)} cells with expected count < 5."))

  } else {
    # Chi-square
    chi <- chisq.test(tbl)
    results$primary <- list(
      test      = "Chi-square test of independence",
      rationale = "Independent groups, all expected counts ≥ 5",
      statistic = chi$statistic,
      df        = chi$parameter,
      p_value   = chi$p.value
    )
  }

  # Effect size
  results$effect_size <- list(
    cramers_v = rstatix::cramer_v(tbl),
    phi       = if (all(dim(tbl) == c(2, 2)))
                  sqrt(chisq.test(tbl)$statistic / sum(tbl)) else NA
  )

  # Odds Ratio + Wilson CI if 2×2
  if (all(dim(tbl) == c(2, 2))) {
    or_res <- epitools::oddsratio(tbl)
    results$odds_ratio <- list(
      or     = or_res$measure[2, "estimate"],
      ci_low = or_res$measure[2, "lower"],
      ci_up  = or_res$measure[2, "upper"]
    )

    rr_res <- epitools::riskratio(tbl)
    results$risk_ratio <- list(
      rr     = rr_res$measure[2, "estimate"],
      ci_low = rr_res$measure[2, "lower"],
      ci_up  = rr_res$measure[2, "upper"]
    )
  }

  results$table    <- tbl
  results$expected <- expected
  results$warnings <- warnings
  results
}
```

### 1.6 Epidemiological tests MISSING from standard engines

```r
# ── GEE: Generalized Estimating Equations for clustered data ──────────────
run_gee <- function(df, outcome_var, predictor_vars, cluster_var,
                     family = binomial(link = "logit")) {
  formula_str <- paste(outcome_var, "~",
                       paste(predictor_vars, collapse = " + "))
  gee_fit <- geepack::geeglm(
    formula  = as.formula(formula_str),
    data     = df,
    id       = df[[cluster_var]],
    family   = family,
    corstr   = "exchangeable"  # intra-cluster correlation structure
  )
  list(
    test      = "Generalized Estimating Equations (GEE)",
    rationale = glue::glue("Clustered data by '{cluster_var}'. ",
                           "Standard errors corrected for intra-cluster correlation."),
    summary   = broom::tidy(gee_fit, conf.int = TRUE, exponentiate = TRUE),
    qic       = geepack::QIC(gee_fit)
  )
}

# ── Cochran-Mantel-Haenszel: OR stratified by confounder ─────────────────
run_cmh <- function(df, exposure_var, outcome_var, stratum_var) {
  tbl_3d <- table(df[[exposure_var]], df[[outcome_var]], df[[stratum_var]])
  cmh    <- mantelhaen.test(tbl_3d)
  list(
    test         = "Cochran-Mantel-Haenszel test",
    rationale    = glue::glue("Stratified analysis controlling for '{stratum_var}'. ",
                              "Provides OR adjusted for stratum."),
    common_or    = cmh$estimate,
    ci           = cmh$conf.int,
    p_value      = cmh$p.value,
    homogeneity  = DescTools::BreslowDayTest(tbl_3d)  # test OR homogeneity
  )
}

# ── Negative Binomial: overdispersed malaria case counts ─────────────────
run_negative_binomial <- function(df, count_var, predictor_vars,
                                   offset_var = NULL) {
  formula_str <- paste(count_var, "~",
                       paste(predictor_vars, collapse = " + "))
  if (!is.null(offset_var))
    formula_str <- paste(formula_str, "+ offset(log(", offset_var, "))")

  nb_fit <- MASS::glm.nb(as.formula(formula_str), data = df)

  # Compare with Poisson to confirm overdispersion
  pois_fit <- glm(as.formula(formula_str), family = poisson, data = df)
  lrt      <- lmtest::lrtest(pois_fit, nb_fit)

  list(
    test       = "Negative Binomial Regression",
    rationale  = glue::glue("Count outcome '{count_var}' with overdispersion. ",
                            "LRT vs Poisson: p={round(lrt$'Pr(>Chisq)'[2],4)}"),
    coefs      = broom::tidy(nb_fit, conf.int = TRUE, exponentiate = TRUE),
    theta      = nb_fit$theta,
    dispersion_confirmed = lrt$`Pr(>Chisq)`[2] < 0.05
  )
}

# ── Population Attributable Fraction ─────────────────────────────────────
compute_paf <- function(p_exposure, rr) {
  # Levin's formula: PAF = p_e * (RR - 1) / (1 + p_e * (RR - 1))
  paf <- (p_exposure * (rr - 1)) / (1 + p_exposure * (rr - 1))
  list(
    paf    = round(paf, 4),
    paf_pct = paste0(round(paf * 100, 1), "%"),
    interpretation = glue::glue("{round(paf*100,1)}% of cases attributable ",
                                "to this exposure in the population.")
  )
}
```

---

## 📊 WHO MALARIA INDICATORS — stats_who_indicators.R

```r
#' Compute all standard WHO malaria surveillance indicators
#' @param df Collected tibble from DataProvider
#' @return Tibble with indicators, Wilson 95% CIs, and WHO targets
compute_who_indicators <- function(df) {

  df |>
    dplyr::summarise(
      # ── Core transmission indicators ───────────────────────────────
      tpr_n         = sum(cas_confirmes,  na.rm = TRUE),
      tpr_d         = sum(cas_testes,     na.rm = TRUE),
      deces_n       = sum(deces,          na.rm = TRUE),
      pop           = sum(population_totale, na.rm = TRUE),
      cas_total     = sum(cas_confirmes,  na.rm = TRUE)
    ) |>
    dplyr::mutate(

      # Test Positivity Rate (TPR) with Wilson CI
      tpr     = tpr_n / tpr_d,
      tpr_ci  = purrr::map2(tpr_n, tpr_d, ~{
        binom::binom.wilson(.x, .y)[, c("lower", "upper")]
      }),

      # Annual Parasite Incidence (API) per 1,000 population
      # WHO target: API < 1 = pre-elimination
      api     = (cas_total / pop) * 1000,

      # Annual Blood Examination Rate (ABER) per 100 population
      # WHO recommendation: ABER ≥ 10%
      aber    = (tpr_d / pop) * 100,

      # Case Fatality Rate (CFR) with Wilson CI
      # WHO alert threshold: CFR > 0.5% in children < 5
      cfr     = deces_n / cas_total,
      cfr_ci  = purrr::map2(deces_n, cas_total, ~{
        binom::binom.wilson(.x, .y)[, c("lower", "upper")]
      }),

      # WHO stratification
      who_strata = dplyr::case_when(
        api == 0           ~ "Absence de transmission",
        api < 1            ~ "Pré-élimination (API < 1)",
        api < 10           ~ "Faible transmission (1–10)",
        api < 100          ~ "Transmission modérée (10–100)",
        TRUE               ~ "Haute transmission (> 100)"
      ),

      # TPR alert flag (WHO: TPR > 10% = high burden)
      tpr_alert = tpr > 0.10,
      cfr_alert = cfr > 0.005
    )
}

# NOTE — MUAC / WHZ / HAZ / WAZ in a malaria study context
# ─────────────────────────────────────────────────────────────────────────────
# These variables may appear in malaria datasets as COVARIATES or RISK FACTORS,
# e.g. "Does malnutrition increase the risk of severe malaria or death?"
#
# They are treated by the stats engine as standard continuous variables:
#   - Included in Table 1 (gtsummary) like hemoglobine_g_dl or age
#   - Available as predictors in multivariate models (GEE, logistic regression)
#   - Tested with run_two_group_comparison() for group comparisons
#
# If a binary "malnutrition" indicator is required for stratified analysis
# (e.g. OR of severe malaria in malnourished vs. non-malnourished patients),
# recode at the data import step:
#   malnutrition = as.integer(muac < 125 | whz < -2)
# Then use this binary variable as any other 0/1 covariate.
#
# There is NO dedicated nutrition prevalence module here.
# This is a MALARIA study. GAM/SAM/stunting are NOT outcomes of interest.
```

---

## 📈 LAYER 2a — mod_stats_descriptives.R

### gtsummary Table 1 with full clinical methodology

```r
mod_stats_descriptives_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::page_fillable(
    bslib::layout_columns(
      col_widths = c(3, 9),

      # ── Controls sidebar ──────────────────────────────────────────
      bslib::card(
        bslib::card_header(shiny::icon("sliders"), " Paramètres"),

        shiny::selectInput(ns("group_var"), "Variable de groupe",
          choices = NULL, selected = NULL),
        shiny::checkboxInput(ns("show_missing"),
          "Afficher les données manquantes (N, %)", TRUE),
        shiny::checkboxInput(ns("show_ci"),
          "Intervalles de confiance 95%", TRUE),
        shiny::selectInput(ns("stat_type"),
          "Statistique centrale",
          choices = c(
            "Médiane [IQR] si non-normal" = "auto",
            "Moyenne ± SD"               = "mean_sd",
            "Médiane [IQR]"              = "median_iqr"
          )
        ),
        shiny::selectInput(ns("p_adjust"),
          "Correction tests multiples",
          choices = c(
            "Holm (recommandé)"      = "holm",
            "Benjamini-Hochberg FDR" = "BH",
            "Bonferroni"             = "bonferroni",
            "Aucune"                 = "none"
          )
        ),
        shiny::hr(),
        shiny::downloadButton(ns("dl_table1"), "Exporter Word/RTF",
          class = "btn-outline-primary btn-sm"),
        shiny::downloadButton(ns("dl_table1_csv"), "Exporter CSV",
          class = "btn-outline-secondary btn-sm mt-2")
      ),

      # ── Outputs ──────────────────────────────────────────────────
      bslib::navset_card_tab(
        bslib::nav_panel("Table 1",
          shiny::uiOutput(ns("table1_output"))
        ),
        bslib::nav_panel("Indicateurs OMS",
          DT::DTOutput(ns("who_indicators_table"))
        ),
        bslib::nav_panel("Données manquantes",
          shiny::plotOutput(ns("missing_plot"), height = "500px")
        ),
        bslib::nav_panel("Design détecté",
          shiny::uiOutput(ns("design_summary"))
        )
      )
    )
  )
}


mod_stats_descriptives_server <- function(id, provider_r, filters_r,
                                           rv_global) {
  shiny::moduleServer(id, function(input, output, session) {

    # ── Collect data from DataProvider (DuckDB → R boundary) ──────────
    collected_data <- reactive({
      req(provider_r())
      # Compute SQL aggregations FIRST in DuckDB, then collect minimum
      provider_r()$get_subset(filters_r()) |>
        dplyr::collect()
    }) |> bindCache(filters_r(), rv_global$last_refresh)

    # ── Study design detection ─────────────────────────────────────────
    design_info <- reactive({
      req(collected_data())
      detect_study_design(collected_data())
    })

    # ── Update group_var selector with binary/categorical columns ──────
    observe({
      df <- collected_data()
      req(df)
      cat_cols <- names(df)[vapply(df, function(col) {
        is.factor(col) || is.character(col) ||
        (is.numeric(col) && dplyr::n_distinct(col) <= 10)
      }, logical(1))]
      shiny::updateSelectInput(session, "group_var",
        choices  = c("(aucun — tableau descriptif simple)" = "", cat_cols),
        selected = ""
      )
    })

    # ── Table 1 via gtsummary ──────────────────────────────────────────
    table1_obj <- reactive({
      df      <- collected_data()
      req(df)
      group   <- input$group_var

      stat_fn <- if (input$stat_type == "mean_sd") {
        list(all_continuous() ~ "{mean} ± {sd}")
      } else if (input$stat_type == "median_iqr") {
        list(all_continuous() ~ "{median} [{p25}, {p75}]")
      } else {
        # Auto: test normality per variable, pick appropriate stat
        # gtsummary handles this via add_stat() when auto is selected
        list(all_continuous() ~ "{median} [{p25}, {p75}]")
      }

      tbl <- gtsummary::tbl_summary(
        data    = df,
        by      = if (nzchar(group)) group else NULL,
        missing = if (input$show_missing) "ifany" else "no",
        statistic = stat_fn,
        digits  = list(all_continuous() ~ 2, all_categorical() ~ c(0, 1))
      )

      # Add p-values if group variable selected
      if (nzchar(group)) {
        tbl <- tbl |>
          gtsummary::add_p(
            pvalue_fun = gtsummary::label_style_pvalue(digits = 3),
            test = list(
              all_continuous()  ~ "kruskal.test",
              all_categorical() ~ "chisq.test"
            )
          ) |>
          gtsummary::add_q(method = input$p_adjust) |>
          gtsummary::bold_p(t = 0.05, q = TRUE)
      }

      tbl |>
        gtsummary::add_n() |>
        gtsummary::bold_labels() |>
        gtsummary::italicize_levels() |>
        gtsummary::modify_caption(
          glue::glue("**Table 1. Caractéristiques de l'échantillon** ",
                     "(N = {nrow(df)}) — ",
                     "Malaria AI Decision System | {Sys.Date()}")
        )
    })

    output$table1_output <- shiny::renderUI({
      req(table1_obj())
      gtsummary::as_gt(table1_obj()) |>
        gt::as_raw_html() |>
        shiny::HTML()
    })

    # ── WHO Indicators table ───────────────────────────────────────────
    output$who_indicators_table <- DT::renderDT({
      df <- collected_data()
      req(df)
      who <- compute_who_indicators(df)
      DT::datatable(
        who |> dplyr::select(-tidyselect::ends_with("_ci")),
        options = list(pageLength = 5, scrollX = TRUE),
        class   = "cell-border stripe"
      ) |>
        DT::formatStyle("tpr_alert",
          backgroundColor = DT::styleEqual(TRUE, "#ffe0e0")) |>
        DT::formatStyle("cfr_alert",
          backgroundColor = DT::styleEqual(TRUE, "#ffe0e0")) |>
        DT::formatPercentage(c("tpr", "cfr"), digits = 1) |>
        DT::formatRound(c("api", "aber"), digits = 2)
    })

    # ── Missing data visualization (naniar) ───────────────────────────
    output$missing_plot <- shiny::renderPlot({
      df <- collected_data()
      req(df)
      naniar::gg_miss_var(df, show_pct = TRUE) +
        ggplot2::labs(
          title    = "Données manquantes par variable",
          subtitle = glue::glue("Total : {naniar::n_miss(df)} valeurs ",
                               "manquantes sur ",
                               "{naniar::n_cells(df)} cellules ",
                               "({round(naniar::pct_miss(df),1)}%)"),
          x = "% manquant", y = NULL
        ) +
        ggplot2::theme_minimal(base_size = 13)
    })

    # ── Design summary ─────────────────────────────────────────────────
    output$design_summary <- shiny::renderUI({
      info <- design_info()
      req(info)

      badge_color <- c(
        cross_sectional = "secondary",
        case_control    = "warning",
        longitudinal    = "info",
        clinical_trial  = "success"
      )

      shiny::tagList(
        shiny::h5("Design détecté automatiquement"),
        shiny::tags$span(
          class = glue::glue("badge bg-{badge_color[[info$design]]}"),
          style = "font-size: 1.1em; padding: 8px 16px;",
          toupper(gsub("_", " ", info$design))
        ),
        shiny::hr(),
        shiny::h6("Modules activés"),
        shiny::tags$ul(
          lapply(names(info$modules), function(m) {
            active <- info$modules[[m]]
            shiny::tags$li(
              shiny::icon(if (active) "check-circle" else "circle-xmark",
                class = if (active) "text-success" else "text-secondary"),
              " ", m
            )
          })
        ),
        shiny::hr(),
        shiny::h6("Colonnes clés détectées"),
        shiny::pre(
          paste(names(info$features)[unlist(info$features)],
                collapse = ", "),
          class = "bg-light p-2 rounded"
        )
      )
    })

    # ── Exports ────────────────────────────────────────────────────────
    output$dl_table1 <- shiny::downloadHandler(
      filename = function()
        glue::glue("Table1_Malaria_{Sys.Date()}.docx"),
      content = function(file) {
        table1_obj() |>
          gtsummary::as_flex_table() |>
          flextable::save_as_docx(path = file)
      }
    )

    output$dl_table1_csv <- shiny::downloadHandler(
      filename = function()
        glue::glue("Table1_Malaria_{Sys.Date()}.csv"),
      content = function(file) {
        table1_obj() |>
          gtsummary::as_tibble() |>
          readr::write_csv(file)
      }
    )
  })
}
```

---

## 📈 LAYER 2b — mod_stats_inferentielles.R

Provide a complete Shiny module that:

1. Receives collected_data from DataProvider (already collected tibble)
2. Detects variable types (continuous / binary / categorical / ordinal)
3. Detects number of groups and paired structure
4. Calls the appropriate stats_engine function
5. Displays:
   - Test selected + justification
   - Assumption check results (normality narrative, Levene)
   - Test statistic, p-value, adjusted p-value, 95% CI
   - Effect size with interpretation
   - Post-hoc table (if applicable) with highlighted significant pairs
   - Power analysis for non-significant results (pwr package)
   - CDISC-compliant output for clinical_trial design only

For visualizations, provide:
  - geom_boxplot + geom_jitter with significance brackets (ggpubr)
  - Violin plot with median + IQR overlay
  - Forest plot for OR/RR (meta or forestplot package)
  - Interaction plot for two-way ANOVA
  - Survival curve (survminer::ggsurvplot) if survival data detected

---

## 📦 REQUIRED PACKAGES

```r
# Statistical tests
library(rstatix)      # tidy wrappers for common tests
library(car)          # leveneTest, Anova type III
library(FSA)          # dunnTest post-hoc
library(geepack)      # GEE for clustered data
library(MASS)         # glm.nb (negative binomial)
library(lme4)         # mixed models
library(lmtest)       # lrtest
library(nortest)      # Anderson-Darling
library(moments)      # skewness, kurtosis
library(epitools)     # oddsratio, riskratio
library(DescTools)    # BreslowDayTest
library(binom)        # binom.wilson
library(effectsize)   # eta_squared, cohens_d
library(pwr)          # power analysis

# Descriptive tables
library(gtsummary)    # Table 1 (PRIMARY — not tableone)
library(flextable)    # Word export

# Missing data
library(naniar)       # missing data visualization

# Visualization
library(ggpubr)       # significance brackets on plots
library(survminer)    # Kaplan-Meier ggplot2-based

# Data access
library(R6)           # DataProvider interface
library(dplyr)        # DplyrProvider backend
library(DBI)          # DuckDBProvider backend
```

---

## 🧪 TEST WITH SIMULATED MALARIA DATA

```r
# ── Simulate a realistic malaria dataset ──────────────────────────────────
set.seed(2847)
n <- 800

malaria_sim <- tibble::tibble(
  # Geography
  district_sanitaire = sample(
    c("Douala I", "Douala II", "Yaoundé I", "Bafoussam"), n, replace = TRUE),
  region_nom = dplyr::case_when(
    district_sanitaire %in% c("Douala I", "Douala II") ~ "Littoral",
    district_sanitaire == "Yaoundé I"  ~ "Centre",
    TRUE                               ~ "Ouest"
  ),

  # Demographics
  age       = round(rnorm(n, 15, 12) |> pmax(0) |> pmin(90), 1),
  sexe      = sample(c("M", "F"), n, replace = TRUE),
  grossesse = ifelse(sexe == "F" & age >= 15 & age <= 45,
                     sample(c(0, 1), sum(sexe == "F" & ...), replace = TRUE,
                            prob = c(0.85, 0.15)), 0),

  # Parasite (log10-normal, typical for malaria)
  densite_parasitaire_ul = round(10^rnorm(n, 3.5, 1.2) |> pmax(50)),
  espece_plasmodium = sample(
    c("P.falciparum", "P.malariae", "Mixte"), n,
    replace = TRUE, prob = c(0.85, 0.10, 0.05)),

  # Diagnosis
  test_TDR      = sample(c(0, 1), n, replace = TRUE, prob = c(0.35, 0.65)),
  goutte_epaisse = test_TDR + rbinom(n, 1, 0.05) - rbinom(n, 1, 0.05),

  # Clinical
  hemoglobine_g_dl          = rnorm(n, 9.8, 2.1) |> pmax(3) |> pmin(18),
  temperature_axillaire_c   = rnorm(n, 38.2, 1.0) |> pmax(36) |> pmin(42),
  hospitalisation_paludisme = rbinom(n, 1, 0.12),
  forme_grave               = rbinom(n, 1, 0.08),
  deces                     = rbinom(n, 1, 0.008),

  # Nutritional status as COVARIATE only (binary risk factor for malaria severity)
  # muac collected as a continuous measure → recoded as binary covariate
  muac             = rnorm(n, 140, 20) |> pmax(90) |> pmin(200) |> round(),
  malnutrition     = as.integer(muac < 125),  # 0/1 covariate for multivariate models

  # Prevention
  utilisation_MII = sample(c(0, 1), n, replace = TRUE, prob = c(0.45, 0.55)),

  # Time
  date = sample(seq(as.Date("2022-01-01"), as.Date("2024-12-31"),
                    by = "day"), n, replace = TRUE),

  # Aggregated
  cas_confirmes = rpois(n, 8),
  cas_testes    = cas_confirmes + rpois(n, 5),
  population_totale = sample(50000:500000, n, replace = TRUE)
)

# ── Test: Two-group comparison ─────────────────────────────────────────────
# Compare hemoglobin between MII users and non-users
result_twogroup <- run_two_group_comparison(
  df          = malaria_sim,
  outcome_var = "hemoglobine_g_dl",
  group_var   = "utilisation_MII",
  paired      = FALSE,
  alpha       = 0.05
)

cat("Test sélectionné:", result_twogroup$primary$test, "\n")
cat("Justification:", result_twogroup$primary$rationale, "\n")
cat("p-value:", round(result_twogroup$primary$p_value, 4), "\n")
cat("Effect size:", round(result_twogroup$effect_size$cohens_d, 3), "\n")

# ── Test: WHO indicators ───────────────────────────────────────────────────
who_ind <- compute_who_indicators(malaria_sim)
print(who_ind |> dplyr::select(api, tpr, cfr, aber, who_strata))

# ── Test: Normality assessment (log-normal parasite density) ──────────────
norm_raw <- assess_normality(malaria_sim$densite_parasitaire_ul,
                              "Densité parasitaire brute")
norm_log <- assess_normality(log10(malaria_sim$densite_parasitaire_ul),
                              "Densité parasitaire log10")
cat("Recommandation brut:", norm_raw$recommendation, "\n")
cat("Recommandation log10:", norm_log$recommendation, "\n")
# Expected: brut = non_parametric, log10 = parametric_robust

# ── Test: Categorical analysis (TDR vs hospitalisation) ───────────────────
result_cat <- run_categorical_analysis(
  df  = malaria_sim,
  var1 = "test_TDR",
  var2 = "hospitalisation_paludisme"
)
cat("Test:", result_cat$primary$test, "\n")
cat("OR:", round(result_cat$odds_ratio$or, 2),
    "[", round(result_cat$odds_ratio$ci_low, 2), "-",
         round(result_cat$odds_ratio$ci_up,  2), "]\n")
```

---

## 🎯 OUTPUT — Deliver in this order

1. stats_normality.R — assess_normality() + check_sample_size()
2. stats_assumptions.R — Levene, Mauchly, expected counts
3. stats_effect_sizes.R — all effect size functions
4. stats_who_indicators.R — compute_who_indicators() only
   (API, TPR, CFR, ABER with Wilson CIs and WHO 2023 alert thresholds)
5. stats_engine.R — run_two_group_comparison(), run_multigroup_comparison(),
   run_repeated_measures(), run_categorical_analysis(), run_gee(),
   run_cmh(), run_negative_binomial(), compute_paf()
6. mod_stats_descriptives.R — complete UI + server (gtsummary Table 1,
   WHO indicators, missing data, design detection, export Word/CSV)
7. mod_stats_inferentielles.R — complete UI + server (test selection,
   assumptions display, effect sizes, post-hoc, power analysis,
   all visualizations)

---

## ⚠️ FINAL CONSTRAINTS

- Shapiro-Wilk is NEVER used as a binary decision switch
- All proportions use Wilson 95% CI (never Wald)
- ALL SQL aggregation stays in DuckDB before collect()
- gtsummary is the primary table engine (NOT tableone)
- CDISC conventions apply ONLY to clinical_trial design
- WHO indicator definitions follow WHO 2023 malaria guidelines
- This is a MALARIA study: GAM/SAM/stunting are NOT outcomes of interest
- If muac/whz/haz appear in the dataset, treat them as standard continuous
  covariates — recode as binary (malnutrition = 1/0) at import if needed
- Parasite density must be log10-transformed before parametric tests
- All functions must be documented with roxygen2
- Required packages: listed in section above

---

## 🛡️ 14. DATA INTEGRITY & PRE-PROCESSING

This section must be executed BEFORE any statistical test.
Implement as a dedicated pipeline: `preprocess_for_test(df, vars, ...)`.
Every test function must call it and carry forward the audit trail.

### 14.1 Missing Data Strategy

```r
# /R/stats/stats_missing.R

#' Assess and handle missing data before a statistical test
#'
#' Detects missing pattern (MCAR/MAR/MNAR), applies chosen strategy,
#' and returns cleaned data with a full audit trail.
#'
#' @param df Collected tibble
#' @param vars Character vector of variables involved in the test
#' @param strategy One of "listwise", "median_impute", "mice"
#' @param notify_threshold Warn user if missing > this fraction (default 0.05)
#' @return List: data_clean, n_original, n_missing, n_used, audit, warnings
handle_missing_data <- function(df, vars, strategy = "listwise",
                                 notify_threshold = 0.05) {

  df_sub      <- df[, vars, drop = FALSE]
  n_original  <- nrow(df_sub)
  missing_per_var <- colSums(is.na(df_sub))
  total_missing   <- sum(is.na(df_sub))
  pct_missing     <- total_missing / (n_original * length(vars))

  warnings <- character(0)
  audit    <- list(
    n_original    = n_original,
    missing_by_var = missing_per_var,
    pct_missing   = round(pct_missing * 100, 2),
    strategy_used = strategy
  )

  # ── Alert if missing exceeds threshold ──────────────────────────────────
  if (pct_missing > notify_threshold) {
    warnings <- c(warnings, glue::glue(
      "{round(pct_missing*100,1)}% de données manquantes détectées sur ",
      "les variables sélectionnées. Stratégie appliquée : '{strategy}'."
    ))
  }

  # ── MCAR test (Little's test) — only if naniar available ────────────────
  mcar_result <- NULL
  if (total_missing > 0 && requireNamespace("naniar", quietly = TRUE)) {
    tryCatch({
      mcar_result <- naniar::mcar_test(df_sub)
      if (mcar_result$p.value < 0.05) {
        warnings <- c(warnings,
          glue::glue("Test MCAR (Little) : p = {round(mcar_result$p.value,3)}. ",
                     "Les données NE sont PAS manquantes complètement au hasard. ",
                     "L'imputation ou l'interprétation doit être prudente.")
        )
      }
    }, error = function(e) NULL)
  }
  audit$mcar_test <- mcar_result

  # ── Apply strategy ───────────────────────────────────────────────────────
  data_clean <- switch(strategy,

    "listwise" = {
      cleaned <- df[complete.cases(df_sub), ]
      audit$n_removed <<- n_original - nrow(cleaned)
      cleaned
    },

    "median_impute" = {
      # Simple imputation: median for numeric, mode for categorical
      # Valid only for MCAR — warn user otherwise
      if (!is.null(mcar_result) && mcar_result$p.value < 0.05) {
        warnings <<- c(warnings,
          "Imputation par la médiane appliquée malgré des données non-MCAR. ",
          "Résultats potentiellement biaisés — interpréter avec précaution.")
      }
      df_imputed <- df
      for (v in vars) {
        if (is.numeric(df_imputed[[v]])) {
          med <- median(df_imputed[[v]], na.rm = TRUE)
          df_imputed[[v]][is.na(df_imputed[[v]])] <- med
          if (any(is.na(df[[v]])))
            audit[[paste0("imputed_", v)]] <<- glue::glue(
              "{sum(is.na(df[[v]]))} valeurs remplacées par médiane={round(med,2)}")
        } else {
          mode_val <- names(sort(table(df_imputed[[v]]), decreasing = TRUE))[1]
          df_imputed[[v]][is.na(df_imputed[[v]])] <- mode_val
        }
      }
      df_imputed
    },

    "mice" = {
      if (!requireNamespace("mice", quietly = TRUE))
        stop("Package 'mice' requis pour l'imputation multiple.")
      imp <- mice::mice(df_sub, m = 5, method = "pmm",
                        printFlag = FALSE, seed = 7391)
      # Use first imputed dataset for single-test context
      # For formal analysis, pool results across m=5 (Rubin's rules)
      df_imputed <- mice::complete(imp, action = 1)
      warning("Imputation multiple (mice, m=5): seul le premier jeu imputé ",
              "est utilisé ici. Pour une inférence formelle, utiliser ",
              "mice::pool() sur les 5 imputations.")
      df[, vars] <- df_imputed
      df
    },

    stop(glue::glue("Stratégie '{strategy}' non reconnue. ",
                    "Choisir: 'listwise', 'median_impute', 'mice'"))
  )

  audit$n_used <- nrow(data_clean)
  audit$n_removed <- n_original - audit$n_used

  list(
    data_clean = data_clean,
    n_original = n_original,
    n_used     = audit$n_used,
    n_removed  = audit$n_removed,
    audit      = audit,
    warnings   = warnings
  )
}

#' Format missing data report for UI display
#' Returns an HTML alert block summarizing what was done
format_missing_report <- function(missing_result) {
  a <- missing_result$audit
  color <- if (a$pct_missing > 20) "danger" else
           if (a$pct_missing > 5)  "warning" else "success"

  shiny::div(
    class = glue::glue("alert alert-{color} mb-2"),
    shiny::strong(
      shiny::icon("database"), " Données utilisées pour ce test : ",
      scales::comma(missing_result$n_used), " / ",
      scales::comma(missing_result$n_original), " observations"
    ),
    shiny::br(),
    shiny::span(
      glue::glue("{a$pct_missing}% manquant | ",
                 "Stratégie : {a$strategy_used} | ",
                 "{missing_result$n_removed} observations exclues")
    ),
    if (length(missing_result$warnings) > 0) {
      shiny::tagList(
        shiny::hr(style = "margin: 5px 0;"),
        lapply(missing_result$warnings, function(w)
          shiny::div(shiny::icon("triangle-exclamation"), " ", w)
        )
      )
    }
  )
}
```

### 14.2 Outlier Detection & Sensitivity Analysis

```r
# /R/stats/stats_outliers.R

#' Detect outliers using multiple methods and run sensitivity analysis
#'
#' NEVER silently removes outliers. Always:
#' 1. Reports which observations are flagged and why
#' 2. Runs the statistical test WITH and WITHOUT outliers
#' 3. Flags discordant conclusions for the user
#'
#' @param x Numeric vector
#' @param method One of "iqr", "zscore", "grubbs", "all"
#' @param iqr_fence Tukey fence multiplier (default 1.5 = mild, 3.0 = extreme)
#' @return List: outlier_indices, n_outliers, methods_used, labels
detect_outliers <- function(x, method = "iqr", iqr_fence = 1.5) {

  x_clean <- x[!is.na(x)]
  n       <- length(x_clean)
  flags   <- list()

  if (method %in% c("iqr", "all")) {
    q1  <- quantile(x_clean, 0.25)
    q3  <- quantile(x_clean, 0.75)
    iqr <- q3 - q1
    flags$iqr <- x_clean < (q1 - iqr_fence * iqr) |
                 x_clean > (q3 + iqr_fence * iqr)
  }

  if (method %in% c("zscore", "all")) {
    z_scores   <- abs(scale(x_clean)[, 1])
    flags$zscore <- z_scores > 3.0
  }

  if (method %in% c("grubbs", "all") && n >= 6) {
    tryCatch({
      grubbs_res   <- outliers::grubbs.test(x_clean)
      # Grubbs flags only the single most extreme value
      extreme_idx  <- which.max(abs(x_clean - mean(x_clean)))
      flags$grubbs <- rep(FALSE, n)
      if (grubbs_res$p.value < 0.05)
        flags$grubbs[extreme_idx] <- TRUE
    }, error = function(e) NULL)
  }

  # Consensus: flagged by at least 2 methods (or 1 if only 1 method used)
  flag_matrix  <- do.call(cbind, flags)
  n_methods    <- ncol(flag_matrix)
  vote_count   <- rowSums(flag_matrix)
  consensus    <- vote_count >= min(2, n_methods)

  list(
    outlier_indices = which(consensus),
    outlier_values  = x_clean[consensus],
    n_outliers      = sum(consensus),
    pct_outliers    = round(mean(consensus) * 100, 1),
    methods_used    = names(flags),
    flags_by_method = flags,
    vote_count      = vote_count
  )
}

#' Run sensitivity analysis: test with and without outliers
#'
#' @param df Collected tibble
#' @param outcome_var Continuous outcome
#' @param group_var Grouping variable
#' @param test_fn Function to call (e.g. run_two_group_comparison)
#' @return List with full results, outlier-removed results, and concordance flag
run_sensitivity_analysis <- function(df, outcome_var, group_var,
                                      test_fn = run_two_group_comparison,
                                      alpha = 0.05) {

  x       <- df[[outcome_var]]
  outliers <- detect_outliers(x)

  # Full dataset result
  result_full <- test_fn(df, outcome_var, group_var, alpha = alpha)

  if (outliers$n_outliers == 0) {
    return(list(
      result_full     = result_full,
      result_trimmed  = NULL,
      outliers        = outliers,
      sensitivity_needed = FALSE,
      note = "Aucun outlier détecté. Analyse de sensibilité non nécessaire."
    ))
  }

  # Remove outliers and re-run
  df_trimmed   <- df[!x %in% outliers$outlier_values, ]
  result_trimmed <- tryCatch(
    test_fn(df_trimmed, outcome_var, group_var, alpha = alpha),
    error = function(e) NULL
  )

  # Check concordance of conclusions
  p_full    <- result_full$primary$p_value
  p_trimmed <- if (!is.null(result_trimmed))
    result_trimmed$primary$p_value else NA

  concordant <- !is.na(p_trimmed) &&
    (p_full < alpha) == (p_trimmed < alpha)

  list(
    result_full     = result_full,
    result_trimmed  = result_trimmed,
    outliers        = outliers,
    sensitivity_needed = TRUE,
    concordant      = concordant,
    interpretation  = if (concordant)
      glue::glue("Résultats concordants avec/sans outliers ",
                 "(p_full={round(p_full,3)}, p_trimmed={round(p_trimmed,3)}). ",
                 "Conclusion robuste.")
    else
      glue::glue("⚠️ RÉSULTATS DISCORDANTS : p_full={round(p_full,3)} ",
                 "vs p_trimmed={round(p_trimmed,3)}. ",
                 "La conclusion change avec/sans les {outliers$n_outliers} outliers. ",
                 "Présenter les deux analyses et discuter l'impact."),
    robust_alternative = list(
      trimmed_mean_g1 = mean(df[[outcome_var]][df[[group_var]] ==
                          unique(df[[group_var]])[1]], trim = 0.1, na.rm = TRUE),
      trimmed_mean_g2 = mean(df[[outcome_var]][df[[group_var]] ==
                          unique(df[[group_var]])[2]], trim = 0.1, na.rm = TRUE),
      note = "Trimmed means (10%) provided as robust alternative."
    )
  )
}
```

### 14.3 Zero-Variance & Near-Zero-Variance Guard

```r
# /R/stats/stats_guard.R

#' Pre-flight checks before running any statistical test
#'
#' Must be called at the TOP of every stats_engine function.
#' Returns early with a structured error if data is invalid.
#'
#' @param df Collected tibble
#' @param vars Variables to check
#' @return List: valid (logical), errors (character), warnings (character)
preflight_checks <- function(df, vars) {

  errors   <- character(0)
  warnings <- character(0)

  for (v in vars) {
    col <- df[[v]]

    # ── Zero-variance check ──────────────────────────────────────────────
    if (is.numeric(col)) {
      var_val <- var(col, na.rm = TRUE)
      n_unique <- dplyr::n_distinct(col, na.rm = TRUE)

      if (is.na(var_val) || var_val == 0 || n_unique == 1) {
        errors <- c(errors,
          glue::glue("Variable '{v}' : variance nulle ",
                     "(valeur unique = {unique(na.omit(col))[1]}). ",
                     "Aucun test statistique ne peut être appliqué."))
      } else if (var_val < 1e-10) {
        warnings <- c(warnings,
          glue::glue("Variable '{v}' : variance quasi-nulle ({signif(var_val,3)}). ",
                     "Résultats numériquement instables."))
      }

    } else if (is.factor(col) || is.character(col)) {
      n_levels <- dplyr::n_distinct(col, na.rm = TRUE)

      if (n_levels == 1) {
        errors <- c(errors,
          glue::glue("Variable '{v}' : une seule modalité ",
                     "('{unique(na.omit(col))[1]}'). ",
                     "Impossible de comparer des groupes."))
      } else if (n_levels > 50) {
        warnings <- c(warnings,
          glue::glue("Variable '{v}' : {n_levels} modalités distinctes. ",
                     "Vérifier que c'est bien une variable catégorielle."))
      }
    }

    # ── Minimum n check ──────────────────────────────────────────────────
    n_valid <- sum(!is.na(col))
    if (n_valid < 4) {
      errors <- c(errors,
        glue::glue("Variable '{v}' : seulement {n_valid} observations valides. ",
                   "n minimal requis = 4."))
    }
  }

  list(
    valid    = length(errors) == 0,
    errors   = errors,
    warnings = warnings
  )
}

#' Shiny-aware wrapper: stop module gracefully if preflight fails
#' Use inside renderUI / observeEvent blocks
shiny_preflight <- function(df, vars, session = NULL) {
  check <- preflight_checks(df, vars)
  if (!check$valid) {
    # Return a UI error block instead of crashing
    shiny::validate(
      shiny::need(FALSE,
        paste(c("Impossible d'exécuter le test :", check$errors),
              collapse = "\n"))
    )
  }
  if (length(check$warnings) > 0 && !is.null(session)) {
    lapply(check$warnings, function(w)
      shinyWidgets::sendSweetAlert(session,
        title = "Avertissement",
        text  = w,
        type  = "warning")
    )
  }
  invisible(check)
}
```

---

## 🩺 15. ÉPIDÉMIOLOGIE SPÉCIFIQUE

### 15.1 Mesures épidémiologiques complètes

```r
# /R/stats/stats_epi_measures.R

#' Compute full set of epidemiological measures for a 2×2 table
#'
#' Automatically selects appropriate measure based on study design:
#'   - case_control  → Odds Ratio (OR)
#'   - cohort        → Risk Ratio (RR) + Risk Difference (RD) + NNT
#'   - cross_sectional → Prevalence Ratio (PR)
#'
#' @param df Collected tibble
#' @param exposure_var Binary exposure (0/1)
#' @param outcome_var  Binary outcome (0/1)
#' @param design Study design: "case_control", "cohort", "cross_sectional"
#' @param conf_level Confidence level (default 0.95)
#' @return Named list with all relevant measures, Wilson CIs, and interpretation
compute_epi_measures <- function(df, exposure_var, outcome_var,
                                  design = "case_control",
                                  conf_level = 0.95) {

  # Build 2×2 table: rows = exposure, cols = outcome
  tbl <- table(
    exposure = factor(df[[exposure_var]], levels = c(1, 0)),
    outcome  = factor(df[[outcome_var]],  levels = c(1, 0))
  )

  a <- tbl[1, 1]  # exposed, outcome+
  b <- tbl[1, 2]  # exposed, outcome-
  c <- tbl[2, 1]  # unexposed, outcome+
  d <- tbl[2, 2]  # unexposed, outcome-

  n1 <- a + b     # total exposed
  n0 <- c + d     # total unexposed
  N  <- a + b + c + d

  results <- list(design = design, table_2x2 = tbl,
                  n_total = N, n_exposed = n1, n_unexposed = n0)

  # ── Odds Ratio (valid for ALL designs, mandatory for case-control) ───────
  or_val <- (a * d) / (b * c)
  or_se  <- sqrt(1/a + 1/b + 1/c + 1/d)
  z_crit <- qnorm(1 - (1 - conf_level) / 2)

  results$odds_ratio <- list(
    estimate = round(or_val, 3),
    ci_low   = round(exp(log(or_val) - z_crit * or_se), 3),
    ci_high  = round(exp(log(or_val) + z_crit * or_se), 3),
    p_value  = epitools::oddsratio(tbl)$p.value[2, "fisher.exact"],
    interpretation = dplyr::case_when(
      or_val > 1 ~ glue::glue("OR={round(or_val,2)}: les sujets exposés ont ",
                               "{round(or_val,2)}x plus de chances d'avoir l'issue."),
      or_val < 1 ~ glue::glue("OR={round(or_val,2)}: l'exposition est protectrice."),
      TRUE       ~ "OR=1: pas d'association."
    )
  )

  # ── Risk Ratio + Risk Difference + NNT (cohort and cross-sectional only) ─
  if (design %in% c("cohort", "cross_sectional")) {
    r1  <- a / n1    # risk in exposed
    r0  <- c / n0    # risk in unexposed
    rr  <- r1 / r0
    rd  <- r1 - r0

    # Wilson CI for each proportion, then delta method for RR
    ci_r1 <- binom::binom.wilson(a, n1, conf.level = conf_level)
    ci_r0 <- binom::binom.wilson(c, n0, conf.level = conf_level)

    rr_se <- sqrt((1 - r1) / (n1 * r1) + (1 - r0) / (n0 * r0))

    results$risk_ratio <- list(
      estimate = round(rr, 3),
      ci_low   = round(exp(log(rr) - z_crit * rr_se), 3),
      ci_high  = round(exp(log(rr) + z_crit * rr_se), 3),
      r_exposed   = round(r1, 4),
      r_unexposed = round(r0, 4),
      interpretation = glue::glue("RR={round(rr,2)}: risque ",
                                   "{round(rr,2)}x {'plus' if rr>1 else 'moins'} ",
                                   "élevé chez les exposés.")
    )

    results$risk_difference <- list(
      estimate = round(rd, 4),
      ci_low   = round(rd - z_crit * sqrt(r1*(1-r1)/n1 + r0*(1-r0)/n0), 4),
      ci_high  = round(rd + z_crit * sqrt(r1*(1-r1)/n1 + r0*(1-r0)/n0), 4),
      nnt      = if (abs(rd) > 0) round(1 / abs(rd), 1) else Inf,
      nnt_label = if (rd > 0) "NNH (Number Needed to Harm)"
                  else "NNT (Number Needed to Treat)"
    )
  }

  # ── Prevalence with Wilson CI (cross-sectional) ──────────────────────────
  if (design == "cross_sectional") {
    prev_n <- a + c
    prev_wilson <- binom::binom.wilson(prev_n, N, conf.level = conf_level)

    results$prevalence <- list(
      estimate  = round(prev_n / N, 4),
      pct       = round(prev_n / N * 100, 2),
      ci_low    = round(prev_wilson$lower, 4),
      ci_high   = round(prev_wilson$upper, 4),
      n_cases   = prev_n,
      n_total   = N,
      method    = "Wilson score interval"
    )
  }

  # ── Attributable Risk (AR) & Population Attributable Fraction (PAF) ──────
  if (design %in% c("cohort", "cross_sectional")) {
    p_exp <- n1 / N  # prevalence of exposure in population
    results$attributable_risk <- list(
      ar_exposed = round(rd, 4),
      paf        = round((p_exp * (rr - 1)) / (1 + p_exp * (rr - 1)), 4),
      paf_pct    = round((p_exp * (rr - 1)) / (1 + p_exp * (rr - 1)) * 100, 1),
      interpretation = glue::glue(
        "{round((p_exp*(rr-1))/(1+p_exp*(rr-1))*100,1)}% des cas dans la population ",
        "sont attribuables à cette exposition.")
    )
  }

  results
}
```

### 15.2 Tests diagnostiques — Sensibilité, Spécificité, ROC

```r
#' Compute diagnostic test performance metrics
#'
#' Use when a binary test variable is compared against a gold standard.
#' Automatically detects if a continuous variable is provided and
#' computes the full ROC curve with optimal cutoff (Youden index).
#'
#' @param df Collected tibble
#' @param test_var Binary (0/1) or continuous test variable
#' @param gold_std Binary (0/1) gold standard variable
#' @param positive_label Value of gold_std indicating disease present
#' @return Full diagnostic performance list
compute_diagnostic_performance <- function(df, test_var, gold_std,
                                            positive_label = 1,
                                            conf_level = 0.95) {

  test <- df[[test_var]]
  ref  <- as.integer(df[[gold_std]] == positive_label)

  results <- list()

  # ── If test is continuous: ROC analysis first ────────────────────────────
  if (is.numeric(test) && dplyr::n_distinct(test) > 2) {
    roc_obj <- pROC::roc(
      response  = ref,
      predictor = test,
      ci        = TRUE,
      ci.method = "delong",
      levels    = c(0, 1),
      direction = "<"
    )

    # Optimal cutoff: Youden index (maximizes Se + Sp - 1)
    youden_idx <- which.max(roc_obj$sensitivities +
                            roc_obj$specificities - 1)
    optimal_cutoff <- roc_obj$thresholds[youden_idx]

    results$roc <- list(
      auc          = round(pROC::auc(roc_obj), 3),
      auc_ci_low   = round(roc_obj$ci[1], 3),
      auc_ci_high  = round(roc_obj$ci[3], 3),
      auc_method   = "DeLong",
      optimal_cutoff = round(optimal_cutoff, 3),
      se_at_cutoff = round(roc_obj$sensitivities[youden_idx], 3),
      sp_at_cutoff = round(roc_obj$specificities[youden_idx], 3),
      youden_j     = round(roc_obj$sensitivities[youden_idx] +
                           roc_obj$specificities[youden_idx] - 1, 3),
      roc_object   = roc_obj,  # kept for ggplot via ggroc()
      interpretation = dplyr::case_when(
        pROC::auc(roc_obj) >= 0.90 ~ "Excellente discrimination (AUC ≥ 0.90)",
        pROC::auc(roc_obj) >= 0.80 ~ "Bonne discrimination (AUC 0.80–0.90)",
        pROC::auc(roc_obj) >= 0.70 ~ "Discrimination acceptable (AUC 0.70–0.80)",
        pROC::auc(roc_obj) >= 0.60 ~ "Faible discrimination (AUC 0.60–0.70)",
        TRUE                       ~ "Non discriminant (AUC < 0.60)"
      )
    )

    # Binarise test at optimal cutoff for Se/Sp/VPP/VPN
    test <- as.integer(test >= optimal_cutoff)
  }

  # ── 2×2 confusion matrix ─────────────────────────────────────────────────
  tbl <- table(test = factor(test, levels = c(1, 0)),
               ref  = factor(ref,  levels = c(1, 0)))

  tp <- tbl[1, 1]; fp <- tbl[1, 2]
  fn <- tbl[2, 1]; tn <- tbl[2, 2]
  n  <- tp + fp + fn + tn

  # Wilson CI for all proportions
  ci_se  <- binom::binom.wilson(tp, tp + fn, conf.level = conf_level)
  ci_sp  <- binom::binom.wilson(tn, tn + fp, conf.level = conf_level)
  ci_vpp <- binom::binom.wilson(tp, tp + fp, conf.level = conf_level)
  ci_vpn <- binom::binom.wilson(tn, tn + fn, conf.level = conf_level)

  results$performance <- list(
    sensitivity = list(
      estimate = round(tp / (tp + fn), 3),
      ci_low   = round(ci_se$lower, 3),
      ci_high  = round(ci_se$upper, 3),
      label    = "Probabilité que le test soit + si malade"
    ),
    specificity = list(
      estimate = round(tn / (tn + fp), 3),
      ci_low   = round(ci_sp$lower, 3),
      ci_high  = round(ci_sp$upper, 3),
      label    = "Probabilité que le test soit - si non malade"
    ),
    ppv = list(
      estimate = round(tp / (tp + fp), 3),
      ci_low   = round(ci_vpp$lower, 3),
      ci_high  = round(ci_vpp$upper, 3),
      label    = "Valeur Prédictive Positive (VPP)"
    ),
    npv = list(
      estimate = round(tn / (tn + fn), 3),
      ci_low   = round(ci_vpn$lower, 3),
      ci_high  = round(ci_vpn$upper, 3),
      label    = "Valeur Prédictive Négative (VPN)"
    ),
    lr_pos = round((tp / (tp + fn)) / (fp / (fp + tn)), 2),
    lr_neg = round((fn / (tp + fn)) / (tn / (fp + tn)), 2),
    accuracy  = round((tp + tn) / n, 3),
    confusion_matrix = tbl
  )

  results$n_total <- n
  results
}

# ── Diagnostic test use case in malaria context ───────────────────────────
# Example: TDR vs goutte_épaisse (gold standard)
# compute_diagnostic_performance(
#   df        = malaria_sim,
#   test_var  = "test_TDR",
#   gold_std  = "goutte_epaisse",
#   positive_label = 1
# )
#
# Example: parasite density (continuous) vs clinical diagnosis
# compute_diagnostic_performance(
#   df        = malaria_sim,
#   test_var  = "densite_parasitaire_ul",  # continuous → ROC computed
#   gold_std  = "cas_confirmes",
#   positive_label = 1
# )
```

### 15.3 Taux standardisés (méthode directe)

```r
#' Compute age-standardized or sex-standardized rates
#'
#' Uses the direct standardization method with a reference population.
#' Useful for comparing malaria incidence across districts with
#' different age/sex distributions.
#'
#' @param df Collected tibble with strata-level data
#' @param cases_var Variable name for case counts per stratum
#' @param pop_var Variable name for population per stratum
#' @param strata_var Stratification variable (e.g. "age_groupe", "sexe")
#' @param ref_pop Named numeric vector: reference population per stratum
#'   Default: WHO World Standard Population 2000–2025 (age groups)
#' @return Tibble with crude rate, standardized rate, and 95% CI
compute_standardized_rate <- function(df, cases_var, pop_var,
                                       strata_var,
                                       ref_pop = NULL,
                                       rate_multiplier = 1000) {

  # Default: WHO World Standard Population 2000 (abridged age groups)
  who_standard_pop <- c(
    "0-4"   = 8860,  "5-9"   = 8690,  "10-14" = 8600,
    "15-19" = 8470,  "20-24" = 8220,  "25-29" = 7930,
    "30-34" = 7610,  "35-39" = 7150,  "40-44" = 6590,
    "45-49" = 6040,  "50-54" = 5370,  "55-59" = 4550,
    "60-64" = 3720,  "65-69" = 2960,  "70-74" = 2210,
    "75-79" = 1520,  "80+"   = 870
  )

  ref <- if (is.null(ref_pop)) who_standard_pop else ref_pop

  df_strata <- df |>
    dplyr::summarise(
      cases = sum(.data[[cases_var]], na.rm = TRUE),
      pop   = sum(.data[[pop_var]],   na.rm = TRUE),
      .by   = dplyr::all_of(strata_var)
    ) |>
    dplyr::mutate(
      stratum_rate = cases / pop * rate_multiplier,
      ref_weight   = ref[as.character(.data[[strata_var]])] /
                     sum(ref, na.rm = TRUE)
    ) |>
    dplyr::filter(!is.na(ref_weight))

  # Direct standardization
  asr       <- sum(df_strata$stratum_rate * df_strata$ref_weight,
                   na.rm = TRUE)

  # Variance (Dobson method for Poisson counts)
  asr_var   <- sum((df_strata$ref_weight^2 * df_strata$cases) /
                   (df_strata$pop^2) * rate_multiplier^2,
                   na.rm = TRUE)
  asr_ci_lo <- asr - 1.96 * sqrt(asr_var)
  asr_ci_hi <- asr + 1.96 * sqrt(asr_var)

  crude_rate <- sum(df_strata$cases) /
                sum(df_strata$pop) * rate_multiplier

  list(
    crude_rate           = round(crude_rate, 2),
    standardized_rate    = round(asr, 2),
    ci_low               = round(max(0, asr_ci_lo), 2),
    ci_high              = round(asr_ci_hi, 2),
    rate_multiplier      = rate_multiplier,
    reference_population = if (is.null(ref_pop)) "WHO World Standard 2000"
                           else "Custom",
    strata_detail        = df_strata,
    interpretation = glue::glue(
      "Taux brut : {round(crude_rate,2)} / {scales::comma(rate_multiplier)}. ",
      "Taux standardisé ({if(is.null(ref_pop)) 'pop. OMS' else 'pop. personnalisée'}) : ",
      "{round(asr,2)} [{round(max(0,asr_ci_lo),2)}–{round(asr_ci_hi,2)}] ",
      "/ {scales::comma(rate_multiplier)}."
    )
  )
}
```

---

## ⚡ 16. OPTIMISATION SHINY & RÉACTIVITÉ

### 16.1 Async Processing for Heavy Computations

```r
# /R/modules/mod_stats_inferentielles.R — async section

# Heavy computations (post-hoc on large datasets, ROC, GEE) must NEVER
# block the Shiny event loop. Use future + promises pattern consistently.

# Setup (already in run_app.R — do not duplicate):
# future::plan(multisession, workers = 2)

#' Run a stats_engine function asynchronously
#' @param session Shiny session object
#' @param computation_fn Function to run in background (no Shiny calls inside)
#' @param args List of arguments for computation_fn
#' @param on_success Callback function receiving the result
#' @param on_error Callback function receiving the error message
run_async_test <- function(session, computation_fn, args,
                            on_success, on_error) {

  # Show loading state
  waiter::waiter_show(
    html = shiny::tagList(
      waiter::spin_flower(),
      shiny::h4("Calcul statistique en cours…",
                style = "color: white; margin-top: 20px;")
    ),
    color = "rgba(44, 62, 80, 0.85)"
  )

  future::future({
    # All stats_engine functions are pure R — safe to run in subprocess
    do.call(computation_fn, args)
  }) %...>% (function(result) {
    waiter::waiter_hide()
    on_success(result)
  }) %...!% (function(err) {
    waiter::waiter_hide()
    on_error(conditionMessage(err))
  })

  NULL  # Return NULL immediately — result arrives via promise callback
}

# ── Usage pattern in observeEvent ────────────────────────────────────────
# observeEvent(input$btn_run_test, {
#
#   df      <- collected_data()
#   filters <- filters_reactive()
#
#   run_async_test(
#     session        = session,
#     computation_fn = run_multigroup_comparison,
#     args = list(
#       df          = df,
#       outcome_var = input$outcome_var,
#       group_var   = input$group_var,
#       alpha       = 0.05
#     ),
#     on_success = function(result) {
#       test_result(result)  # write to reactiveVal
#     },
#     on_error = function(msg) {
#       shinyWidgets::sendSweetAlert(session,
#         title = "Erreur de calcul", text = msg, type = "error")
#     }
#   )
# })
```

### 16.2 Namespace Safety — Rules & Patterns

```r
# RULE: Every inputId and outputId in a module MUST go through ns()
# No exceptions. This prevents ID collisions between module instances.

# ── Correct pattern ───────────────────────────────────────────────────────

mod_stats_inferentielles_ui <- function(id) {
  ns <- shiny::NS(id)

  # ✓ All IDs wrapped in ns()
  shiny::tagList(
    shiny::selectInput(ns("outcome_var"),   "Variable outcome", choices = NULL),
    shiny::selectInput(ns("group_var"),     "Variable de groupe", choices = NULL),
    shiny::selectInput(ns("test_strategy"), "Stratégie", choices = NULL),
    shiny::actionButton(ns("btn_run"),      "Lancer l'analyse"),
    shiny::uiOutput(ns("result_ui")),
    shiny::plotOutput(ns("result_plot"))
  )
}

mod_stats_inferentielles_server <- function(id, provider_r,
                                             filters_r, rv_global) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ✓ Dynamic UI uses ns() for nested IDs
    output$result_ui <- shiny::renderUI({
      shiny::tagList(
        # ✓ Nested outputId also wrapped in ns()
        DT::DTOutput(ns("posthoc_table")),
        shiny::verbatimTextOutput(ns("test_summary"))
      )
    })

    # ✓ Dynamic plot IDs in loops: use ns() + unique suffix
    output$result_plot <- shiny::renderPlot({
      req(test_result())
      plot_test_result(test_result())  # pure function, no Shiny inside
    })

    # ✓ Render outputs declared in dynamic UI
    output[["posthoc_table"]] <- DT::renderDT({
      req(test_result(), !is.null(test_result()$posthoc))
      DT::datatable(test_result()$posthoc$dunn_fdr,
                    options = list(pageLength = 10, scrollX = TRUE))
    })
  })
}
```

### 16.3 Dynamic UI Validation — shiny::validate() patterns

```r
# All user-facing errors must use shiny::validate(need(...))
# NEVER let R errors surface raw to the user.
# Each validate() message must:
#   1. Explain what is missing or wrong (in French)
#   2. Tell the user what to do to fix it
#   3. Include minimum requirements when applicable

# ── Validation catalogue for inferential stats module ────────────────────

validate_test_inputs <- function(df, outcome_var, group_var, test_type) {

  # ── Variable selection ──────────────────────────────────────────────
  shiny::validate(
    shiny::need(
      !is.null(outcome_var) && nzchar(outcome_var),
      "Sélectionnez une variable outcome pour lancer l'analyse."
    ),
    shiny::need(
      !is.null(group_var) && nzchar(group_var),
      "Sélectionnez une variable de groupe."
    ),
    shiny::need(
      outcome_var != group_var,
      "La variable outcome et la variable de groupe doivent être différentes."
    )
  )

  # ── Data availability ───────────────────────────────────────────────
  shiny::validate(
    shiny::need(
      !is.null(df) && nrow(df) > 0,
      "Aucune donnée disponible avec les filtres actuels. Élargissez la période."
    )
  )

  # ── Variable in dataset ─────────────────────────────────────────────
  shiny::validate(
    shiny::need(
      outcome_var %in% names(df),
      glue::glue("Variable '{outcome_var}' introuvable dans le jeu de données.")
    ),
    shiny::need(
      group_var %in% names(df),
      glue::glue("Variable '{group_var}' introuvable dans le jeu de données.")
    )
  )

  groups    <- unique(na.omit(df[[group_var]]))
  n_groups  <- length(groups)
  n_per_grp <- tapply(df[[outcome_var]], df[[group_var]],
                      function(x) sum(!is.na(x)))

  # ── Test-specific requirements ──────────────────────────────────────
  if (test_type == "friedman") {
    time_points <- n_groups
    shiny::validate(
      shiny::need(
        time_points >= 3,
        glue::glue("Le test de Friedman nécessite au moins 3 points de temps. ",
                   "Détecté : {time_points}. ",
                   "Pour 2 groupes appariés, utilisez le test de Wilcoxon signé.")
      )
    )
  }

  if (test_type %in% c("t_test", "mann_whitney")) {
    shiny::validate(
      shiny::need(
        n_groups == 2,
        glue::glue("Ce test requiert exactement 2 groupes. ",
                   "Détecté : {n_groups} groupes ({paste(groups, collapse=', ')}). ",
                   "Utilisez ANOVA ou Kruskal-Wallis pour ≥ 3 groupes.")
      )
    )
  }

  if (test_type %in% c("anova", "kruskal")) {
    shiny::validate(
      shiny::need(
        n_groups >= 3,
        glue::glue("ANOVA/Kruskal-Wallis nécessite ≥ 3 groupes. ",
                   "Détecté : {n_groups} groupe(s). ",
                   "Utilisez un test à 2 groupes.")
      )
    )
  }

  shiny::validate(
    shiny::need(
      all(n_per_grp >= 4),
      glue::glue("Certains groupes ont moins de 4 observations : ",
                 paste(names(n_per_grp[n_per_grp < 4]),
                       n_per_grp[n_per_grp < 4],
                       sep = " (n=", collapse = "), "),
                 "). Résultats non fiables.")
    )
  )

  # ── Zero-variance guard (calls preflight_checks) ────────────────────
  check <- preflight_checks(df, c(outcome_var, group_var))
  shiny::validate(
    shiny::need(
      check$valid,
      paste(check$errors, collapse = "\n")
    )
  )

  invisible(TRUE)  # All checks passed
}

# ── Integration in renderUI ───────────────────────────────────────────────
# output$result_ui <- shiny::renderUI({
#   df          <- collected_data()
#   outcome_var <- input$outcome_var
#   group_var   <- input$group_var
#
#   # This call either renders the UI or shows an elegant error message
#   validate_test_inputs(df, outcome_var, group_var, test_type = "anova")
#
#   # If we reach here, all checks passed
#   result <- test_result()
#   req(result)
#   render_test_result_ui(result, ns = ns)
# })
```

---

## 📦 UPDATED REQUIRED PACKAGES

```r
# Statistical tests
library(rstatix)      # tidy test wrappers
library(car)          # leveneTest, type III ANOVA
library(FSA)          # dunnTest post-hoc
library(geepack)      # GEE for clustered data
library(MASS)         # glm.nb (negative binomial)
library(lme4)         # mixed models
library(lmtest)       # lrtest
library(nortest)      # Anderson-Darling normality test
library(moments)      # skewness, kurtosis
library(outliers)     # grubbs.test
library(mice)         # multiple imputation (optional, strategy = "mice")
library(epitools)     # oddsratio, riskratio
library(DescTools)    # BreslowDayTest (CMH homogeneity)
library(binom)        # binom.wilson (all proportions)
library(effectsize)   # eta_squared, cohens_d
library(pwr)          # power analysis
library(pROC)         # ROC curves, AUC, DeLong CI

# Descriptive tables
library(gtsummary)    # Table 1 — PRIMARY engine
library(flextable)    # Word/RTF export

# Missing data
library(naniar)       # mcar_test, gg_miss_var

# Async + UI
library(future)       # multisession workers
library(promises)     # %...>% pipe for async
library(waiter)       # loading screens for async

# Visualization
library(ggpubr)       # significance brackets on boxplots
library(survminer)    # Kaplan-Meier (clinical trial module)

# Data access (already installed)
library(R6)
library(dplyr)
library(DBI)
```

---

## 🎯 UPDATED OUTPUT — Deliver in this order

1.  stats_normality.R     — assess_normality(), check_sample_size()
2.  stats_guard.R         — preflight_checks(), shiny_preflight()
3.  stats_missing.R       — handle_missing_data(), format_missing_report()
4.  stats_outliers.R      — detect_outliers(), run_sensitivity_analysis()
5.  stats_assumptions.R   — Levene, Mauchly, expected counts
6.  stats_effect_sizes.R  — Cohen d, eta², Cramér V
7.  stats_epi_measures.R  — compute_epi_measures(), compute_diagnostic_performance(),
                            compute_standardized_rate()
8.  stats_who_indicators.R — compute_who_indicators() (API, TPR, CFR, ABER)
9.  stats_engine.R        — all test orchestration functions (calls sections 1–8)
10. mod_stats_descriptives.R   — UI + server (Table 1, WHO indicators,
                                  missing data viz, design detection)
11. mod_stats_inferentielles.R — UI + server (async tests, validate(),
                                  outlier sensitivity, full viz suite)

---

## ⚠️ FINAL CONSTRAINTS (UPDATED)

- Shapiro-Wilk is NEVER used as a binary decision switch
- All proportions use Wilson 95% CI (never Wald)
- ALL SQL aggregation stays in DuckDB before collect()
- gtsummary is the primary table engine (NOT tableone)
- CDISC conventions apply ONLY to clinical_trial design
- WHO indicator definitions follow WHO 2023 malaria guidelines
- This is a MALARIA study: GAM/SAM/stunting are NOT outcomes of interest
- muac/whz/haz: standard continuous covariates only, binary recodage at import
- Parasite density MUST be log10-transformed before any parametric test
- preflight_checks() MUST be called before every statistical test
- Outliers are NEVER silently removed — always report sensitivity analysis
- handle_missing_data() MUST report N_original, N_used, N_removed to the user
- Heavy computations (post-hoc, ROC, GEE) MUST use future + promises
- ALL inputId/outputId MUST go through ns() — zero hardcoded IDs
- shiny::validate(need(...)) MUST be used for all user-facing validation
- All functions documented with roxygen2
```
