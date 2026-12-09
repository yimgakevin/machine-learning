# Tests des moteurs experts en épidémiologie : logistique uni/multivariée,
# Poisson, dose-réponse, interaction, hétérogénéité et PAF ajusté.
library(testthat)
library(dplyr)

source("../../utils.R", chdir = TRUE)
source("../../module_epidemio.R", chdir = TRUE)
source("../../module_epidemio_expert.R", chdir = TRUE)

test_that("run_logistic_univariate reproduit les glm univariés", {
  set.seed(9101)
  n <- 120
  d <- data.frame(
    age = round(rnorm(n, 35, 10), 1),
    exposition = rbinom(n, 1, 0.4),
    stringsAsFactors = FALSE
  )
  d$GAM <- rbinom(n, 1, plogis(-2 + 0.04 * d$age + 0.6 * d$exposition))

  res <- run_logistic_univariate(d, "GAM", c("age", "exposition"))
  expect_equal(nrow(res), 2)
  expect_equal(res$Variable, c("age", "exposition"))

  for (v in c("age", "exposition")) {
    mod <- glm(as.formula(paste0("GAM ~ `", v, "`")), data = d,
               family = binomial)
    ci <- suppressMessages(exp(confint(mod)))
    sm <- summary(mod)$coefficients
    row <- res[res$Variable == v, ]
    expect_equal(row$OR, round(exp(sm[2, 1]), 3))
    expect_equal(row$`IC inf`, round(ci[2, 1], 3))
    expect_equal(row$`IC sup`, round(ci[2, 2], 3))
    expect_equal(row$Beta, round(sm[2, 1], 4))
    expect_equal(row$SE, round(sm[2, 2], 4))
    expect_equal(row$z, round(sm[2, 3], 3))
    expect_equal(row$`p-valeur`, signif(sm[2, 4], 4))
    expect_equal(row$AIC, round(AIC(mod), 1))
    expect_equal(row$`R² McF`, round(1 - deviance(mod) / mod$null.deviance, 4))
    expect_equal(row$N, n)
  }

  expect_equal(nrow(run_logistic_univariate(d[1:15, ], "GAM", "age")), 0)
})

test_that("run_logistic_multivariate recalcule coefficients et diagnostics", {
  set.seed(9102)
  n <- 150
  d <- data.frame(
    age = round(rnorm(n, 35, 10), 1),
    sexe = sample(c("M", "F"), n, replace = TRUE),
    region = sample(c("Nord", "Sud", "Est"), n, replace = TRUE),
    exposition = rbinom(n, 1, 0.4),
    stringsAsFactors = FALSE
  )
  d$GAM <- rbinom(n, 1, plogis(-2 + 0.04 * d$age + 0.6 * d$exposition))

  res <- run_logistic_multivariate(d, "GAM",
                                   c("age", "sexe", "region", "exposition"))
  expect_false(is.null(res))

  mod <- glm(GAM ~ age + sexe + region + exposition, data = d,
             family = binomial)
  ci <- suppressMessages(exp(confint(mod)))
  sm <- summary(mod)$coefficients
  expect_equal(res$coefficients$estimate, unname(exp(sm[, 1])), tolerance = 1e-8)
  expect_equal(res$coefficients$conf.low, unname(ci[, 1]), tolerance = 1e-8)
  expect_equal(res$coefficients$conf.high, unname(ci[, 2]), tolerance = 1e-8)
  expect_equal(res$coefficients$p.value, unname(sm[, 4]), tolerance = 1e-8)

  diag <- res$diagnostics
  expect_equal(diag$N, n)
  expect_equal(diag$n_predictors, 5)
  expect_equal(diag$AIC, round(AIC(mod), 1))
  expect_equal(diag$BIC, round(BIC(mod), 1))
  expect_equal(diag$McFadden_R2,
               round(1 - deviance(mod) / mod$null.deviance, 4))

  pred <- fitted(mod)
  grps <- cut(pred, breaks = quantile(pred, probs = seq(0, 1, 0.1)),
              include.lowest = TRUE)
  tab <- data.frame(obs = mod$y, pred = pred, grp = grps) |>
    group_by(grp) |>
    summarise(n = n(), obs_pos = sum(obs), exp_pos = sum(pred),
              .groups = "drop")
  chi2 <- sum((tab$obs_pos - tab$exp_pos)^2 /
                (tab$exp_pos * (1 - tab$exp_pos / tab$n)))
  expect_equal(diag$HL_chi2, round(chi2, 3))
  expect_equal(diag$HL_df, nrow(tab) - 2)
  expect_equal(diag$HL_p, signif(1 - pchisq(chi2, nrow(tab) - 2), 3))
  expect_equal(diag$AUC,
               round(as.numeric(pROC::auc(pROC::roc(d$GAM, pred,
                                                    quiet = TRUE))), 4))
  expect_true(is.matrix(res$vif) || is.numeric(res$vif))

  # Sous 2 × p + 10 observations, le modèle est refusé.
  expect_null(run_logistic_multivariate(d[1:15, ], "GAM",
                                        c("age", "sexe", "region")))
})

test_that("run_poisson_regression reproduit les IRR et la surdispersion", {
  set.seed(9103)
  n <- 120
  d <- data.frame(
    age = round(rnorm(n, 35, 10), 1),
    exposition = rbinom(n, 1, 0.4),
    stringsAsFactors = FALSE
  )
  d$consult <- rpois(n, exp(0.5 + 0.02 * d$age + 0.3 * d$exposition))

  res <- run_poisson_regression(d, "consult", c("age", "exposition"))
  mod <- glm(consult ~ age + exposition, data = d, family = poisson)
  ci <- suppressMessages(exp(confint(mod)))
  expect_equal(res$coefficients$estimate, unname(exp(coef(mod))), tolerance = 1e-8)
  expect_equal(res$coefficients$conf.low, unname(ci[, 1]), tolerance = 1e-8)
  expect_equal(res$coefficients$conf.high, unname(ci[, 2]), tolerance = 1e-8)
  expect_equal(res$diagnostics$AIC, round(AIC(mod), 1))
  expect_equal(res$diagnostics$deviance, round(deviance(mod), 1))
  expect_equal(res$diagnostics$df_residual, mod$df.residual)
  ratio <- deviance(mod) / mod$df.residual
  expect_equal(res$diagnostics$overdispersion$ratio, round(ratio, 3))
  expect_equal(res$diagnostics$overdispersion$overdispersed, ratio > 1.5)

  expect_null(run_poisson_regression(d[1:15, ], "consult", "age"))
})

test_that("run_dose_response recrée les quantiles et la tendance", {
  set.seed(9104)
  n <- 150
  d <- data.frame(
    dose = round(rnorm(n, 12, 2), 1),
    stringsAsFactors = FALSE
  )
  d$GAM <- rbinom(n, 1, plogis(2 - 0.25 * d$dose))

  res <- run_dose_response(d, "dose", "GAM", n_doses = 4)
  expect_equal(nrow(res$prevalence), 4)
  expect_equal(sum(res$prevalence$N), n)

  brks <- unique(quantile(d$dose, probs = seq(0, 1, length.out = 5)))
  dd <- d
  dd$dose_cat <- cut(dd$dose, breaks = brks, include.lowest = TRUE,
                     labels = paste0("Q", seq_len(length(brks) - 1)))
  dd$dose_cat <- relevel(dd$dose_cat, ref = "Q1")
  prev <- dd |>
    group_by(dose_cat) |>
    summarise(N = n(), Cas = sum(GAM),
              Prevalence = round(mean(GAM) * 100, 1),
              Dose_med = round(median(dose), 2), .groups = "drop")
  expect_equal(res$prevalence$N, prev$N)
  expect_equal(res$prevalence$Cas, prev$Cas)
  expect_equal(res$prevalence$Prevalence, prev$Prevalence)
  expect_equal(res$prevalence$Dose_med, prev$Dose_med)

  lin <- glm(GAM ~ dose, data = d, family = binomial)
  lrt <- anova(glm(GAM ~ 1, data = d, family = binomial), lin, test = "Chisq")
  expect_equal(res$trend_p, signif(lrt$`Pr(>Chi)`[2], 4))
  expect_equal(res$aic_lin, round(AIC(lin), 1))

  expect_null(run_dose_response(d[1:20, ], "dose", "GAM"))
  expect_null(run_dose_response(transform(d, dose = 1), "dose", "GAM"))
})

test_that("run_interaction_test reproduit le LRT et le RERI", {
  set.seed(9105)
  n <- 150
  d <- data.frame(
    exposition = rbinom(n, 1, 0.4),
    sexe = sample(c("M", "F"), n, replace = TRUE),
    stringsAsFactors = FALSE
  )
  d$GAM <- rbinom(n, 1, plogis(-2 + 0.7 * d$exposition -
                                 0.3 * (d$sexe == "M") +
                                 0.5 * d$exposition * (d$sexe == "M")))

  res <- run_interaction_test(d, "GAM", "exposition", "sexe")
  m1 <- glm(GAM ~ exposition + sexe, data = d, family = binomial)
  m2 <- glm(GAM ~ exposition * sexe, data = d, family = binomial)
  lrt <- anova(m1, m2, test = "Chisq")
  expect_equal(res$lrt_p, signif(lrt$`Pr(>Chi)`[2], 4))
  expect_equal(res$interaction_sig, lrt$`Pr(>Chi)`[2] < 0.05)
  expect_equal(res$aic_main, round(AIC(m1), 1))
  expect_equal(res$aic_inter, round(AIC(m2), 1))

  cf <- coef(m2)
  reri <- exp(sum(cf[c("exposition", "sexeM", "exposition:sexeM")])) -
    exp(cf["exposition"]) - exp(cf["sexeM"]) + 1
  expect_equal(res$reri$RERI, round(reri, 3))

  expect_null(run_interaction_test(d[1:20, ], "GAM", "exposition", "sexe"))
})

test_that("calc_heterogeneity recalcule Q, I² et les effets combinés", {
  or <- c(1.2, 1.8, 0.7)
  lo <- c(0.9, 1.1, 0.4)
  hi <- c(1.6, 2.9, 1.2)
  res <- calc_heterogeneity(or, lo, hi, labels = c("A", "B", "C"))

  z <- qnorm(0.975)
  se <- (log(hi) - log(lo)) / (2 * z)
  w <- 1 / se^2
  fixed <- sum(w * log(or)) / sum(w)
  se_f <- 1 / sqrt(sum(w))
  Q <- sum(w * (log(or) - fixed)^2)
  df <- length(or) - 1
  I2 <- max(0, (Q - df) / Q * 100)
  C <- sum(w) - sum(w^2) / sum(w)
  tau2 <- max(0, (Q - df) / C)
  w_re <- 1 / (se^2 + tau2)
  re <- sum(w_re * log(or)) / sum(w_re)
  se_r <- 1 / sqrt(sum(w_re))

  expect_equal(res$fe_or, round(exp(fixed), 3))
  expect_equal(res$fe_lo, round(exp(fixed - z * se_f), 3))
  expect_equal(res$fe_hi, round(exp(fixed + z * se_f), 3))
  expect_equal(res$re_or, round(exp(re), 3))
  expect_equal(res$re_lo, round(exp(re - z * se_r), 3))
  expect_equal(res$re_hi, round(exp(re + z * se_r), 3))
  expect_equal(res$Q, round(Q, 3))
  expect_equal(res$Q_df, df)
  expect_equal(res$Q_p, signif(1 - pchisq(Q, df), 4))
  expect_equal(res$I2, round(I2, 1))
  expect_equal(res$tau2, round(tau2, 4))

  expect_null(calc_heterogeneity(1.2, 0.9, 1.6))
})

test_that("calc_paf_adjusted applique Bruzzi et encadre l'estimation", {
  set.seed(9106)
  n <- 80
  d <- data.frame(
    exposition = rbinom(n, 1, 0.45),
    sexe = sample(c("M", "F"), n, replace = TRUE),
    stringsAsFactors = FALSE
  )
  d$GAM <- rbinom(n, 1, plogis(-2 + 0.8 * d$exposition +
                                 0.3 * (d$sexe == "M")))

  res <- suppressWarnings(
    calc_paf_adjusted(d, "GAM", "exposition", confounders = "sexe")
  )
  mod <- glm(`GAM` ~ `exposition` + `sexe`, data = d, family = binomial)
  or_adj <- exp(coef(mod)["exposition"])
  cases <- d[d$GAM == 1, ]
  pe <- mean(as.numeric(cases$exposition) > 0)
  paf <- pe * (1 - 1 / or_adj)

  expect_equal(res$paf_brut, unname(round(paf, 4)))
  expect_equal(res$paf_pct, unname(round(paf * 100, 1)))
  expect_equal(res$or_adj, unname(round(or_adj, 3)))
  expect_equal(res$p_expo_cases, round(pe, 3))
  expect_equal(res$n_cases, nrow(cases))
  expect_equal(res$n_total, n)
  expect_true(res$paf_lo <= res$paf_hi)
  expect_true(res$paf_lo <= res$paf_brut && res$paf_brut <= res$paf_hi)

  expect_null(calc_paf_adjusted(d[1:20, ], "GAM", "exposition"))
})

test_that("les graphiques experts restent des objets plotly", {
  set.seed(9107)
  n <- 90
  d <- data.frame(
    exposition = rbinom(n, 1, 0.4),
    sexe = sample(c("M", "F"), n, replace = TRUE),
    age = round(rnorm(n, 35, 8), 1),
    stringsAsFactors = FALSE
  )
  d$GAM <- rbinom(n, 1, plogis(-2 + 0.5 * d$exposition + 0.03 * d$age))

  mv <- run_logistic_multivariate(d, "GAM", c("exposition", "sexe", "age"))
  expect_s3_class(suppressWarnings(plot_or_forest(mv)), "plotly")

  dr <- run_dose_response(d, "age", "GAM", n_doses = 3)
  expect_s3_class(suppressWarnings(plot_dose_response(dr)), "plotly")

  ht <- calc_heterogeneity(
    c(1.2, 1.8), c(0.9, 1.1), c(1.6, 2.9), labels = c("A", "B")
  )
  expect_s3_class(suppressWarnings(plot_meta_forest(ht)), "plotly")

  expect_s3_class(
    suppressWarnings(plot_interaction_stratified(d, "GAM", "exposition", "sexe")),
    "plotly"
  )
  expect_s3_class(suppressWarnings(plot_logistic_roc(mv, d, "GAM")), "plotly")
})
