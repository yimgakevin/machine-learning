# Moteurs descriptifs experts : bootstrap, robustesse, normalité, outliers,
# ajustement de distributions, profil par groupe et corrélations ajustées.

library(dplyr)
library(tidyr)
library(tibble)
source("../../module_desc_expert.R", chdir = TRUE)

test_that("calc_bootstrap_ci est reproductible et couvre l'estimation", {
  set.seed(11)
  x <- rnorm(30, 10, 2)
  res <- calc_bootstrap_ci(x, mean, B = 200, conf = 0.90, seed = 99)
  set.seed(99)
  boot <- replicate(200, mean(sample(x, length(x), replace = TRUE)))

  expect_equal(unname(res$estimate), mean(x))
  expect_equal(unname(res$lower), unname(quantile(boot, 0.05)))
  expect_equal(unname(res$upper), unname(quantile(boot, 0.95)))
  expect_equal(unname(res$se), sd(boot))
  expect_true(res$lower <= res$estimate && res$estimate <= res$upper)

  court <- calc_bootstrap_ci(1:4, mean)
  expect_true(all(is.na(unlist(court))))
})

test_that("calc_stats_bootstrap couvre les dix statistiques", {
  set.seed(12)
  x <- rnorm(40, 5, 1.5)
  res <- calc_stats_bootstrap(x, B = 100, conf = 0.95)

  expect_equal(nrow(res), 10)
  expect_equal(unname(res$Estimation[res$Statistique == "Moyenne"]),
               round(mean(x), 4))
  expect_equal(unname(res$Estimation[res$Statistique == "Mediane"]),
               round(median(x), 4))
  expect_equal(unname(res$Estimation[res$Statistique == "Ecart-type"]),
               round(sd(x), 4))
  expect_equal(unname(res$Estimation[res$Statistique == "MAD"]),
               round(mad(x), 4))
  expect_equal(unname(res$Estimation[res$Statistique == "Q1"]),
               round(unname(quantile(x, 0.25)), 4))
  expect_equal(unname(res$Estimation[res$Statistique == "CV (%)"]),
               round(sd(x) / mean(x) * 100, 4))
  expect_true(all(res$`IC inf` <= res$Estimation))
  expect_true(all(res$Estimation <= res$`IC sup`))
})

test_that("calc_robust_stats reproduit les mesures classiques et robustes", {
  set.seed(13)
  x <- c(rnorm(45, 3, 1), 12, -6)
  res <- calc_robust_stats(x)
  expect_equal(nrow(res), 15)

  lim <- quantile(x, c(0.05, 0.95))
  wins <- x
  wins[wins < lim[1]] <- lim[1]
  wins[wins > lim[2]] <- lim[2]
  huber <- MASS::huber(x)

  attendu <- c(
    mean(x), median(x), mean(quantile(x, c(0.25, 0.75))),
    mean(x, trim = 0.05), mean(x, trim = 0.10), mean(x, trim = 0.20),
    mean(wins), huber$mu, huber$s, sd(x), mad(x), IQR(x),
    sd(x) / mean(x) * 100, mad(x) / median(x) * 100,
    abs(mean(x) - median(x)) / sd(x)
  )
  expect_equal(res$Valeur, round(attendu, 4))
  expect_equal(res$Type,
               c("Classique", "Classique", "Robuste", "Robuste", "Robuste",
                 "Robuste", "Robuste", "Robuste", "Robuste", "Classique",
                 "Robuste", "Robuste", "Classique", "Robuste", "Diagnostic"))
})

test_that("calc_normality_battery recoupe les six tests et le verdict", {
  set.seed(14)
  x <- rnorm(60, 1, 2)
  res <- calc_normality_battery(x)
  expect_equal(nrow(res), 6)
  expect_equal(attr(res, "n_obs"), 60)
  expect_match(attr(res, "verdict"), "NORMALE")

  sw <- shapiro.test(x)
  expect_equal(unname(res$Statistique[res$Test == "Shapiro-Wilk"]),
               round(unname(sw$statistic), 5))
  expect_equal(res$`p-valeur`[res$Test == "Shapiro-Wilk"],
               signif(sw$p.value, 4))

  ad <- nortest::ad.test(x)
  expect_equal(unname(res$Statistique[res$Test == "Anderson-Darling"]),
               round(unname(ad$statistic), 5))
  expect_equal(res$`p-valeur`[res$Test == "Anderson-Darling"],
               signif(ad$p.value, 4))

  ll <- nortest::lillie.test(x)
  expect_equal(unname(res$Statistique[res$Test == "Lilliefors (KS corrigé)"]),
               round(unname(ll$statistic), 5))
  expect_equal(res$`p-valeur`[res$Test == "Lilliefors (KS corrigé)"],
               signif(ll$p.value, 4))

  cv <- nortest::cvm.test(x)
  expect_equal(unname(res$Statistique[res$Test == "Cramér-von Mises"]),
               round(unname(cv$statistic), 5))
  expect_equal(res$`p-valeur`[res$Test == "Cramér-von Mises"],
               signif(cv$p.value, 4))

  jb <- tseries::jarque.bera.test(x)
  expect_equal(unname(res$Statistique[res$Test == "Jarque-Bera"]),
               round(unname(jb$statistic), 5))
  expect_equal(res$`p-valeur`[res$Test == "Jarque-Bera"],
               signif(jb$p.value, 4))

  n <- length(x)
  chi2 <- (e1071::skewness(x) / sqrt(6 / n))^2 +
    (e1071::kurtosis(x) / sqrt(24 / n))^2
  expect_equal(unname(res$Statistique[res$Test == "D'Agostino-Pearson (K²)"]),
               round(chi2, 5))
  expect_equal(res$`p-valeur`[res$Test == "D'Agostino-Pearson (K²)"],
               signif(1 - pchisq(chi2, df = 2), 4))

  expect_null(calc_normality_battery(rnorm(7)))
})

test_that("calc_outlier_detection recoupe IQR, Z, MAD, Grubbs et percentiles", {
  skip_if_not_installed("outliers")
  set.seed(15)
  x <- c(rnorm(40), 10, -10)
  res <- calc_outlier_detection(x)
  expect_equal(nrow(res), 5)
  expect_equal(res$Methode,
               c("IQR (Tukey)", "Z-score", "MAD (robuste)",
                 "Grubbs (max outlier)", "Percentiles extrêmes"))

  q1 <- quantile(x, 0.25); q3 <- quantile(x, 0.75); iqr <- q3 - q1
  n_mild <- sum(x < q1 - 1.5 * iqr | x > q3 + 1.5 * iqr)
  n_ext <- sum(x < q1 - 3 * iqr | x > q3 + 3 * iqr)
  expect_equal(res$`N outliers modérés`[1], n_mild)
  expect_equal(res$`N outliers extrêmes`[1], n_ext)

  z <- (x - mean(x)) / sd(x)
  expect_equal(res$`N outliers modérés`[2], sum(abs(z) > 2))
  expect_equal(res$`N outliers extrêmes`[2], sum(abs(z) > 3))

  ms <- abs(x - median(x)) / mad(x, constant = 1.4826)
  expect_equal(res$`N outliers modérés`[3], sum(ms > 3))
  expect_equal(res$`N outliers extrêmes`[3], sum(ms > 4))

  gr <- outliers::grubbs.test(x)
  expect_equal(res$`N outliers modérés`[4],
               as.integer(gr$p.value < 0.05))
  expect_equal(res$`N outliers extrêmes`[4],
               as.integer(gr$p.value < 0.01))

  p01 <- quantile(x, 0.01); p05 <- quantile(x, 0.05)
  p95 <- quantile(x, 0.95); p99 <- quantile(x, 0.99)
  expect_equal(res$`N outliers modérés`[5], sum(x < p05 | x > p95))
  expect_equal(res$`N outliers extrêmes`[5], sum(x < p01 | x > p99))

  expect_null(calc_outlier_detection(rnorm(9)))
})

test_that("calc_distribution_fit classe les cinq lois par AIC", {
  set.seed(16)
  x <- rgamma(120, shape = 2, rate = 1)
  res <- calc_distribution_fit(x)
  expect_equal(nrow(res), 5)
  expect_equal(res$Distribution[1], attr(res, "best"))
  expect_true(all(diff(res$AIC) >= 0))
  expect_true(all(c("Normale", "Log-Normale", "Gamma", "Weibull",
                    "Exponentielle") %in% res$Distribution))

  fn <- MASS::fitdistr(x, "normal")
  expect_equal(res$AIC[res$Distribution == "Normale"],
               round(-2 * fn$loglik + 4, 2))
  expect_equal(res$BIC[res$Distribution == "Normale"],
               round(-2 * fn$loglik + log(length(x)) * 2, 2))
  expect_equal(res$LogLik[res$Distribution == "Normale"],
               round(fn$loglik, 2))

  fe <- MASS::fitdistr(x, "exponential")
  expect_equal(res$AIC[res$Distribution == "Exponentielle"],
               round(-2 * fe$loglik + 2, 2))
  expect_equal(res$BIC[res$Distribution == "Exponentielle"],
               round(-2 * fe$loglik + log(length(x)), 2))

  ks <- suppressWarnings(ks.test(x, "pnorm", mean = fn$estimate["mean"],
                                 sd = fn$estimate["sd"]))
  expect_equal(unname(res$KS_stat[res$Distribution == "Normale"]),
               round(unname(ks$statistic), 4))
  expect_equal(unname(res$KS_pval[res$Distribution == "Normale"]),
               signif(ks$p.value, 3))

  expect_null(calc_distribution_fit(rgamma(19, 2, 1)))
})

test_that("calc_group_profile produit les statistiques par groupe", {
  df <- data.frame(
    g = rep(c("A", "B"), each = 5),
    x = c(1:5, 2:6),
    y = c(10, NA, 12, 14, 16, 20, 22, 24, NA, 28),
    stringsAsFactors = FALSE
  )
  prof <- calc_group_profile(df, c("x", "y"), "g")
  expect_equal(nrow(prof), 4)

  ax <- prof[prof$g == "A" & prof$Variable == "x", ]
  expect_equal(ax$N, 5)
  expect_equal(ax$Moyenne, 3)
  expect_equal(ax$Mediane, 3)
  expect_equal(ax$`Ec-type`, round(sd(1:5), 2))
  expect_equal(ax$`CV (%)`, round(sd(1:5) / 3 * 100, 1))
  expect_equal(ax$Min, 1)
  expect_equal(unname(ax$Q1), 2)
  expect_equal(unname(ax$Q3), 4)
  expect_equal(ax$Max, 5)
  expect_equal(ax$Skew, round(e1071::skewness(1:5), 3))
  expect_equal(ax$Kurt, round(e1071::kurtosis(1:5), 3))
  expect_equal(ax$`NA (%)`, 0)

  ay <- prof[prof$g == "A" & prof$Variable == "y", ]
  expect_equal(ay$N, 4)
  expect_equal(ay$`NA (%)`, 20)
  expect_equal(ay$Moyenne, 13)

  expect_null(calc_group_profile(df, "x", "absent"))
  expect_null(calc_group_profile(df, character(0), "g"))
})

test_that("calc_correlation_matrix_advanced ajuste les p-valeurs", {
  set.seed(17)
  df <- data.frame(a = rnorm(30), b = rnorm(30), c = rnorm(30))
  res <- calc_correlation_matrix_advanced(df, c("a", "b", "c"),
                                          method = "spearman",
                                          p_adjust = "BH")
  expect_equal(res$n, 30)
  expect_equal(res$n_tests, 3)
  expect_equal(res$cor["a", "a"], 1)
  expect_equal(res$pval["a", "a"], 0)

  ab <- cor.test(df$a, df$b, method = "spearman")
  expect_equal(res$cor["a", "b"], round(unname(ab$estimate), 4))
  expect_equal(res$pval["a", "b"], ab$p.value)
  expect_equal(res$pval["b", "a"], ab$p.value)

  raw <- c(res$pval["a", "b"], res$pval["a", "c"], res$pval["b", "c"])
  adj <- p.adjust(raw, method = "BH")
  expect_equal(res$pval_adj["a", "b"], adj[1])
  expect_equal(res$pval_adj["a", "c"], adj[2])
  expect_equal(res$pval_adj["b", "c"], adj[3])
  expect_equal(res$n_sig_raw, sum(raw < 0.05))
  expect_equal(res$n_sig_adj, sum(adj < 0.05))

  tbl <- format_cor_table(res)
  expect_equal(nrow(tbl), 3)
  expect_true(all(diff(abs(tbl$r)) <= 0))
  expect_equal(tbl$`p brute`, signif(tbl$`p brute`, 3))
  expect_equal(tbl$Significative,
               ifelse(tbl$`p ajustée` < 0.05, "Oui", "Non"))

  expect_null(calc_correlation_matrix_advanced(df[1:4, ], c("a", "b")))
  expect_null(calc_correlation_matrix_advanced(df, "a"))
})
