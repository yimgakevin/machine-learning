library(testthat)

source("../../mod_temporal_tests.R", chdir = TRUE)
source("../../module_temporel_expert.R", chdir = TRUE)

test_that("test_temporal_proportion couvre chi², z-test et Fisher", {
  d1 <- data.frame(g = c(rep(1, 10), rep(0, 20)))
  d2 <- data.frame(g = c(rep(1, 20), rep(0, 15)))

  r <- test_temporal_proportion(d1, d2, "g")
  mat <- matrix(c(10, 20, 20, 15), nrow = 2, byrow = TRUE)
  ct <- chisq.test(mat, correct = TRUE)
  expect_identical(r$method, "Chi-carré (Yates)")
  expect_equal(r$p_value, ct$p.value)
  expect_equal(unname(r$statistic), round(as.numeric(ct$statistic), 3))
  expect_equal(r$diff_pp, round((20 / 35 - 10 / 30) * 100, 2))
  expect_equal(r$effect_size_h,
               round(2 * asin(sqrt(20 / 35)) - 2 * asin(sqrt(10 / 30)), 3))
  expect_identical(r$direction, "↗ Augmentation")

  rz <- test_temporal_proportion(d1, d2, "g", method = "z_test")
  pz <- prop.test(c(10, 20), c(30, 35), correct = TRUE)
  expect_equal(rz$p_value, pz$p.value)
  expect_identical(rz$method, "Z-test (prop.test avec correction Yates)")

  d3 <- data.frame(g = c(rep(1, 1), rep(0, 9)))
  d4 <- data.frame(g = c(rep(1, 8), rep(0, 2)))
  rf <- test_temporal_proportion(d3, d4, "g")
  mf <- matrix(c(1, 9, 8, 2), nrow = 2, byrow = TRUE)
  ff <- fisher.test(mf)
  expect_identical(rf$method, "Fisher exact")
  expect_equal(rf$p_value, ff$p.value)
  expect_equal(unname(rf$or), round(as.numeric(ff$estimate), 3))

  tiny <- data.frame(g = c(1, 0, 1))
  expect_match(test_temporal_proportion(tiny[1:2, , drop = FALSE],
                                        tiny[3, , drop = FALSE], "g")$error,
               "Effectifs insuffisants")
})

test_that("test_temporal_by_zone applique une correction de Holm", {
  set.seed(101)
  zones <- rep(c("A", "B", "C"), each = 30)
  d1 <- data.frame(zone = zones,
                   g = rbinom(90, 1, ifelse(zones == "A", 0.10, 0.20)))
  d2 <- data.frame(zone = zones,
                   g = rbinom(90, 1, ifelse(zones == "B", 0.35, 0.25)))
  res <- test_temporal_by_zone(d1, d2, "g", "zone")
  expect_length(res, 3)
  expect_equal(sapply(res, `[[`, "zone"), c("A", "B", "C"))
  expect_equal(sapply(res, `[[`, "p_adjusted"),
               p.adjust(sapply(res, `[[`, "p_value"), method = "holm"))
})

test_that("run_did_analysis retrouve le coefficient d'interaction", {
  set.seed(102)
  d <- expand.grid(round = c("R1", "R3"),
                   groupe = c("Controle", "Traitement"),
                   rep = 1:60)
  d$y <- 10 + 2 * (d$round == "R3") + 3 * (d$groupe == "Traitement") +
    4 * (d$round == "R3" & d$groupe == "Traitement") + rnorm(nrow(d))

  res <- run_did_analysis(d, "round", "R1", "R3", "y", "groupe",
                          "Traitement", "Controle")
  dd <- transform(d, post = as.integer(round == "R3"),
                  treat = as.integer(groupe == "Traitement"))
  fit <- lm(y ~ post * treat, data = dd)
  expect_equal(res$did_estimate,
               round(unname(coef(fit)["post:treat"]), 3))
  expect_equal(res$n_total, nrow(d))
  expect_equal(nrow(res$cells), 4)

  same <- run_did_analysis(d, "round", "R1", "R3", "y", "groupe",
                           "Traitement", "Traitement")
  expect_match(same$error, "identiques")
  expect_match(run_did_analysis(d[1:15, ], "round", "R1", "R3", "y", "groupe",
                                "Traitement", "Controle")$error, "n < 20")
})

test_that("run_trend_analysis couvre Cochran-Armitage et la pente", {
  set.seed(103)
  d <- data.frame(
    round = rep(c("R1", "R2", "R3"), each = 60),
    g = rbinom(180, 1, rep(c(0.10, 0.20, 0.30), each = 60)),
    x = rep(c(10, 12, 15), each = 60) + rnorm(180)
  )
  res <- suppressWarnings(run_trend_analysis(d, "round", c("g", "x")))
  ks <- sapply(c("R1", "R2", "R3"), function(r) sum(d$g[d$round == r]))
  ns <- sapply(c("R1", "R2", "R3"), function(r) sum(d$round == r))
  expect_equal(res$results$g$trend_tests$cochran_armitage$p_value,
               prop.trend.test(ks, ns)$p.value)
  est <- sapply(c("R1", "R2", "R3"), function(r)
    round(mean(d$x[d$round == r]), 2))
  fit <- lm(est ~ seq_along(est))
  expect_equal(unname(res$results$x$trend_tests$linear$slope),
               round(unname(coef(fit)[2]), 3))
  expect_null(res$results$g$trend_tests$jonckheere)
  expect_match(run_trend_analysis(d[d$round == "R1", ], "round", "g")$error,
               "Au moins 2 vagues")
})

test_that("run_cusum_analysis detecte un decalage persistant", {
  set.seed(104)
  d <- data.frame(
    round = rep(c("R1", "R2", "R3"), each = 20),
    x = rep(c(10, 12, 20), each = 20) + rnorm(60, 0, 0.1)
  )
  res <- run_cusum_analysis(d, "round", "x", k = 0.5, h = 0.5)
  expect_equal(res$cusum$Valeur, c(10, 12, 20), tolerance = 0.2)
  expect_true(res$cusum$Alerte_hausse[3])
  expect_equal(res$n_alerts,
               sum(res$cusum$Alerte_hausse | res$cusum$Alerte_baisse))
  expect_match(run_cusum_analysis(d[d$round == "R1", ], "round", "x")$error,
               "insuffisantes")
})

test_that("run_bootstrap_temporal est reproductible et garde les petits n", {
  set.seed(105)
  d <- data.frame(round = rep(c("R1", "R2"), each = 25),
                  x = c(rnorm(25, 10), rnorm(25, 12)))
  set.seed(42)
  b1 <- run_bootstrap_temporal(d, "round", "R1", "R2", "x", n_boot = 100)
  set.seed(42)
  b2 <- run_bootstrap_temporal(d, "round", "R1", "R2", "x", n_boot = 100)
  expect_equal(b1, b2)
  expect_equal(b1$Diff_obs,
               round(mean(d$x[d$round == "R2"]) -
                       mean(d$x[d$round == "R1"]), 2))
  expect_true(b1$IC_perc_lo <= b1$Diff_obs &&
                b1$Diff_obs <= b1$IC_perc_hi)

  small <- run_bootstrap_temporal(d[1:12, ], "round", "R1", "R2", "x",
                                  n_boot = 20)
  expect_true(all(is.na(small$Diff_obs)))
})

test_that("heatmap et trajectoires gerent une seule vague", {
  set.seed(106)
  d <- data.frame(
    round = rep(c("R1", "R2", "R3"), each = 30),
    zone = rep(c("Nord", "Sud"), 45),
    g = rbinom(90, 1, 0.3),
    x = rep(c(10, 12, 14), each = 30) + rnorm(90)
  )
  hm <- build_temporal_heatmap(d, "round", c("g", "x"))
  expect_equal(dim(hm$values), c(2, 3))
  expect_equal(dim(hm$changes), c(2, 2))
  expect_equal(colnames(hm$changes), c("R1 → R2", "R2 → R3"))

  tj <- run_zone_trajectory(d, "round", "x", "zone")
  expect_equal(length(tj$zones), 2)
  expect_equal(nrow(tj$anomalies), 2)
  expect_equal(tj$anomalies$Rang, 1:2)

  one <- d[d$round == "R1", ]
  expect_null(build_temporal_heatmap(one, "round", c("g", "x"))$changes)
  expect_null(run_zone_trajectory(one, "round", "x", "zone")$anomalies)
})
