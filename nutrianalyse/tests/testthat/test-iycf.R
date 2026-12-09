library(dplyr)
library(tibble)
source("../../utils.R", chdir = TRUE)
source("../../module_secu_alimentaire.R", chdir = TRUE)
source("../../module_iycf.R", chdir = TRUE)

test_that("calc_iycf_indicators calcule l'EBF sur les enfants éligibles", {
  d <- data.frame(
    age = c(0, 1, 2, 3, 4, 5),
    ebf = c(1, 1, 0, 1, NA, 1)
  )
  res <- calc_iycf_indicators(
    d, col_age = "age", col_ebf = "ebf", use_design = FALSE
  )

  expect_null(res$error)
  ebf <- res$results$ebf
  expect_equal(ebf$n, 5)
  expect_equal(ebf$n_pos, 4)
  expect_equal(ebf$pct, 80)
  expect_equal(ebf$ci_lower, 37.6)
  expect_equal(ebf$ci_upper, 96.4)
})

test_that("iycf_eligible applique les bornes d'âge des indicateurs", {
  ages <- c(0, 5, 6, 11, 12, 23, 24)

  expect_equal(iycf_eligible(ages, "ebf"), c(TRUE, TRUE, rep(FALSE, 5)))
  expect_equal(iycf_eligible(ages, "cbf"), c(rep(FALSE, 4), TRUE, TRUE, FALSE))
})

test_that("iycf_binary reconnaît les modalités Oui/Non et numériques", {
  res <- iycf_binary(c("Oui", "Non", "oui ", NA, "NA", "1"))

  expect_equal(res$n_known, 4)
  expect_equal(res$n_pos, 3)
  expect_equal(iycf_norm(c("Allaitement exclusif", "Oui ")),
               c("allaitement_exclusif", "oui"))
})

test_that("iycf_anc_is_count distingue visites et indicateur binaire", {
  expect_false(iycf_anc_is_count(c("oui", "non")))
  expect_false(iycf_anc_is_count(c(0, 1, 0, 1)))
  expect_true(iycf_anc_is_count(c(0, 1, 2, 3)))
  expect_true(iycf_anc_is_count(c("0", "1", "2", "4")))
})

test_that("l'ANC4 binaire oui/non est détecté et résolu", {
  d <- data.frame(
    age = rep(0:11, 4),
    cpn4 = rep(c("oui", "non"), 24),
    stringsAsFactors = FALSE
  )
  res <- calc_iycf_indicators(
    d, col_age = "age", col_anc = "cpn4", use_design = FALSE
  )

  expect_null(res$error)
  expect_equal(res$n_indicators, 1)
  expect_equal(res$results$anc4$n, 48)
  expect_equal(res$results$anc4$n_pos, 24)
  expect_equal(res$summary$Prevalence, 50)
})

test_that("l'ANC4 en nombre de visites applique le seuil de 4", {
  d <- data.frame(
    age = rep(12, 6),
    cpn4 = c(0, 1, 3, 4, 6, NA)
  )
  res <- calc_iycf_indicators(
    d, col_age = "age", col_anc = "cpn4", use_design = FALSE
  )

  expect_null(res$error)
  expect_equal(res$results$anc4$n, 5)
  expect_equal(res$results$anc4$n_pos, 2)
  expect_equal(res$results$anc4$pct, 40)
})

test_that("calc_iycf_rounds ajuste la tendance au design avec des libellés", {
  set.seed(4412)
  n <- 90
  round <- rep(c("R1", "R2", "R3"), each = 30)
  p <- rep(c(0.3, 0.5, 0.7), each = 30)
  d <- data.frame(
    age = rep(3, n),
    ebf = ifelse(stats::runif(n) < p, "oui", "non"),
    round = round,
    cluster = rep(1:15, each = 6),
    strata = rep(c("A", "B"), length.out = n),
    poids = 1,
    stringsAsFactors = FALSE
  )
  res <- calc_iycf_indicators(
    d, col_age = "age", col_ebf = "ebf",
    col_cluster = "cluster", col_strata = "strata", col_weights = "poids",
    use_design = TRUE
  )
  expect_true(isTRUE(res$design_info$enabled))

  rt <- calc_iycf_rounds(res, "ebf", "round", d)
  expect_equal(rt$trend_method, "svyglm quasi-binomial (design-based)")
  expect_true(is.finite(rt$p_trend))
  expect_equal(rt$summary$n, rep(30, 3))
})
