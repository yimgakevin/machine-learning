library(dplyr)
source("../../utils.R", chdir = TRUE)
source("../../module_epidemio.R", chdir = TRUE)

test_that("analyse_2x2 calcule RR, OR, PAF correctement", {
  set.seed(7351)
  exposed <- c(rep(1, 60), rep(0, 40))
  outcome <- c(rbinom(60, 1, 0.4), rbinom(40, 1, 0.1))
  res <- analyse_2x2(exposed, outcome)
  expect_true(!is.null(res))
  expect_true("rr" %in% names(res))
  expect_true("or" %in% names(res))
  expect_true(res$rr > 0)
  expect_true(res$or > 0)
  expect_true(res$rr_lo < res$rr && res$rr < res$rr_hi)
})

test_that("analyse_2x2 reproduit un tableau à résultat analytique connu", {
  # Exposés : 20 cas / 100 ; non exposés : 10 cas / 100.
  # RR = (20/100) / (10/100) = 2 ; OR = (20 × 90) / (80 × 10) = 2,25.
  exposed <- c(rep(1, 100), rep(0, 100))
  outcome <- c(rep(1, 20), rep(0, 80), rep(1, 10), rep(0, 90))
  res <- analyse_2x2(exposed, outcome)

  expect_equal(res$rr, 2, tolerance = 1e-8)
  expect_equal(res$or, 2.25, tolerance = 1e-8)
  expect_equal(res$r_exp, 0.20, tolerance = 1e-8)
  expect_equal(res$r_nexp, 0.10, tolerance = 1e-8)
})

test_that("analyse_2x2 retourne NULL hors tableau 2x2 strict", {
  expect_null(analyse_2x2(c(1, 1, 1), c(1, 1, 1)))

  # Trois niveaux d'exposition ne doivent pas être réduits aux deux premiers.
  set.seed(7352)
  d <- data.frame(
    exposition = sample(c("A", "B", "C"), 90, replace = TRUE),
    outcome = rbinom(90, 1, 0.3)
  )
  expect_null(analyse_2x2(d$exposition, d$outcome))
  expect_null(analyse_2x2(d$outcome, d$exposition))
})

test_that("multi_exposition ignore les variables non binaires", {
  set.seed(2848)
  d <- data.frame(
    exp1 = rbinom(120, 1, 0.3),
    tri = sample(c("A", "B", "C"), 120, replace = TRUE),
    outcome = rbinom(120, 1, 0.2)
  )
  res <- multi_exposition(d, c("exp1", "tri"), "outcome")
  expect_equal(nrow(res), 1)
  expect_equal(res$Exposition, "exp1")
})

test_that("multi_exposition traite plusieurs variables", {
  set.seed(2847)
  d <- data.frame(
    exp1 = rbinom(200, 1, 0.3),
    exp2 = rbinom(200, 1, 0.5),
    outcome = rbinom(200, 1, 0.2)
  )
  res <- multi_exposition(d, c("exp1", "exp2"), "outcome")
  expect_true(is.data.frame(res) || is.list(res))
})
