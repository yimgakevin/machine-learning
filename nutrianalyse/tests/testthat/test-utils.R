library(dplyr)
source("../../config_oms.R", chdir = TRUE)
source("../../utils.R", chdir = TRUE)

test_that("detect_col trouve les colonnes par motifs", {
  noms <- c("region", "departement", "age_mois", "sexe")
  expect_equal(detect_col(noms, c("region", "reg")), "region")
  expect_equal(detect_col(noms, c("dept", "departement")), "departement")
  expect_null(detect_col(noms, c("pays", "country")))
})

test_that("detect_col est insensible à la casse", {
  noms <- c("Region", "DEPARTEMENT")
  res <- detect_col(noms, c("region"))
  expect_true(!is.null(res))
})

test_that("wilson_bounds retrouve l'IC de Wilson de référence", {
  ref <- binom::binom.confint(3, 10, methods = "wilson")
  ci  <- wilson_bounds(3, 10)

  expect_equal(unname(ci[1, "lower"]), ref$lower, tolerance = 1e-10)
  expect_equal(unname(ci[1, "upper"]), ref$upper, tolerance = 1e-10)

  pct <- wilson_ci(3, 10)
  expect_equal(unname(pct["lower"]), ref$lower * 100, tolerance = 1e-8)
  expect_equal(unname(pct["upper"]), ref$upper * 100, tolerance = 1e-8)
})

test_that("wilson_bounds gère les cas limites et l'effectif design", {
  expect_true(all(is.na(wilson_bounds(0, 0))))
  expect_equal(unname(wilson_bounds(0, 20)[1, "lower"]), 0)
  expect_equal(unname(wilson_bounds(20, 20)[1, "upper"]), 1)

  srs  <- wilson_bounds(3, 10)
  deff <- wilson_bounds(3, 10, n_eff = 5)
  expect_lt(deff[1, "lower"], srs[1, "lower"])
  expect_gt(deff[1, "upper"], srs[1, "upper"])
})
