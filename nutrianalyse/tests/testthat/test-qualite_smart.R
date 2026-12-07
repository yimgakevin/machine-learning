library(dplyr)
library(purrr)
source("../../utils.R", chdir = TRUE)
source("../../module_qualite_smart.R", chdir = TRUE)

test_that("calc_digit_preference retourne un score", {
  set.seed(9182)
  x <- round(rnorm(500, 0, 1), 1)
  res <- calc_digit_preference(x, "WHZ")
  expect_true(!is.null(res))
  expect_true("score" %in% names(res) || "dps" %in% names(res) || is.numeric(res))
})

test_that("calc_digit_preference utilise le dernier chiffre pertinent", {
  # Colonne entière (MUAC en mm) : chiffre des unités, pas toujours 0.
  entier <- rep(80:89, each = 10)
  res_int <- calc_digit_preference(entier, "MUAC")
  expect_equal(res_int$dps, 0)
  expect_equal(res_int$freq$N, rep(10, 10))
  expect_equal(res_int$freq$Chiffre, 0:9)

  # Colonne décimale (poids en kg) : premier chiffre décimal.
  decimal <- rep(seq(10, 10.9, by = 0.1), 10)
  res_dec <- calc_digit_preference(decimal, "Poids")
  expect_equal(res_dec$dps, 0)
  expect_equal(res_dec$freq$N, rep(10, 10))
})

test_that("calc_completude gère les colonnes manquantes", {
  d <- data.frame(a = c(1, NA, 3), b = c(NA, NA, 1))
  res <- calc_completude(d)
  expect_true(!is.null(res))
})

test_that("score_quality_pct respecte les seuils SMART", {
  expect_equal(score_quality_pct(1, 2.5), "🟢 Excellent")
  expect_equal(score_quality_pct(2.5, 2.5), "🟡 Acceptable")
  expect_equal(score_quality_pct(3.5, 2.5), "🟠 Problématique")
  expect_equal(score_quality_pct(4, 2.5), "🔴 Sérieux")
})

test_that("calc_age_heaping distingue une distribution uniforme d'un heaping", {
  uniforme <- calc_age_heaping(rep(6:59, 2))
  expect_equal(uniforme$index, 1, tolerance = 0.05)
  expect_match(uniforme$quality, "Excellent")

  heaping <- calc_age_heaping(rep(c(6, 12, 18, 24, 30, 36, 42, 48, 54), 4))
  expect_gt(heaping$index, 3)
  expect_match(heaping$quality, "Sérieux")

  trop_peu <- calc_age_heaping(1:10)
  expect_true(is.na(trop_peu$index))
  expect_equal(trop_peu$quality, "N/A")
})

test_that("calc_sd_by_team signale les équipes hors norme", {
  d <- data.frame(
    whz = c(-1, 0, 1, -1, 0, 1, -3, -1, 0, 1, 3, 0),
    equipe = rep(c("A", "B"), each = 6),
    stringsAsFactors = FALSE
  )
  res <- calc_sd_by_team(d, "whz", "equipe")
  expect_true(is.list(res))
  expect_equal(nrow(res$table), 2)
  expect_true(all(c("Équipe", "SD", "Qualité") %in% names(res$table)))
  expect_match(res$quality, "Problème")
  expect_null(calc_sd_by_team(d, NULL, "equipe"))
})

test_that("summarise_flags calcule les pourcentages et la qualité", {
  flags <- data.frame(
    flag_whz = c(TRUE, FALSE, FALSE, FALSE),
    flag_haz = c(FALSE, TRUE, FALSE, FALSE),
    flag_waz = c(FALSE, FALSE, FALSE, FALSE),
    flag_muac = c(FALSE, FALSE, FALSE, FALSE),
    any_flag = c(TRUE, TRUE, FALSE, FALSE)
  )
  res <- summarise_flags(flags, n_total = 4)
  expect_equal(nrow(res), 6)
  expect_equal(res$`N flaggé`[5], 2)
  expect_equal(res$`% flaggé`[5], 50)
  expect_match(res$Qualité[5], "Sérieux")
})

test_that("calc_plausibility_score produit un score global structuré", {
  set.seed(2026)
  n <- 120
  d <- data.frame(
    whz = rep(c(-1, 0, 1), length.out = n),
    haz = rep(c(-0.8, 0, 0.8), length.out = n),
    waz = rep(c(-0.6, 0, 0.6), length.out = n),
    muac = rep(c(130, 140, 150), length.out = n),
    sexe = rep(c("M", "F"), length.out = n),
    age = rep(6:59, length.out = n),
    poids = rep(seq(8, 20, length.out = 12), length.out = n),
    taille = rep(seq(70, 110, length.out = 12), length.out = n),
    equipe = rep(c("A", "B"), length.out = n)
  )
  res <- calc_plausibility_score(
    d, "whz", "haz", "waz", "muac", "sexe", "age", "poids", "taille", "equipe"
  )
  expect_true(is.list(res))
  expect_true(is.numeric(res$score_global))
  expect_gte(res$n_criteres, 5)
  expect_match(res$classification, "EXCELLENT|BON|ACCEPTABLE|PROBLÉMATIQUE")
})
