# =============================================================================
# tests/testthat/test-metrics-senior.R
# Tests reels des fonctions vivantes de R/utils_metrics.R
# =============================================================================

source("../../R/utils_metrics.R", local = TRUE)

test_that("calculer_metriques_classification retourne les 7 metriques attendues", {
  y_actual <- c(1, 1, 1, 1, 0, 0, 0, 0, 0, 0)
  y_prob   <- c(0.9, 0.8, 0.7, 0.6, 0.45, 0.4, 0.3, 0.2, 0.1, 0.05)

  m <- calculer_metriques_classification(y_actual, y_prob)

  expect_s3_class(m, "data.frame")
  expect_equal(nrow(m), 7L)
  expect_true(all(c("metrique", "valeur", "categorie", "sens") %in% names(m)))
  expect_true(all(m$categorie == "Classification"))
  expect_equal(m$valeur[m$metrique == "Précision (Accuracy)"], 1)
  expect_equal(m$valeur[m$metrique == "Sensibilité (Recall)"], 1)
  expect_equal(m$valeur[m$metrique == "Spécificité"], 1)
  expect_equal(m$valeur[m$metrique == "Précision (Pos. Pred)"], 1)
  expect_equal(m$valeur[m$metrique == "F1-Score"], 1)
  expect_equal(m$valeur[m$metrique == "AUC-ROC"], 1)
  expect_true(is.finite(m$valeur[m$metrique == "Log-Loss"]))
  expect_true(m$valeur[m$metrique == "Log-Loss"] > 0)
})

test_that("calculer_metriques_classification respecte le seuil", {
  y_actual <- c(1, 1, 0, 0)
  y_prob   <- c(0.6, 0.4, 0.6, 0.4)

  m50 <- calculer_metriques_classification(y_actual, y_prob, threshold = 0.5)
  expect_equal(m50$valeur[m50$metrique == "Précision (Accuracy)"], 0.5)

  m70 <- calculer_metriques_classification(y_actual, y_prob, threshold = 0.7)
  expect_equal(m70$valeur[m70$metrique == "Précision (Accuracy)"], 0.5)
  expect_equal(m70$valeur[m70$metrique == "Sensibilité (Recall)"], 0)
})

test_that("les visualisations senior retournent des objets ggplot", {
  y_actual <- c(1, 1, 1, 0, 0, 0, 0, 0)
  y_prob   <- c(0.9, 0.6, 0.4, 0.5, 0.3, 0.2, 0.1, 0.05)

  p_roc <- suppressWarnings(plot_roc_senior(y_actual, y_prob))
  expect_s3_class(p_roc, "ggplot")

  p_cal <- plot_calibration_senior(y_actual, y_prob)
  expect_s3_class(p_cal, "ggplot")

  imp <- c(age = 0.4, temperature = 0.3, tpr = 0.2, district = 0.1)
  p_imp <- plot_importance_expert(imp)
  expect_s3_class(p_imp, "ggplot")
})
