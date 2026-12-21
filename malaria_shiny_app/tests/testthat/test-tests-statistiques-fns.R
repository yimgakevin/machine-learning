# =============================================================================
# tests/testthat/test-tests-statistiques-fns.R
# Tests unitaires des fonctions run_* de mod_tests_statistiques.R
# (implémentations ajoutées : ancova, anova_rep, wilcoxon_paired, cochran_q,
# prop2 + câblage kendall). Données synthétiques à effet connu, seed fixée.
# =============================================================================

test_that("nouvelles fonctions de tests statistiques calculent une p-value", {
  racine <- getwd()
  for (i in 1:5) {
    if (file.exists(file.path(racine, "R", "mod_tests_statistiques.R"))) break
    racine <- dirname(racine)
  }
  skip_if_not(file.exists(file.path(racine, "R", "mod_tests_statistiques.R")))
  source(file.path(racine, "R", "utils.R"), encoding = "UTF-8")
  source(file.path(racine, "R", "mod_tests_statistiques.R"), encoding = "UTF-8")

  set.seed(7)
  d_ancova <- data.frame(
    y = rnorm(90, 10) + ifelse(rep(c("A", "B"), each = 45) == "B", 2, 0),
    grp = rep(c("A", "B"), each = 45), cov = rnorm(90))
  r1 <- run_ancova(d_ancova, "y", "grp", "cov")
  expect_null(r1$erreur); expect_lt(r1$p_value, 0.01)

  d_rep <- tidyr::crossing(sujet = paste0("S", 1:20), grp = c("A", "B", "C"))
  d_rep$y <- rnorm(nrow(d_rep), 10) + ifelse(d_rep$grp == "C", 1.5, 0)
  r2 <- run_anova_rep(d_rep, "y", "grp", "sujet")
  expect_null(r2$erreur); expect_lt(r2$p_value, 0.01)

  d_w <- data.frame(x = rnorm(30), y = rnorm(30, 0.6))
  r3 <- run_wilcoxon_paired(d_w, "x", "y")
  expect_null(r3$erreur); expect_lt(r3$p_value, 0.05)

  d_q <- tidyr::crossing(sujet = paste0("S", 1:40), cond = c("C1", "C2", "C3"))
  d_q$bin <- rbinom(nrow(d_q), 1, ifelse(d_q$cond == "C3", 0.6, 0.3))
  r4 <- run_cochran_q(d_q, "bin", "cond", "sujet")
  expect_null(r4$erreur); expect_lt(r4$p_value, 0.05)

  d_p <- data.frame(outcome = rbinom(100, 1, 0.4),
                    grp = rep(c("A", "B"), each = 50))
  r5 <- run_prop2(d_p, "outcome", "grp")
  expect_null(r5$erreur); expect_true(r5$p_value >= 0 && r5$p_value <= 1)

  d_c <- data.frame(x = rnorm(40), y = rnorm(40))
  r6 <- run_correlation(d_c, "x", "y", "kendall")
  expect_null(r6$erreur); expect_true(r6$p_value >= 0 && r6$p_value <= 1)
})
