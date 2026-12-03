# Helpers purs du tableau de bord Accueil : tri des rounds, agrégation
# temporelle avec IC 95 % et palette des séries.

source("../../mod_accueil_helpers.R", chdir = TRUE)

test_that("accueil_sort_rounds trie les rounds numériques puis alphabétiques", {
  expect_equal(accueil_sort_rounds(c("R10", "R2", "R1")),
               c("R1", "R2", "R10"))
  expect_equal(accueil_sort_rounds(c("Round 3", "Round 1", "Round 2")),
               c("Round 1", "Round 2", "Round 3"))
  expect_equal(accueil_sort_rounds(c("Baseline", "Endline", "Baseline")),
               c("Baseline", "Endline"))
})

test_that("accueil_temporal_agg agrège par round et par groupe avec IC", {
  d <- data.frame(
    round = c("R2", "R2", "R10", "R10", "R1", "R1"),
    score = c(1, 3, 10, 14, 2, 4),
    grp = c("A", "A", "A", "A", "B", "B"),
    stringsAsFactors = FALSE
  )

  res <- accueil_temporal_agg(d, "round", "score", "grp")
  expect_equal(nrow(res), 3)
  expect_equal(levels(res$.round_chr), c("R1", "R2", "R10"))

  r2 <- res[res$.round_chr == "R2" & res$grp == "A", ]
  expect_equal(r2$mean_val, 2)
  expect_equal(r2$n, 2)
  expect_equal(r2$ci_lo, 2 - 1.96 * sqrt(2) / sqrt(2), tolerance = 1e-8)
  expect_equal(r2$ci_hi, 2 + 1.96 * sqrt(2) / sqrt(2), tolerance = 1e-8)

  global <- accueil_temporal_agg(d, "round", "score")
  expect_equal(nrow(global), 3)
  expect_equal(global$mean_val[global$.round_chr == "R10"], 12)
})

test_that("accueil_temporal_palette gère une ou plusieurs séries", {
  expect_equal(accueil_temporal_palette(1), "#0077B6")
  pal <- accueil_temporal_palette(4)
  expect_length(pal, 4)
  expect_equal(anyDuplicated(pal), 0L)
})
