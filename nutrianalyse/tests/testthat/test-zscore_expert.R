library(dplyr)
library(tibble)
library(plotly)
source("../../utils.R", chdir = TRUE)
source("../../module_zscore_oms.R", chdir = TRUE)
source("../../zscore_expert_engine.R", chdir = TRUE)

# ── Standardisation OMS de la taille ────────────────────────────────────────
test_that("standardiser_taille_oms applique la convention OMS dans les deux sens", {
  expect_equal(
    standardiser_taille_oms(c(80, 80, 80, 80), c(12, 24, 12, 24),
                            c("h", "h", "l", "l")),
    c(80.7, 80, 80, 79.3)
  )

  # Position inconnue ou absente : aucune conversion.
  expect_equal(
    standardiser_taille_oms(c(80, 80), c(12, 30), c(NA, NA)),
    c(80, 80)
  )

  # Repli historique : seule la mesure couchée après 24 mois est ajustée.
  expect_equal(
    standardiser_taille_oms(c(80, 80, 80), c(12, 24, 36), NULL,
                            ajust_couche = TRUE),
    c(80, 79.3, 79.3)
  )
})

test_that("normaliser_position_mesure reconnaît les codes et les libellés", {
  expect_equal(
    normaliser_position_mesure(c("1", "2", "Couché", "DEBOUT", "x", NA)),
    c("l", "h", "l", "h", NA, NA)
  )
})

# ── MUAC : bornes et synthèse Wilson ────────────────────────────────────────
test_that("calc_muac_class respecte les bornes 115/125/135", {
  expect_equal(
    calc_muac_class(c(114.9, 115, 124.9, 125, 134.9, 135, NA)),
    c("MAS (< 115mm)", "MAM (115–124mm)", "MAM (115–124mm)",
      "Risque (125–134mm)", "Risque (125–134mm)", "Normal (≥ 135mm)",
      NA_character_)
  )
})

test_that("calc_muac_summary calcule les prévalences et l'IC Wilson", {
  muac <- c(110, 120, 130, 140, NA)
  summ <- calc_muac_summary(muac)

  expect_equal(nrow(summ), 1)
  expect_equal(summ$N, 4)
  expect_equal(c(summ$N_MAS, summ$N_MAM, summ$N_MAG, summ$N_Risque, summ$N_Normal),
               c(1, 1, 2, 1, 1))
  expect_equal(c(summ$Pct_MAS, summ$Pct_MAM, summ$Pct_MAG),
               c(25, 25, 50))

  ci <- wilson_ci(2, 4)
  expect_equal(c(summ$MAG_CI_lo, summ$MAG_CI_hi),
               c(round(ci[["lower"]], 1), round(ci[["upper"]], 1)))
})

test_that("calc_muac_summary groupe sans perdre les NA", {
  summ <- calc_muac_summary(
    c(110, 120, 130, 140, NA),
    c("A", "A", "B", "B", "B")
  )

  expect_equal(nrow(summ), 2)
  a <- summ[summ$groupe == "A", ]
  b <- summ[summ$groupe == "B", ]
  expect_equal(c(a$N, a$N_MAG), c(2, 2))
  expect_equal(c(b$N, b$N_MAG), c(2, 0))
})

# ── Résumé des Z-scores ─────────────────────────────────────────────────────
test_that("resume_zscores restitue effectifs, moments et prévalences", {
  z <- c(-4, -2.5, -2, -1, 0, 1, 2, 2.5, 3, NA)
  d <- data.frame(WHZ_calc = z, HAZ_calc = z, WAZ_calc = z)
  tab <- resume_zscores(d)
  whz <- tab[tab$Indicateur == "WHZ", ]

  expect_equal(whz$N, 9)
  expect_equal(whz$Moyenne, round(mean(z, na.rm = TRUE), 3))
  expect_equal(whz$`Écart-type`, round(sd(z, na.rm = TRUE), 3))
  expect_equal(whz$`% < -3 SD`, round(100 * mean(z < -3, na.rm = TRUE), 1))
  expect_equal(whz$`% < -2 SD`, round(100 * mean(z < -2, na.rm = TRUE), 1))
  expect_equal(whz$`% > 2 SD`, round(100 * mean(z > 2, na.rm = TRUE), 1))
})

# ── Qualité experte : dix critères ──────────────────────────────────────────
test_that("calc_quality_score_expert agrège dix critères cohérents", {
  set.seed(7)
  n <- 40
  d <- data.frame(
    WHZ_calc = rnorm(n),
    HAZ_calc = rnorm(n),
    WAZ_calc = rnorm(n),
    age_mois = sample(6:59, n, replace = TRUE),
    sexe = rep(c("M", "F"), length.out = n)
  )
  q <- calc_quality_score_expert(d)

  expect_equal(nrow(q$criteria_scores), 10)
  expect_equal(q$score_global, round(mean(q$criteria_scores$Score), 1))
  expect_true(q$classification %in% c("Excellent", "Bon", "Acceptable", "Problématique"))
  expect_true(q$criteria_scores$Score[4] == 100)  # sex ratio équilibré
})

test_that("calc_quality_score_expert signale l'absence d'âge et un sexe unique", {
  d <- data.frame(
    WHZ_calc = c(-1, 0, 1, 2, -2, 0.5),
    HAZ_calc = rep(NA_real_, 6),
    WAZ_calc = rep(NA_real_, 6),
    sexe = rep("F", 6)
  )
  q <- calc_quality_score_expert(d)

  expect_equal(q$criteria_scores$Score[3], 100)
  expect_match(q$criteria_scores$Note[3], "pas de colonne âge")
  expect_equal(q$criteria_scores$Score[4], 50)
  expect_match(q$criteria_scores$Note[4], "M=0")
  expect_true(any(vapply(q$anomalies, function(a) grepl("Sex ratio", a$type),
                         logical(1))))
})

test_that("calc_quality_score_expert compare les SD entre équipes", {
  qdat <- data.frame(
    WHZ_calc = c(rep(c(-1, 1), 5), rep(c(-1, 1), 5)),
    HAZ_calc = rep(c(-0.5, 0.5), 10),
    WAZ_calc = rep(c(-0.5, 0.5), 10),
    age_mois = rep(24, 20),
    sexe = rep(c("M", "F"), 10),
    equipe = rep(c("A", "B"), each = 10)
  )
  hom <- calc_quality_score_expert(qdat, col_team = "equipe")
  expect_equal(hom$criteria_scores$Score[10], 100)
  expect_match(hom$criteria_scores$Note[10], "homogène")

  qdat$WHZ_calc[11:20] <- rep(c(-8, 8), 5)
  het <- calc_quality_score_expert(qdat, col_team = "equipe")
  expect_equal(het$criteria_scores$Score[10], 50)
  expect_match(het$criteria_scores$Note[10], "Hétérogène")
})

# ── Tranches d'âge ──────────────────────────────────────────────────────────
test_that("calc_zscore_by_age_group découpe en cinq tranches", {
  d <- data.frame(
    age_mois = c(6, 11, 12, 23, 24, 35, 36, 47, 48, 59),
    WHZ_calc = c(-3, -2, NA, 0, 1, 2, -1, 0, 1, -2),
    HAZ_calc = 0,
    WAZ_calc = 0
  )
  tab <- calc_zscore_by_age_group(d)

  expect_equal(nrow(tab), 5)
  expect_equal(sum(tab$N), 10)
  expect_equal(as.character(tab$age_group),
               c("6–11 mois", "12–23 mois", "24–35 mois",
                 "36–47 mois", "48–59 mois"))
  expect_equal(tab$WHZ_calc_pct_m2[1], 50)

  expect_null(calc_zscore_by_age_group(NULL))
  expect_null(calc_zscore_by_age_group(d[, "WHZ_calc", drop = FALSE]))
})

# ── Narratifs et rapport ────────────────────────────────────────────────────
test_that("gen_narrative_kpi applique les seuils OMS", {
  expect_match(gen_narrative_kpi("GAM", 15, 4, 11, 0, 1, 2, 100, 95), "CRITIQUE")
  expect_match(gen_narrative_kpi("HAZ", 40, 12, 28, -1, 1.2, 3, 100, 95), "CRITIQUE")
  expect_match(gen_narrative_kpi("WAZ", 30, 8, 22, -1, 1.1, 0, 100, 95), "CRITIQUE")
  expect_match(gen_narrative_kpi("GAM", 4.9, 0, 4.9, 0, 1, 0, 100, 95),
               "ACCEPTABLE")
})

test_that("gen_rapport_expert reprend prévalences, score et anomalies", {
  d <- data.frame(
    WHZ_calc = c(-3, -1, 0, 1, 2),
    HAZ_calc = c(-4, -3, 0, 1, 2),
    WAZ_calc = c(-2, -1, 0, 1, 2),
    age_mois = c(12, 18, 24, 36, 48),
    sexe = c("M", "F", "M", "F", "M")
  )
  quality <- list(
    score_global = 55,
    classification = "Problématique",
    criteria_scores = tibble(
      Critère = paste("Critère", 1:10),
      Score = rep(55, 10),
      Note = rep("test", 10),
      Sévérité = rep("Sérieux", 10)
    ),
    anomalies = list(list(type = "Test", interpretation = "Anomalie de test")),
    color = "#d32f2f"
  )

  rapport <- gen_rapport_expert(d, NULL, quality)
  expect_match(rapport, "Rapport Expert Z-scores OMS 2006", fixed = TRUE)
  expect_match(rapport, "**Score global : 55/100 (Problématique)**", fixed = TRUE)
  expect_match(rapport, "Anomalie de test", fixed = TRUE)
  expect_match(rapport, "Situation critique", fixed = TRUE)
})

# ── Graphiques MUAC : régression add_vline non exporté ──────────────────────
test_that("les graphiques MUAC et âge produisent des formes sans add_vline", {
  muac <- c(105, 110, 118, 122, 128, 132, 138, 142, 146, 150)
  grp <- rep(c("A", "B"), each = 5)
  whz <- c(-3, -2, -1, 0, 1, -2, -1, 0, 1, 2)

  p_dist <- plotly::plotly_build(plot_muac_distribution(muac, grp))
  expect_s3_class(p_dist, "plotly")
  expect_gte(length(p_dist$x$layout$shapes), 7)
  expect_true(any(vapply(p_dist$x$layout$annotations %||% list(),
                         function(a) grepl("MAS", a$text %||% ""), logical(1))))

  p_grp <- plotly::plotly_build(plot_muac_by_group(muac, grp))
  expect_s3_class(p_grp, "plotly")

  p_vs <- plotly::plotly_build(plot_muac_vs_whz(muac, whz, grp))
  expect_s3_class(p_vs, "plotly")
  expect_gte(length(p_vs$x$layout$shapes), 4)

  d_age <- data.frame(
    age_mois = c(6, 12, 24, 36, 48),
    WHZ_calc = c(-2, -1, 0, 1, 2)
  )
  p_age <- plotly::plotly_build(plot_zscore_by_age_group(d_age, "WHZ_calc"))
  expect_s3_class(p_age, "plotly")
  expect_gte(length(p_age$x$layout$shapes), 2)
})
