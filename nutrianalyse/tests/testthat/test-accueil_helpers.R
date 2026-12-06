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

test_that("accueil_normalize_region translittère et compacte les libellés", {
  expect_equal(accueil_normalize_region("Côte-d'Ivoire"), "cotedivoire")
  expect_equal(accueil_normalize_region("  Centre Est  "), "centreest")
  expect_true(is.na(accueil_normalize_region(NA)))
})

test_that("accueil_match_gadm_regions gère exact, VARNAME et absence", {
  sf_obj <- data.frame(
    NAME_1 = c("Nord", "Sud", "Centre-Est"),
    VARNAME_1 = c(NA, "South", "Centre Est"),
    stringsAsFactors = FALSE
  )
  expect_equal(
    accueil_match_gadm_regions(c("nord", "SUD", "Centre Est", "Inconnu"), sf_obj),
    c("Nord", "Sud", "Centre-Est", NA_character_)
  )
  expect_equal(
    accueil_match_gadm_regions(c("Nordville"), sf_obj),
    "Nord"
  )
})

test_that("accueil_build_crosstab produit détail, sous-total et total", {
  d <- data.frame(
    rcsi_cat = rep(c("Pas/Peu de coping", "Coping moyen",
                     "Coping élevé (≥19)"), each = 2),
    fcs_cat  = rep(c("Pauvre (<21)", "Limite (21-35)", "Acceptable (>35)"), 2),
    region   = rep(c("Nord", "Sud"), each = 3),
    stringsAsFactors = FALSE
  )

  ct <- accueil_build_crosstab(d, "region")
  expect_equal(nrow(ct), 9)
  expect_true(all(c("n_P", "n_L", "n_A", "pct_P", "is_subtotal",
                    "is_dblvuln") %in% names(ct)))
  expect_equal(sum(ct$is_subtotal == 2L), 1L)
  expect_equal(ct$N_grp[ct$is_subtotal == 2L], nrow(d))
  expect_equal(ct$Total_n[ct$is_subtotal == 2L], nrow(d))
  expect_equal(ct$is_dblvuln[ct$rcsi_cat == "Coping élevé (≥19)"], c(1L, 1L))
  expect_equal(ct$pct_T[ct$is_subtotal == 2L], 100)

  seul <- accueil_build_crosstab(d, NULL)
  expect_equal(nrow(seul), 5)
  expect_true(all(seul$.grp %in% c("Ensemble", "► TOTAL GÉNÉRAL")))
  expect_null(accueil_build_crosstab(d[, c("region"), drop = FALSE], "region"))
})

test_that("accueil_agg_cat_by_grp ventile à 100 % par groupe", {
  d <- data.frame(
    grp = rep(c("A", "B"), each = 4),
    cat = c("x", "x", "y", "z", "x", "y", "y", "z"),
    stringsAsFactors = FALSE
  )
  res <- accueil_agg_cat_by_grp(d, "cat", "grp")
  expect_true("cat" %in% names(res))
  expect_equal(sort(unique(res$grp)), c("A", "B"))
  expect_equal(as.numeric(tapply(res$pct, res$grp, sum)), c(100, 100))
  expect_null(accueil_agg_cat_by_grp(d, "absente", "grp"))
})

test_that("accueil_build_report_data calcule KPI, croisement et Chi²", {
  set.seed(3)
  n <- 40
  d <- data.frame(
    .fcs  = sample(0:60, n, replace = TRUE),
    .rcsi = sample(0:30, n, replace = TRUE),
    .hdds = sample(0:12, n, replace = TRUE),
    .hhs  = sample(0:6, n, replace = TRUE),
    region = rep(c("Nord", "Sud"), each = n / 2),
    round  = rep(c("R1", "R2"), length.out = n),
    stringsAsFactors = FALSE
  )
  d$fcs_cat <- ifelse(d$.fcs < 21, "Pauvre (<21)",
                      ifelse(d$.fcs <= 35, "Limite (21-35)", "Acceptable (>35)"))
  d$rcsi_cat <- ifelse(d$.rcsi < 5, "Pas/Peu de coping",
                       ifelse(d$.rcsi < 19, "Coping moyen", "Coping élevé (≥19)"))
  d$hdds_cat <- ifelse(d$.hdds <= 3, "Faible diversité (≤3)",
                       ifelse(d$.hdds <= 5, "Diversité moyenne (4-5)",
                              "Bonne diversité (≥6)"))

  rpt <- accueil_build_report_data(
    d, list(region = "region", survey = "round"), pays = "Testland"
  )
  expect_equal(rpt$n_total, n)
  expect_equal(rpt$pays, "Testland")
  expect_true(rpt$has_fcs)
  expect_true(rpt$has_rcsi)
  expect_true(rpt$has_hdds)
  expect_true(rpt$has_temporal)
  expect_s3_class(rpt$crosstab_disp, "data.frame")
  expect_equal(nrow(rpt$crosstab_disp), 9)
  expect_false(is.null(rpt$fcs_cat_by_grp))
  expect_false(is.null(rpt$temporal_fcs))
  expect_true(rpt$n_dv >= 0)
  if (!is.null(rpt$chi2_pval)) {
    expect_true(rpt$chi2_pval >= 0 && rpt$chi2_pval <= 1)
    expect_true(rpt$cramer_v >= 0)
  }
  expect_null(accueil_build_report_data(d[0, ], list(region = "region", survey = "round")))

  minimal <- d[, c(".fcs", "region"), drop = FALSE]
  rpt_min <- accueil_build_report_data(
    minimal, list(region = "region", survey = NULL), pays = ""
  )
  expect_true(rpt_min$has_fcs)
  expect_false(rpt_min$has_rcsi)
  expect_equal(rpt_min$n_dv, 0L)
  expect_null(rpt_min$crosstab_disp)
})

test_that("accueil_build_dv_map apparie les unités et gère GADM absent", {
  d <- data.frame(
    region = rep(c("Nord", "Sud"), each = 3),
    rcsi_cat = rep(c("Coping élevé (≥19)", "Coping moyen",
                     "Pas/Peu de coping"), 2),
    fcs_cat  = rep(c("Pauvre (<21)", "Limite (21-35)", "Acceptable (>35)"), 2),
    stringsAsFactors = FALSE
  )
  fake_sf <- sf::st_sf(
    NAME_1 = c("Nord", "Sud"),
    geometry = sf::st_sfc(
      sf::st_polygon(list(rbind(c(0, 0), c(1, 0), c(1, 1), c(0, 1), c(0, 0)))),
      sf::st_polygon(list(rbind(c(2, 0), c(3, 0), c(3, 1), c(2, 1), c(2, 0)))),
      crs = 4326
    )
  )
  geo <- list(country_code = "TST", country_name = "Testland")

  res <- accueil_build_dv_map(
    d, list(region = "region", dept = NULL), geo, 1L,
    load_gadm = function(country_code, level = 1L, ...) fake_sf
  )
  expect_equal(nrow(res$sf), 2)
  expect_equal(res$n_matched, 2)
  expect_equal(res$n_survey, 2)
  expect_null(res$error)
  expect_true("pct_dv" %in% names(res$sf))

  absent <- accueil_build_dv_map(
    d, list(region = "region", dept = NULL), geo, 1L,
    load_gadm = function(country_code, level = 1L, ...) NULL
  )
  expect_equal(absent$error, "gadm_unavailable")
  expect_null(absent$sf)

  expect_null(accueil_build_dv_map(d, list(region = "region"), NULL, 1L,
                                   load_gadm = function(...) fake_sf))
  expect_null(accueil_build_dv_map(d[, "region", drop = FALSE],
                                   list(region = "region"), geo, 1L,
                                   load_gadm = function(...) fake_sf))
})
