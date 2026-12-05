# Tests des fonctions restantes du moteur d'analyse spatiale sourcé par
# module_carto_v2.R. LISA et Gi* sont déjà couverts par test-lot1_fiabilite.R.

source("../../utils.R", chdir = TRUE)
source("../../spatial_analysis_engine.R", chdir = TRUE)

make_grid <- function(gam = c(10, 11, 12, 9, 10, 11, 8, 9, 30),
                      haz = NULL, waz = NULL, muac = NULL) {
  carre <- sf::st_polygon(list(rbind(c(0, 0), c(3, 0), c(3, 3), c(0, 3), c(0, 0))))
  grille <- sf::st_make_grid(sf::st_sfc(carre), n = c(3, 3))
  sf::st_sf(
    id = seq_along(grille),
    GAM = gam,
    HAZ = if (is.null(haz)) rev(gam) else haz,
    WAZ = if (is.null(waz)) gam / 2 else waz,
    MUAC_GAM = if (is.null(muac)) gam / 3 else muac,
    geometry = grille
  )
}

test_that("calc_morans_i renvoie les statistiques et gère les cas limites", {
  res <- calc_morans_i(make_grid(), "GAM")

  expect_true(is.numeric(res$I_value))
  expect_true(is.numeric(res$p_value))
  expect_true(res$p_value >= 0 && res$p_value <= 1)
  expect_true(is.logical(res$significant))
  expect_true(nzchar(res$interpretation))
  expect_true(is.numeric(res$expected))
  expect_true(is.numeric(res$variance))

  expect_error(calc_morans_i(make_grid()[1:3, ], "GAM"), "moins de 4 zones")
})

test_that("rank_hotspots ne garde que les hotspots significatifs", {
  lisa <- data.frame(
    id = c("A", "B", "C", "D", "E"),
    value = c(35, 22, 16, 40, 10),
    Ii = c(1.2, 0.9, 0.5, 2.0, 0.1),
    p_value = c(0.01, 0.02, 0.03, 0.04, 0.20),
    significant = c(TRUE, TRUE, TRUE, TRUE, FALSE),
    lisa_class = c("Hotspot (H-H)", "Hotspot (H-H)", "Hotspot (H-H)",
                   "Outlier (H-L)", "Non-significatif")
  )
  res <- rank_hotspots(lisa)

  expect_equal(res$id, c("A", "B", "C"))
  expect_equal(res$rank, 1:3)
  expect_equal(res$priority, c(
    "CRITIQUE - Action immédiate",
    "SÉRIEUX - Action rapide",
    "MONTRER - Surveillance renforcée"
  ))
  expect_equal(res$priority_color, c("#8b0000", "#d32f2f", "#ff6f00"))
})

test_that("prepare_radar_data compare une région à la moyenne nationale", {
  grid <- make_grid()

  res <- prepare_radar_data(grid, c("GAM", "HAZ"), region_id = 1)
  expect_equal(res$indicator, c("GAM", "HAZ"))
  expect_equal(res$region, c(grid$GAM[1], grid$HAZ[1]))
  expect_equal(res$national, colMeans(as.data.frame(grid)[, c("GAM", "HAZ")]))
  expect_equal(res$difference, res$region - res$national)

  nat <- prepare_radar_data(grid, c("GAM", "HAZ"))
  expect_false("region" %in% names(nat))
  expect_equal(nat$national, res$national)

  absente <- prepare_radar_data(grid, c("GAM", "HAZ"), region_id = 999)
  expect_true(all(is.na(absente$region)))
  expect_true(all(is.na(absente$difference)))
})

test_that("calc_correlation_matrix et calc_distance_matrix sont cohérentes", {
  grid <- make_grid()
  grid$HAZ <- grid$GAM * 2

  corr <- calc_correlation_matrix(grid, c("GAM", "HAZ"))
  expect_equal(dim(corr), c(2L, 2L))
  expect_equal(unname(diag(corr)), c(1, 1))
  expect_equal(unname(corr["GAM", "HAZ"]), 1)

  dist <- calc_distance_matrix(grid)
  expect_equal(dim(dist), c(9L, 9L))
  expect_true(isSymmetric(dist))
  expect_equal(unname(diag(dist)), rep(0, 9))
})

test_that("spatial_clustering ajoute clusters, noms et couleurs", {
  grid <- make_grid()

  res <- spatial_clustering(grid, c("GAM", "HAZ", "WAZ"), k = 3)

  expect_s3_class(res, "sf")
  expect_true(all(c("cluster", "cluster_name", "cluster_color") %in% names(res)))
  expect_s3_class(res$cluster, "factor")
  expect_equal(nlevels(res$cluster), 3L)
  expect_true(all(grepl("^Cluster [123]: ", res$cluster_name)))
  expect_true(all(grepl("^#", res$cluster_color)))
})

test_that("spatial_anova teste les différences entre clusters", {
  grid <- make_grid()
  grid$cluster <- factor(rep(c("A", "B", "C"), each = 3))

  res <- spatial_anova(grid, "GAM")

  expect_true(is.numeric(res$f_statistic))
  expect_true(is.numeric(res$p_value))
  expect_true(res$p_value >= 0 && res$p_value <= 1)
  expect_true(is.logical(res$significant))
  expect_true(nzchar(res$interpretation))
})
