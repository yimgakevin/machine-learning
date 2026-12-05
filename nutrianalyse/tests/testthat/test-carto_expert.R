# Tests du moteur expert cartographique : lissage EB, IPC, forest, inégalités,
# profil temporel. Gi* est déjà couvert par test-lot1_fiabilite.R.

source("../../utils.R", chdir = TRUE)
source("../../module_carto_expert.R", chdir = TRUE)
suppressPackageStartupMessages(library(plotly))
suppressPackageStartupMessages(library(leaflet))

test_that("calc_eb_smoothing lisse vers la moyenne globale et gère les totaux nuls", {
  eb <- calc_eb_smoothing(c(10, 20, 30), c(100, 100, 100))

  expect_s3_class(eb, "tbl_df")
  expect_equal(nrow(eb), 3)
  expect_equal(unique(eb$p_global), 20)
  expect_equal(eb$prev_brute, c(10, 20, 30))
  expect_equal(eb$prev_lissee, c(11.6, 20, 28.4))
  expect_equal(eb$poids_w, rep(0.84, 3))
  expect_equal(eb$shrinkage, rep(16, 3))
  expect_true(all(eb$ic_lo >= 0 & eb$ic_hi <= 100))
  expect_true(all(eb$ic_lo <= eb$prev_lissee & eb$prev_lissee <= eb$ic_hi))

  # Prévalences identiques : variance inter-zones nulle, aucun lissage.
  eb_same <- calc_eb_smoothing(c(10, 20, 30), c(50, 100, 150))
  expect_equal(eb_same$prev_lissee, rep(20, 3))
  expect_equal(eb_same$poids_w, rep(0, 3))

  eb0 <- calc_eb_smoothing(c(5, 10), c(0, 100))
  expect_false(anyNA(eb0$prev_lissee))
  expect_equal(eb0$poids_w[1], 0)

  expect_error(calc_eb_smoothing(1, 100), "Au moins 2 zones")
})

test_that("calc_ipc_by_zone classe les phases et agrège par zone", {
  d <- data.frame(
    zone = rep(c("A", "B"), each = 3),
    FCS_score = c(10, 10, 10, 50, 50, 50)
  )
  res <- calc_ipc_by_zone(d, "zone")

  expect_equal(nrow(res), 2)
  a <- res[res$Zone == "A", ]
  b <- res[res$Zone == "B", ]
  expect_equal(a$phase_dominante, 4L)
  expect_equal(a$pct_phase3plus, 100)
  expect_equal(b$phase_dominante, 1L)
  expect_equal(b$pct_phase3plus, 0)
  expect_equal(a$phase_label, "Phase 4")
  expect_true(all(grepl("^Phase [1-5]$", res$phase_label)))
})

test_that("calc_ipc_by_zone avertit quand aucun indicateur n'est présent", {
  d <- data.frame(zone = c("A", "A", "B"), autre = 1:3)
  expect_warning(
    res <- calc_ipc_by_zone(d, "zone"),
    "Aucune colonne indicateur"
  )
  expect_true(all(res$phase_dominante == 1L))
})

test_that("calc_forest_data calcule les IC Wilson et la classification OMS", {
  d <- data.frame(
    zone = rep(c("A", "B", "C"), each = 10),
    GAM = c(rep(1, 2), rep(0, 8), rep(1, 1), rep(0, 9), rep(0, 10))
  )
  res <- calc_forest_data(d, "zone", "GAM", "GAM")

  expect_equal(res$n, c(10, 10, 10))
  expect_equal(res$cas, c(2, 1, 0))
  expect_equal(res$prev, c(20, 10, 0))
  expect_true(all(res$ic_lo <= res$prev & res$prev <= res$ic_hi))
  expect_match(res$oms_class[res$Zone == "A"], "Critique")
  expect_match(res$oms_class[res$Zone == "B"], "Sérieux")
  expect_match(res$oms_class[res$Zone == "C"], "Acceptable")
  expect_true(all(res$indicateur == "GAM"))
})

test_that("les indices d'inégalité spatiale sont exacts et robustes aux NA", {
  expect_equal(calc_spatial_gini(c(10, 10, 10)), 0)
  expect_equal(calc_spatial_gini(c(0, 10)), 0.5)
  expect_equal(calc_theil_index(c(10, 10, 10)), 0)
  expect_equal(calc_spatial_cv(c(10, 10)), 0)
  expect_equal(calc_spatial_cv(c(10, 20)), 47.14)
  expect_equal(calc_range_ratio(c(0, 5, 20)), 4)

  expect_equal(calc_spatial_gini(c(NA, 5, 15)), calc_spatial_gini(c(5, 15)))
  expect_true(is.na(calc_spatial_gini(5)))
  expect_true(is.na(calc_theil_index(c(0, 0))))
  expect_true(is.na(calc_range_ratio(c(1, NA))))

  tbl <- calc_spatial_inequality(c(5, 10, 15))
  expect_equal(nrow(tbl), 8)
  expect_equal(tbl$Valeur[tbl$Indice == "Gini"], calc_spatial_gini(c(5, 10, 15)))
  expect_equal(tbl$Valeur[tbl$Indice == "Ratio Max/Min"], 3)
  expect_true(all(nzchar(tbl$Interpretation[1:5])))
})

test_that("calc_temporal_comparison calcule variations et tendances", {
  d <- data.frame(
    zone = rep(c("A", "B", "C"), each = 40),
    round = rep(rep(c(1, 2), each = 20), 3),
    GAM = c(
      rep(1, 2), rep(0, 18), rep(1, 5), rep(0, 15),   # A : 10% -> 25%
      rep(1, 4), rep(0, 16), rep(1, 4), rep(0, 16),   # B : stable
      rep(1, 10), rep(0, 10), rep(1, 4), rep(0, 16)   # C : 50% -> 20%
    )
  )
  res <- calc_temporal_comparison(d, "zone", "GAM", "round")

  expect_equal(nrow(res), 6)
  expect_true(all(is.na(res$variation[res$tendance == "Baseline"])))
  a2 <- res[res$Zone == "A" & res$Round == 2, ]
  expect_equal(a2$variation, 15)
  expect_equal(a2$variation_pct, 150)
  expect_match(a2$tendance, "D\u00e9t\u00e9rioration")
  b2 <- res[res$Zone == "B" & res$Round == 2, ]
  expect_match(b2$tendance, "Stable")
  c2 <- res[res$Zone == "C" & res$Round == 2, ]
  expect_match(c2$tendance, "Am\u00e9lioration")
})

test_that("les graphiques experts se rendent sans erreur", {
  eb <- calc_eb_smoothing(c(10, 20, 30), c(100, 100, 100))
  expect_s3_class(plot_eb_comparison(eb, c("A", "B", "C")), "plotly")

  forest <- calc_forest_data(
    data.frame(zone = rep(c("A", "B"), each = 10),
               GAM = c(rep(1, 2), rep(0, 8), rep(0, 10))),
    "zone", "GAM"
  )
  expect_s3_class(suppressWarnings(plot_forest(forest)), "plotly")

  temp <- calc_temporal_comparison(
    data.frame(
      zone = rep(c("A", "B"), each = 20),
      round = rep(rep(c(1, 2), each = 10), 2),
      GAM = c(rep(1, 2), rep(0, 8), rep(1, 4), rep(0, 6),
              rep(1, 3), rep(0, 7), rep(1, 3), rep(0, 7))
    ),
    "zone", "GAM", "round"
  )
  expect_s3_class(plot_temporal_heatmap(temp), "plotly")

  agg <- data.frame(
    Zone = c("A", "B"),
    GAM = c(10, 20), SAM = c(2, 5), Stunting = c(30, 40)
  )
  expect_s3_class(
    plot_regional_profile(agg, "A", c("GAM", "SAM", "Stunting")),
    "plotly"
  )
  expect_s3_class(plot_regional_profile(agg, "Inconnue", "GAM"), "plotly")
})

test_that("les cartes leaflet Getis-Ord et IPC se rendent", {
  carre <- function(x0) {
    sf::st_polygon(list(rbind(
      c(x0, 0), c(x0 + 1, 0), c(x0 + 1, 1), c(x0, 1), c(x0, 0)
    )))
  }
  grid <- sf::st_sf(
    id = c("A", "B"),
    geometry = sf::st_sfc(carre(0), carre(1))
  )

  gi <- data.frame(
    id = c("A", "B"),
    value = c(22, 8),
    Gi_z = c(2.6, 0.4),
    p_value = c(0.01, 0.50),
    p_adj = c(0.02, 0.50),
    gi_class = c("Hotspot fort", "Non significatif"),
    gi_color = c("#8b0000", "#cccccc")
  )
  expect_s3_class(plot_getis_ord_map(grid, gi, "id"), "leaflet")

  ipc <- calc_ipc_by_zone(
    data.frame(
      zone = rep(c("A", "B"), each = 3),
      FCS_score = c(10, 10, 10, 50, 50, 50)
    ),
    "zone"
  )
  expect_s3_class(plot_ipc_map(grid, ipc, "id"), "leaflet")
})
