# Tests du Lot 1 — fiabilité statistique
# Couvre : IC design-based, IC anémie, CV groupé sans fuite, correction BH
# des tests spatiaux locaux (LISA et Getis-Ord Gi*).
library(dplyr)
library(tidyr)
source("../../utils.R", chdir = TRUE)
source("../../module_anemie.R", chdir = TRUE)
source("../../module_predictif.R", chdir = TRUE)

test_that("survey_prev reste Wilson sans plan et devient design-based avec grappes", {
  skip_if_not_installed("survey")
  set.seed(1207)
  d <- data.frame(
    y       = rbinom(120, 1, 0.35),
    cluster = rep(seq_len(12), each = 10),
    w       = runif(120, 0.5, 2)
  )

  w <- survey_prev(d, "y", "Y")
  expect_equal(w$Methode, "Wilson")
  expect_true(is.na(w$DEFF))
  expect_equal(w$N, 120L)
  expect_lte(w$`IC bas (%)`, w$`Prév. (%)`)
  expect_gte(w$`IC haut (%)`, w$`Prév. (%)`)

  des <- survey_prev(d, "y", "Y", cluster = "cluster", weights = "w")
  expect_match(des$Methode, "Design-based")
  expect_true(is.finite(des$DEFF))
  expect_lte(des$`IC bas (%)`, des$`Prév. (%)`)
  expect_gte(des$`IC haut (%)`, des$`Prév. (%)`)
})

test_that("survey_prev ignore les valeurs manquantes au lieu de les compter 0", {
  d <- data.frame(y = c(1, 0, 1, NA, NA, 0, 1, 0, NA, 1))
  res <- survey_prev(d, "y", "Y")
  expect_equal(res$N, 7L)
  expect_equal(res$Cas, 4L)
  expect_equal(res$`Prév. (%)`, round(4 / 7 * 100, 2))
})

test_that("calc_anemia_prevalence renvoie un IC Wilson cohérent", {
  d <- data.frame(hb = c(7, 9, 11, 13, 14, NA, 12, 8, 10, 15))
  res <- calc_anemia_prevalence(d, "hb", population = "enfant_6_59")

  expect_equal(res$n_valid, 9)
  expect_equal(res$prev$N[1], 9L)
  expect_equal(res$total_anemia, res$prev$`Prév. (%)`[1])
  expect_lte(unname(res$total_anemia_ci["lower"]), res$total_anemia)
  expect_gte(unname(res$total_anemia_ci["upper"]), res$total_anemia)
  expect_equal(res$prev$Methode[1], "Wilson")
})

test_that("le CV groupé isole les grappes entre train et test", {
  set.seed(77)
  n_cl  <- 10
  n_per <- 20
  grp   <- rep(seq_len(n_cl), each = n_per)
  eff   <- rep(rnorm(n_cl, sd = 0.8), each = n_per)
  d <- data.frame(
    cluster = grp,
    x       = rnorm(n_cl * n_per),
    outcome = factor(ifelse(eff + rnorm(n_cl * n_per) > 0, "Oui", "Non"))
  )

  res <- run_predictive_pipeline(d, "outcome", "x", k_folds = 3,
                                 models = "glm", group = "cluster",
                                 allow_parallel = FALSE)

  expect_true(res$grouped_cv)
  expect_length(intersect(res$train_groups, res$test_groups), 0)
  expect_true(all(!as.character(res$group_train) %in% res$test_groups))
  expect_equal(length(unique(res$group_test)), res$n_test_groups)

  g_train <- as.character(res$group_train)
  y_train <- as.character(d$outcome[res$idx_train])
  for (idx in res$cv_folds) {
    held <- setdiff(seq_along(g_train), idx)
    expect_length(intersect(unique(g_train[idx]), unique(g_train[held])), 0)
    expect_true(all(c("Non", "Oui") %in% unique(y_train[idx])))
    expect_true(all(c("Non", "Oui") %in% unique(y_train[held])))
  }
})

test_that("les coordonnées simulées sont marquées et les exports le signalent", {
  skip_if_not_installed("sf")
  source("../../mod_advanced_geolocation.R", chdir = TRUE)

  d <- data.frame(.geo_lat = c(1, 2, 3), .geo_lon = c(1, 2, 3),
                  .geo_simule = c(TRUE, TRUE, TRUE))
  expect_true(geo_is_simulated(d))
  expect_equal(geo_suffix(d), "_SIMULE")
  g <- geo_sf(d)
  expect_s3_class(g, "sf")
  expect_true(all(g$simule))

  d2 <- data.frame(.geo_lat = 1, .geo_lon = 1, .geo_simule = FALSE)
  expect_false(geo_is_simulated(d2))
  expect_equal(geo_suffix(d2), "")
  expect_false(geo_sf(d2)$simule)
})

test_that("calc_lisa et calc_getis_ord corrigent les tests multiples (BH)", {
  skip_if_not_installed("sf")
  skip_if_not_installed("spdep")
  source("../../spatial_analysis_engine.R", chdir = TRUE)
  source("../../module_carto_expert.R", chdir = TRUE)

  carre <- sf::st_polygon(list(rbind(c(0, 0), c(3, 0), c(3, 3), c(0, 3), c(0, 0))))
  grille <- sf::st_make_grid(sf::st_sfc(carre), n = c(3, 3))
  grid <- sf::st_sf(
    id = seq_along(grille),
    value = c(10, 11, 12, 9, 10, 11, 8, 9, 30),
    geometry = grille
  )

  lisa <- calc_lisa(grid, "value", "id")
  expect_true(all(c("p_value", "p_adj", "significant_raw", "significant") %in%
                    names(lisa$results)))
  expect_true(all(lisa$results$p_adj >= lisa$results$p_value))
  expect_equal(lisa$results$significant, lisa$results$p_adj < 0.05)
  expect_true("p_adj" %in% names(lisa$sf_data))

  gi <- calc_getis_ord(grid, "value", "id")
  expect_true(all(c("p_value", "p_adj", "significant") %in% names(gi)))
  ok <- is.finite(gi$p_value) & is.finite(gi$p_adj)
  expect_true(any(ok))
  expect_true(all(gi$p_adj[ok] >= gi$p_value[ok]))
  expect_true(is.logical(gi$significant))
  expect_true(all(is.na(gi$gi_class) | gi$gi_class %in% c(
    "Hotspot fort", "Hotspot mod\u00e9r\u00e9", "Hotspot faible",
    "Coldspot fort", "Coldspot mod\u00e9r\u00e9", "Coldspot faible",
    "Non significatif")))
})
