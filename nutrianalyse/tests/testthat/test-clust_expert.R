# Tests des moteurs experts du clustering : ARI, qualité, rééchantillonnage,
# stabilité bootstrap et garde-fous.
library(dplyr)
source("../../utils.R", chdir = TRUE)
source("../../mod_expert_helpers.R", chdir = TRUE)

test_that("expert_ari couvre identité, relabellisation et indépendance", {
  expect_equal(expert_ari(c(1, 1, 2, 2), c(1, 1, 2, 2)), 1)
  expect_equal(expert_ari(c(1, 1, 2, 2), c(2, 2, 1, 1)), 1)
  expect_equal(expert_ari(c(1, 1, 2, 2), c(1, 2, 1, 2)), -0.5)
  expect_true(is.na(expert_ari(1, 1)))
})

test_that("expert_quality mesure complétude, extrêmes et négatifs", {
  d <- data.frame(
    num = c(1, 2, 2, 3, 3, 4, 100, -5, NA, 2),
    cat = c("A", "A", "", "B", NA, "B", " ", "A", "B", "A"),
    stringsAsFactors = FALSE
  )
  q <- expert_quality(d, c("num", "cat"))

  expect_equal(nrow(q), 2)
  num <- q[q$Variable == "num", ]
  expect_equal(c(num$N, num$`N valides`, num$Manquants), c(10, 9, 1))
  expect_equal(num$`% manquants`, 10)
  expect_gte(num$`Valeurs extrêmes (3 IQR)`, 1)
  expect_equal(num$`Valeurs négatives`, 1)

  cat_row <- q[q$Variable == "cat", ]
  expect_equal(c(cat_row$`N valides`, cat_row$Manquants), c(7, 3))
  expect_equal(cat_row$Modalités, 2)

  expect_equal(nrow(expert_quality(d, character(0))), 0)
})

test_that("expert_recluster reproduit CAH et DBSCAN", {
  set.seed(11)
  d <- rbind(
    matrix(rnorm(60, mean = -3, sd = 0.3), ncol = 2),
    matrix(rnorm(60, mean = 3, sd = 0.3), ncol = 2)
  )
  ds <- scale(d)

  cl_h <- expert_recluster(ds, "hclust", k = 2)
  expect_equal(cl_h, cutree(hclust(dist(ds), method = "ward.D2"), k = 2))

  skip_if_not_installed("dbscan")
  cl_db <- expert_recluster(ds, "dbscan", k = 2, eps = 0.5)
  expect_equal(cl_db, dbscan::dbscan(ds, eps = 0.5, minPts = 5)$cluster)

  expect_null(expert_recluster(matrix(NA_real_, nrow = 20, ncol = 2), "kmeans", 3))
})

test_that("expert_bootstrap_stability est seedé et cohérent", {
  set.seed(12)
  d <- rbind(
    matrix(rnorm(40, mean = -2, sd = 0.4), ncol = 2),
    matrix(rnorm(40, mean = 2, sd = 0.4), ncol = 2)
  )
  ds <- scale(d)
  set.seed(2026)
  cl <- kmeans(ds, centers = 2, nstart = 25)$cluster

  st1 <- expert_bootstrap_stability(ds, cl, "kmeans", 2, B = 20)
  st2 <- expert_bootstrap_stability(ds, cl, "kmeans", 2, B = 20)

  expect_equal(st1$aris, st2$aris)
  expect_equal(st1$mean_ari, mean(st1$aris))
  expect_equal(st1$sd_ari, sd(st1$aris))
  expect_equal(st1$B, 20)
  expect_true(st1$mean_ari > 0.8)

  expect_null(expert_bootstrap_stability(ds[1:4, , drop = FALSE], 1:4,
                                         "kmeans", 2, B = 5))
  expect_null(expert_bootstrap_stability(ds, 1:3, "kmeans", 2, B = 5))
})
