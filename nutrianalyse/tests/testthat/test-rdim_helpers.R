# Helpers purs de la réduction de dimension : bâton brisé et extraction des
# coordonnées variables/individus pour PCA, MCA, FAMD et AFC.

source("../../utils.R", chdir = TRUE)
source("../../mod_rdim_helpers.R", chdir = TRUE)

mock_mat <- function(values, rows = c("v1", "v2", "v3")) {
  matrix(values, nrow = length(rows),
         dimnames = list(rows, c("Dim.1", "Dim.2")))
}

test_that("rdim_broken_stick décroît et somme à 100", {
  bs <- rdim_broken_stick(3)
  expect_length(bs, 3)
  expect_true(all(diff(bs) < 0))
  expect_equal(sum(bs), 100, tolerance = 1e-8)
  expect_equal(bs[1], 100 * (1 + 1 / 2 + 1 / 3) / 3, tolerance = 1e-8)
})

test_that("rdim_var_info extrait les variables d'une ACP", {
  r <- list(var = list(
    coord   = mock_mat(1:6),
    cos2    = mock_mat(7:12),
    contrib = mock_mat(13:18)
  ))
  out <- rdim_var_info(r, "pca")
  expect_equal(dim(out$coord), c(3, 2))
  expect_equal(out$coord$Dim.1, c(1, 2, 3))
  expect_equal(out$cos2$Dim.1, c(7, 8, 9))
  expect_equal(out$contrib$Dim.1, c(13, 14, 15))
  expect_null(rdim_var_info(list(), "pca"))
})

test_that("rdim_var_info combine quantitatives et qualitatives en FAMD", {
  qn <- list(coord = mock_mat(1:6), cos2 = mock_mat(7:12),
             contrib = mock_mat(13:18))
  ql <- list(coord = mock_mat(21:26), cos2 = mock_mat(27:32),
             contrib = mock_mat(33:38))
  out <- rdim_var_info(list(quanti.var = qn, quali.var = ql), "famd")
  expect_equal(nrow(out$coord), 6)
  expect_equal(out$coord$.var_type, rep(c("quanti", "quali"), each = 3))
  expect_equal(nrow(out$quanti_coord), 3)
  expect_equal(nrow(out$quali_coord), 3)
})

test_that("rdim_ind_info et rdim_ca_both gèrent les individus et l'AFC", {
  r <- list(ind = list(coord = mock_mat(1:6), cos2 = mock_mat(7:12)))
  ind <- rdim_ind_info(r, "pca")
  expect_equal(dim(ind$coord), c(3, 2))
  expect_equal(ind$cos2$Dim.2, c(10, 11, 12))

  afc <- list(
    row = list(coord = matrix(1:4, nrow = 2,
             dimnames = list(c("r1", "r2"), c("Dim.1", "Dim.2")))),
    col = list(coord = matrix(5:8, nrow = 2,
             dimnames = list(c("c1", "c2"), c("Dim.1", "Dim.2"))))
  )
  both <- rdim_ca_both(afc)
  expect_equal(nrow(both), 4)
  expect_equal(sort(unique(both$Type)), c("Colonne", "Ligne"))
  expect_null(rdim_ca_both(list()))
})
