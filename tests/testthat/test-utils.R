# =============================================================================
# tests/testthat/test-utils.R
# Tests unitaires complets pour R/utils.R
# =============================================================================

# ── %||% ─────────────────────────────────────────────────────────────────────

test_that("%||% retourne la valeur de droite si gauche est NULL", {
  expect_equal(NULL %||% "default", "default")
  expect_equal(NULL %||% 42L,       42L)
  expect_equal(NULL %||% NULL,      NULL)
})

test_that("%||% retourne la valeur de gauche si non-NULL", {
  expect_equal("value" %||% "default", "value")
  expect_equal(0       %||% 10,        0)       # 0 n'est pas NULL
  expect_equal(FALSE   %||% TRUE,      FALSE)   # FALSE n'est pas NULL
  expect_equal(NA      %||% "fallback", NA)      # NA n'est pas NULL
})

# ── fmt_nombre ────────────────────────────────────────────────────────────────

test_that("fmt_nombre formate les entiers avec séparateurs", {
  expect_equal(fmt_nombre(1000),    "1,000")
  expect_equal(fmt_nombre(1000000), "1,000,000")
  expect_equal(fmt_nombre(0),       "0")
})

test_that("fmt_nombre gère NA et NULL", {
  expect_equal(fmt_nombre(NA),   "N/A")
  expect_equal(fmt_nombre(NULL), "N/A")
})

test_that("fmt_nombre ajoute le suffixe", {
  expect_equal(fmt_nombre(500, suffix = " cas"), "500 cas")
})

test_that("stats_desc calcule les statistiques de base", {
  s <- stats_desc(c(1, 2, 3, 4, 5))
  expect_equal(s$n,       5)
  expect_equal(s$moyenne, 3)
  expect_equal(s$mediane, 3)
  expect_equal(s$min,     1)
  expect_equal(s$max,     5)
})

test_that("stats_desc ignore les NA", {
  s <- stats_desc(c(1, NA, 3, NA, 5))
  expect_equal(s$n,       3)
  expect_equal(s$moyenne, 3)
})

test_that("stats_desc retourne des NA sur vecteur vide ou tout-NA", {
  s1 <- stats_desc(c())
  expect_equal(s1$n, 0)
  expect_true(is.na(s1$moyenne))

  s2 <- stats_desc(c(NA, NA))
  expect_equal(s2$n, 0)
})

test_that("stats_desc retourne les bons quartiles", {
  s <- stats_desc(1:100)
  # quantile() retourne un vecteur nommé ; unname() pour comparer valeurs seules
  expect_equal(unname(s$q25), 25.75)
  expect_equal(unname(s$q75), 75.25)
})

# ── test_normalite ────────────────────────────────────────────────────────────

test_that("test_normalite retourne p_value et booléen normal", {
  set.seed(8831)
  res <- test_normalite(rnorm(100))
  expect_type(res$p_value, "double")
  expect_type(res$normal,  "logical")
})

test_that("test_normalite accepte un grand échantillon sans erreur", {
  set.seed(1234)
  res <- test_normalite(rnorm(10000))
  expect_false(is.na(res$p_value))
  expect_match(res$message, "sous-échantillon")
})

test_that("test_normalite retourne NA sur échantillon trop petit", {
  res <- test_normalite(c(1, 2))
  expect_true(is.na(res$normal))
  expect_match(res$message, "trop petit")
})

test_that("test_normalite gère le vecteur vide", {
  res <- test_normalite(c())
  expect_true(is.na(res$normal))
})
