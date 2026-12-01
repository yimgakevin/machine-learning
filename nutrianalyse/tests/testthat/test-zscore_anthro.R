library(dplyr)
library(tibble)
source("../../utils.R", chdir = TRUE)
source("../../module_zscore_oms.R", chdir = TRUE)

# Test de non-régression contre le package officiel de l'OMS.
# `anthro` arrondit les z-scores à deux décimales : la tolérance 0,01 absorbe
# cet arrondi tout en détectant une dérive des tables LMS.
skip_if_not_installed("anthro")

construire_cas <- function() {
  cas <- list()

  for (sexe in c("M", "F")) {
    hfa <- if (sexe == "M") HFA_BOYS else HFA_GIRLS
    wfa <- if (sexe == "M") WFA_BOYS else WFA_GIRLS
    wfl <- if (sexe == "M") WFL_BOYS else WFL_GIRLS
    wfh <- if (sexe == "M") WFH_BOYS else WFH_GIRLS

    # HAZ / WAZ : mois charnières et valeurs à ±2 écarts-types.
    for (a in c(0, 6, 12, 23, 24, 36, 59)) {
      hrow <- hfa[hfa$age == a, ]
      wrow <- wfa[wfa$age == a, ]
      for (k in c(-2, 0, 2)) {
        taille <- hrow$M * (1 + k * hrow$L * hrow$S)^(1 / hrow$L)
        poids  <- wrow$M * (1 + k * wrow$L * wrow$S)^(1 / wrow$L)
        cas[[length(cas) + 1]] <- data.frame(
          sexe = sexe, age = a, poids = poids, taille = taille,
          mesure = if (a < 24) "l" else "h"
        )
      }
    }

    # WHZ : bords de table et zone de recouvrement 65–110 cm.
    for (h in c(45, 45.5, 60, 75, 86.5, 87, 87.5, 90, 109.5, 110)) {
      row <- wfl[abs(wfl$length - h) < 1e-9, ]
      if (nrow(row) == 0) next
      for (k in c(-2, 0, 2)) {
        poids <- row$M * (1 + k * row$L * row$S)^(1 / row$L)
        cas[[length(cas) + 1]] <- data.frame(
          sexe = sexe, age = 12, poids = poids, taille = h, mesure = "l"
        )
      }
    }

    for (h in c(65, 65.5, 75, 87, 90, 110, 119.5, 120)) {
      row <- wfh[abs(wfh$height - h) < 1e-9, ]
      if (nrow(row) == 0) next
      for (k in c(-2, 0, 2)) {
        poids <- row$M * (1 + k * row$L * row$S)^(1 / row$L)
        cas[[length(cas) + 1]] <- data.frame(
          sexe = sexe, age = 24, poids = poids, taille = h, mesure = "h"
        )
      }
    }
  }

  bind_rows(cas)
}

construire_cas_extremes <- function() {
  cas <- list()

  for (sexe in c("M", "F")) {
    hfa <- if (sexe == "M") HFA_BOYS else HFA_GIRLS
    wfa <- if (sexe == "M") WFA_BOYS else WFA_GIRLS
    wfl <- if (sexe == "M") WFL_BOYS else WFL_GIRLS
    wfh <- if (sexe == "M") WFH_BOYS else WFH_GIRLS

    # Valeurs à ±3,5 et ±4 écarts-types : la zone où s'applique l'ajustement
    # SD23 de l'OMS pour les indicateurs pondéraux.
    for (a in c(0, 6, 12, 23, 24, 36, 59)) {
      hrow <- hfa[hfa$age == a, ]
      wrow <- wfa[wfa$age == a, ]
      for (k in c(-4, -3.5, 3.5, 4)) {
        taille <- hrow$M * (1 + k * hrow$L * hrow$S)^(1 / hrow$L)
        poids  <- wrow$M * (1 + k * wrow$L * wrow$S)^(1 / wrow$L)
        cas[[length(cas) + 1]] <- data.frame(
          sexe = sexe, age = a, poids = poids, taille = taille,
          mesure = if (a < 24) "l" else "h"
        )
      }
    }

    for (h in c(45, 60, 87, 110)) {
      row <- wfl[abs(wfl$length - h) < 1e-9, ]
      if (nrow(row) == 0) next
      for (k in c(-4, -3.5, 3.5, 4)) {
        poids <- row$M * (1 + k * row$L * row$S)^(1 / row$L)
        cas[[length(cas) + 1]] <- data.frame(
          sexe = sexe, age = 12, poids = poids, taille = h, mesure = "l"
        )
      }
    }

    for (h in c(65, 90, 120)) {
      row <- wfh[abs(wfh$height - h) < 1e-9, ]
      if (nrow(row) == 0) next
      for (k in c(-4, -3.5, 3.5, 4)) {
        poids <- row$M * (1 + k * row$L * row$S)^(1 / row$L)
        cas[[length(cas) + 1]] <- data.frame(
          sexe = sexe, age = 24, poids = poids, taille = h, mesure = "h"
        )
      }
    }
  }

  bind_rows(cas)
}

comparer_anthro <- function(d, tolerance = 0.01) {
  res <- calcul_zscores_oms(d, "poids", "taille", "age", "sexe")
  ref <- anthro::anthro_zscores(
    sex = ifelse(d$sexe == "M", "1", "2"),
    age = d$age,
    is_age_in_month = TRUE,
    weight = d$poids,
    lenhei = d$taille,
    measure = d$mesure
  )

  expect_equal(res$HAZ_calc, ref$zlen, tolerance = tolerance)
  expect_equal(res$WAZ_calc, ref$zwei, tolerance = tolerance)
  expect_equal(res$WHZ_calc, ref$zwfl, tolerance = tolerance)
}

test_that("les z-scores reproduisent anthro sur les plages critiques", {
  comparer_anthro(construire_cas())
})

test_that("l'ajustement SD23 reproduit anthro au-delà de 3 écarts-types", {
  d <- construire_cas_extremes()
  res <- calcul_zscores_oms(d, "poids", "taille", "age", "sexe")
  ref <- anthro::anthro_zscores(
    sex = ifelse(d$sexe == "M", "1", "2"),
    age = d$age,
    is_age_in_month = TRUE,
    weight = d$poids,
    lenhei = d$taille,
    measure = d$mesure
  )

  # Le jeu de cas doit réellement franchir le seuil de l'ajustement SD23.
  expect_true(any(abs(ref$zwei) > 3, na.rm = TRUE))
  expect_true(any(abs(ref$zwfl) > 3, na.rm = TRUE))

  expect_equal(res$HAZ_calc, ref$zlen, tolerance = 0.01)
  expect_equal(res$WAZ_calc, ref$zwei, tolerance = 0.01)
  expect_equal(res$WHZ_calc, ref$zwfl, tolerance = 0.01)
})

test_that("des valeurs brutes fixes reproduisent anthro pour les deux sexes", {
  d <- data.frame(
    sexe   = c("M", "M", "M", "F", "F", "F", "F", "F", "F"),
    age    = c(12, 12, 12, 23, 23, 23, 36, 36, 36),
    poids  = c(9.6, 7.0, 13.5, 9.0, 6.0, 14.0, 14.0, 9.0, 20.0),
    taille = c(75.7, 75.7, 75.7, 82.0, 82.0, 82.0, 95.0, 95.0, 95.0),
    mesure = c("l", "l", "l", "l", "l", "l", "h", "h", "h")
  )

  comparer_anthro(d)

  ref <- anthro::anthro_zscores(
    sex = ifelse(d$sexe == "M", "1", "2"),
    age = d$age,
    is_age_in_month = TRUE,
    weight = d$poids,
    lenhei = d$taille,
    measure = d$mesure
  )
  expect_true(any(abs(c(ref$zlen, ref$zwei, ref$zwfl)) > 3, na.rm = TRUE))
})

test_that("l'ajustement couché/debout reproduit la convention OMS", {
  # À 24 mois, une taille mesurée couchée est convertie en taille debout
  # (−0,7 cm) avant d'appliquer le standard weight-for-height.
  d <- data.frame(
    poids  = c(12, 12),
    taille = c(90, 90),
    age    = c(24, 24),
    sexe   = c("M", "F")
  )

  res <- calcul_zscores_oms(d, "poids", "taille", "age", "sexe",
                            ajust_couche = TRUE)
  ref <- anthro::anthro_zscores(
    sex = c("1", "2"),
    age = c(24, 24),
    is_age_in_month = TRUE,
    weight = c(12, 12),
    lenhei = c(90, 90),
    measure = c("l", "l")
  )

  expect_equal(res$WHZ_calc, ref$zwfl, tolerance = 0.01)
})

test_that("l'âge manquant sélectionne le standard au seuil de 87 cm", {
  d <- data.frame(
    poids  = c(10, 12),
    taille = c(80, 90),
    age    = c(NA_real_, NA_real_),
    sexe   = c("M", "M")
  )

  res <- calcul_zscores_oms(d, "poids", "taille", "age", "sexe")
  ref <- anthro::anthro_zscores(
    sex = c("1", "1"),
    age = c(NA_real_, NA_real_),
    weight = c(10, 12),
    lenhei = c(80, 90),
    measure = c(NA_character_, NA_character_)
  )

  expect_equal(res$WHZ_calc, ref$zwfl, tolerance = 0.01)
})

test_that("les mesures hors table restent NA", {
  d <- data.frame(
    poids  = c(3, 20),
    taille = c(44.9, 120.1),
    age    = c(12, 24),
    sexe   = c("M", "M")
  )

  res <- calcul_zscores_oms(d, "poids", "taille", "age", "sexe")
  expect_true(is.na(res$WHZ_calc[1]))
  expect_true(is.na(res$WHZ_calc[2]))
})

test_that("la position de mesure discordante est convertie dans les deux sens", {
  # Avant 24 mois, une taille mesurée debout est convertie en longueur
  # (+0,7 cm) ; après 24 mois, une longueur couchée est convertie en taille
  # debout (-0,7 cm). L'ajustement porte sur WHZ et HAZ, comme anthro.
  d <- data.frame(
    sexe   = c("M", "F", "M", "F", "M", "F", "M", "F"),
    age    = c(12, 12, 23, 23, 24, 24, 36, 36),
    poids  = c(9.6, 8.8, 10.5, 9.8, 12.0, 11.4, 14.0, 13.2),
    taille = c(75.7, 74.0, 82.0, 80.5, 90.0, 88.5, 95.0, 93.5),
    mesure = c("h", "h", "h", "h", "l", "l", "l", "l")
  )

  res <- calcul_zscores_oms(d, "poids", "taille", "age", "sexe",
                            col_mesure = "mesure")
  ref <- anthro::anthro_zscores(
    sex = ifelse(d$sexe == "M", "1", "2"),
    age = d$age,
    is_age_in_month = TRUE,
    weight = d$poids,
    lenhei = d$taille,
    measure = d$mesure
  )

  expect_equal(res$HAZ_calc, ref$zlen, tolerance = 0.01)
  expect_equal(res$WHZ_calc, ref$zwfl, tolerance = 0.01)
  expect_equal(res$WAZ_calc, ref$zwei, tolerance = 0.01)
})

test_that("les libellés de position de mesure sont normalisés", {
  expect_equal(
    normaliser_position_mesure(c("L", "couché", "couchée", "1",
                                 "H", "debout", "2", NA)),
    c("l", "l", "l", "l", "h", "h", "h", NA)
  )
  expect_null(normaliser_position_mesure(NULL))

  cols <- detect_zscore_columns(c("poids", "taille", "age", "sexe", "mesure"))
  expect_equal(cols$mesure, "mesure")
})
