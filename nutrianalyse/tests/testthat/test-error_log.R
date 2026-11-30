source("../../utils.R", chdir = TRUE)

test_that("nutri_log_error enregistre contexte, niveau et message", {
  nutri_clear_errors()
  entree <- nutri_log_error("module_test.R:fonction", simpleError("échec simulé"))

  expect_equal(entree$context, "module_test.R:fonction")
  expect_equal(entree$level, "error")
  expect_match(entree$message, "échec simulé")
  expect_true(nutri_has_errors())
  expect_length(nutri_errors(), 1)

  nutri_clear_errors()
  expect_false(nutri_has_errors())
  expect_length(nutri_errors(), 0)
})

test_that("nutri_fallback journalise puis renvoie la valeur de repli", {
  nutri_clear_errors()
  handler <- nutri_fallback("module_test.R:fallback", NA_real_)

  valeur <- tryCatch(stop("boom"), error = handler)

  expect_true(is.na(valeur))
  expect_true(nutri_has_errors())
  expect_equal(nutri_errors(1)[[1]]$context, "module_test.R:fallback")
  expect_match(nutri_errors(1)[[1]]$message, "boom")

  nutri_clear_errors()
})

test_that("nutri_errors renvoie les erreurs les plus récentes en premier", {
  nutri_clear_errors()
  for (i in 1:5) {
    nutri_log_error(paste0("contexte_", i), simpleError(paste0("erreur_", i)))
  }

  errs <- nutri_errors(3)
  expect_length(errs, 3)
  expect_equal(errs[[1]]$context, "contexte_5")
  expect_equal(errs[[2]]$context, "contexte_4")
  expect_equal(errs[[3]]$context, "contexte_3")

  nutri_clear_errors()
})

test_that("le journal est borné à 100 entrées", {
  nutri_clear_errors()
  for (i in 1:105) {
    nutri_log_error("borne", simpleError(paste0("erreur_", i)))
  }

  errs <- nutri_errors(200)
  expect_length(errs, 100)
  expect_equal(errs[[1]]$message, "erreur_105")
  expect_equal(errs[[100]]$message, "erreur_6")

  nutri_clear_errors()
})

test_that("le journal est isolé par session Shiny", {
  skip_if_not_installed("shiny")
  nutri_clear_errors()

  session_a <- shiny::MockShinySession$new()
  session_b <- shiny::MockShinySession$new()

  shiny::withReactiveDomain(session_a, {
    nutri_log_error("session_a", simpleError("erreur A"))
  })
  shiny::withReactiveDomain(session_b, {
    nutri_log_error("session_b", simpleError("erreur B"))
  })

  shiny::withReactiveDomain(session_a, {
    expect_length(nutri_errors(), 1)
    expect_equal(nutri_errors(1)[[1]]$context, "session_a")
  })
  shiny::withReactiveDomain(session_b, {
    expect_length(nutri_errors(), 1)
    expect_equal(nutri_errors(1)[[1]]$context, "session_b")
  })

  # Le journal global n'a pas été pollué par les sessions.
  expect_length(nutri_errors(), 0)

  # Vider une session ne vide pas l'autre.
  shiny::withReactiveDomain(session_a, nutri_clear_errors())
  shiny::withReactiveDomain(session_a, expect_false(nutri_has_errors()))
  shiny::withReactiveDomain(session_b, expect_true(nutri_has_errors()))

  shiny::withReactiveDomain(session_b, nutri_clear_errors())
})

test_that("une erreur d'analyse est journalisée, pas avalée", {
  skip_if_not_installed("dplyr")
  source("../../module_epidemio.R", chdir = TRUE)
  nutri_clear_errors()

  # Colonne absente : le moteur intercepte l'erreur, mais l'échec doit laisser
  # une trace exploitable dans le journal et remonter dans le bandeau UI.
  d <- data.frame(cas = c(0, 1, 0, 1))
  res <- cochran_armitage_test(d, "tabac_absent", "cas")

  expect_true(is.na(res$p))
  expect_match(res$interpretation, "Erreur")
  expect_true(nutri_has_errors())
  expect_match(nutri_errors(1)[[1]]$context, "cochran_armitage_test")

  nutri_clear_errors()
})
