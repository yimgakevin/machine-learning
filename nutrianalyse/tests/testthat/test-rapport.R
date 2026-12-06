library(officer)
source("../../utils.R", chdir = TRUE)
source("../../module_rapport.R", chdir = TRUE)

test_that("interpreter_prevalence retourne du texte", {
  res <- interpreter_prevalence("GAM", 18.5)
  expect_true(is.character(res))
  expect_true(nchar(res) > 10)
})

test_that("interpreter_prevalence gère les cas limites", {
  expect_true(is.character(interpreter_prevalence("GAM", 0)))
  expect_true(is.character(interpreter_prevalence("GAM", 100)))
  expect_true(is.character(interpreter_prevalence("INCONNU", 10)))
})

test_that("generate_word_report produit un document complet malgré ggpubr", {
  skip_if_not_installed("flextable")
  skip_if_not_installed("ggpubr")
  # Reproduit l'ordre d'attachement de l'application : ggpubr masque font().
  withr::local_package("tibble")
  withr::local_package("dplyr")
  withr::local_package("ggplot2")
  withr::local_package("forcats")
  withr::local_package("flextable")
  withr::local_package("ggpubr")

  set.seed(71)
  n <- 40
  d <- data.frame(
    GAM = rbinom(n, 1, 0.12), SAM = rbinom(n, 1, 0.03),
    MAM = rbinom(n, 1, 0.08), Stunting = rbinom(n, 1, 0.25),
    Underweight = rbinom(n, 1, 0.15),
    age = round(runif(n, 6, 59), 1),
    sexe = sample(c("M", "F"), n, replace = TRUE),
    .whz = rnorm(n, -0.8, 1.1),
    stringsAsFactors = FALSE
  )

  doc <- generate_word_report(
    d, list(), "Rapport test", "Auteur", "Organisation", "Zone", "2026"
  )
  f <- tempfile(fileext = ".docx")
  expect_silent(print(doc, target = f))
  expect_gt(file.info(f)$size, 20000)

  exdir <- tempfile()
  xml_file <- unzip(f, files = "word/document.xml", exdir = exdir)
  xml <- paste(readLines(xml_file[1], warn = FALSE, encoding = "UTF-8"),
               collapse = "")
  expect_match(xml, "GAM")
  expect_false(grepl("Erreur rencontrée", xml, fixed = TRUE))
})
