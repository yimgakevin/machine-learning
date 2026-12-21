# =============================================================================
# tests/testthat/test-accessibilite.R
# Module Accessibilité : contraste WCAG mesuré (21:1 noir/blanc, 1:1 identique),
# rapport sans mention fabriquée, réglages persistés dans rv_global.
# Opt-in lourd : MALARIA_MODULE_SMOKE=1
# =============================================================================

test_that("contraste WCAG : valeurs connues et rapport réel", {
  skip_if(Sys.getenv("MALARIA_MODULE_SMOKE") != "1",
          "Smoke Accessibilité opt-in : MALARIA_MODULE_SMOKE=1 requis")

  racine <- getwd()
  for (i in 1:5) {
    if (file.exists(file.path(racine, "R", "mod_accessibilite.R"))) break
    racine <- dirname(racine)
  }
  skip_if_not(file.exists(file.path(racine, "R", "mod_accessibilite.R")))
  oldwd <- getwd()
  on.exit(setwd(oldwd), add = TRUE)
  setwd(racine)

  source("R/00_startup.R", encoding = "UTF-8")
  source("R/mod_accessibilite.R", encoding = "UTF-8")

  # Valeurs de référence WCAG
  expect_equal(a11y_ratio_contraste("#000000", "#ffffff"), 21, tolerance = 0.02)
  expect_equal(a11y_ratio_contraste("#ffffff", "#000000"), 21, tolerance = 0.02)
  expect_equal(a11y_ratio_contraste("#007bff", "#007bff"), 1, tolerance = 1e-9)
  # En-tête sombre de l'application : contraste élevé attendu
  expect_gt(a11y_ratio_contraste("#ffffff", "#173340"), 7)

  library(shiny)
  rv <- shiny::reactiveValues(
    a11y_prefs = list(high_contrast = FALSE, daltonisme = FALSE,
                      font_size = 100, liens_soulignes = FALSE,
                      sans_animation = FALSE))

  verdict <- NULL
  testServer(mod_accessibilite_server, args = list(rv_global = rv), {
    verdict <<- tryCatch({
      st <- paste(as.character(output$wcag_status), collapse = "\n")
      if (!grepl("En-tête sombre", st, fixed = TRUE)) "SANS-PAIRE"
      else if (grepl("Dernier audit", st, fixed = TRUE)) "MENTION-FAUSSE"
      else if (!grepl("Niveau mesuré", st, fixed = TRUE)) "SANS-VERDICT"
      else "OK"
    }, shiny.silent.error = function(e) "SILENCIEUX",
       error = function(e) paste("ERREUR:", conditionMessage(e)))

    session$setInputs(high_contrast = TRUE, daltonisme = TRUE,
                      font_size = 125, liens_soulignes = TRUE,
                      sans_animation = TRUE)
    prefs <- tryCatch(rv$a11y_prefs, error = function(e) NULL)
    if (!isTRUE(prefs$daltonisme) || !isTRUE(prefs$liens_soulignes) ||
        !isTRUE(prefs$sans_animation) || is.null(prefs$font_size) ||
        prefs$font_size != 125) {
      verdict <<- "PREFS-NON-ENREGISTREES"
    }
  })
  expect_identical(verdict, "OK")
})
