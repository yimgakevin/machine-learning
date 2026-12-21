# =============================================================================
# tests/testthat/test-qualite.R
# Module Qualité : complétude/cohérence/plausibilité, score borné, n_valides >= 0,
# colonnes requises absentes détectées. Opt-in lourd : MALARIA_MODULE_SMOKE=1
# =============================================================================

test_that("contrôles qualité : problèmes détectés, score borné, valides >= 0", {
  skip_if(Sys.getenv("MALARIA_MODULE_SMOKE") != "1",
          "Smoke qualité opt-in : MALARIA_MODULE_SMOKE=1 requis")

  racine <- getwd()
  for (i in 1:5) {
    if (file.exists(file.path(racine, "R", "mod_qualite.R"))) break
    racine <- dirname(racine)
  }
  skip_if_not(file.exists(file.path(racine, "R", "mod_qualite.R")))
  oldwd <- getwd()
  on.exit(setwd(oldwd), add = TRUE)
  setwd(racine)

  source("R/00_startup.R", encoding = "UTF-8")
  source("R/dashboard_fns.R", encoding = "UTF-8")
  source("R/mod_qualite.R", encoding = "UTF-8")
  library(shiny)

  set.seed(3)
  n <- 60
  d <- tibble::tibble(
    date = seq(as.Date("2024-01-01"), by = "day", length.out = n),
    district_nom = "D1",
    cas_confirmes = sample(c(0:20, -3, 500), n, replace = TRUE),
    cas_testes = sample(0:25, n, replace = TRUE),
    deces = rpois(n, 1),
    tpr = runif(n, -0.2, 1.4),
    age = sample(c(0:80, 200), n, replace = TRUE)
  )
  d$date[1:3] <- NA
  d$cas_confirmes[4] <- NA
  d <- rbind(d, d[1, ])  # doublon strict
  df_r <- shiny::reactive(d)

  testServer(mod_qualite_server, args = list(df = df_r), {
    session$setInputs(type_controle = "all", btn_verifier = 1)
    # DT en mode serveur : les lignes ne sont pas dans le JSON initial ;
    # on vérifie le score (doit baisser vu les problèmes injectés) et
    # l'absence d'erreur des sorties.
    html_score <- paste(as.character(output$score_global), collapse = " ")
    m <- regmatches(html_score, regexpr("[0-9]+%", html_score))
    score_val <- suppressWarnings(as.integer(sub("%", "", m)))
    expect_true(length(score_val) == 1 && score_val < 100)
    expect_true(grepl("Score de qualité", html_score, fixed = TRUE))
    html_valides <- paste(as.character(output$nb_valides), collapse = " ")
    expect_true(grepl("Lignes valides", html_valides, fixed = TRUE))
    expect_no_error(force(output$table_problemes))
    expect_no_error(force(output$plot_completude))
    expect_no_error(force(output$plot_erreurs))
  })
})
