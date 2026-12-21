# =============================================================================
# tests/testthat/test-simulation.R
# Module Simulation : validations avant clic, TPR initial 0 sans NaN,
# paramètres par défaut si curseurs pas encore livrés, calibration sur les
# données importées (population/tests) affichée dans les hypothèses.
# Opt-in lourd : MALARIA_MODULE_SMOKE=1
# =============================================================================

test_that("simulation : gardes, zéro sans NaN, calibration données", {
  skip_if(Sys.getenv("MALARIA_MODULE_SMOKE") != "1",
          "Smoke Simulation opt-in : MALARIA_MODULE_SMOKE=1 requis")

  racine <- getwd()
  for (i in 1:5) {
    if (file.exists(file.path(racine, "R", "mod_simulation.R"))) break
    racine <- dirname(racine)
  }
  skip_if_not(file.exists(file.path(racine, "R", "mod_simulation.R")))
  oldwd <- getwd()
  on.exit(setwd(oldwd), add = TRUE)
  setwd(racine)

  source("R/00_startup.R", encoding = "UTF-8")
  source("R/mod_simulation.R", encoding = "UTF-8")
  library(shiny)

  statut <- function(expr) {
    tryCatch({ force(expr); "OK" },
             shiny.silent.error = function(e) "SILENCIEUX",
             error = function(e) paste("ERREUR:", conditionMessage(e)))
  }
  d <- tibble::tibble(
    date = seq.Date(as.Date("2024-01-01"), by = "day", length.out = 90),
    district_id = "D1", population_totale = 50000,
    cas_confirmes = 25, cas_testes = 100, tpr = 0.25)
  df_r <- shiny::reactive(d)
  params_defaut <- list(couverture_moustiquaires = 50,
                        aspersion_intradomiciliaire = 30,
                        traitement_rapide = 70, tpr_initial = 25,
                        duree_simulation = 12)

  # A : avant le premier clic — invitations validées, pas de tableau codé en dur
  res_a <- NULL
  testServer(mod_simulation_server, args = list(df = df_r), {
    res_a <<- c(statut(output$plot_simulation), statut(output$table_scenarios))
  })
  expect_identical(res_a, c("SILENCIEUX", "SILENCIEUX"))

  # B : TPR initial à zéro — réduction 0 % (jamais NaN)
  params_tpr0 <- params_defaut; params_tpr0$tpr_initial <- 0
  red_b <- NULL; res_b <- NULL
  testServer(mod_simulation_server, args = list(df = df_r), {
    session$setInputs(btn_simuler = 1, !!!params_tpr0)
    red_b <<- statut(output$reduction)
    res_b <<- as.character(output$reduction)
  })
  expect_identical(red_b, "OK")
  expect_identical(res_b, "0%")

  # C : clic avant livraison des curseurs — défauts, pas d'erreur dure
  res_c <- NULL
  testServer(mod_simulation_server, args = list(df = df_r), {
    session$setInputs(btn_simuler = 1)
    res_c <<- statut(output$plot_simulation)
  })
  expect_identical(res_c, "OK")

  # D : calibration sur les données importées (population 50 000, tests observés)
  res_d <- NULL; hyp_d <- ""
  testServer(mod_simulation_server, args = list(df = df_r), {
    session$setInputs(btn_simuler = 1, !!!params_defaut)
    res_d <<- c(statut(output$plot_simulation), statut(output$table_scenarios),
                statut(output$cas_evites))
    hyp_d <<- paste(as.character(output$hypotheses_simu), collapse = " ")
  })
  expect_identical(res_d, c("OK", "OK", "OK"))
  expect_true(grepl("50,000", hyp_d, fixed = TRUE))
  expect_true(grepl("calibrée", hyp_d, fixed = TRUE))
})
