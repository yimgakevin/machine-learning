# =============================================================================
# tests/testthat/test-risque.R
# Module Risque : colonnes optionnelles absentes tolérées (score calculé),
# poids tous à zéro gardés (message, pas de NaN silencieux), données
# complètes : carte/histogramme/tableau sans erreur dure.
# Opt-in lourd : MALARIA_MODULE_SMOKE=1
# =============================================================================

test_that("risque : gardes colonnes/poids et rendus complets", {
  skip_if(Sys.getenv("MALARIA_MODULE_SMOKE") != "1",
          "Smoke Risque opt-in : MALARIA_MODULE_SMOKE=1 requis")

  racine <- getwd()
  for (i in 1:5) {
    if (file.exists(file.path(racine, "R", "mod_risque.R"))) break
    racine <- dirname(racine)
  }
  skip_if_not(file.exists(file.path(racine, "R", "mod_risque.R")))
  oldwd <- getwd()
  on.exit(setwd(oldwd), add = TRUE)
  setwd(racine)

  source("R/00_startup.R", encoding = "UTF-8")
  source("R/mod_risque.R", encoding = "UTF-8")
  library(shiny)

  dates <- seq.Date(as.Date("2024-01-01"), by = "week", length.out = 6)
  complet <- tibble::tibble(
    date = rep(dates, 2),
    district_id = rep(c("D1", "D2"), each = 6),
    district_nom = rep(c("Alpha", "Beta"), each = 6),
    region_nom = "R1",
    latitude = rep(c(3.9, 4.2), each = 6),
    longitude = rep(c(11.5, 12.1), each = 6),
    population_totale = rep(c(100000, 50000), each = 6),
    cas_confirmes = c(10, 12, 15, 20, 30, 45, 5, 5, 6, 6, 7, 7),
    cas_testes = 100,
    deces = c(0, 0, 1, 1, 2, 3, 0, 0, 0, 0, 0, 0),
    tpr = rep(c(.2, .1), each = 6)
  )
  sans_optionnelles <- complet |>
    dplyr::select(-latitude, -longitude, -population_totale)

  statut <- function(expr) {
    tryCatch({ force(expr); "OK" },
             shiny.silent.error = function(e) "SILENCIEUX",
             error = function(e) paste("ERREUR:", conditionMessage(e)))
  }
  poids_defaut <- list(poids_tpr = 35, poids_croissance = 25,
                       poids_mortalite = 20, poids_incidence = 20)

  # A : sans coordonnées ni population — le score reste calculable
  res_a <- NULL
  testServer(mod_risque_server, args = list(df = shiny::reactive(sans_optionnelles)), {
    session$setInputs(btn_calculer = 1, !!!poids_defaut)
    res_a <<- statut(output$table_risque)
    res_carte_a <<- statut(output$carte_risque)
  })
  expect_identical(res_a, "OK")
  # Carte gardée proprement (message validé, pas d'erreur dure)
  expect_identical(res_carte_a, "SILENCIEUX")

  # B : tous les poids à zéro — garde explicite, aucun score NaN rendu
  res_b <- NULL
  testServer(mod_risque_server, args = list(df = shiny::reactive(complet)), {
    session$setInputs(btn_calculer = 1, poids_tpr = 0, poids_croissance = 0,
                      poids_mortalite = 0, poids_incidence = 0)
    res_b <<- statut(output$table_risque)
  })
  expect_identical(res_b, "SILENCIEUX")

  # C : données complètes — trois sorties rendues
  res_c <- NULL
  testServer(mod_risque_server, args = list(df = shiny::reactive(complet)), {
    session$setInputs(btn_calculer = 1, !!!poids_defaut)
    res_c <<- c(statut(output$table_risque),
                statut(output$plot_distribution),
                statut(output$carte_risque))
  })
  expect_identical(res_c, c("OK", "OK", "OK"))
})
