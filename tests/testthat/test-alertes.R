# =============================================================================
# tests/testthat/test-alertes.R
# Module Alertes : normalisation accents/statuts (filtre eleve matche
# "Élevé", clos matche "résolue"), filtres pas encore livrés tolérés,
# carte gardée sans coordonnées, camembert filtré aux bonnes couleurs.
# Opt-in lourd : MALARIA_MODULE_SMOKE=1
# =============================================================================

test_that("alertes : normalisation, gardes, carte et camembert filtré", {
  skip_if(Sys.getenv("MALARIA_MODULE_SMOKE") != "1",
          "Smoke Alertes opt-in : MALARIA_MODULE_SMOKE=1 requis")

  racine <- getwd()
  for (i in 1:5) {
    if (file.exists(file.path(racine, "R", "mod_alertes.R"))) break
    racine <- dirname(racine)
  }
  skip_if_not(file.exists(file.path(racine, "R", "mod_alertes.R")))
  oldwd <- getwd()
  on.exit(setwd(oldwd), add = TRUE)
  setwd(racine)

  source("R/00_startup.R", encoding = "UTF-8")
  source("R/mod_alertes.R", encoding = "UTF-8")
  library(shiny)

  statut <- function(expr) {
    tryCatch({ force(expr); "OK" },
             shiny.silent.error = function(e) "SILENCIEUX",
             error = function(e) paste("ERREUR:", conditionMessage(e)))
  }
  al <- tibble::tibble(
    date_detection = as.Date(c("2024-01-05", "2024-01-06", "2024-01-07")),
    district_id = c("D1", "D2", "D1"),
    district_nom = c("Alpha", "Beta", "Alpha"),
    niveau = c("Modéré", "Élevé", "Critique"),
    statut = c("active", "résolue", "active"),
    tpr = c(.3, .45, .6), cas_semaine = c(10, 50, 90),
    deces = c(0, 1, 2))
  al_r <- shiny::reactive(al)
  d_coords <- shiny::reactive(tibble::tibble(
    district_id = c("D1", "D2"), latitude = c(3.9, 4.2),
    longitude = c(11.5, 12.1)))
  d_sans <- shiny::reactive(tibble::tibble(
    district_id = c("D1", "D2"), cas_confirmes = 5))

  # A : filtres pas encore livrés — pas d'erreur "longueur nulle"
  res_a <- NULL
  testServer(mod_alertes_server, args = list(alertes = al_r, df = d_coords), {
    res_a <<- statut(output$table_alertes)
  })
  expect_identical(res_a, "OK")

  # B : filtre "eleve" matche la valeur accentuée "Élevé" (camembert filtré)
  pie_b <- NULL; res_b <- NULL
  testServer(mod_alertes_server, args = list(alertes = al_r, df = d_coords), {
    session$setInputs(filtre_niveau = "eleve", filtre_statut = "all")
    res_b <<- c(statut(output$table_alertes), statut(output$carte_alertes))
    pie_b <<- paste(as.character(output$plot_repartition), collapse = " ")
    # Sélection d'une ligne : le zoom carte ne doit pas planter la session
    session$setInputs(table_alertes_rows_selected = 1L)
  })
  expect_identical(res_b, c("OK", "OK"))
  expect_true(grepl("Élevé", pie_b, fixed = TRUE))
  expect_false(grepl("Modéré", pie_b, fixed = TRUE))
  expect_true(grepl("#e67e22", pie_b, fixed = TRUE))

  # C : filtre statut "clos" matche la valeur "résolue"
  pie_c <- NULL
  testServer(mod_alertes_server, args = list(alertes = al_r, df = d_coords), {
    session$setInputs(filtre_niveau = "all", filtre_statut = "clos")
    pie_c <<- paste(as.character(output$plot_repartition), collapse = " ")
  })
  expect_true(grepl("Élevé", pie_c, fixed = TRUE))
  expect_false(grepl("Critique", pie_c, fixed = TRUE))

  # D : carte sans coordonnées dans df — message validé, pas d'erreur dure
  res_d <- NULL
  testServer(mod_alertes_server, args = list(alertes = al_r, df = d_sans), {
    session$setInputs(filtre_niveau = "all", filtre_statut = "all")
    res_d <<- statut(output$carte_alertes)
  })
  expect_identical(res_d, "SILENCIEUX")
})
