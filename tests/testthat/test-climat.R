# =============================================================================
# tests/testthat/test-climat.R
# Module Climat : source centrale gatée (df vide -> rien), jointure météo
# par date sur la série agrégée quotidienne, lag en périodes, repli cas.
# Opt-in lourd : MALARIA_MODULE_SMOKE=1
# =============================================================================

test_that("climat : gate df, jointure donnees_climat, lag agrégé", {
  skip_if(Sys.getenv("MALARIA_MODULE_SMOKE") != "1",
          "Smoke Climat opt-in : MALARIA_MODULE_SMOKE=1 requis")

  racine <- getwd()
  for (i in 1:5) {
    if (file.exists(file.path(racine, "R", "mod_climat.R"))) break
    racine <- dirname(racine)
  }
  skip_if_not(file.exists(file.path(racine, "R", "mod_climat.R")))
  oldwd <- getwd()
  on.exit(setwd(oldwd), add = TRUE)
  setwd(racine)

  source("R/00_startup.R", encoding = "UTF-8")
  source("R/mod_climat.R", encoding = "UTF-8")
  library(shiny)

  statut <- function(expr) {
    tryCatch({ force(expr); "OK" },
             shiny.silent.error = function(e) "SILENCIEUX",
             error = function(e) paste("ERREUR:", conditionMessage(e)))
  }

  # Base temporaire avec données climatiques importées
  fichier_db <- tempfile(fileext = ".duckdb")
  con <- DBI::dbConnect(duckdb::duckdb(fichier_db))
  on.exit({
    try(DBI::dbDisconnect(con, shutdown = TRUE), silent = TRUE)
    unlink(c(fichier_db, paste0(fichier_db, ".wal")))
  }, add = TRUE)
  dates <- seq.Date(as.Date("2024-01-01"), by = "day", length.out = 60)
  clim <- data.frame(
    id = paste0("C", 1:60), date = dates, district_id = "D1",
    precipitations_mm = rep(5, 60),
    temperature_moy_c = 25 + sin(1:60 / 7),
    temperature_min_c = 20, temperature_max_c = 30, humidite_pct = 70,
    ndvi = 0.5, stringsAsFactors = FALSE)
  DBI::dbWriteTable(con, "donnees_climat", clim, overwrite = TRUE)

  cas_df <- tibble::tibble(
    date = rep(dates, 2), district_id = rep(c("D1", "D2"), each = 60),
    cas_confirmes = rep(round(50 + 30 * sin(1:60 / 7 - 2)), 2),
    cas_testes = 200, deces = 1, tpr = 0.25)
  dd_r <- shiny::reactive(as.Date("2024-01-01"))
  dff_r <- shiny::reactive(as.Date("2024-03-31"))

  # A : df vide (démarrage vide gaté) — aucun rendu, aucune erreur dure,
  #     même si la table climatique contient des données
  res_a <- NULL
  testServer(mod_climat_server,
             args = list(df = shiny::reactive(tibble::tibble()), con = con,
                         date_debut = dd_r, date_fin = dff_r), {
    session$setInputs(btn_analyser = 1, var_climat = "temperature_moy_c",
                      var_epi = "cas_confirmes", lag_jours = 14)
    res_a <<- statut(output$plot_climat)
  })
  expect_identical(res_a, "SILENCIEUX")

  # B : jointure météo — les 3 graphiques rendus, résultats étiquetés du lag stocké
  res_b <- NULL; txt_b <- ""
  testServer(mod_climat_server,
             args = list(df = shiny::reactive(cas_df), con = con,
                         date_debut = dd_r, date_fin = dff_r), {
    session$setInputs(btn_analyser = 1, var_climat = "temperature_moy_c",
                      var_epi = "cas_confirmes", lag_jours = 14)
    res_b <<- c(statut(output$plot_climat), statut(output$plot_correlation),
                statut(output$plot_lag))
    txt_b <<- paste(capture.output(force(output$resultats_cor)), collapse = " ")
  })
  expect_identical(res_b, c("OK", "OK", "OK"))
  expect_true(grepl("temperature_moy_c", txt_b, fixed = TRUE))
  expect_true(grepl("Lag: 14 périodes", txt_b, fixed = TRUE))
  expect_true(grepl("données climatiques importées", txt_b, fixed = TRUE))

  # C : sans connexion climat — repli sur les variables des cas importés
  res_c <- NULL
  testServer(mod_climat_server,
             args = list(df = shiny::reactive(cas_df), con = NULL,
                         date_debut = dd_r, date_fin = dff_r), {
    session$setInputs(btn_analyser = 1, var_climat = "cas_testes",
                      var_epi = "cas_confirmes", lag_jours = 7)
    res_c <<- statut(output$plot_climat)
  })
  expect_identical(res_c, "OK")
})
