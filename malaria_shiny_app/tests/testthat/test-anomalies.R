# =============================================================================
# tests/testthat/test-anomalies.R
# Module Anomalies : contrat des détecteurs (jamais de NA, série constante =
# aucune anomalie), variable absente gardée, résumé avant détection rendu.
# Opt-in lourd : MALARIA_MODULE_SMOKE=1
# =============================================================================

test_that("anomalies : détecteurs robustes et gardes du handler", {
  skip_if(Sys.getenv("MALARIA_MODULE_SMOKE") != "1",
          "Smoke Anomalies opt-in : MALARIA_MODULE_SMOKE=1 requis")

  racine <- getwd()
  for (i in 1:5) {
    if (file.exists(file.path(racine, "R", "mod_anomalies.R"))) break
    racine <- dirname(racine)
  }
  skip_if_not(file.exists(file.path(racine, "R", "mod_anomalies.R")))
  oldwd <- getwd()
  on.exit(setwd(oldwd), add = TRUE)
  setwd(racine)

  source("R/00_startup.R", encoding = "UTF-8")
  source("R/mod_anomalies.R", encoding = "UTF-8")

  # ── Contrat des helpers : jamais de NA ────────────────────────────────────
  expect_identical(detect_zscore(rep(7, 20), 3), rep(FALSE, 20))
  z_na <- detect_zscore(c(1, 2, 3, NA, 2), 3)
  expect_false(z_na[4]); expect_false(any(is.na(z_na)))
  expect_identical(detect_ma(c(1, 2, 3, 2, 1), 2), rep(FALSE, 5))
  expect_true(sum(detect_ma(c(rep(10, 29), 100), 2)) >= 1)
  iqr_na <- detect_iqr(c(1, 2, 3, NA, 100), 1.5)
  expect_false(iqr_na[4]); expect_true(iqr_na[5]); expect_false(any(is.na(iqr_na)))
  expect_identical(detect_lof(c(1, 2, 3, 2, 1, 50), 2),
                   c(FALSE, FALSE, FALSE, FALSE, FALSE, TRUE))

  # ── Handler : variable absente -> message validé, pas d'erreur dure ──────
  library(shiny)
  statut <- function(expr) {
    tryCatch({ force(expr); "OK" },
             shiny.silent.error = function(e) "SILENCIEUX",
             error = function(e) paste("ERREUR:", conditionMessage(e)))
  }
  d_court <- tibble::tibble(
    date = seq.Date(as.Date("2024-01-01"), by = "day", length.out = 5),
    cas_confirmes = c(1, 2, 3, 2, 1))
  res_a <- res_resume <- NULL
  testServer(mod_anomalies_server, args = list(df = shiny::reactive(d_court)), {
    # Résumé avant toute détection (bug empty_state corrigé)
    res_resume <<- statut(output$resume_anomalies)
    session$setInputs(btn_detect = 1, methode = "iqr", seuil = 3)
    res_a <<- statut(output$plot_anomalies)
  })
  expect_identical(res_resume, "OK")
  expect_identical(res_a, "SILENCIEUX")

  # ── MA sur série trop courte : garde explicite ───────────────────────────
  res_b <- NULL
  testServer(mod_anomalies_server, args = list(df = shiny::reactive(d_court)), {
    session$setInputs(btn_detect = 1, methode = "ma", seuil = 2,
                      var_analyse = "cas_confirmes")
    res_b <<- statut(output$plot_anomalies)
  })
  expect_identical(res_b, "SILENCIEUX")

  # ── IQR sur pic franc : tableau rendu ────────────────────────────────────
  d_long <- tibble::tibble(
    date = seq.Date(as.Date("2024-01-01"), by = "day", length.out = 30),
    cas_confirmes = c(rep(10, 29), 100))
  res_e <- NULL
  testServer(mod_anomalies_server, args = list(df = shiny::reactive(d_long)), {
    session$setInputs(btn_detect = 1, methode = "iqr", seuil = 1.5,
                      var_analyse = "cas_confirmes")
    res_e <<- c(statut(output$plot_anomalies), statut(output$table_anomalies))
  })
  expect_identical(res_e, c("OK", "OK"))
})
