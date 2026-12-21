# =============================================================================
# tests/testthat/test-dhis2-export.R
# Module Export DHIS2 : génération ADX (aperçu sans URL), échappement XML,
# repli orgUnit sur le nom de district quand l'identifiant est absent.
# Opt-in lourd : MALARIA_MODULE_SMOKE=1
# =============================================================================

test_that("push sans URL : aperçu ADX généré, orgUnit échappé avec repli nom", {
  skip_if(Sys.getenv("MALARIA_MODULE_SMOKE") != "1",
          "Smoke DHIS2 opt-in : MALARIA_MODULE_SMOKE=1 requis")

  racine <- getwd()
  for (i in 1:5) {
    if (file.exists(file.path(racine, "R", "mod_dhis2_export.R"))) break
    racine <- dirname(racine)
  }
  skip_if_not(file.exists(file.path(racine, "R", "mod_dhis2_export.R")))
  oldwd <- getwd()
  on.exit(setwd(oldwd), add = TRUE)
  setwd(racine)

  source("R/00_startup.R", encoding = "UTF-8")
  source("R/mod_dhis2_export.R", encoding = "UTF-8")
  library(shiny)

  d <- tibble::tibble(
    date = as.Date(c("2024-01-15", "2024-01-20", "2024-02-10")),
    district_id = c(NA_character_, NA_character_, "UID2"),
    district_nom = c("A & B", "A & B", "D2"),
    cas_confirmes = c(10, 5, 7),
    cas_testes = c(20, 9, 11),
    deces = c(1, 0, 0),
    cas_hospitalises = c(2, 1, 0)
  )
  df_r <- shiny::reactive(d)

  testServer(mod_dhis2_export_server, args = list(df = df_r), {
    session$setInputs(
      exp_dates = c(as.Date("2024-01-01"), as.Date("2024-12-31")),
      exp_districts = "",
      d2_server = "", d2_user = "u", d2_pass = "p",
      d2_dataset = "malaria_ds", d2_dryrun = TRUE,
      btn_push_dhis2 = 1
    )
    ap <- paste(as.character(output$adx_preview), collapse = " ")
    # renderText échappe le HTML : "A &amp; B" (ADX) devient "A &amp;amp; B" dans le HTML
    ap <- gsub("&amp;amp;", "&amp;", ap, fixed = TRUE)
    expect_true(grepl("<adx", ap, fixed = TRUE))
    expect_true(grepl("A &amp; B", ap, fixed = TRUE))
    expect_true(grepl('orgUnit="UID2"', ap, fixed = TRUE))
    res <- paste(as.character(output$dhis2_result), collapse = " ")
    expect_true(grepl("Aperçu ADX généré", res, fixed = TRUE))
  })
})
