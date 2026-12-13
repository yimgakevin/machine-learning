# =============================================================================
# tests/testthat/test-import-mapping.R
# Mapping manuel d'import : une colonne inconnue du dictionnaire (ex. "idu")
# doit pouvoir être renommée vers une cible proposée ("id") ou libre
# ("ma_colonne_cible"), avec aperçu reflétant le renommage.
# Opt-in lourd (charge l'environnement de l'app) : MALARIA_MODULE_SMOKE=1
# =============================================================================

test_that("mapping manuel idu -> id + cible libre, aperçu à jour", {
  skip_if(Sys.getenv("MALARIA_MODULE_SMOKE") != "1",
          "Smoke import opt-in : MALARIA_MODULE_SMOKE=1 requis")
  skip_if_not(requireNamespace("duckdb", quietly = TRUE))

  racine <- getwd()
  for (i in 1:5) {
    if (file.exists(file.path(racine, "R", "mod_import.R"))) break
    racine <- dirname(racine)
  }
  skip_if_not(file.exists(file.path(racine, "R", "mod_import.R")))
  oldwd <- getwd()
  on.exit(setwd(oldwd), add = TRUE)
  setwd(racine)

  source("R/00_startup.R", encoding = "UTF-8")
  source("R/mod_import.R", encoding = "UTF-8")
  library(shiny)

  con <- DBI::dbConnect(duckdb::duckdb(), tempfile(fileext = ".duckdb"))
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  initialize_schema(con)

  csv_path <- tempfile(fileext = ".csv")
  utils::write.csv(data.frame(
    idu = 1:5,
    colonne_mystere_xyz = letters[1:5],
    date = seq(as.Date("2024-01-01"), by = "day", length.out = 5),
    district_nom = "D1",
    cas_confirmes = c(3, 5, 2, 7, 4),
    stringsAsFactors = FALSE
  ), csv_path, row.names = FALSE)

  testServer(mod_import_server, args = list(con = con), {
    session$setInputs(file_upload = list(name = "test.csv", datapath = csv_path,
                                         size = file.size(csv_path),
                                         type = "text/csv"),
                      has_header = TRUE, sep = ",", encoding = "UTF-8",
                      btn_preview = 1)
    html_avant <- paste(as.character(output$preview_table), collapse = " ")
    expect_true(grepl("idu", html_avant, fixed = TRUE))

    session$setInputs(`map_col_1` = "id", `map_col_2` = "ma_colonne_cible")
    html_apres <- paste(as.character(output$preview_table), collapse = " ")
    expect_false(grepl("idu", html_apres, fixed = TRUE))
    expect_true(grepl(">id<", html_apres, fixed = TRUE))
    expect_true(grepl("ma_colonne_cible", html_apres, fixed = TRUE))

    session$setInputs(target_table = "cas_paludisme", dry_run = TRUE,
                      replace_dupes = FALSE, btn_import = 1)
    # Aucune erreur levée par le handler (dry-run : rien n'est écrit)
    expect_no_error(force(output$preview_table))
  })
})
