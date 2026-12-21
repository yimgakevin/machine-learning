# =============================================================================
# tests/testthat/test-rapports.R
# Module Rapports : génération docx/pptx/html réels (fichiers valides),
# extension selon le format, sections respectées, TPR=NA toléré,
# et lancement du handler async sans erreur dure.
# Opt-in lourd : MALARIA_MODULE_SMOKE=1
# =============================================================================

test_that("générateurs docx/pptx/html produisent des fichiers valides", {
  skip_if(Sys.getenv("MALARIA_MODULE_SMOKE") != "1",
          "Smoke Rapports opt-in : MALARIA_MODULE_SMOKE=1 requis")
  skip_if_not(requireNamespace("officer", quietly = TRUE))
  skip_if_not(requireNamespace("flextable", quietly = TRUE))

  racine <- getwd()
  for (i in 1:5) {
    if (file.exists(file.path(racine, "R", "rapports_expert.R"))) break
    racine <- dirname(racine)
  }
  skip_if_not(file.exists(file.path(racine, "R", "rapports_expert.R")))
  oldwd <- getwd()
  on.exit(setwd(oldwd), add = TRUE)
  setwd(racine)

  source("R/00_startup.R", encoding = "UTF-8")
  source("R/rapports_expert.R", encoding = "UTF-8")
  source("R/mod_rapports.R", encoding = "UTF-8")

  d <- tibble::tibble(
    date = as.Date(c("2024-01-05", "2024-01-12", "2024-02-03")),
    district_id = c("D1", "D2", "D1"),
    district_nom = c("Alpha", "Beta", "Alpha"),
    cas_confirmes = c(10, 30, 5), cas_testes = c(40, 60, 20),
    deces = c(1, 2, 0), cas_hospitalises = c(2, 3, 1),
    tpr = c(.25, .5, .25)
  )
  al <- tibble::tibble(district_nom = "Beta", niveau = "Élevée")
  kp <- list(cas = 45, deces = 3, hosp = 6, tpr = 33.3, cfr = 1.5,
             districts = 2, n_alertes = 1)
  inp <- list(titre = "T & T", institution = "Inst", auteur = "A",
              intro = "Intro <b>test</b>",
              sections = c("resume", "kpi", "districts", "alertes", "reco"),
              col_cas = "cas_confirmes", col_deces = "deces", col_tpr = "tpr",
              col_district = "district_id")
  dd_fn <- function() as.Date("2024-01-01")
  df_fn <- function() as.Date("2024-03-01")
  td <- file.path(tempdir(), "rapports_test"); dir.create(td, showWarnings = FALSE)

  # ── Word : fichier .docx réel (zip OOXML), district_id comme colonne ──
  f_docx <- file.path(td, "r.docx")
  expect_error(generer_word_expert(f_docx, d, al, kp, inp, dd_fn, df_fn), NA)
  expect_true(file.exists(f_docx) && file.info(f_docx)$size > 1000)
  expect_true(utils::unzip(f_docx, list = TRUE)$Name[1] == "[Content_Types].xml" ||
              "[Content_Types].xml" %in% utils::unzip(f_docx, list = TRUE)$Name)

  # ── PowerPoint : fichier .pptx réel ──
  f_pptx <- file.path(td, "r.pptx")
  expect_error(generer_pptx_expert(f_pptx, d, al, kp, inp, dd_fn, df_fn), NA)
  expect_true(file.exists(f_pptx) && file.info(f_pptx)$size > 1000)
  expect_true("[Content_Types].xml" %in% utils::unzip(f_pptx, list = TRUE)$Name)

  # ── HTML : autonome, échappé, sections respectées ──
  f_html <- file.path(td, "r.html")
  expect_error(.generer_html(f_html, d, al, kp, inp, dd_fn, df_fn), NA)
  html <- paste(readLines(f_html, encoding = "UTF-8"), collapse = "\n")
  expect_true(grepl("<!DOCTYPE html>", html, fixed = TRUE))
  expect_true(grepl("T &amp; T", html, fixed = TRUE))          # titre échappé
  expect_true(grepl("Indicateurs clés", html, fixed = TRUE))
  expect_true(grepl("D2", html, fixed = TRUE))               # top districts (par district_id, plus gros cas)

  inp_sans_kpi <- inp; inp_sans_kpi$sections <- c("resume")
  f_html2 <- file.path(td, "r2.html")
  .generer_html(f_html2, d, al, kp, inp_sans_kpi, dd_fn, df_fn)
  html2 <- paste(readLines(f_html2, encoding = "UTF-8"), collapse = "\n")
  expect_false(grepl("<h2>Indicateurs clés</h2>", html2, fixed = TRUE))

  # ── TPR/CFR NA : recommandations et interprétation tolérées ──
  kp_na <- list(cas = 0, deces = 0, hosp = 0, tpr = NA_real_, cfr = NA_real_,
                districts = 2, n_alertes = 0)
  expect_error(recommandations_oms_dynamiques(kp_na, d, al), NA)
  expect_error(rapport_interpretation_auto(kp_na, d, al), NA)
  f_docx_na <- file.path(td, "rna.docx")
  expect_error(generer_word_expert(f_docx_na, d, al, kp_na, inp, dd_fn, df_fn), NA)
  expect_true(file.exists(f_docx_na))
})

test_that("handler async des Rapports se lance sans erreur dure", {
  skip_if(Sys.getenv("MALARIA_MODULE_SMOKE") != "1",
          "Smoke Rapports opt-in : MALARIA_MODULE_SMOKE=1 requis")

  racine <- getwd()
  for (i in 1:5) {
    if (file.exists(file.path(racine, "R", "mod_rapports.R"))) break
    racine <- dirname(racine)
  }
  skip_if_not(file.exists(file.path(racine, "R", "mod_rapports.R")))
  oldwd <- getwd()
  on.exit(setwd(oldwd), add = TRUE)
  setwd(racine)

  source("R/00_startup.R", encoding = "UTF-8")
  source("R/rapports_expert.R", encoding = "UTF-8")
  source("R/mod_rapports.R", encoding = "UTF-8")
  library(shiny)

  d <- tibble::tibble(
    date = as.Date(c("2024-01-05", "2024-01-12")),
    district_id = c("D1", "D2"), district_nom = c("Alpha", "Beta"),
    cas_confirmes = c(10, 30), cas_testes = c(40, 60),
    deces = c(1, 2), cas_hospitalises = c(2, 3), tpr = c(.25, .5)
  )
  df_r <- shiny::reactive(d)
  al_r <- shiny::reactive(tibble::tibble(district_nom = "Beta"))
  dd_r <- shiny::reactive(as.Date("2024-01-01"))
  dfn_r <- shiny::reactive(as.Date("2024-03-01"))

  erreur_dure <- NULL
  testServer(mod_rapports_server,
             args = list(df = df_r, alertes = al_r,
                         date_debut = dd_r, date_fin = dfn_r), {
    # aperçu et comparaisons sans erreur dure sur données synthétiques
    erreur_dure <<- tryCatch({
      force(output$apercu); force(output$comparaison_kpis)
      force(output$resume_directionnel); force(output$plot_inter_annees)
      "OK"
    }, shiny.silent.error = function(e) "SILENCIEUX",
       error = function(e) paste("ERREUR:", conditionMessage(e)))
    session$setInputs(
      titre = "T", institution = "I", auteur = "A", intro = "Intro",
      sections = c("resume", "kpi"), format = "docx",
      col_cas = "cas_confirmes", col_deces = "deces", col_tpr = "tpr",
      col_district = "district_id", btn_preparer = 1)
  })
  expect_true(erreur_dure %in% c("OK", "SILENCIEUX"))
})
