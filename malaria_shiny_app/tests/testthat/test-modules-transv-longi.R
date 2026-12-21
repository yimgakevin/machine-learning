# =============================================================================
# tests/testthat/test-modules-transv-longi.R
# Smoke tests testServer des modules Transversales et Longitudinales :
# chargement simulé + évaluation de chaque sortie principale/experte.
#
# Opt-in (lourd : charge tout l'environnement de l'app) :
#   MALARIA_MODULE_SMOKE=1 Rscript -e 'testthat::test_file("tests/testthat/test-modules-transv-longi.R")'
# ou via test_check avec la variable d'environnement positionnée.
# =============================================================================

test_that("dictionnaire DOM fusionné intègre (source unique)", {
  racine <- getwd()
  for (i in 1:5) {
    if (file.exists(file.path(racine, "R", "i18n_dict_dom.R"))) break
    racine <- dirname(racine)
  }
  skip_if_not(file.exists(file.path(racine, "R", "i18n_dict_dom.R")))
  # Environnement héritant de base : le dictionnaire utilise c() et <-
  dict <- new.env(parent = globalenv())
  source(file.path(racine, "R", "i18n_dict_dom.R"), encoding = "UTF-8",
         local = dict)
  d <- dict$I18N_DOM_FR_EN
  expect_true(length(d) > 1000)
  expect_false(anyNA(d))
  expect_true(all(nzchar(names(d))))
})

test_that("transversales et longitudinales produisent toutes leurs sorties", {
  skip_if(Sys.getenv("MALARIA_MODULE_SMOKE") != "1",
          "Smoke modules opt-in : MALARIA_MODULE_SMOKE=1 requis")

  # Racine du projet : remonter depuis tests/testthat jusqu'à R/00_startup.R
  racine <- getwd()
  for (i in 1:5) {
    if (file.exists(file.path(racine, "R", "00_startup.R"))) break
    racine <- dirname(racine)
  }
  skip_if_not(file.exists(file.path(racine, "R", "00_startup.R")),
              "Racine projet introuvable")

  oldwd <- getwd()
  on.exit(setwd(oldwd), add = TRUE)
  setwd(racine)

  source("R/00_startup.R", encoding = "UTF-8")
  source("R/mod_import.R", encoding = "UTF-8")
  source("R/mod_transversales.R", encoding = "UTF-8")
  source("R/mod_longitudinales.R", encoding = "UTF-8")
  library(shiny)

  resultats <- new.env(parent = emptyenv())
  check <- function(tag, val) {
    resultats[[tag]] <- tryCatch(
      { force(val); "OK" },
      shiny.silent.error = function(e) "SILENCIEUX",
      error = function(e) paste("ERREUR:", conditionMessage(e)))
  }

  testServer(mod_transversales_server, {
    session$setInputs(source_data = "sim", n_sujets = 300, btn_charger = 1)
    session$setInputs(var_cas = "tdr_positif", var_cas_fr = "tdr_positif",
                      vars_fr = c("sexe", "milieu"),
                      var_cas_demo = "tdr_positif", var_age = "age",
                      var_sexe = "sexe",
                      var_cas_rp = "tdr_positif", var_groupe_rp = "milieu",
                      groupe_expose = "Rural", groupe_ref = "Urbain",
                      stratifier = FALSE, methode_ic = "wilson",
                      mesure_fr = "OR",
                      var_grappe = "district", pwr_precision = 3, pwr_deff = 1.5)
    check("table_desc", output$table_desc)
    check("desc_interpretation", output$desc_interpretation)
    check("table_prevalence", output$table_prevalence)
    check("plot_prevalence", output$plot_prevalence)
    check("prev_interpretation", output$prev_interpretation)
    check("plot_fr", output$plot_fr)
    check("table_fr", output$table_fr)
    check("fr_interpretation", output$fr_interpretation)
    check("evalue_fr", output$evalue_fr)
    check("plot_age", output$plot_age)
    check("plot_sexe", output$plot_sexe)
    check("rp_result", output$rp_result)
    check("deff", output$deff_resultat)
    check("pwr", output$pwr_transv_resultat)
    check("poisson", output$poisson_resultats)
    session$setInputs(mv_var_cas = "tdr_positif", mv_var_expo = "milieu",
                      mv_vars_ajust = c("sexe", "saison"), btn_mv = 1)
    for (i in 1:120) { later::run_now(0.2); Sys.sleep(0.05) }
    check("table_mv", output$table_mv)
    check("mv_result", output$mv_result)
    check("plot_mv", output$plot_mv)
  })

  testServer(mod_longitudinales_server, {
    session$setInputs(source_data = "sim", n_sujets = 120, n_visites = 5,
                      btn_charger = 1)
    session$setInputs(var_event = "episode", var_temps = "jours_suivi",
                      var_groupe_inc = "groupe",
                      unite_temps = "personnes-années",
                      var_present = "present", var_groupe_ret = "groupe",
                      var_biomarker = "hb_g_dl", var_temps_bio = "visite_num",
                      var_groupe_bio = "groupe",
                      var_episode = "episode", var_visite_ep = "visite_num",
                      var_groupe_ep = "groupe")
    check("table_cohorte", output$table_cohorte)
    check("cohorte_interpretation", output$cohorte_interpretation)
    check("plot_incidence", output$plot_incidence)
    check("table_incidence", output$table_incidence)
    check("inc_interpretation", output$inc_interpretation)
    check("irr_resultats", output$irr_resultats)
    check("pwr_longi", output$pwr_longi_resultat)
    check("plot_retention", output$plot_retention)
    check("plot_biomarker", output$plot_biomarker)
    check("table_biomarker", output$table_biomarker)
    check("plot_episode", output$plot_episode)
    session$setInputs(cox_temps = "jours_suivi", cox_event = "episode",
                      cox_groupe = "groupe", cox_vars = c("sexe", "age"),
                      btn_cox = 1)
    for (i in 1:120) { later::run_now(0.2); Sys.sleep(0.05) }
    check("table_cox", output$table_cox)
    check("cox_result", output$cox_result)
    check("plot_cox_forest", output$plot_cox_forest)
    check("plot_cox_km", output$plot_cox_km)
    # LME asynchrone : pomper la boucle later puis accepter OK ou SILENCIEUX
    session$setInputs(lme_outcome = "hb_g_dl", lme_temps = "visite_num",
                      lme_groupe = "groupe", btn_lme = 1)
    for (i in 1:200) { later::run_now(0.2); Sys.sleep(0.1) }
    check("table_lme", output$table_lme)
  })

  vals <- unlist(as.list(resultats))
  ko <- vals[grepl("^ERREUR", vals)]
  expect_length(ko, 0)
  if (length(ko)) print(ko)
})
