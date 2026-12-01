# Garde-fou : les moteurs d'analyse instrumentés ne doivent pas réintroduire
# de tryCatch qui avale une erreur sans passer par le journal.

moteurs_instrumentes <- c(
  "measures.R",
  "module_zscore_oms.R",
  "module_iycf.R",
  "module_prevalence_smart.R",
  "module_secu_alimentaire.R",
  "module_infer_expert.R",
  "mod_predictif.R",
  "module_predictif.R",
  "mod_rdim.R",
  "carto_server_pro.R",
  "carto_server_outputs.R",
  "mod_survie.R",
  "mod_prevalence.R",
  "inferentiel_v4.R",
  "module_desc_expert.R",
  "mod_expert_helpers.R",
  "mod_secu_alim.R",
  "module_rdim_expert.R",
  "module_carto_v2.R",
  "mod_infer.R",
  "mod_descoms.R",
  "mod_zscore.R",
  "module_temporel_expert.R",
  "mod_epidemio.R",
  "mod_rapport.R",
  "module_menage_protection.R",
  "mod_import.R",
  "module_mortalite.R",
  "zscore_expert_engine.R",
  "module_kobo_import.R",
  "mod_advanced_forecasting.R",
  "module_paludisme.R",
  "module_handicap_wg.R",
  "module_anemie.R",
  "module_wash.R",
  "module_qualite_smart.R",
  "mod_uni.R",
  "mod_oms.R",
  "mod_clust.R",
  "mod_biv.R",
  "mod_dplyr.R",
  "mod_accueil.R",
  "mod_temporal_tests.R",
  "mod_qualite_auto.R",
  "mod_explor.R",
  "mod_dashboard_exec.R",
  "expert_analyzer_engine.R",
  "carto_predictive_engine.R",
  "mod_advanced_geolocation.R",
  "mod_advanced_benchmarking.R"
)

contient_appel <- function(expr, noms) {
  if (is.function(expr)) return(contient_appel(body(expr), noms))
  if (!is.call(expr)) return(FALSE)
  tete <- expr[[1]]
  if (is.symbol(tete) && as.character(tete) == "function") {
    return(contient_appel(expr[[3]], noms))
  }
  if (is.symbol(tete) && as.character(tete) %in% noms) return(TRUE)
  any(vapply(as.list(expr)[-1], contient_appel, logical(1), noms = noms))
}

corps_fonction <- function(handler) {
  if (is.function(handler)) return(body(handler))
  if (is.call(handler) && is.symbol(handler[[1]]) &&
      identical(as.character(handler[[1]]), "function")) {
    return(handler[[3]])
  }
  NULL
}

trycatch_non_journalises <- function(expr) {
  if (is.function(expr)) return(trycatch_non_journalises(body(expr)))
  if (!is.call(expr)) return(character(0))

  manquants <- character(0)
  tete <- expr[[1]]
  if (is.symbol(tete) && identical(as.character(tete), "tryCatch")) {
    args <- as.list(expr)[-1]
    nms  <- names(args)
    if (is.null(nms)) nms <- rep("", length(args))
    idx <- which(nms == "error")
    if (length(idx) > 0) {
      handler <- args[[idx[1]]]
      if (!is.null(handler)) {
        journalise <- is.call(handler) && is.symbol(handler[[1]]) &&
          identical(as.character(handler[[1]]), "nutri_fallback")
        if (!journalise) {
          corps <- corps_fonction(handler)
          journalise <- !is.null(corps) &&
            contient_appel(corps, c("nutri_log_error", "nutri_fallback"))
        }
        if (!journalise) manquants <- "tryCatch sans journal"
      }
    }
  }

  enfants <- unlist(
    lapply(as.list(expr)[-1], trycatch_non_journalises),
    use.names = FALSE
  )
  c(manquants, enfants)
}

test_that("aucun moteur d'analyse n'avale une erreur sans la journaliser", {
  for (f in moteurs_instrumentes) {
    chemin <- file.path("..", "..", f)
    expect_true(file.exists(chemin), info = f)
    expr <- parse(chemin)
    manquants <- unlist(lapply(as.list(expr), trycatch_non_journalises))
    expect_equal(manquants, character(0), info = f)
  }
})
