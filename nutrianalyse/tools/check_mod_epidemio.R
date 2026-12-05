# Vérifie le module Épidémiologie en isolation, y compris les 7 onglets experts.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(epidemioUI("epi"))
ids <- c(
  "epi-sel_exposition", "epi-sel_outcome", "epi-sel_expositions_multi",
  "epi-sel_outcome_multi", "epi-sel_var_ord", "epi-sel_outcome_ca",
  "epi-sel_expo_mh", "epi-sel_out_mh", "epi-sel_strata_mh",
  "epi-res_2x2_table", "epi-plot_mesures_2x2", "epi-table_multi",
  "epi-ca_table", "epi-mh_strata_table",
  "epi-epid_screen_outcome_ui", "epi-run_screen", "epi-epid_screen_table",
  "epi-epid_multi_outcome_ui", "epi-run_multi_logistic", "epi-epid_multi_coef_table",
  "epi-epid_pois_outcome_ui", "epi-run_poisson", "epi-epid_pois_coef_table",
  "epi-epid_dr_dose_ui", "epi-run_dose_response", "epi-epid_dr_table",
  "epi-epid_inter_outcome_ui", "epi-run_interaction", "epi-epid_inter_coef_table",
  "epi-epid_het_expo_ui", "epi-run_heterogeneity", "epi-epid_het_table",
  "epi-epid_paf_expo_ui", "epi-run_paf_adj", "epi-epid_paf_result"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_EPIDEMIO_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_EPIDEMIO_UI_OK |", length(ids), "IDs namespacés\n")

set.seed(83)
n <- 150
exposition <- rbinom(n, 1, 0.42)
region <- sample(c("Nord", "Sud", "Est"), n, replace = TRUE)
sexe <- sample(c("M", "F"), n, replace = TRUE)
p <- plogis(-2.1 + 0.9 * exposition + ifelse(region == "Nord", 0.4, 0))
d <- data.frame(
  exposition = exposition,
  GAM = rbinom(n, 1, p),
  sexe = sexe,
  region = region,
  niveau = sample(1:4, n, replace = TRUE),
  nb_consult = rpois(n, 2),
  poids = round(rnorm(n, 12, 2), 1),
  stringsAsFactors = FALSE
)

verifier <- function(valeur, nom) {
  if (is.null(valeur)) stop("Sortie vide : ", nom)
  cat(sprintf("%-26s : %s\n", nom, paste(class(valeur), collapse = "/")))
}

ok <- tryCatch({
  shiny::testServer(
    epidemioServer,
    args = list(
      df_f = shiny::reactive(d),
      map_cols = shiny::reactive(list()),
      lang = shiny::reactive("fr")
    ),
    {
      session$setInputs(
        var_expo = "exposition",
        var_out = "GAM",
        conf_level = 0.95,
        run_2x2 = 1,
        vars_multi = c("exposition", "sexe"),
        var_out_multi = "GAM",
        conf_multi = 0.95,
        multi_show_sig = FALSE,
        multi_sort_or = TRUE,
        run_multi = 1,
        var_ord = "niveau",
        var_out_ca = "GAM",
        run_ca = 1,
        expo_mh = "exposition",
        out_mh = "GAM",
        strata_mh = "region",
        run_mh = 1
      )
      session$flushReact()
      verifier(output$res_2x2_table, "res_2x2_table")
      verifier(output$plot_mesures_2x2, "plot_mesures_2x2")
      verifier(output$table_multi, "table_multi")
      verifier(output$ca_table, "ca_table")
      verifier(output$mh_strata_table, "mh_strata_table")

      # Sélecteurs dynamiques (9)
      verifier(output$sel_exposition, "sel_exposition")
      verifier(output$sel_outcome, "sel_outcome")
      verifier(output$sel_expositions_multi, "sel_expositions_multi")
      verifier(output$sel_outcome_multi, "sel_outcome_multi")
      verifier(output$sel_var_ord, "sel_var_ord")
      verifier(output$sel_outcome_ca, "sel_outcome_ca")
      verifier(output$sel_expo_mh, "sel_expo_mh")
      verifier(output$sel_out_mh, "sel_out_mh")
      verifier(output$sel_strata_mh, "sel_strata_mh")

      # Lectures et graphiques de base
      verifier(output$res_2x2_html, "res_2x2_html")
      verifier(output$interpretation_2x2, "interpretation_2x2")
      verifier(output$forest_or, "forest_or")
      verifier(output$multi_summary, "multi_summary")
      verifier(output$ca_result_html, "ca_result_html")
      verifier(output$ca_trend_plot, "ca_trend_plot")
      verifier(output$mh_result_html, "mh_result_html")
      verifier(output$mh_forest, "mh_forest")

      vider_log <- function() session$userData$nutri_error_log <- list()
      verifier_log <- function(etape) {
        errs <- session$userData$nutri_error_log
        if (length(errs) > 0) {
          stop(etape, " : ",
               paste(vapply(errs, `[[`, "", "message"), collapse = " | "))
        }
      }

      # 1. Screening logistique univarié
      vider_log()
      session$setInputs(
        epid_screen_outcome = "GAM",
        epid_screen_vars = c("exposition", "sexe", "region", "niveau"),
        epid_screen_conf = 0.95,
        run_screen = 1
      )
      session$flushReact()
      verifier(output$epid_screen_table, "epid_screen_table")
      verifier(output$epid_screen_forest, "epid_screen_forest")
      verifier_log("screening logistique")

      # 2. Logistique multivariée
      vider_log()
      session$setInputs(
        epid_multi_outcome = "GAM",
        epid_multi_pred = c("exposition", "sexe", "region", "niveau"),
        epid_multi_conf = 0.95,
        epid_multi_stepwise = FALSE,
        run_multi_logistic = 1
      )
      session$flushReact()
      verifier(output$epid_multi_coef_table, "epid_multi_coef_table")
      verifier(output$epid_multi_forest, "epid_multi_forest")
      verifier(output$epid_multi_roc, "epid_multi_roc")
      verifier(output$epid_multi_vif_table, "epid_multi_vif_table")
      verifier(output$epid_multi_diag_table, "epid_multi_diag_table")
      verifier(output$epid_multi_summary, "epid_multi_summary")
      verifier(output$epid_multi_diag_interp, "epid_multi_diag_interp")
      verifier_log("logistique multivariée")

      # 3. Poisson / binomiale négative
      vider_log()
      session$setInputs(
        epid_pois_outcome = "nb_consult",
        epid_pois_pred = c("exposition", "sexe", "region"),
        epid_pois_offset = "",
        epid_pois_type = "poisson",
        run_poisson = 1
      )
      session$flushReact()
      verifier(output$epid_pois_coef_table, "epid_pois_coef_table")
      verifier(output$epid_pois_diag, "epid_pois_diag")
      verifier_log("Poisson")

      # 4. Dose-réponse
      vider_log()
      session$setInputs(
        epid_dr_dose = "niveau",
        epid_dr_outcome = "GAM",
        epid_dr_ndoses = 4,
        run_dose_response = 1
      )
      session$flushReact()
      verifier(output$epid_dr_table, "epid_dr_table")
      verifier(output$epid_dr_plot, "epid_dr_plot")
      verifier(output$epid_dr_summary, "epid_dr_summary")
      verifier_log("dose-réponse")

      # 5. Interaction
      vider_log()
      session$setInputs(
        epid_inter_outcome = "GAM",
        epid_inter_expo1 = "exposition",
        epid_inter_expo2 = "sexe",
        run_interaction = 1
      )
      session$flushReact()
      verifier(output$epid_inter_coef_table, "epid_inter_coef_table")
      verifier(output$epid_inter_result, "epid_inter_result")
      verifier(output$epid_inter_plot, "epid_inter_plot")
      verifier_log("interaction")

      # 6. Hétérogénéité I²
      vider_log()
      session$setInputs(
        epid_het_outcome = "GAM",
        epid_het_expo = "exposition",
        epid_het_strata = "region",
        run_heterogeneity = 1
      )
      session$flushReact()
      verifier(output$epid_het_table, "epid_het_table")
      verifier(output$epid_het_forest, "epid_het_forest")
      verifier(output$epid_het_summary, "epid_het_summary")
      verifier_log("hétérogénéité")

      # 7. PAF ajusté
      vider_log()
      session$setInputs(
        epid_paf_outcome = "GAM",
        epid_paf_expo = "exposition",
        epid_paf_conf = c("sexe", "region"),
        run_paf_adj = 1
      )
      session$flushReact()
      verifier(output$epid_paf_result, "epid_paf_result")
      verifier(output$epid_paf_details, "epid_paf_details")
      verifier_log("PAF ajusté")

      # Exports réels (downloadHandler -> fichier temporaire)
      p_csv <- output$dl_csv
      if (!is.character(p_csv) || !file.exists(p_csv))
        stop("Export CSV 2x2 absent")
      csv <- utils::read.csv(p_csv, check.names = FALSE)
      if (nrow(csv) != 7) stop("Export CSV 2x2 : ", nrow(csv), " lignes")

      p_multi <- output$dl_multi_csv
      if (!is.character(p_multi) || !file.exists(p_multi))
        stop("Export CSV multi-exposition absent")
      multi <- utils::read.csv(p_multi, check.names = FALSE)
      if (nrow(multi) < 2) stop("Export CSV multi-exposition incomplet")

      p_png <- output$dl_forest_png
      if (!is.character(p_png) || !file.exists(p_png) || file.info(p_png)$size == 0)
        stop("Export PNG forest plot absent ou vide")

      p_xlsx <- output$dl_excel
      if (!is.character(p_xlsx) || !file.exists(p_xlsx))
        stop("Export Excel absent")
      sheets <- openxlsx::getSheetNames(p_xlsx)
      if (!all(c("Tableau 2x2", "Multi-exposition", "Cochran-Armitage",
                 "Mantel-Haenszel") %in% sheets))
        stop("Feuilles Excel manquantes : ", paste(sheets, collapse = ", "))

      cat("exports           :", length(sheets), "feuille(s) Excel |",
          nrow(csv), "mesures 2x2 |", nrow(multi), "expositions\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_EPIDEMIO_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_EPIDEMIO_OK\n") else quit(status = 1)
