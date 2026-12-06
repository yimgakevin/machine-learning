# Vérifie le module inférentiel en isolation, y compris les 7 onglets experts.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(mod_infer_ui("infer"))
ids <- c(
  "infer-infer_x_ui", "infer-infer_y_ui", "infer-infer_alpha",
  "infer-run_infer", "infer-infer_summary_table", "infer-infer_all_cards",
  "infer-infer_plot", "infer-multi_outcome_ui", "infer-multi_forest",
  "infer-infer_expert_tabs", "infer-infer_paired_plot",
  "infer-infer_power_curve", "infer-infer_expert_summary_table",
  "infer-infer_power_grid", "infer-run_infer_power", "infer-infer_power_result",
  "infer-infer_bf_x_ui", "infer-run_infer_bf", "infer-infer_bf_table",
  "infer-infer_tost_grp_ui", "infer-run_infer_tost", "infer-infer_tost_result",
  "infer-infer_reg_outcome_ui", "infer-run_infer_reg", "infer-infer_reg_coef_table",
  "infer-infer_repeat_vars_ui", "infer-run_infer_repeat", "infer-infer_repeat_result",
  "infer-infer_es_x_ui", "infer-run_infer_es", "infer-infer_es_table",
  "infer-infer_expert_corrections_table", "infer-dl_expert_synthesis"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_INFER_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_INFER_UI_OK |", length(ids), "IDs namespacés\n")

set.seed(71)
n <- 60
d <- data.frame(
  GAM = rbinom(n, 1, 0.2),
  WHZ = rnorm(n, -0.3, 1.1),
  HAZ = rnorm(n, -0.6, 1.2),
  age_mois = sample(6:59, n, replace = TRUE),
  sexe = rep(c("M", "F"), n / 2),
  region = rep(c("Nord", "Sud"), length.out = n),
  stringsAsFactors = FALSE
)

verifier <- function(valeur, nom) {
  if (is.null(valeur)) stop("Sortie vide : ", nom)
  cat(sprintf("%-26s : %s\n", nom, paste(class(valeur), collapse = "/")))
}

ok <- tryCatch({
  shiny::testServer(
    mod_infer_server,
    args = list(
      df_f = shiny::reactive(d),
      vars_cat = shiny::reactive(c("GAM", "sexe", "region")),
      vars_num = shiny::reactive(c("WHZ", "HAZ", "age_mois"))
    ),
    {
      session$setInputs(
        infer_x = "sexe", infer_y = "WHZ", infer_alpha = 0.05,
        multi_out = "GAM", multi_vars = c("WHZ", "age_mois"),
        infer_paired_x1 = "WHZ", infer_paired_x2 = "HAZ",
        infer_paired_alpha = 0.05,
        infer_power_n = 60, infer_power_effect = 0.5,
        infer_power_alpha = 0.05, infer_power_k = 2,
        infer_power_type = "t2",
        run_infer = 1
      )
      session$flushReact()

      # Sélecteurs dynamiques (15 sorties renderUI)
      for (nm in c("infer_x_ui", "infer_y_ui", "multi_outcome_ui", "multi_vars_ui",
                   "infer_paired_x1_ui", "infer_paired_x2_ui",
                   "infer_bf_x_ui", "infer_bf_y_ui",
                   "infer_tost_grp_ui", "infer_tost_y_ui",
                   "infer_es_x_ui", "infer_es_y_ui",
                   "infer_repeat_vars_ui")) {
        verifier(output[[nm]], nm)
      }

      verifier(output$infer_type_badge, "infer_type_badge")
      verifier(output$infer_summary_table, "infer_summary_table")
      verifier(output$infer_all_cards, "infer_all_cards")
      verifier(output$infer_plot, "infer_plot")
      verifier(output$multi_summary, "multi_summary")
      verifier(output$multi_forest, "multi_forest")

      session$setInputs(run_infer_paired = 1)
      session$flushReact()
      verifier(output$infer_paired_plot, "infer_paired_plot")
      verifier(output$infer_paired_cards, "infer_paired_cards")

      vider_log <- function() session$userData$nutri_error_log <- list()
      verifier_log <- function(etape) {
        errs <- session$userData$nutri_error_log
        if (length(errs) > 0) {
          stop(etape, " : ",
               paste(vapply(errs, `[[`, "", "message"), collapse = " | "))
        }
      }

      # Puissance
      vider_log()
      session$setInputs(run_infer_power = 1)
      session$flushReact()
      verifier(output$infer_power_result, "infer_power_result")
      verifier(output$infer_power_curve, "infer_power_curve")
      verifier(output$infer_power_grid, "infer_power_grid")
      verifier_log("puissance")

      # Bayes Factor
      vider_log()
      session$setInputs(
        infer_bf_x = "sexe",
        infer_bf_y = "WHZ",
        run_infer_bf = 1
      )
      session$flushReact()
      verifier(output$infer_bf_table, "infer_bf_table")
      verifier(output$infer_bf_interpretation, "infer_bf_interpretation")
      verifier_log("Bayes Factor")

      # TOST
      vider_log()
      session$setInputs(
        infer_tost_grp = "sexe",
        infer_tost_y = "WHZ",
        infer_tost_delta = 0.5,
        infer_tost_alpha = 0.05,
        run_infer_tost = 1
      )
      session$flushReact()
      verifier(output$infer_tost_result, "infer_tost_result")
      verifier(output$infer_tost_plot, "infer_tost_plot")
      verifier_log("TOST")

      # Régression multivariée
      vider_log()
      session$setInputs(
        infer_reg_outcome = "WHZ",
        infer_reg_pred = c("HAZ", "age_mois"),
        run_infer_reg = 1
      )
      session$flushReact()
      verifier(output$infer_reg_outcome_ui, "infer_reg_outcome_ui")
      verifier(output$infer_reg_pred_ui, "infer_reg_pred_ui")
      verifier(output$infer_reg_coef_table, "infer_reg_coef_table")
      verifier(output$infer_reg_summary, "infer_reg_summary")
      verifier(output$infer_reg_vif_table, "infer_reg_vif_table")
      verifier(output$infer_reg_vif_interp, "infer_reg_vif_interp")
      verifier(output$infer_reg_diag_table, "infer_reg_diag_table")
      verifier(output$infer_reg_forest, "infer_reg_forest")
      verifier(output$infer_reg_diag_plots, "infer_reg_diag_plots")
      verifier_log("régression")

      # Friedman
      vider_log()
      session$setInputs(
        infer_repeat_vars = c("WHZ", "HAZ", "age_mois"),
        infer_repeat_alpha = 0.05,
        run_infer_repeat = 1
      )
      session$flushReact()
      verifier(output$infer_repeat_result, "infer_repeat_result")
      verifier(output$infer_repeat_plot, "infer_repeat_plot")
      verifier(output$infer_repeat_posthoc, "infer_repeat_posthoc")
      verifier_log("Friedman")

      # Tailles d'effet + bootstrap
      vider_log()
      session$setInputs(
        infer_es_x = "sexe",
        infer_es_y = "WHZ",
        infer_es_B = 500,
        run_infer_es = 1
      )
      session$flushReact()
      verifier(output$infer_es_table, "infer_es_table")
      verifier(output$infer_es_interpretation, "infer_es_interpretation")
      verifier_log("tailles d'effet")

      # Synthèse expert (8e onglet) : agrège fréquentiste, bayésien, puissance, TOST
      vider_log()
      verifier(output$infer_expert_summary_table, "infer_expert_summary_table")
      verifier(output$infer_expert_corrections_table, "infer_expert_corrections_table")
      verifier_log("synthèse expert")

      # Export réel de la synthèse expert
      vider_log()
      p_syn <- output$dl_expert_synthesis
      if (!is.character(p_syn) || length(p_syn) != 1L || !file.exists(p_syn))
        stop("Export de synthèse expert absent")
      syn <- utils::read.csv(p_syn, check.names = FALSE, fileEncoding = "UTF-8")
      if (nrow(syn) == 0) stop("Export de synthèse expert vide")
      verifier_log("export synthèse expert")
      cat(sprintf("%-26s : %s lignes\n", "dl_expert_synthesis", nrow(syn)))
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_INFER_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_INFER_OK | 33 IDs UI, 45 sorties, 1 export réel\n") else quit(status = 1)
