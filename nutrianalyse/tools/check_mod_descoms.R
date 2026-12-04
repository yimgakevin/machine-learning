# Vérifie le module descriptif en isolation, y compris les 7 onglets experts.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(mod_descoms_ui("descoms"))
ids <- c(
  "descoms-desc_by_ui", "descoms-desc_vars_ui", "descoms-desc_add_p",
  "descoms-dl_gt", "descoms-desc_gt_out", "descoms-desc_corr_plot",
  "descoms-desc_zscore_plot", "descoms-desc_expert_tabs",
  "descoms-desc_boot_var_ui", "descoms-run_desc_boot", "descoms-desc_boot_table",
  "descoms-desc_robust_var_ui", "descoms-run_desc_robust", "descoms-desc_robust_table",
  "descoms-desc_norm_var_ui", "descoms-run_desc_norm", "descoms-desc_norm_table",
  "descoms-desc_outlier_var_ui", "descoms-run_desc_outlier", "descoms-desc_outlier_table",
  "descoms-desc_distfit_var_ui", "descoms-run_desc_distfit", "descoms-desc_distfit_table",
  "descoms-desc_profile_vars_ui", "descoms-run_desc_profile", "descoms-desc_profile_table",
  "descoms-desc_cor_adv_vars_ui", "descoms-run_desc_cor_adv", "descoms-desc_cor_adv_table"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_DESCOMS_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_DESCOMS_UI_OK |", length(ids), "IDs namespacés\n")

set.seed(61)
n <- 50
d <- data.frame(
  WHZ = rnorm(n, -0.3, 1.1),
  HAZ = rnorm(n, -0.6, 1.2),
  WAZ = rnorm(n, -0.4, 1.0),
  age_mois = sample(6:59, n, replace = TRUE),
  sexe = rep(c("M", "F"), n / 2),
  region = rep(c("Nord", "Sud"), length.out = n),
  stringsAsFactors = FALSE
)

verifier <- function(valeur, nom) {
  if (is.null(valeur)) stop("Sortie vide : ", nom)
  cat(sprintf("%-24s : %s\n", nom, paste(class(valeur), collapse = "/")))
}

ok <- tryCatch({
  shiny::testServer(
    mod_descoms_server,
    args = list(
      df_f = shiny::reactive(d),
      vars_cat = shiny::reactive(c("sexe", "region")),
      vars_num = shiny::reactive(c("WHZ", "HAZ", "WAZ", "age_mois")),
      map_cols = shiny::reactive(list(whz = "WHZ", haz = "HAZ", waz = "WAZ")),
      gpal = function(n, type = "cat") grDevices::rainbow(n)
    ),
    {
      session$setInputs(
        desc_by = "none",
        desc_vars = c("WHZ", "HAZ", "age_mois", "sexe"),
        desc_add_p = FALSE,
        desc_grp = "sexe",
        desc_corr_vars = c("WHZ", "HAZ", "age_mois"),
        desc_boot_var = "WHZ",
        desc_boot_B = 500,
        desc_boot_conf = 0.95,
        run_desc_boot = 1
      )
      session$flushReact()
      verifier(output$desc_gt_out, "desc_gt_out")
      verifier(output$desc_corr_plot, "desc_corr_plot")
      verifier(output$desc_zscore_plot, "desc_zscore_plot")
      verifier(output$desc_boot_table, "desc_boot_table")
      verifier(output$desc_boot_comparison, "desc_boot_comparison")

      vider_log <- function() session$userData$nutri_error_log <- list()
      verifier_log <- function(etape) {
        errs <- session$userData$nutri_error_log
        if (length(errs) > 0) {
          stop(etape, " : ",
               paste(vapply(errs, `[[`, "", "message"), collapse = " | "))
        }
      }

      # Robustesse
      vider_log()
      session$setInputs(desc_robust_var = "WHZ", run_desc_robust = 1)
      session$flushReact()
      verifier(output$desc_robust_table, "desc_robust_table")
      verifier_log("robustesse")

      # Normalité
      vider_log()
      session$setInputs(
        desc_norm_var = "WHZ",
        desc_norm_alpha = 0.05,
        run_desc_norm = 1
      )
      session$flushReact()
      verifier(output$desc_norm_table, "desc_norm_table")
      verifier(output$desc_norm_qqplot, "desc_norm_qqplot")
      verifier(output$desc_norm_verdict, "desc_norm_verdict")
      verifier_log("normalité")

      # Outliers
      vider_log()
      session$setInputs(desc_outlier_var = "WHZ", run_desc_outlier = 1)
      session$flushReact()
      verifier(output$desc_outlier_table, "desc_outlier_table")
      verifier(output$desc_outlier_plot, "desc_outlier_plot")
      verifier_log("outliers")

      # Distributions
      vider_log()
      session$setInputs(desc_distfit_var = "WHZ", run_desc_distfit = 1)
      session$flushReact()
      verifier(output$desc_distfit_table, "desc_distfit_table")
      verifier(output$desc_distfit_best, "desc_distfit_best")
      verifier(output$desc_distfit_plot, "desc_distfit_plot")
      verifier_log("distributions")

      # Profil par groupe
      vider_log()
      session$setInputs(
        desc_profile_vars = c("WHZ", "HAZ", "age_mois"),
        desc_profile_grp = "sexe",
        run_desc_profile = 1
      )
      session$flushReact()
      verifier(output$desc_profile_table, "desc_profile_table")
      verifier(output$desc_profile_heatmap, "desc_profile_heatmap")
      verifier_log("profil de groupe")

      # Corrélations avancées
      vider_log()
      session$setInputs(
        desc_cor_adv_vars = c("WHZ", "HAZ", "age_mois"),
        desc_cor_method = "spearman",
        desc_cor_padj = "BH",
        run_desc_cor_adv = 1
      )
      session$flushReact()
      verifier(output$desc_cor_adv_table, "desc_cor_adv_table")
      verifier(output$desc_cor_adv_summary, "desc_cor_adv_summary")
      verifier(output$desc_cor_adv_plot, "desc_cor_adv_plot")
      verifier_log("corrélations avancées")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_DESCOMS_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_DESCOMS_OK\n") else quit(status = 1)
