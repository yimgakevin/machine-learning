# Vérifie l'onglet Expert Temporel (7 techniques) en isolation.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(temporalTestsUI("temp"))
ids <- c(
  "temp-temp_cont_vars_ui", "temp-run_temp_continu", "temp-temp_cont_table",
  "temp-temp_cont_forest", "temp-temp_cont_summary",
  "temp-did_outcome_ui", "temp-did_group_ui", "temp-run_did",
  "temp-did_cells_table", "temp-did_coef_table", "temp-did_estimate_box",
  "temp-trend_vars_ui", "temp-run_trend", "temp-trend_summary_table",
  "temp-cusum_var_ui", "temp-run_cusum", "temp-cusum_table",
  "temp-boot_temp_vars_ui", "temp-run_boot_temp", "temp-boot_temp_table",
  "temp-hm_vars_ui", "temp-run_heatmap", "temp-hm_plot",
  "temp-traj_var_ui", "temp-traj_zone_ui", "temp-run_trajectory", "temp-traj_plot"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_TEMP_EXPERT_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_TEMP_EXPERT_UI_OK |", length(ids), "IDs namespacés\n")

set.seed(2026)
n_round <- 60
rounds <- rep(c("R1", "R2", "R3", "R4"), each = n_round)
region <- rep(rep(c("Nord", "Sud", "Est"), each = 20), 4)
groupe <- rep(rep(c("Traitement", "Controle"), each = 30), 4)
rang <- as.integer(factor(rounds, levels = c("R1", "R2", "R3", "R4")))
d <- data.frame(
  round = rounds,
  region = region,
  groupe = groupe,
  poids = round(rnorm(length(rounds), 12 + 0.5 * rang +
                        ifelse(groupe == "Traitement", 0.4, 0), 1.4), 1),
  muac = round(rnorm(length(rounds), 14 + 0.25 * rang, 1.1), 1),
  GAM = rbinom(length(rounds), 1, plogis(-2.0 + 0.25 * rang)),
  SAM = rbinom(length(rounds), 1, 0.04),
  stringsAsFactors = FALSE
)

verifier <- function(valeur, nom) {
  if (is.null(valeur)) stop("Sortie vide : ", nom)
  cat(sprintf("%-22s : %s\n", nom, paste(class(valeur), collapse = "/")))
}

ok <- tryCatch({
  shiny::testServer(
    temporalTestsServer,
    args = list(
      df_f = shiny::reactive(d),
      map_cols = shiny::reactive(list(survey = "round", region = "region")),
      audit_log = NULL,
      lang = shiny::reactive("fr")
    ),
    {
      session$setInputs(
        temporal_vague_col = "round",
        temporal_r1 = "R1",
        temporal_r2 = "R4",
        temporal_indicators = c("GAM", "SAM"),
        temporal_method = "auto",
        temporal_alpha = 0.05,
        temporal_by_zone = TRUE,
        temporal_zone_col = "region"
      )
      session$flushReact()

      vider_log <- function() session$userData$nutri_error_log <- list()
      verifier_log <- function(etape) {
        errs <- session$userData$nutri_error_log
        if (length(errs) > 0) {
          stop(etape, " : ",
               paste(vapply(errs, `[[`, "", "message"), collapse = " | "))
        }
      }

      # 1. Comparaison de moyennes continues
      vider_log()
      session$setInputs(
        run_temp_continu = 1,
        temp_cont_vars = c("poids", "muac"),
        temp_cont_conf = 0.95
      )
      session$flushReact()
      verifier(output$temp_cont_table, "temp_cont_table")
      verifier(output$temp_cont_forest, "temp_cont_forest")
      verifier(output$temp_cont_summary, "temp_cont_summary")
      verifier_log("comparaison continue")

      # 2. Difference-in-differences
      vider_log()
      session$setInputs(
        run_did = 1,
        did_outcome = "poids",
        did_group_col = "groupe",
        did_treat_label = "Traitement",
        did_control_label = "Controle"
      )
      session$flushReact()
      verifier(output$did_cells_table, "did_cells_table")
      verifier(output$did_coef_table, "did_coef_table")
      verifier(output$did_estimate_box, "did_estimate_box")
      verifier(output$did_plot, "did_plot")
      verifier_log("DID")

      # 3. Tendances multi-vagues
      vider_log()
      session$setInputs(
        run_trend = 1,
        trend_vars = c("GAM", "poids"),
        trend_plot_var = "GAM"
      )
      session$flushReact()
      verifier(output$trend_summary_table, "trend_summary_table")
      verifier(output$trend_plot, "trend_plot")
      verifier(output$trend_interpretation, "trend_interpretation")
      verifier_log("tendances")

      # 4. CUSUM
      vider_log()
      session$setInputs(
        run_cusum = 1,
        cusum_var = "GAM",
        cusum_zone_col = "region",
        cusum_target = 15,
        cusum_k = 0.5,
        cusum_h = 4
      )
      session$flushReact()
      verifier(output$cusum_table, "cusum_table")
      verifier(output$cusum_plot, "cusum_plot")
      verifier(output$cusum_alert_box, "cusum_alert_box")
      verifier_log("CUSUM")

      # 5. Bootstrap temporel
      vider_log()
      session$setInputs(
        run_boot_temp = 1,
        boot_temp_vars = "poids",
        boot_temp_n = 200,
        boot_temp_conf = 0.95
      )
      session$flushReact()
      verifier(output$boot_temp_table, "boot_temp_table")
      verifier(output$boot_temp_forest, "boot_temp_forest")
      verifier(output$boot_temp_summary, "boot_temp_summary")
      verifier_log("bootstrap")

      # 6. Heatmap temporelle
      vider_log()
      session$setInputs(
        run_heatmap = 1,
        hm_vars = c("GAM", "SAM", "poids"),
        hm_show = "values"
      )
      session$flushReact()
      verifier(output$hm_plot, "hm_plot")
      verifier(output$hm_summary, "hm_summary")
      verifier_log("heatmap")

      # 7. Trajectoires par zone
      vider_log()
      session$setInputs(
        run_trajectory = 1,
        traj_var = "GAM",
        traj_zone_col = "region"
      )
      session$flushReact()
      verifier(output$traj_plot, "traj_plot")
      verifier(output$traj_summary, "traj_summary")
      verifier(output$traj_anomaly_table, "traj_anomaly_table")
      verifier_log("trajectoires")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_TEMP_EXPERT_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_TEMP_EXPERT_OK\n") else quit(status = 1)
