# Vérifie le Dashboard exécutif en isolation avec des indicateurs synthétiques.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(dashboardExecUI("exec"))
ids <- c(
  "exec-exec_status_badge", "exec-refresh_dashboard", "exec-exec_score_global",
  "exec-exec_alertes_panel", "exec-exec_kpi_anthro", "exec-exec_kpi_muac_z",
  "exec-exec_kpi_secu_row", "exec-exec_prevalence_bars",
  "exec-exec_gauge_gam_html", "exec-exec_gauge_sam_html",
  "exec-exec_gauge_stunting_html", "exec-exec_gauge_muac_html",
  "exec-exec_heatmap_zones", "exec-exec_priority_table",
  "exec-exec_recommandations", "exec-exec_zscore_dist"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_DASHBOARD_EXEC_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_DASHBOARD_EXEC_UI_OK |", length(ids), "IDs namespacés\n")

set.seed(41)
n <- 90
d <- data.frame(
  region = rep(c("Nord", "Sud", "Est"), each = 30),
  GAM = rbinom(n, 1, 0.12),
  SAM = rbinom(n, 1, 0.03),
  Stunting = rbinom(n, 1, 0.25),
  Underweight = rbinom(n, 1, 0.15),
  MUAC_GAM = rbinom(n, 1, 0.08),
  MUAC_SAM = rbinom(n, 1, 0.02),
  .whz = rnorm(n, -0.7, 1.1),
  .haz = rnorm(n, -1.0, 1.2),
  .waz = rnorm(n, -0.8, 1.0),
  FCS = round(runif(n, 20, 60), 1),
  rCSI = round(runif(n, 4, 24), 1),
  stringsAsFactors = FALSE
)

ok <- tryCatch({
  shiny::testServer(
    dashboardExecServer,
    args = list(
      df_f = shiny::reactive(d),
      map_cols = shiny::reactive(list(region = "region")),
      mapped_data = shiny::reactive(d),
      has_oms = shiny::reactive(TRUE),
      audit_log = NULL,
      lang = shiny::reactive("fr"),
      filter_context = NULL
    ),
    {
      session$flushReact()
      cat("exec_status_badge     :", class(output$exec_status_badge)[1], "\n")
      cat("exec_score_global     :", class(output$exec_score_global)[1], "\n")
      cat("exec_kpi_anthro       :", class(output$exec_kpi_anthro)[1], "\n")
      cat("exec_prevalence_bars  :", class(output$exec_prevalence_bars)[1], "\n")
      cat("exec_heatmap_zones    :", class(output$exec_heatmap_zones)[1], "\n")
      cat("exec_priority_table   :", class(output$exec_priority_table)[1], "\n")
      cat("exec_recommandations  :", class(output$exec_recommandations)[1], "\n")
      cat("exec_zscore_dist      :", class(output$exec_zscore_dist)[1], "\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_DASHBOARD_EXEC_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_DASHBOARD_EXEC_OK\n") else quit(status = 1)
