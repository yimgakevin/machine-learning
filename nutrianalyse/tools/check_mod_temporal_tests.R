# Vérifie le module Tests temporels en isolation avec deux vagues synthétiques.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(temporalTestsUI("temp"))
ids <- c(
  "temp-temporal_vague_col_ui", "temp-temporal_r1_ui", "temp-temporal_r2_ui",
  "temp-temporal_indicators_ui", "temp-temporal_zone_col_ui",
  "temp-temporal_method", "temp-temporal_alpha", "temp-temporal_by_zone",
  "temp-run_temporal_test", "temp-temporal_results_table",
  "temp-temporal_comparison_plot", "temp-temporal_interpretation",
  "temp-temporal_zone_table", "temp-temporal_zone_plot"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_TEMPORAL_TESTS_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_TEMPORAL_TESTS_UI_OK |", length(ids), "IDs namespacés\n")

set.seed(89)
n <- 120
round <- rep(c("R1", "R2"), each = 60)
region <- sample(c("Nord", "Sud", "Est"), n, replace = TRUE)
p <- ifelse(round == "R1", 0.10, 0.18) + ifelse(region == "Nord", 0.04, 0)
d <- data.frame(
  round = round,
  GAM = rbinom(n, 1, p),
  SAM = rbinom(n, 1, ifelse(round == "R1", 0.02, 0.035)),
  region = region,
  stringsAsFactors = FALSE
)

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
        temporal_r2 = "R2",
        temporal_indicators = c("GAM", "SAM"),
        temporal_method = "auto",
        temporal_alpha = 0.05,
        temporal_by_zone = TRUE,
        temporal_zone_col = "region",
        run_temporal_test = 1
      )
      session$flushReact()
      cat("temporal_results_table :", class(output$temporal_results_table)[1], "\n")
      cat("temporal_comparison_plot:", class(output$temporal_comparison_plot)[1], "\n")
      cat("temporal_interpretation:", class(output$temporal_interpretation)[1], "\n")
      cat("temporal_zone_table    :", class(output$temporal_zone_table)[1], "\n")
      cat("temporal_zone_plot     :", class(output$temporal_zone_plot)[1], "\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_TEMPORAL_TESTS_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_TEMPORAL_TESTS_OK\n") else quit(status = 1)
