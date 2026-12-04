# Vérifie le module Benchmarking avancé en isolation avec des données synthétiques.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(advancedBenchmarkingUI("bench"))
ids <- c(
  "bench-bench_ref_source", "bench-bench_upload", "bench-bench_indicators_ui",
  "bench-bench_agg_fn", "bench-bench_run", "bench-bench_status",
  "bench-bench_comparison_plot", "bench-bench_gap_plot",
  "bench-bench_percentile_plot", "bench-bench_detailed_table",
  "bench-bench_rankings_table", "bench-bench_zscore_plot",
  "bench-bench_report", "bench-bench_dl_comparison"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_ADVANCED_BENCHMARKING_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_ADVANCED_BENCHMARKING_UI_OK |", length(ids), "IDs namespacés\n")

set.seed(37)
n <- 60
d <- data.frame(
  region = rep(c("Nord", "Sud", "Est"), each = 20),
  GAM = round(runif(n, 0.03, 0.18), 3),
  SAM = round(runif(n, 0.005, 0.05), 3),
  MUAC = round(rnorm(n, 142, 9), 1),
  stringsAsFactors = FALSE
)

ok <- tryCatch({
  shiny::testServer(
    advancedBenchmarkingServer,
    args = list(
      data_reactive = shiny::reactive(d),
      lang = shiny::reactive("fr")
    ),
    {
      session$setInputs(
        bench_ref_source = "internal",
        bench_group_col = "region",
        bench_ref_level = "Nord",
        bench_indicators = c("GAM", "SAM", "MUAC"),
        bench_agg_fn = "mean",
        bench_run = 1
      )
      session$flushReact()
      cat("bench_comparison_plot :", class(output$bench_comparison_plot)[1], "\n")
      cat("bench_gap_plot        :", class(output$bench_gap_plot)[1], "\n")
      cat("bench_detailed_table  :", class(output$bench_detailed_table)[1], "\n")
      cat("bench_rankings_table  :", class(output$bench_rankings_table)[1], "\n")
      cat("bench_report          :", class(output$bench_report)[1], "\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_ADVANCED_BENCHMARKING_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_ADVANCED_BENCHMARKING_OK\n") else quit(status = 1)
