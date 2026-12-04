# Vérifie le module Prévisions avancées en isolation avec une série synthétique.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(advancedForecastingUI("forecast"))
ids <- c(
  "forecast-sel_date_col", "forecast-sel_value_col", "forecast-sel_agg_fn",
  "forecast-fc_temporal", "forecast-fc_horizon", "forecast-fc_method",
  "forecast-fc_run", "forecast-fc_forecast_plot", "forecast-fc_forecast_table",
  "forecast-fc_diagnostics", "forecast-fc_backtest_table",
  "forecast-fc_backtest_note", "forecast-fc_acf_plot",
  "forecast-fc_residuals_plot", "forecast-fc_dl_csv"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_ADVANCED_FORECASTING_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_ADVANCED_FORECASTING_UI_OK |", length(ids), "IDs namespacés\n")

set.seed(23)
mois <- seq(as.Date("2023-01-01"), by = "month", length.out = 24)
d <- data.frame(
  date = rep(mois, each = 2),
  valeur = 45 + seq_along(rep(mois, each = 2)) * 0.4 +
    sin(seq_along(rep(mois, each = 2)) / 3) * 4 +
    rnorm(length(mois) * 2, 0, 0.6),
  region = rep(c("Nord", "Sud"), length.out = length(mois) * 2),
  stringsAsFactors = FALSE
)

ok <- tryCatch({
  shiny::testServer(
    advancedForecastingServer,
    args = list(
      data_reactive = shiny::reactive(d),
      map_cols = shiny::reactive(list()),
      lang = shiny::reactive("fr")
    ),
    {
      session$setInputs(
        date_col = "date",
        value_col = "valeur",
        agg_fn = "mean",
        fc_temporal = "month",
        fc_method = "ets",
        fc_horizon = 6,
        fc_adf_test = TRUE,
        fc_acf_plot = FALSE,
        fc_residuals = TRUE,
        fc_run = 1
      )
      session$flushReact()
      cat("fc_forecast_plot   :", class(output$fc_forecast_plot)[1], "\n")
      cat("fc_forecast_table  :", class(output$fc_forecast_table)[1], "\n")
      cat("fc_diagnostics     :", class(output$fc_diagnostics)[1], "\n")
      cat("fc_backtest_table  :", class(output$fc_backtest_table)[1], "\n")
      cat("fc_backtest_note   :", class(output$fc_backtest_note)[1], "\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_ADVANCED_FORECASTING_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_ADVANCED_FORECASTING_OK\n") else quit(status = 1)
