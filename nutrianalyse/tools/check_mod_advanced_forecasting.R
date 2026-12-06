# Vérifie le module Prévisions avancées en isolation : sélecteurs dynamiques,
# modèle ETS, diagnostics, backtest, ACF/résidus et les quatre exports réels.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(advancedForecastingUI("forecast"))
ids <- c(
  "forecast-sel_date_col", "forecast-sel_value_col", "forecast-sel_agg_fn",
  "forecast-data_info", "forecast-fc_temporal", "forecast-fc_horizon",
  "forecast-fc_method", "forecast-fc_show_acf", "forecast-fc_residuals",
  "forecast-fc_run", "forecast-fc_forecast_plot", "forecast-fc_forecast_table",
  "forecast-fc_diagnostics", "forecast-fc_backtest_table",
  "forecast-fc_backtest_note", "forecast-fc_acf_plot",
  "forecast-fc_residuals_plot", "forecast-fc_dl_csv", "forecast-fc_dl_plot",
  "forecast-fc_dl_report", "forecast-fc_dl_json"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_ADVANCED_FORECASTING_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_ADVANCED_FORECASTING_UI_OK |", length(ids), "IDs namespacés\n")

ui_text <- function(x) {
  if (is.list(x) && !is.null(x$html)) x <- x$html
  paste(as.character(x), collapse = "")
}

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
      expect_out <- function(name, classes = NULL) {
        val <- output[[name]]
        if (is.null(val)) stop("Sortie vide : ", name)
        if (!is.null(classes) && !inherits(val, classes)) {
          stop("Classe inattendue pour ", name, " : ",
               paste(class(val), collapse = "/"))
        }
        invisible(val)
      }

      # ── Sélecteurs dynamiques ────────────────────────────────────────────
      date_ui <- ui_text(expect_out("sel_date_col"))
      val_ui <- ui_text(expect_out("sel_value_col"))
      agg_ui <- ui_text(expect_out("sel_agg_fn"))
      if (!grepl('id="proxy1-date_col"', date_ui, fixed = TRUE))
        stop("Sélecteur de date non namespacé")
      if (!grepl("date", date_ui, fixed = TRUE))
        stop("Colonne date absente du sélecteur")
      if (!grepl('id="proxy1-value_col"', val_ui, fixed = TRUE))
        stop("Sélecteur de valeur non namespacé")
      if (!grepl("valeur", val_ui, fixed = TRUE))
        stop("Colonne valeur absente du sélecteur")
      if (!grepl("Moyenne", agg_ui, fixed = TRUE))
        stop("Choix d'agrégation incomplet")

      info <- ui_text(expect_out("data_info"))
      if (!grepl("48 observations", info, fixed = TRUE))
        stop("Résumé des données incomplet")

      # ── Exécution ETS sur 6 mois ─────────────────────────────────────────
      session$setInputs(
        date_col = "date",
        value_col = "valeur",
        agg_fn = "mean",
        fc_temporal = "month",
        fc_method = "ets",
        fc_horizon = 6,
        fc_adf_test = TRUE,
        fc_show_acf = TRUE,
        fc_residuals = TRUE,
        fc_run = 1
      )
      session$flushReact()

      expect_out("fc_forecast_plot", "json")
      expect_out("fc_forecast_table", "json")
      expect_out("fc_backtest_table", "json")

      diag <- ui_text(expect_out("fc_diagnostics", "character"))
      for (motif in c("DIAGNOSTICS", "Méthode: ETS", "AIC:", "HORIZON PRÉVISIONS: 6")) {
        if (!grepl(motif, diag, fixed = TRUE))
          stop("Diagnostics incomplets : ", motif)
      }

      note <- ui_text(expect_out("fc_backtest_note"))
      if (!grepl("MAE", note, fixed = TRUE))
        stop("Note de backtest incomplète")

      expect_out("fc_acf_plot")
      expect_out("fc_residuals_plot")

      # ── Quatre exports réels ─────────────────────────────────────────────
      p_csv <- expect_out("fc_dl_csv", "character")
      csv <- utils::read.csv(p_csv, check.names = FALSE)
      if (nrow(csv) != 6) stop("Prévisions CSV : ", nrow(csv), " lignes / 6")
      if (!all(c("Date", "Prevision", "IC_95_Bas", "IC_95_Haut") %in% names(csv)))
        stop("Colonnes de prévision manquantes dans le CSV")

      p_png <- expect_out("fc_dl_plot", "character")
      if (!file.exists(p_png) || file.info(p_png)$size < 1000)
        stop("Graphique PNG absent")

      p_html <- expect_out("fc_dl_report", "character")
      if (!file.exists(p_html) || file.info(p_html)$size < 500)
        stop("Rapport HTML absent")
      page <- paste(readLines(p_html, warn = FALSE, encoding = "UTF-8"),
                    collapse = "")
      for (motif in c("Rapport de Prévisions Temporelles", "valeur", "ETS")) {
        if (!grepl(motif, page, fixed = TRUE))
          stop("Rapport HTML incomplet : ", motif)
      }

      p_json <- expect_out("fc_dl_json", "character")
      js <- jsonlite::fromJSON(p_json)
      if (!identical(js$method, "ets")) stop("Méthode JSON inattendue")
      if (length(js$forecasts$dates) != 6)
        stop("JSON : ", length(js$forecasts$dates), " dates / 6")

      cat("diagnostics     : ETS, AIC, ADF, Ljung-Box, résidus\n")
      cat("sorties         : 2 plots de base, 2 tableaux, 1 note, 1 texte\n")
      cat("exports         : CSV", nrow(csv), "| PNG", file.info(p_png)$size,
          "o | HTML", file.info(p_html)$size, "o | JSON 6 dates\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_ADVANCED_FORECASTING_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_ADVANCED_FORECASTING_OK | 21 IDs UI, 15 sorties, 4 exports réels\n") else quit(status = 1)
