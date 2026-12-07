# Vérifie le module Prévisions avancées en isolation : agrégation temporelle,
# modèles ETS/ARIMA, diagnostics, backtest, ACF/résidus, garde-fous et les
# quatre exports réels. Les valeurs sont recalculées indépendamment.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)
source("mod_advanced_forecasting_helpers.R", local = FALSE)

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

plain_text <- function(x) {
  txt <- paste(as.character(x), collapse = " ")
  txt <- gsub("<[^>]+>", "", txt)
  txt <- gsub("&gt;", ">", txt, fixed = TRUE)
  txt <- gsub("&lt;", "<", txt, fixed = TRUE)
  txt <- gsub("&amp;", "&", txt, fixed = TRUE)
  gsub("[[:space:]]+", " ", txt)
}
ui_text <- function(x) {
  if (is.list(x) && !is.null(x$html)) x <- x$html
  gsub("[[:space:]]+", " ", paste(as.character(x), collapse = " "))
}
dt_json <- function(val) {
  jsonlite::fromJSON(as.character(val), simplifyVector = FALSE)
}
dt_container <- function(val) plain_text(dt_json(val)$x$container)
expect_cols <- function(val, cols, label) {
  txt <- dt_container(val)
  for (col in cols) {
    if (!grepl(col, txt, fixed = TRUE))
      stop(label, " : colonne absente ", col)
  }
}
same_num <- function(a, b, tol = 1e-8) {
  a <- as.numeric(a); b <- as.numeric(b)
  if (length(a) != length(b)) return(FALSE)
  if (length(a) == 0) return(TRUE)
  all((is.na(a) & is.na(b)) |
        (!is.na(a) & !is.na(b) & abs(a - b) <= tol))
}

# ── Scénario A : mensuel, moyenne, ETS, horizon 6 ──────────────────────────
set.seed(2024)
mois <- seq(as.Date("2022-01-01"), by = "month", length.out = 24)
d_a <- data.frame(
  date = rep(mois, each = 2),
  valeur = 50 + 0.6 * seq_len(48) + 3 * sin(seq_len(48) / 2.5) +
    rnorm(48, 0, 0.5),
  region = rep(c("Nord", "Sud"), length.out = 48),
  stringsAsFactors = FALSE
)
agg_a <- d_a |>
  dplyr::mutate(period = lubridate::floor_date(date, "month")) |>
  dplyr::group_by(period) |>
  dplyr::summarise(value = mean(valeur), .groups = "drop") |>
  dplyr::rename(date = period)
fit_a <- forecast::ets(ts(agg_a$value, frequency = min(12, nrow(agg_a) - 1)))
fc_a <- forecast::forecast(fit_a, h = 6)
bt_a <- forecast_backtest(agg_a$value, method = "ets", horizon = 6,
                          frequency = 12)
lb_a <- stats::Box.test(stats::residuals(fit_a),
                        lag = min(10, nrow(agg_a) - 1), type = "Ljung-Box")
adf_a <- suppressWarnings(tseries::adf.test(agg_a$value))
dates_a <- seq(tail(agg_a$date, 1), by = "month", length.out = 7)[-1]

# ── Scénario B : trimestriel, somme, ARIMA, dates FR ───────────────────────
set.seed(2025)
trimestres <- seq(as.Date("2018-01-01"), by = "quarter", length.out = 16)
d_b <- data.frame(
  date_fr = rep(format(trimestres, "%d/%m/%Y"), each = 3),
  montant = 100 + 2 * seq_len(48) + 8 * sin(seq_len(48) / 4) +
    rnorm(48, 0, 1),
  stringsAsFactors = FALSE
)
agg_b <- d_b |>
  dplyr::mutate(date = forecast_as_date_flex(date_fr)) |>
  dplyr::mutate(period = lubridate::floor_date(date, "quarter")) |>
  dplyr::group_by(period) |>
  dplyr::summarise(value = sum(montant), .groups = "drop") |>
  dplyr::rename(date = period)
fit_b <- forecast::auto.arima(ts(agg_b$value, frequency = min(4, nrow(agg_b) - 1)),
                              stepwise = TRUE, approximation = FALSE,
                              max.d = 2, max.D = 1, seasonal = TRUE)
fc_b <- forecast::forecast(fit_b, h = 4)
bt_b <- forecast_backtest(agg_b$value, method = "arima", horizon = 4,
                          frequency = 4)
dates_b <- seq(tail(agg_b$date, 1), by = "3 months", length.out = 5)[-1]

# ── Scénario C : comptage puis médiane ─────────────────────────────────────
set.seed(2026)
mois_c <- seq(as.Date("2021-01-01"), by = "month", length.out = 24)
d_c <- do.call(rbind, lapply(seq_along(mois_c), function(i) {
  n <- c(1L, 2L, 3L)[(i - 1L) %% 3L + 1L]
  data.frame(date = mois_c[i],
             valeur = 10 + i + seq_len(n) * 0.1 + rnorm(n, 0, 0.01))
}))
agg_c_n <- d_c |>
  dplyr::mutate(period = lubridate::floor_date(date, "month")) |>
  dplyr::group_by(period) |>
  dplyr::summarise(value = dplyr::n(), .groups = "drop") |>
  dplyr::rename(date = period)
agg_c_med <- d_c |>
  dplyr::mutate(period = lubridate::floor_date(date, "month")) |>
  dplyr::group_by(period) |>
  dplyr::summarise(value = median(valeur), .groups = "drop") |>
  dplyr::rename(date = period)
fit_cn <- forecast::ets(ts(agg_c_n$value,
                           frequency = min(12, nrow(agg_c_n) - 1)))
fc_cn <- forecast::forecast(fit_cn, h = 4)
fit_cm <- forecast::ets(ts(agg_c_med$value,
                           frequency = min(12, nrow(agg_c_med) - 1)))
fc_cm <- forecast::forecast(fit_cm, h = 3)

# ── Scénario D : garde-fous ────────────────────────────────────────────────
mois_d <- seq(as.Date("2023-01-01"), by = "month", length.out = 7)
d_d <- data.frame(date = mois_d, valeur = 20 + seq_along(mois_d) + c(0, 0.5))
fit_d <- forecast::ets(ts(d_d$valeur, frequency = min(12, nrow(d_d) - 1)))
d_short <- d_a[1:4, ]
d_nodate <- data.frame(x1 = seq_len(10), x2 = rnorm(10))
d_nonum <- data.frame(date = mois_d, texte = letters[seq_along(mois_d)],
                      stringsAsFactors = FALSE)

ok <- tryCatch({
  rv <- shiny::reactiveVal(d_a)
  shiny::testServer(
    advancedForecastingServer,
    args = list(
      data_reactive = rv,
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
      if (!grepl('id="proxy1-date_col"', date_ui, fixed = TRUE) ||
          !grepl('value="date"', date_ui, fixed = TRUE))
        stop("Sélecteur de date incomplet")
      if (!grepl('id="proxy1-value_col"', val_ui, fixed = TRUE) ||
          !grepl('value="valeur"', val_ui, fixed = TRUE))
        stop("Sélecteur de valeur incomplet")
      for (motif in c("Moyenne", "Somme", "Médiane", "Comptage"))
        if (!grepl(motif, agg_ui, fixed = TRUE))
          stop("Choix d'agrégation incomplet : ", motif)

      info <- ui_text(expect_out("data_info"))
      for (motif in c("48 observations", "1 var. numériques",
                      "1 colonnes de date détectées"))
        if (!grepl(motif, info, fixed = TRUE))
          stop("Résumé des données incomplet : ", motif)

      # ── A : ETS mensuel, moyenne ─────────────────────────────────────────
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

      res <- forecast_result()
      if (is.null(res)) stop("Résultat ETS vide")
      if (!identical(res$method, "ets") ||
          !identical(res$agg_fn, "mean") ||
          !identical(res$temporal, "month") ||
          !identical(res$var_name, "valeur"))
        stop("Métadonnées ETS incohérentes")
      if (!identical(as.character(res$data$date), as.character(agg_a$date)) ||
          !same_num(res$data$value, agg_a$value))
        stop("Agrégation mensuelle incohérente")
      if (nrow(res$data) != 24 || res$h != 6)
        stop("Dimensions ETS incohérentes")
      if (!identical(res$model$method, fit_a$method))
        stop("Modèle ETS différent : ", res$model$method, " / ", fit_a$method)
      if (!same_num(stats::AIC(res$model), stats::AIC(fit_a), 1e-6) ||
          !same_num(stats::BIC(res$model), stats::BIC(fit_a), 1e-6))
        stop("AIC/BIC ETS incohérents")
      fc_res <- forecast::forecast(res$model, h = res$h)
      if (!same_num(fc_res$mean, fc_a$mean) ||
          !same_num(fc_res$lower[, 2], fc_a$lower[, 2]) ||
          !same_num(fc_res$upper[, 2], fc_a$upper[, 2]))
        stop("Prévisions ou IC ETS incohérents")

      if (!isTRUE(res$backtest$ok))
        stop("Backtest ETS indisponible : ", res$backtest$message)
      if (res$backtest$n_train != 18 || res$backtest$horizon != 6)
        stop("Dimensions du backtest ETS incohérentes")
      for (nm in c("mae", "rmse", "mape")) {
        if (!same_num(res$backtest[[nm]], bt_a[[nm]], 1e-8))
          stop("Métrique de backtest incohérente : ", nm)
      }

      diag <- ui_text(expect_out("fc_diagnostics", "character"))
      for (motif in c(
        "DIAGNOSTICS — ETS",
        "Variable : valeur | Agrégation : mean",
        paste0("p-value: ", round(adf_a$p.value, 4)),
        "Méthode: ETS",
        paste0("AIC: ", round(stats::AIC(fit_a), 2)),
        paste0("BIC: ", round(stats::BIC(fit_a), 2)),
        paste0("Ljung-Box p-value: ", round(lb_a$p.value, 4)),
        "NOMBRE DE PÉRIODES: 24",
        "HORIZON PRÉVISIONS: 6"
      )) {
        if (!grepl(motif, diag, fixed = TRUE))
          stop("Diagnostics ETS incomplets : ", motif)
      }

      plot_json <- as.character(expect_out("fc_forecast_plot", "json"))
      for (motif in c("valeur", "Historique", "Prévision", "IC 95%")) {
        if (!grepl(motif, plot_json, fixed = TRUE))
          stop("Graphique de prévision incomplet : ", motif)
      }

      tbl <- expect_out("fc_forecast_table", "json")
      expect_cols(tbl, c("Date", "Prévision", "IC 80% Bas", "IC 80% Haut",
                         "IC 95% Bas", "IC 95% Haut"),
                  "Table des prévisions")
      btbl <- expect_out("fc_backtest_table", "json")
      expect_cols(btbl, c("Indicateur", "Valeur"), "Table du backtest")

      note <- plain_text(expect_out("fc_backtest_note"))
      for (motif in c(
        paste0("MAE : ", round(bt_a$mae, 2)),
        paste0("RMSE : ", round(bt_a$rmse, 2)),
        paste0("MAPE : ", round(bt_a$mape, 1), " %"),
        "18 période(s) d'entraînement",
        "6 période(s) testée(s)",
        "méthode ETS"
      )) {
        if (!grepl(motif, note, fixed = TRUE))
          stop("Note de backtest incomplète : ", motif)
      }

      expect_out("fc_acf_plot")
      expect_out("fc_residuals_plot")

      # ── Exports réels du scénario A ──────────────────────────────────────
      p_csv <- expect_out("fc_dl_csv", "character")
      csv <- utils::read.csv(p_csv, check.names = FALSE,
                             stringsAsFactors = FALSE)
      if (nrow(csv) != 6 ||
          !all(c("Date", "Prevision", "IC_95_Bas", "IC_95_Haut") %in%
                 names(csv)))
        stop("Structure du CSV de prévisions incohérente")
      if (!identical(as.character(csv$Date), as.character(dates_a)) ||
          !same_num(csv$Prevision, round(fc_a$mean, 2)) ||
          !same_num(csv$IC_95_Bas, round(fc_a$lower[, 2], 2)) ||
          !same_num(csv$IC_95_Haut, round(fc_a$upper[, 2], 2)))
        stop("Valeurs du CSV de prévisions incohérentes")

      p_png <- expect_out("fc_dl_plot", "character")
      if (!file.exists(p_png) || file.info(p_png)$size < 1000)
        stop("Graphique PNG absent")

      p_html <- expect_out("fc_dl_report", "character")
      if (!file.exists(p_html) || file.info(p_html)$size < 500)
        stop("Rapport HTML absent")
      page <- paste(readLines(p_html, warn = FALSE, encoding = "UTF-8"),
                    collapse = "")
      for (motif in c("Rapport de Prévisions Temporelles", "valeur",
                      "ETS", as.character(dates_a[1]),
                      as.character(round(fc_a$mean[1], 2)))) {
        if (!grepl(motif, page, fixed = TRUE))
          stop("Rapport HTML incomplet : ", motif)
      }

      p_json <- expect_out("fc_dl_json", "character")
      js <- jsonlite::fromJSON(p_json)
      if (!identical(js$method, "ets") ||
          !identical(js$aggregation, "mean") ||
          js$observations != 24)
        stop("Métadonnées JSON incohérentes")
      if (!same_num(js$aic, round(stats::AIC(fit_a), 2)) ||
          !identical(as.character(js$forecasts$dates), as.character(dates_a)) ||
          !same_num(js$forecasts$values, round(fc_a$mean, 2)) ||
          !same_num(js$forecasts$ci_lower, round(fc_a$lower[, 2], 2)) ||
          !same_num(js$forecasts$ci_upper, round(fc_a$upper[, 2], 2)))
        stop("Valeurs JSON incohérentes")

      # ── B : ARIMA trimestriel, somme, dates FR ───────────────────────────
      rv(d_b)
      session$setInputs(
        date_col = "date_fr",
        value_col = "montant",
        agg_fn = "sum",
        fc_temporal = "quarter",
        fc_method = "arima",
        fc_horizon = 4,
        fc_adf_test = TRUE,
        fc_show_acf = FALSE,
        fc_residuals = TRUE,
        fc_run = 2
      )
      session$flushReact()

      res_b <- forecast_result()
      if (is.null(res_b)) stop("Résultat ARIMA vide")
      if (!identical(res_b$method, "arima") ||
          !identical(res_b$agg_fn, "sum") ||
          !identical(res_b$temporal, "quarter"))
        stop("Métadonnées ARIMA incohérentes")
      if (!identical(as.character(res_b$data$date), as.character(agg_b$date)) ||
          !same_num(res_b$data$value, agg_b$value))
        stop("Agrégation trimestrielle incohérente")
      if (!identical(forecast_arima_label(res_b$model),
                     forecast_arima_label(fit_b)))
        stop("Ordres ARIMA différents")
      fc_res_b <- forecast::forecast(res_b$model, h = res_b$h)
      if (!same_num(fc_res_b$mean, fc_b$mean) ||
          !same_num(fc_res_b$lower[, 2], fc_b$lower[, 2]) ||
          !same_num(fc_res_b$upper[, 2], fc_b$upper[, 2]))
        stop("Prévisions ou IC ARIMA incohérents")
      if (!isTRUE(res_b$backtest$ok) ||
          res_b$backtest$n_train != 12 || res_b$backtest$horizon != 4)
        stop("Backtest ARIMA incohérent")
      for (nm in c("mae", "rmse", "mape")) {
        if (!same_num(res_b$backtest[[nm]], bt_b[[nm]], 1e-8))
          stop("Métrique ARIMA incohérente : ", nm)
      }

      diag_b <- ui_text(expect_out("fc_diagnostics", "character"))
      for (motif in c(
        paste0("Formule: ", forecast_arima_label(fit_b)),
        paste0("AIC: ", round(stats::AIC(fit_b), 2)),
        "NOMBRE DE PÉRIODES: 16",
        "HORIZON PRÉVISIONS: 4"
      )) {
        if (!grepl(motif, diag_b, fixed = TRUE))
          stop("Diagnostics ARIMA incomplets : ", motif)
      }

      note_b <- plain_text(expect_out("fc_backtest_note"))
      for (motif in c(paste0("MAE : ", round(bt_b$mae, 2)),
                      paste0("RMSE : ", round(bt_b$rmse, 2)),
                      "12 période(s) d'entraînement",
                      "méthode ARIMA")) {
        if (!grepl(motif, note_b, fixed = TRUE))
          stop("Note ARIMA incomplète : ", motif)
      }

      js_b <- jsonlite::fromJSON(expect_out("fc_dl_json", "character"))
      if (!identical(js_b$method, "arima") ||
          !identical(js_b$aggregation, "sum") ||
          js_b$observations != 16 ||
          !identical(as.character(js_b$forecasts$dates), as.character(dates_b)) ||
          !same_num(js_b$forecasts$values, round(fc_b$mean, 2)))
        stop("JSON ARIMA incohérent")

      csv_b <- utils::read.csv(expect_out("fc_dl_csv", "character"),
                               check.names = FALSE)
      if (nrow(csv_b) != 4 ||
          !identical(as.character(csv_b$Date), as.character(dates_b)) ||
          !same_num(csv_b$Prevision, round(fc_b$mean, 2)))
        stop("CSV ARIMA incohérent")

      # ── C : comptage puis médiane ────────────────────────────────────────
      rv(d_c)
      session$setInputs(
        date_col = "date",
        value_col = "valeur",
        agg_fn = "n",
        fc_temporal = "month",
        fc_method = "ets",
        fc_horizon = 4,
        fc_adf_test = FALSE,
        fc_show_acf = FALSE,
        fc_residuals = TRUE,
        fc_run = 3
      )
      session$flushReact()

      res_cn <- forecast_result()
      if (is.null(res_cn)) stop("Résultat comptage vide")
      if (!identical(res_cn$agg_fn, "n") ||
          !same_num(res_cn$data$value, agg_c_n$value) ||
          !same_num(forecast::forecast(res_cn$model, h = 4)$mean, fc_cn$mean))
        stop("Agrégation par comptage incohérente")
      diag_cn <- ui_text(expect_out("fc_diagnostics", "character"))
      if (!grepl("Agrégation : n", diag_cn, fixed = TRUE))
        stop("Diagnostics du comptage incomplets")

      session$setInputs(agg_fn = "median", fc_horizon = 3, fc_run = 4)
      session$flushReact()
      res_cm <- forecast_result()
      if (is.null(res_cm)) stop("Résultat médiane vide")
      if (!identical(res_cm$agg_fn, "median") ||
          !same_num(res_cm$data$value, agg_c_med$value) ||
          !same_num(forecast::forecast(res_cm$model, h = 3)$mean, fc_cm$mean))
        stop("Agrégation par médiane incohérente")
      diag_cm <- ui_text(expect_out("fc_diagnostics", "character"))
      if (!grepl("Agrégation : median", diag_cm, fixed = TRUE))
        stop("Diagnostics de la médiane incomplets")

      # ── D : garde-fous ──────────────────────────────────────────────────
      rv(d_d)
      session$setInputs(
        date_col = "date",
        value_col = "valeur",
        agg_fn = "mean",
        fc_temporal = "month",
        fc_method = "ets",
        fc_horizon = 3,
        fc_adf_test = TRUE,
        fc_show_acf = FALSE,
        fc_residuals = TRUE,
        fc_run = 5
      )
      session$flushReact()

      res_d <- forecast_result()
      if (is.null(res_d)) stop("Résultat court vide")
      if (!identical(res_d$model$method, fit_d$method))
        stop("Modèle court différent : ", res_d$model$method)
      if (isTRUE(res_d$backtest$ok) ||
          !grepl("8 périodes", res_d$backtest$message, fixed = TRUE))
        stop("Le backtest court aurait dû être refusé")
      note_d <- plain_text(expect_out("fc_backtest_note"))
      if (!grepl("Au moins 8 périodes", note_d, fixed = TRUE))
        stop("Message de backtest court absent")

      rv(d_short)
      session$setInputs(fc_run = 6)
      session$flushReact()
      if (!is.null(ts_data())) stop("Série trop courte acceptée")

      rv(d_nodate)
      session$flushReact()
      date_alert <- plain_text(expect_out("sel_date_col"))
      if (!grepl("Aucune colonne de date détectée", date_alert, fixed = TRUE))
        stop("Alerte de date absente")
      info_bad <- plain_text(expect_out("data_info"))
      if (!grepl("0 colonnes de date détectées", info_bad, fixed = TRUE))
        stop("Résumé sans date incohérent")

      rv(d_nonum)
      session$flushReact()
      num_alert <- plain_text(expect_out("sel_value_col"))
      if (!grepl("Aucune colonne numérique détectée", num_alert, fixed = TRUE))
        stop("Alerte numérique absente")

      cat("scénario A      : ETS", fit_a$method, "| AIC",
          round(stats::AIC(fit_a), 2), "| MAE", round(bt_a$mae, 3),
          "| RMSE", round(bt_a$rmse, 3), "\n")
      cat("scénario B      :", forecast_arima_label(fit_b), "| AIC",
          round(stats::AIC(fit_b), 2), "| MAE", round(bt_b$mae, 3), "\n")
      cat("scénario C      : comptage 1-3 | médiane | ETS\n")
      cat("garde-fous      : 7 périodes, 4 lignes, sans date, sans numérique\n")
      cat("exports         : CSV/PNG/HTML/JSON réels et valeurs vérifiées\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_ADVANCED_FORECASTING_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_ADVANCED_FORECASTING_OK | 21 IDs UI, 15 sorties, 4 exports réels, 4 scénarios\n") else quit(status = 1)
