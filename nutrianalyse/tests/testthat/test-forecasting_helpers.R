# Helpers purs des prévisions : parsing de dates, backtest holdout et métriques.

source("../../mod_advanced_forecasting_helpers.R", chdir = TRUE)

test_that("forecast_as_date_flex accepte les formats courants", {
  d <- forecast_as_date_flex(c("2024-01-15", "15/01/2024", "01/15/2024"))
  expect_s3_class(d, "Date")
  expect_equal(as.character(d), rep("2024-01-15", 3))

  deja <- as.Date("2024-03-01")
  expect_identical(forecast_as_date_flex(deja), deja)
})

test_that("forecast_arima_label restitue les ordres p,d,q et saisonniers", {
  expect_identical(forecast_arima_label(list(arma = c(1, 2, 0, 0, 12, 1, 0))),
                   "ARIMA(1,1,2)")
  expect_identical(forecast_arima_label(list(arma = c(2, 1, 1, 1, 12, 1, 1))),
                   "ARIMA(2,1,1)(1,1,1)[12]")
  expect_identical(forecast_arima_label(list()), "ARIMA")
})

test_that("forecast_backtest mesure l'erreur hors échantillon", {
  skip_if_not_installed("forecast")
  set.seed(42)
  n <- 30
  values <- 10 + sin(seq_len(n) / 3) + seq_len(n) * 0.1 + rnorm(n, 0, 0.2)

  bt <- forecast_backtest(values, method = "ets", horizon = 4, frequency = 12)
  expect_true(bt$ok)
  expect_equal(bt$method, "ets")
  expect_equal(bt$horizon, 4)
  expect_equal(bt$n_train, 26)
  expect_length(bt$actual, 4)
  expect_length(bt$predicted, 4)
  expect_true(is.finite(bt$mae))
  expect_true(is.finite(bt$rmse))
  expect_true(is.finite(bt$mape))
  expect_gte(bt$rmse, bt$mae)
})

test_that("forecast_backtest refuse les séries trop courtes", {
  bt <- forecast_backtest(1:5, method = "ets", horizon = 2)
  expect_false(bt$ok)
  expect_match(bt$message, "8 périodes")
})

test_that("forecast_accuracy_table formate les métriques", {
  ok <- list(ok = TRUE, mae = 1.234, rmse = 2.345, mape = 3.456,
             n_train = 20, horizon = 4)
  tab <- forecast_accuracy_table(ok)
  expect_equal(nrow(tab), 5)
  expect_equal(tab$Valeur[1], 1.23)
  expect_equal(tab$Valeur[2], 2.35)

  ko <- forecast_accuracy_table(list(ok = FALSE, message = "Indisponible"))
  expect_equal(nrow(ko), 1)
  expect_match(ko$Valeur, "Indisponible")
})
