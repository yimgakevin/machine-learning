# ╔══════════════════════════════════════════════════════════════════════════════╗
# ║  mod_advanced_forecasting_helpers.R — Helpers purs des prévisions          ║
# ║  Parsing de dates, backtest holdout et métriques d'erreur                  ║
# ╚══════════════════════════════════════════════════════════════════════════════╝

# Parsing tolérant des dates : ISO, FR, US, année/mois seul.
forecast_as_date_flex <- function(x) {
  if (inherits(x, "Date")) return(x)
  if (inherits(x, "POSIXct")) return(as.Date(x))
  out <- suppressWarnings(lubridate::parse_date_time(
    as.character(x),
    orders = c("ymd", "dmy", "mdy", "Ymd", "dmY", "mdY",
               "Y-m-d", "d/m/Y", "m/d/Y", "Y/m/d", "Ym", "Y")
  ))
  as.Date(out)
}

# Backtest holdout : ajuste le modèle sur les n - h premières périodes,
# prévoit les h dernières et calcule MAE, RMSE et MAPE.
forecast_backtest <- function(values, method = c("arima", "ets"),
                              horizon = 6L, frequency = 12L) {
  method <- match.arg(method)
  values <- as.numeric(values)
  values <- values[is.finite(values)]
  n <- length(values)

  if (n < 8L) {
    return(list(ok = FALSE,
                message = "Au moins 8 périodes sont nécessaires pour un backtest."))
  }

  horizon <- suppressWarnings(as.integer(horizon))
  if (is.na(horizon) || horizon < 1L) horizon <- 1L
  horizon <- min(horizon, n - 4L)

  train <- values[seq_len(n - horizon)]
  test  <- values[(n - horizon + 1L):n]
  freq  <- max(1L, min(as.integer(frequency), length(train) - 1L))
  ts_train <- stats::ts(train, frequency = freq)

  fit <- tryCatch({
    if (identical(method, "arima")) {
      forecast::auto.arima(ts_train, stepwise = TRUE, approximation = FALSE,
                           max.d = 2, max.D = 1, seasonal = TRUE)
    } else {
      forecast::ets(ts_train)
    }
  }, error = function(e) NULL)

  if (is.null(fit)) {
    return(list(ok = FALSE,
                message = "Le modèle n'a pas pu être ajusté sur l'échantillon d'entraînement."))
  }

  fc <- tryCatch(forecast::forecast(fit, h = horizon), error = function(e) NULL)
  if (is.null(fc)) {
    return(list(ok = FALSE, message = "La prévision de backtest a échoué."))
  }

  predicted <- as.numeric(fc$mean)
  err <- test - predicted
  mae  <- mean(abs(err))
  rmse <- sqrt(mean(err^2))
  denom <- abs(test)
  mape <- if (any(denom > 0)) {
    mean(abs(err[denom > 0] / test[denom > 0])) * 100
  } else {
    NA_real_
  }

  list(
    ok = TRUE,
    method = method,
    n_train = length(train),
    horizon = horizon,
    frequency = freq,
    actual = test,
    predicted = predicted,
    mae = mae,
    rmse = rmse,
    mape = mape,
    message = "Backtest réalisé."
  )
}

# Libellé ARIMA lisible : ordres non saisonniers (p,d,q) puis saisonniers
# (P,D,Q)[m] lorsque l'un d'eux est non nul.
forecast_arima_label <- function(model) {
  ord <- model$arma
  if (is.null(ord) || length(ord) < 7) return("ARIMA")
  p <- ord[1]; q <- ord[2]; P <- ord[3]; Q <- ord[4]
  m <- ord[5]; d <- ord[6]; D <- ord[7]
  label <- paste0("ARIMA(", p, ",", d, ",", q, ")")
  if (P > 0 || D > 0 || Q > 0) {
    label <- paste0(label, "(", P, ",", D, ",", Q, ")[", m, "]")
  }
  label
}

# Table prête pour l'affichage DT des métriques de backtest.
forecast_accuracy_table <- function(bt) {
  if (is.null(bt) || !isTRUE(bt$ok)) {
    return(data.frame(
      Indicateur = "Backtest",
      Valeur = if (is.null(bt$message)) "Indisponible" else bt$message,
      stringsAsFactors = FALSE
    ))
  }
  data.frame(
    Indicateur = c("MAE", "RMSE", "MAPE (%)", "Périodes d'entraînement", "Horizon"),
    Valeur = c(
      round(bt$mae, 2),
      round(bt$rmse, 2),
      if (is.na(bt$mape)) "NA" else round(bt$mape, 2),
      bt$n_train,
      bt$horizon
    ),
    stringsAsFactors = FALSE
  )
}
