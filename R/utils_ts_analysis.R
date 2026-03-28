# =============================================================================
# R/utils_ts_analysis.R
# Fonctions pures d'analyse de séries temporelles
# Compatible workers future — aucune dépendance Shiny
# =============================================================================

# ── 1. Corrélogramme ──────────────────────────────────────────────────────────

#' ACF sous forme de data.frame (pour plotly)
#' @param ts_data ts ou vecteur numérique
#' @param lag_max Nombre max de lags (NULL = auto)
#' @return data.frame(lag, acf, ci)
ts_acf_df <- function(ts_data, lag_max = NULL) {
  n <- length(ts_data)
  if (is.null(lag_max)) lag_max <- min(40L, floor(n / 3))
  acf_obj <- stats::acf(as.numeric(ts_data), lag.max = lag_max, plot = FALSE)
  data.frame(
    lag = as.numeric(acf_obj$lag[-1]),
    acf = as.numeric(acf_obj$acf[-1]),
    ci  = 1.96 / sqrt(n)
  )
}

#' PACF sous forme de data.frame (pour plotly)
#' @param ts_data ts ou vecteur numérique
#' @param lag_max Nombre max de lags (NULL = auto)
#' @return data.frame(lag, pacf, ci)
ts_pacf_df <- function(ts_data, lag_max = NULL) {
  n <- length(ts_data)
  if (is.null(lag_max)) lag_max <- min(40L, floor(n / 3))
  pacf_obj <- stats::pacf(as.numeric(ts_data), lag.max = lag_max, plot = FALSE)
  data.frame(
    lag  = as.numeric(pacf_obj$lag),
    pacf = as.numeric(pacf_obj$acf),
    ci   = 1.96 / sqrt(n)
  )
}

# ── 2. Décomposition STL ──────────────────────────────────────────────────────

#' Décomposition STL robuste
#' @return list(t, observed, trend, seasonal, remainder) ou NULL si données insuff.
ts_stl_decomp <- function(ts_data) {
  n    <- length(ts_data)
  freq <- stats::frequency(ts_data)
  if (freq <= 1 || n < 2 * freq) return(NULL)
  stl_fit <- tryCatch(
    stats::stl(ts_data, s.window = "periodic", robust = TRUE),
    error = function(e) NULL
  )
  if (is.null(stl_fit)) return(NULL)
  list(
    t         = seq_len(n),
    observed  = as.numeric(ts_data),
    trend     = as.numeric(stl_fit$time.series[, "trend"]),
    seasonal  = as.numeric(stl_fit$time.series[, "seasonal"]),
    remainder = as.numeric(stl_fit$time.series[, "remainder"])
  )
}

# ── 3. Saisonnalité ───────────────────────────────────────────────────────────

#' Données pour graphique de saisonnalité (lignes par cycle d'année)
#' @return data.frame(periode, cycle, valeur) ou NULL
ts_seasonal_df <- function(ts_data) {
  freq <- stats::frequency(ts_data)
  n    <- length(ts_data)
  if (freq <= 1 || n < freq) return(NULL)
  n_complet <- floor(n / freq)
  if (n_complet < 1) return(NULL)
  vals <- as.numeric(ts_data)[seq_len(n_complet * freq)]
  data.frame(
    periode = rep(seq_len(freq), times = n_complet),
    cycle   = rep(seq_len(n_complet), each = freq),
    valeur  = vals
  )
}

# ── 4. Tests statistiques ─────────────────────────────────────────────────────

#' Batterie complète de tests : stationnarité, autocorrélation, saisonnalité
#'
#' Tests inclus :
#'   ADF (Dickey-Fuller augmenté) — racine unitaire
#'   KPSS — stationnarité de niveau
#'   Ljung-Box — autocorrélation
#'   Friedman — saisonnalité non paramétrique
#'   Shapiro-Wilk — normalité des résidus STL
#'
#' @param ts_data Objet ts
#' @return data.frame(test, statistique, p_valeur, conclusion, interpretation) ou NULL
ts_stationarity_tests <- function(ts_data) {
  n    <- length(ts_data)
  freq <- stats::frequency(ts_data)
  results <- list()

  # ── ADF ──────────────────────────────────────────────────────────────────
  if (requireNamespace("tseries", quietly = TRUE)) {
    adf <- tryCatch(tseries::adf.test(ts_data), error = function(e) NULL)
    if (!is.null(adf)) {
      p <- adf$p.value
      results[["adf"]] <- data.frame(
        test           = "ADF — Dickey-Fuller augmenté",
        statistique    = round(as.numeric(adf$statistic), 3),
        p_valeur       = round(p, 4),
        conclusion     = if (p < 0.05) "\u2705 Stationnaire" else "\u26a0\ufe0f Non-stationnaire",
        interpretation = if (p < 0.05)
          "H\u2080 rejet\u00e9e (p\u202f<\u202f0.05)\u202f: pas de racine unitaire, s\u00e9rie stationnaire"
        else
          "H\u2080 non rejet\u00e9e (p\u202f\u2265\u202f0.05)\u202f: racine unitaire probable \u2014 envisager une diff\u00e9renciation",
        stringsAsFactors = FALSE
      )
    }

    # ── KPSS ───────────────────────────────────────────────────────────────
    kpss <- tryCatch(tseries::kpss.test(ts_data, null = "Level"),
                     error = function(e) NULL)
    if (!is.null(kpss)) {
      p <- kpss$p.value
      results[["kpss"]] <- data.frame(
        test           = "KPSS — Kwiatkowski-Phillips-Schmidt-Shin",
        statistique    = round(as.numeric(kpss$statistic), 3),
        p_valeur       = round(p, 4),
        conclusion     = if (p >= 0.05) "\u2705 Stationnaire" else "\u26a0\ufe0f Non-stationnaire",
        interpretation = if (p >= 0.05)
          "H\u2080 non rejet\u00e9e (p\u202f\u2265\u202f0.05)\u202f: s\u00e9rie stationnaire autour d\u2019un niveau constant"
        else
          "H\u2080 rejet\u00e9e (p\u202f<\u202f0.05)\u202f: tendance d\u00e9tect\u00e9e, s\u00e9rie non-stationnaire",
        stringsAsFactors = FALSE
      )
    }
  }

  # ── Ljung-Box ─────────────────────────────────────────────────────────────
  lag_lb <- min(floor(n / 5), 20L)
  lb <- tryCatch(stats::Box.test(ts_data, lag = lag_lb, type = "Ljung-Box"),
                 error = function(e) NULL)
  if (!is.null(lb)) {
    p <- lb$p.value
    results[["ljung_box"]] <- data.frame(
      test           = paste0("Ljung-Box (lag\u202f=\u202f", lag_lb, ")"),
      statistique    = round(as.numeric(lb$statistic), 3),
      p_valeur       = round(p, 4),
      conclusion     = if (p < 0.05) "\ud83d\udcca Autocorr\u00e9l\u00e9e" else "\u2705 Ind\u00e9pendante",
      interpretation = if (p < 0.05)
        "Autocorr\u00e9lation significative (p\u202f<\u202f0.05)\u202f: structure temporelle exploitable par un mod\u00e8le"
      else
        "Pas d\u2019autocorr\u00e9lation significative (p\u202f\u2265\u202f0.05)",
      stringsAsFactors = FALSE
    )
  }

  # ── Friedman (saisonnalité non paramétrique) ──────────────────────────────
  if (freq > 1 && n >= 2 * freq) {
    n_c <- floor(n / freq)
    if (n_c >= 2) {
      m  <- matrix(as.numeric(ts_data)[seq_len(n_c * freq)],
                   nrow = freq, ncol = n_c)
      fr <- tryCatch(stats::friedman.test(m), error = function(e) NULL)
      if (!is.null(fr)) {
        p <- fr$p.value
        results[["friedman"]] <- data.frame(
          test           = paste0("Friedman \u2014 Saisonnalit\u00e9 (p\u00e9riode\u202f=\u202f", freq, ")"),
          statistique    = round(as.numeric(fr$statistic), 3),
          p_valeur       = round(p, 4),
          conclusion     = if (p < 0.05) "\ud83d\udcc5 Saisonni\u00e8re" else "\u27a1\ufe0f Pas de saisonnalit\u00e9",
          interpretation = if (p < 0.05)
            "Saisonnalit\u00e9 statistiquement significative (p\u202f<\u202f0.05)"
          else
            "Aucune saisonnalit\u00e9 significative d\u00e9tect\u00e9e (p\u202f\u2265\u202f0.05)",
          stringsAsFactors = FALSE
        )
      }
    }
  }

  # ── Shapiro-Wilk sur résidus STL ──────────────────────────────────────────
  stl_res <- tryCatch({
    stl_fit <- stats::stl(ts_data, s.window = "periodic", robust = TRUE)
    as.numeric(stl_fit$time.series[, "remainder"])
  }, error = function(e) NULL)

  if (!is.null(stl_res) && length(stl_res) >= 3 && length(stl_res) <= 5000) {
    r_clean <- stl_res[!is.na(stl_res)]
    sw <- tryCatch(stats::shapiro.test(r_clean), error = function(e) NULL)
    if (!is.null(sw)) {
      p <- sw$p.value
      results[["shapiro"]] <- data.frame(
        test           = "Shapiro-Wilk \u2014 Normalit\u00e9 r\u00e9sidus STL",
        statistique    = round(as.numeric(sw$statistic), 4),
        p_valeur       = round(p, 4),
        conclusion     = if (p >= 0.05) "\u2705 Normaux" else "\u26a0\ufe0f Non-normaux",
        interpretation = if (p >= 0.05)
          "R\u00e9sidus STL compatibles avec une loi normale (p\u202f\u2265\u202f0.05)"
        else
          "R\u00e9sidus STL non-gaussiens (p\u202f<\u202f0.05) \u2014 envisager une log-transformation",
        stringsAsFactors = FALSE
      )
    }
  }

  if (length(results) == 0) return(NULL)
  do.call(rbind, results)
}

# ── 5. Diagnostics des résidus du modèle ──────────────────────────────────────

#' Ajuster le modèle en in-sample et retourner les diagnostics de résidus
#' @param ts_data Série temporelle
#' @param methode "arima", "ets", "hw", "ensemble"
#' @return list(residuals_df, acf_resid, ljung_box, shapiro, model_name) ou NULL
ts_model_residuals <- function(ts_data, methode = "arima") {
  if (!requireNamespace("forecast", quietly = TRUE)) return(NULL)

  fit <- tryCatch({
    switch(methode,
      "arima"    = forecast::auto.arima(ts_data, seasonal = TRUE,
                                        stepwise = TRUE, approximation = TRUE),
      "ets"      = forecast::ets(ts_data),
      "hw"       = tryCatch(
        {
          hw_obj <- stats::HoltWinters(ts_data)
          # Wrapper léger pour disposer de residuals() / fitted()
          list(
            residuals  = as.numeric(residuals(hw_obj)),
            fitted_val = as.numeric(fitted(hw_obj)[, 1]),
            name       = "Holt-Winters"
          )
        },
        error = function(e) forecast::ets(ts_data)
      ),
      # ensemble → on ajuste l'ARIMA (représentatif)
      forecast::auto.arima(ts_data, seasonal = TRUE,
                           stepwise = TRUE, approximation = TRUE)
    )
  }, error = function(e) NULL)
  if (is.null(fit)) return(NULL)

  # Extraire résidus / ajustés selon le type retourné
  if (is.list(fit) && !inherits(fit, "ARIMA") && !inherits(fit, "ets")) {
    resid_vec  <- fit$residuals
    fitted_vec <- fit$fitted_val
    model_name <- fit$name
  } else {
    resid_vec  <- as.numeric(residuals(fit))
    fitted_vec <- as.numeric(fitted(fit))
    model_name <- tryCatch(as.character(fit), error = function(e) methode)
  }

  n       <- length(resid_vec)
  sigma_r <- max(sd(resid_vec, na.rm = TRUE), 1e-9)

  # ACF des résidus
  r_clean   <- resid_vec[!is.na(resid_vec)]
  acf_resid <- tryCatch(ts_acf_df(r_clean), error = function(e) NULL)

  # Ljung-Box sur résidus
  lag_lb <- min(floor(n / 5), 20L)
  lb_res <- tryCatch(
    stats::Box.test(r_clean, lag = lag_lb, type = "Ljung-Box"),
    error = function(e) NULL
  )

  # Shapiro-Wilk sur résidus
  sw_res <- if (length(r_clean) >= 3 && length(r_clean) <= 5000) {
    tryCatch(stats::shapiro.test(r_clean), error = function(e) NULL)
  } else NULL

  list(
    residuals_df = data.frame(
      t         = seq_len(n),
      fitted    = fitted_vec,
      residuals = resid_vec,
      std_res   = resid_vec / sigma_r
    ),
    acf_resid  = acf_resid,
    ljung_box  = lb_res,
    shapiro    = sw_res,
    model_name = model_name
  )
}

# =============================================================================
# Fonctions graphiques plotly — pures, sans Shiny
# =============================================================================

#' Corrélogramme ACF ou PACF interactif (plotly)
#' @param df data.frame(lag, acf/pacf, ci) produit par ts_acf_df() ou ts_pacf_df()
#' @param type "ACF" ou "PACF"
#' @param col Couleur principale
plot_correlogram_plotly <- function(df, type = "ACF", col = "#3498db") {
  val_col <- if (type == "ACF") "acf" else "pacf"
  ci      <- df$ci[1]
  x_rng   <- range(df$lag)

  plotly::plot_ly() |>
    # Barres verticales
    plotly::add_segments(
      data  = df,
      x = ~lag, xend = ~lag,
      y = 0,    yend = as.formula(paste0("~", val_col)),
      line  = list(color = col, width = 2.5),
      showlegend = FALSE,
      hovertemplate = paste0("Lag %{x}<br>", type, " = %{y:.3f}<extra></extra>")
    ) |>
    # Points au sommet de chaque barre
    plotly::add_markers(
      data   = df,
      x = ~lag, y = as.formula(paste0("~", val_col)),
      marker = list(color = col, size = 5),
      showlegend = FALSE
    ) |>
    # Bandes de confiance 95%
    plotly::add_lines(
      x = x_rng, y = c(ci, ci),
      line = list(color = "#e74c3c", dash = "dash", width = 1.2),
      name = "IC 95%"
    ) |>
    plotly::add_lines(
      x = x_rng, y = c(-ci, -ci),
      line = list(color = "#e74c3c", dash = "dash", width = 1.2),
      showlegend = FALSE
    ) |>
    plotly::add_lines(
      x = x_rng, y = c(0, 0),
      line = list(color = "grey", width = 0.5),
      showlegend = FALSE
    ) |>
    plotly::layout(
      xaxis  = list(title = "Lag"),
      yaxis  = list(title = type, zeroline = FALSE, range = c(-1.05, 1.05)),
      margin = list(t = 15, b = 40),
      legend = list(orientation = "h")
    )
}

#' Décomposition STL — 4 sous-graphiques empilés (plotly subplot)
#' @param stl_res list produit par ts_stl_decomp()
#' @param dates Vecteur de dates (facultatif)
plot_stl_plotly <- function(stl_res, dates = NULL) {
  x_vals <- if (!is.null(dates) && length(dates) == length(stl_res$t)) {
    dates
  } else {
    stl_res$t
  }

  mk <- function(y, col, name) {
    plotly::plot_ly(x = x_vals, y = y, type = "scatter", mode = "lines",
                    line = list(color = col, width = 1.5), name = name) |>
      plotly::layout(yaxis = list(title = name))
  }

  p1 <- mk(stl_res$observed,  "#2c3e50", "Observ\u00e9")
  p2 <- mk(stl_res$trend,     "#e74c3c", "Tendance")
  p3 <- mk(stl_res$seasonal,  "#27ae60", "Saisonnalit\u00e9")
  p4 <- plotly::plot_ly(x = x_vals, y = stl_res$remainder,
                         type = "scatter", mode = "markers+lines",
                         marker = list(size = 3, color = "#8e44ad"),
                         line   = list(color = "#8e44ad", width = 1),
                         name   = "R\u00e9sidus") |>
    plotly::layout(yaxis = list(title = "R\u00e9sidus"))

  plotly::subplot(p1, p2, p3, p4,
    nrows = 4, shareX = TRUE,
    heights = c(0.30, 0.25, 0.25, 0.20),
    titleY  = TRUE
  ) |>
    plotly::layout(
      showlegend = FALSE,
      xaxis      = list(title = ""),
      margin     = list(t = 10, b = 30)
    )
}

#' Graphique de saisonnalité — lignes superposées par cycle (plotly)
#' @param seasonal_df data.frame produit par ts_seasonal_df()
#' @param freq Fréquence de la série (12 = mensuel, 52 = hebdo)
plot_seasonal_plotly <- function(seasonal_df, freq) {
  lbl_fn <- if (freq == 12) {
    function(p) c("Jan", "F\u00e9v", "Mar", "Avr", "Mai", "Jun",
                  "Jul", "Ao\u00fb", "Sep", "Oct", "Nov", "D\u00e9c")[p]
  } else if (freq == 52) {
    function(p) paste0("S", p)
  } else {
    function(p) paste0("P", p)
  }

  n_cycles <- max(seasonal_df$cycle)
  cols     <- grDevices::colorRampPalette(
    c("#3498db", "#e74c3c", "#27ae60", "#f39c12", "#9b59b6")
  )(n_cycles)

  p <- plotly::plot_ly()
  for (k in seq_len(n_cycles)) {
    sub <- seasonal_df[seasonal_df$cycle == k, ]
    p <- plotly::add_lines(p,
      x       = sub$periode,
      y       = sub$valeur,
      name    = paste0("Cycle ", k),
      line    = list(color = cols[k], width = 1.5),
      opacity = 0.75
    )
  }
  # Profil moyen (en gras)
  moy <- aggregate(valeur ~ periode, data = seasonal_df, FUN = mean)
  p <- plotly::add_lines(p,
    x    = moy$periode,
    y    = moy$valeur,
    name = "Moyenne",
    line = list(color = "#2c3e50", width = 3.5, dash = "dash")
  )

  plotly::layout(p,
    xaxis  = list(
      title    = "P\u00e9riode dans le cycle",
      tickvals = seq_len(freq),
      ticktext = lbl_fn(seq_len(freq))
    ),
    yaxis  = list(title = "Valeur"),
    legend = list(orientation = "h", y = -0.25),
    margin = list(t = 15, b = 70)
  )
}

#' Q-Q Plot des résidus (plotly)
#' @param residuals_vec Vecteur de résidus
plot_qq_plotly <- function(residuals_vec) {
  r      <- sort(residuals_vec[!is.na(residuals_vec)])
  n      <- length(r)
  if (n < 3) return(plotly::plot_ly() |>
    plotly::layout(title = "Donn\u00e9es insuffisantes"))
  q_theo <- qnorm(ppoints(n))
  fit_q  <- lm(r ~ q_theo)

  plotly::plot_ly() |>
    plotly::add_markers(
      x = q_theo, y = r,
      marker = list(color = "#3498db", size = 5, opacity = 0.7),
      name   = "Quantiles",
      hovertemplate = "Q th\u00e9o\u202f: %{x:.2f}<br>Q obs\u202f: %{y:.2f}<extra></extra>"
    ) |>
    plotly::add_lines(
      x    = range(q_theo),
      y    = predict(fit_q, data.frame(q_theo = range(q_theo))),
      line = list(color = "#e74c3c", width = 2, dash = "dash"),
      name = "Droite normale"
    ) |>
    plotly::layout(
      xaxis  = list(title = "Quantiles th\u00e9oriques N(0,1)"),
      yaxis  = list(title = "Quantiles des r\u00e9sidus"),
      margin = list(t = 15)
    )
}

#' Résidus vs Valeurs ajustées — détection d'hétéroscédasticité (plotly)
#' @param fitted_vec Vecteur de valeurs ajustées
#' @param residuals_vec Vecteur de résidus
plot_resid_fitted_plotly <- function(fitted_vec, residuals_vec) {
  mask <- !is.na(fitted_vec) & !is.na(residuals_vec)
  df   <- data.frame(fitted = fitted_vec[mask], residuals = residuals_vec[mask])
  x_rng <- range(df$fitted)

  p <- plotly::plot_ly(df) |>
    plotly::add_markers(
      x = ~fitted, y = ~residuals,
      marker = list(color = "#3498db", size = 5, opacity = 0.65),
      name   = "R\u00e9sidus",
      hovertemplate = "Ajust\u00e9\u202f: %{x:.1f}<br>R\u00e9sidu\u202f: %{y:.2f}<extra></extra>"
    ) |>
    plotly::add_lines(
      x = x_rng, y = c(0, 0),
      line = list(color = "#e74c3c", dash = "dash", width = 1.5),
      showlegend = FALSE
    )

  # Courbe Loess pour détecter les patterns
  smooth_df <- tryCatch({
    lo  <- loess(residuals ~ fitted, data = df, span = 0.75)
    x_s <- seq(x_rng[1], x_rng[2], length.out = 80)
    data.frame(x = x_s, y = predict(lo, data.frame(fitted = x_s)))
  }, error = function(e) NULL)

  if (!is.null(smooth_df)) {
    p <- plotly::add_lines(p,
      x    = smooth_df$x,
      y    = smooth_df$y,
      line = list(color = "#27ae60", width = 2),
      name = "Loess"
    )
  }
  plotly::layout(p,
    xaxis  = list(title = "Valeurs ajust\u00e9es"),
    yaxis  = list(title = "R\u00e9sidus"),
    legend = list(orientation = "h"),
    margin = list(t = 15)
  )
}

#' Distribution des résidus — histogramme + courbe normale théorique (plotly)
#' @param residuals_vec Vecteur de résidus
plot_resid_hist_plotly <- function(residuals_vec) {
  r     <- residuals_vec[!is.na(residuals_vec)]
  if (length(r) < 3) return(plotly::plot_ly() |>
    plotly::layout(title = "Donn\u00e9es insuffisantes"))
  mu    <- mean(r)
  sigma <- sd(r)
  x_seq <- seq(min(r) - sigma, max(r) + sigma, length.out = 200)

  plotly::plot_ly() |>
    plotly::add_histogram(
      x        = r,
      nbinsx   = min(30L, max(5L, as.integer(length(r) / 4))),
      histnorm = "probability density",
      marker   = list(color = "#3498db", opacity = 0.7,
                      line = list(color = "white", width = 0.5)),
      name = "R\u00e9sidus"
    ) |>
    plotly::add_lines(
      x    = x_seq,
      y    = dnorm(x_seq, mu, sigma),
      line = list(color = "#e74c3c", width = 2.5),
      name = paste0("N(", round(mu, 1), ",\u2009", round(sigma, 1), ")")
    ) |>
    plotly::layout(
      xaxis  = list(title = "R\u00e9sidu"),
      yaxis  = list(title = "Densit\u00e9"),
      bargap = 0.05,
      legend = list(orientation = "h"),
      margin = list(t = 15)
    )
}

#' Résidus du modèle en fonction du temps (plotly)
#' @param residuals_df data.frame(t, residuals) produit par ts_model_residuals()
plot_resid_time_plotly <- function(residuals_df) {
  df <- residuals_df[!is.na(residuals_df$residuals), ]

  plotly::plot_ly(df) |>
    plotly::add_lines(
      x    = ~t, y = ~residuals,
      line = list(color = "#8e44ad", width = 1.2),
      name = "R\u00e9sidus"
    ) |>
    plotly::add_markers(
      x      = ~t, y = ~residuals,
      marker = list(color = "#8e44ad", size = 4),
      showlegend = FALSE
    ) |>
    plotly::add_lines(
      x = range(df$t), y = c(0, 0),
      line = list(color = "#e74c3c", dash = "dash", width = 1),
      showlegend = FALSE
    ) |>
    plotly::layout(
      xaxis  = list(title = "Temps"),
      yaxis  = list(title = "R\u00e9sidu"),
      margin = list(t = 15)
    )
}
