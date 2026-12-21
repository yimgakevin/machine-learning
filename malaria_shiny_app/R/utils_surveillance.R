# =============================================================================
# R/utils_surveillance.R
# Algorithmes de surveillance épidémiologique — Niveau Expert
# =============================================================================
# Fonctions PURES (pas de dépendance Shiny), compatibles workers future.
#
# Contenu :
#   1. detecter_farrington()        — Algorithme Farrington (quasi-Poisson)
#   2. prevoir_glm_poisson()        — GLM Poisson avec harmoniques saisonnières
#   3. prevoir_glm_nb()             — GLM Négatif Binomial (sur-dispersion)
#   4. prevoir_gam_nb()             — GAM NB avec splines cycliques
#   5. canal_epidemique_oms()       — Canal endémique OMS (moyenne ± 2 SD)
#   6. prevoir_tbats()              — TBATS (saisonnalités complexes)
#   7. prevoir_nnetar()             — Réseau de neurones autorégressif
#   8. prevoir_ensemble_pondere()   — Ensemble à poids cross-validés
#   9. detecter_cusum()             — CUSUM pour détection de changements
# =============================================================================


# =============================================================================
# 1. FARRINGTON — Gold standard européen pour la détection d'outbreaks
# =============================================================================
# Référence : Farrington et al. (1996), Noufaily et al. (2013)
# Implémentation via le package {surveillance} (ECDC, PHE)
# Principe : GLM quasi-Poisson avec trend + saisonnalité, fenêtre historique,
#            seuil = quantile supérieur de la distribution prédictive.

#' Détection d'alertes épidémiologiques par algorithme Farrington
#'
#' Applique l'algorithme Farrington Flexible (Noufaily 2013) sur un vecteur
#' de comptages. Retourne les seuils d'alerte et les drapeaux.
#'
#' @param counts   Vecteur numérique de comptages (cas hebdo/mensuels)
#' @param freq     Fréquence (52 = hebdo, 12 = mensuel)
#' @param alpha    Niveau de significativité pour les seuils (défaut 0.01)
#' @param w        Fenêtre historique en périodes de chaque côté (défaut 3)
#' @param b        Nombre d'années de référence (défaut 3)
#' @param trend    Inclure un terme de tendance ? (défaut TRUE)
#' @return Liste : thresholds (vecteur), alarms (logical), upperbound, expected
#' @export
detecter_farrington <- function(counts,
                                freq    = 52L,
                                alpha   = 0.01,
                                w       = 3L,
                                b       = 3L,
                                trend   = TRUE) {
  n <- length(counts)

  if (requireNamespace("surveillance", quietly = TRUE)) {
    # ── Méthode 1 : package {surveillance} (référence) ───────────────────
    sts <- surveillance::sts(
      observed = matrix(as.integer(round(counts)), ncol = 1),
      freq     = freq,
      start    = c(2020, 1)
    )

    ctrl <- list(
      range  = seq(max(freq * b + 1, 1), n),
      noPeriods = 1L,
      b      = b,
      w      = w,
      alpha  = alpha,
      trend  = trend,
      powertrans    = "2/3",
      fitFun        = "algo.farrington.fitGLM.flexible",
      populationBool = FALSE
    )

    result <- tryCatch(
      surveillance::farringtonFlexible(sts, control = ctrl),
      error = function(e) NULL
    )

    if (!is.null(result)) {
      # Construire le vecteur complet (NAs pour la période de warm-up)
      ub_full     <- rep(NA_real_, n)
      alarm_full  <- rep(FALSE, n)
      expect_full <- rep(NA_real_, n)

      idx <- ctrl$range
      ub_full[idx]     <- as.numeric(surveillance::upperbound(result))
      alarm_full[idx]  <- as.logical(surveillance::alarms(result))
      expect_full[idx] <- as.numeric(result@control$expected)

      return(list(
        thresholds  = ub_full,
        alarms      = alarm_full,
        expected    = expect_full,
        n_alarms    = sum(alarm_full, na.rm = TRUE),
        method      = "Farrington Flexible (surveillance)",
        alpha       = alpha
      ))
    }
  }

  # ── Méthode 2 : Fallback quasi-Poisson maison ─────────────────────────
  # Si {surveillance} n'est pas installé ou échoue
  .farrington_fallback(counts, freq, alpha, w, b, trend)
}


# Farrington simplifié : GLM quasi-Poisson avec harmoniques
.farrington_fallback <- function(counts, freq, alpha, w, b, trend) {
  n <- length(counts)
  t_idx <- seq_len(n)
  # Harmoniques saisonnières de Fourier (ordre 1)
  sin_t <- sin(2 * pi * t_idx / freq)
  cos_t <- cos(2 * pi * t_idx / freq)

  thresholds <- rep(NA_real_, n)
  alarms     <- rep(FALSE, n)
  expected   <- rep(NA_real_, n)

  start <- max(freq * b + 1L, w * 2 + 1L)
  if (start >= n) {
    return(list(thresholds = thresholds, alarms = alarms, expected = expected,
                n_alarms = 0L, method = "Farrington (fallback quasi-Poisson)",
                alpha = alpha))
  }

  for (i in seq(start, n)) {
    # Fenêtre historique : b années × (2w+1) semaines autour de la même saison
    ref_indices <- integer(0)
    for (yr in seq_len(b)) {
      center <- i - yr * freq
      if (center > 0) {
        rng <- seq(max(1, center - w), min(n, center + w))
        ref_indices <- c(ref_indices, rng)
      }
    }
    ref_indices <- unique(ref_indices[ref_indices < i])
    if (length(ref_indices) < 5L) next

    df_ref <- data.frame(
      y     = counts[ref_indices],
      t     = ref_indices,
      sin_t = sin_t[ref_indices],
      cos_t = cos_t[ref_indices]
    )

    formula <- if (trend) y ~ t + sin_t + cos_t else y ~ sin_t + cos_t

    fit <- tryCatch(
      stats::glm(formula, data = df_ref, family = stats::quasipoisson()),
      error = function(e) NULL
    )
    if (is.null(fit)) next

    new_data <- data.frame(t = i, sin_t = sin_t[i], cos_t = cos_t[i])
    pred <- stats::predict(fit, newdata = new_data, type = "response",
                           se.fit = TRUE)
    mu   <- pred$fit
    phi  <- max(summary(fit)$dispersion, 1)
    se   <- pred$se.fit

    # Seuil : quantile de la distribution quasi-Poisson
    # Approx normale : mu + z_alpha * sqrt(phi * mu + se^2)
    z <- stats::qnorm(1 - alpha)
    ub <- mu + z * sqrt(phi * mu + se^2)

    expected[i]   <- mu
    thresholds[i] <- ub
    alarms[i]     <- counts[i] > ub
  }

  list(
    thresholds = thresholds,
    alarms     = alarms,
    expected   = expected,
    n_alarms   = sum(alarms, na.rm = TRUE),
    method     = "Farrington (fallback quasi-Poisson)",
    alpha      = alpha
  )
}


# =============================================================================
# 2. GLM POISSON — Prévision par modèle linéaire généralisé
# =============================================================================
# Pour données de comptage (cas confirmés, décès, hospitalisations)
# Avantage : loi de Poisson native → IC appropriés pour les comptages
# Harmoniques de Fourier pour la saisonnalité

#' Prévision par GLM Poisson avec harmoniques saisonnières
#'
#' @param ts_data Objet ts ou vecteur numérique de comptages
#' @param h       Horizon de prévision (périodes)
#' @param n_harm  Nombre d'harmoniques de Fourier (défaut 2)
#' @return Liste standard : mean, lower80, upper80, lower95, upper95, model_name, AIC, BIC
#' @export
prevoir_glm_poisson <- function(ts_data, h = 12L, n_harm = 2L) {
  y    <- as.numeric(ts_data)
  n    <- length(y)
  freq <- stats::frequency(ts_data)

  t_idx <- seq_len(n)
  df <- data.frame(y = round(pmax(y, 0)), t = t_idx)

  # Harmoniques de Fourier (ordre n_harm)
  for (k in seq_len(n_harm)) {
    df[[paste0("sin", k)]] <- sin(2 * pi * k * t_idx / freq)
    df[[paste0("cos", k)]] <- cos(2 * pi * k * t_idx / freq)
  }

  harm_vars <- grep("^(sin|cos)", names(df), value = TRUE)
  formula   <- stats::as.formula(paste("y ~ t +", paste(harm_vars, collapse = " + ")))

  fit <- stats::glm(formula, data = df, family = stats::poisson())

  # Vérifier la sur-dispersion
  phi <- sum(stats::residuals(fit, type = "pearson")^2) / fit$df.residual
  sur_dispersion <- phi > 1.5

  # Prévision
  t_fut <- seq(n + 1L, n + h)
  df_fut <- data.frame(t = t_fut)
  for (k in seq_len(n_harm)) {
    df_fut[[paste0("sin", k)]] <- sin(2 * pi * k * t_fut / freq)
    df_fut[[paste0("cos", k)]] <- cos(2 * pi * k * t_fut / freq)
  }

  pred <- stats::predict(fit, newdata = df_fut, type = "response", se.fit = TRUE)
  mu   <- pred$fit
  se   <- pred$se.fit * sqrt(if (sur_dispersion) phi else 1)

  list(
    mean       = mu,
    lower80    = pmax(0, mu - 1.282 * se),
    upper80    = mu + 1.282 * se,
    lower95    = pmax(0, mu - 1.96 * se),
    upper95    = mu + 1.96 * se,
    model_name = paste0("GLM Poisson (", n_harm, " harmoniques",
                        if (sur_dispersion) ", sur-dispersé φ=" else "",
                        if (sur_dispersion) round(phi, 2) else "", ")"),
    AIC        = round(stats::AIC(fit), 1),
    BIC        = round(stats::BIC(fit), 1)
  )
}


# =============================================================================
# 3. GLM NÉGATIF BINOMIAL — Pour sur-dispersion
# =============================================================================
# Quand la variance >> moyenne (fréquent en épidémiologie : clusters spatiaux)
# Utilise MASS::glm.nb()

#' Prévision par GLM Négatif Binomial avec harmoniques saisonnières
#'
#' Plus robuste que Poisson quand la variance des cas est bien supérieure
#' à la moyenne (sur-dispersion), ce qui est typique en paludisme.
#'
#' @param ts_data Objet ts ou vecteur numérique de comptages
#' @param h       Horizon de prévision
#' @param n_harm  Nombre d'harmoniques de Fourier (défaut 2)
#' @return Liste standard de prévision
#' @export
prevoir_glm_nb <- function(ts_data, h = 12L, n_harm = 2L) {
  if (!requireNamespace("MASS", quietly = TRUE))
    stop("Package 'MASS' requis pour le GLM Négatif Binomial.")

  y    <- as.numeric(ts_data)
  n    <- length(y)
  freq <- stats::frequency(ts_data)

  t_idx <- seq_len(n)
  df <- data.frame(y = round(pmax(y, 0)), t = t_idx)

  for (k in seq_len(n_harm)) {
    df[[paste0("sin", k)]] <- sin(2 * pi * k * t_idx / freq)
    df[[paste0("cos", k)]] <- cos(2 * pi * k * t_idx / freq)
  }

  harm_vars <- grep("^(sin|cos)", names(df), value = TRUE)
  formula   <- stats::as.formula(paste("y ~ t +", paste(harm_vars, collapse = " + ")))

  fit <- MASS::glm.nb(formula, data = df)

  t_fut  <- seq(n + 1L, n + h)
  df_fut <- data.frame(t = t_fut)
  for (k in seq_len(n_harm)) {
    df_fut[[paste0("sin", k)]] <- sin(2 * pi * k * t_fut / freq)
    df_fut[[paste0("cos", k)]] <- cos(2 * pi * k * t_fut / freq)
  }

  pred <- stats::predict(fit, newdata = df_fut, type = "response", se.fit = TRUE)
  mu   <- pred$fit
  se   <- pred$se.fit

  # IC via delta method : log(mu) ~ Normal → exp pour retour
  # Plus conservateur qu'une approche naïve mu ± z*se
  theta <- fit$theta
  variance_pred <- mu + mu^2 / theta + se^2
  sd_pred <- sqrt(variance_pred)

  list(
    mean       = mu,
    lower80    = pmax(0, mu - 1.282 * sd_pred),
    upper80    = mu + 1.282 * sd_pred,
    lower95    = pmax(0, mu - 1.96 * sd_pred),
    upper95    = mu + 1.96 * sd_pred,
    model_name = paste0("GLM NB (θ=", round(theta, 2), ", ",
                        n_harm, " harmoniques)"),
    AIC        = round(stats::AIC(fit), 1),
    BIC        = round(stats::BIC(fit), 1)
  )
}


# =============================================================================
# 4. GAM NÉGATIF BINOMIAL — Splines lisses (non-linéarité)
# =============================================================================
# Avantage sur GLM : la tendance et la saisonnalité sont modélisées par des
# splines lisses → capture des relations non-linéaires.
# mgcv::gam avec family = nb() pour la sur-dispersion.

#' Prévision par GAM Négatif Binomial avec splines
#'
#' @param ts_data Objet ts ou vecteur numérique de comptages
#' @param h       Horizon de prévision
#' @param k_trend  Nombre de nœuds pour la spline de tendance (défaut 10)
#' @param k_season Nombre de nœuds pour la spline saisonnière cyclique (défaut freq-1)
#' @return Liste standard de prévision
#' @export
prevoir_gam_nb <- function(ts_data, h = 12L, k_trend = 10L, k_season = NULL) {
  if (!requireNamespace("mgcv", quietly = TRUE))
    stop("Package 'mgcv' requis pour le GAM.")

  y    <- as.numeric(ts_data)
  n    <- length(y)
  freq <- stats::frequency(ts_data)

  if (is.null(k_season)) k_season <- min(freq - 1L, 10L)
  k_trend <- min(k_trend, floor(n / 3))

  t_idx  <- seq_len(n)
  season <- ((t_idx - 1) %% freq) + 1  # 1..freq cyclique

  df <- data.frame(
    y      = round(pmax(y, 0)),
    t      = t_idx,
    season = season
  )

  fit <- mgcv::gam(
    y ~ s(t, k = k_trend, bs = "tp") + s(season, k = k_season, bs = "cc"),
    data   = df,
    family = mgcv::nb(),
    method = "REML"
  )

  t_fut      <- seq(n + 1L, n + h)
  season_fut <- ((t_fut - 1) %% freq) + 1

  df_fut <- data.frame(t = t_fut, season = season_fut)
  pred   <- stats::predict(fit, newdata = df_fut, type = "response", se.fit = TRUE)
  mu     <- as.numeric(pred$fit)
  se     <- as.numeric(pred$se.fit)

  theta <- fit$family$getTheta(TRUE)
  sd_pred <- sqrt(mu + mu^2 / theta + se^2)

  list(
    mean       = mu,
    lower80    = pmax(0, mu - 1.282 * sd_pred),
    upper80    = mu + 1.282 * sd_pred,
    lower95    = pmax(0, mu - 1.96 * sd_pred),
    upper95    = mu + 1.96 * sd_pred,
    model_name = paste0("GAM NB (k_trend=", k_trend,
                        ", k_season=", k_season, ")"),
    AIC        = round(stats::AIC(fit), 1),
    BIC        = round(stats::BIC(fit), 1)
  )
}


# =============================================================================
# 5. CANAL ÉPIDÉMIQUE OMS — Méthode des quartiles / moyenne ± 2 SD
# =============================================================================
# Le canal endémique (Bortman 1999, OMS) est l'outil de référence pour la
# surveillance de routine. Il compare l'observation courante à une bande
# construite à partir des données des années précédentes.

#' Calcule le canal épidémique OMS
#'
#' Pour chaque période (semaine/mois), calcule la médiane, Q25, Q75
#' et moyenne ± 2SD des années historiques.
#'
#' @param ts_data Objet ts ou vecteur numérique
#' @param method  "quartile" (Bortman) ou "mean_sd" (classique OMS)
#' @return Data frame : period, zone_securite, zone_alerte, zone_epidemique,
#'         mediane, current (dernière année)
#' @export
canal_epidemique_oms <- function(ts_data, method = "quartile") {
  y    <- as.numeric(ts_data)
  n    <- length(y)
  freq <- stats::frequency(ts_data)

  if (n < freq * 2) {
    stop("Au moins 2 années de données requises pour le canal épidémique.")
  }

  # Découper en années
  n_years    <- floor(n / freq)
  n_complete <- n_years * freq

  # Matrice : lignes = période (1..freq), colonnes = années
  mat <- matrix(y[seq_len(n_complete)], nrow = freq, ncol = n_years)

  # Si année en cours partielle
  current_len <- n - n_complete
  current_year <- if (current_len > 0) y[seq(n_complete + 1L, n)] else NULL

  # Années historiques (exclure la dernière pour ne pas biaiser)
  if (n_years >= 3) {
    hist_mat <- mat[, seq_len(n_years - 1), drop = FALSE]
    current  <- mat[, n_years]
  } else {
    hist_mat <- mat
    current  <- if (!is.null(current_year)) {
      c(current_year, rep(NA, freq - current_len))
    } else mat[, n_years]
  }

  canal <- data.frame(
    period = seq_len(freq)
  )

  if (method == "quartile") {
    canal$zone_securite   <- apply(hist_mat, 1, stats::quantile, 0.25, na.rm = TRUE)
    canal$mediane         <- apply(hist_mat, 1, stats::median, na.rm = TRUE)
    canal$zone_alerte     <- apply(hist_mat, 1, stats::quantile, 0.75, na.rm = TRUE)
    canal$zone_epidemique <- apply(hist_mat, 1, stats::quantile, 0.90, na.rm = TRUE)
  } else {
    mu <- apply(hist_mat, 1, mean, na.rm = TRUE)
    sd <- apply(hist_mat, 1, stats::sd, na.rm = TRUE)
    canal$zone_securite   <- pmax(0, mu - sd)
    canal$mediane         <- mu
    canal$zone_alerte     <- mu + sd
    canal$zone_epidemique <- mu + 2 * sd
  }

  canal$current <- current

  # Alertes
  canal$alerte   <- canal$current > canal$zone_alerte & canal$current <= canal$zone_epidemique
  canal$epidemie <- canal$current > canal$zone_epidemique

  attr(canal, "method") <- method
  attr(canal, "freq")   <- freq
  canal
}


#' Graphique plotly du canal épidémique OMS
#'
#' @param canal   Data frame retourné par \code{canal_epidemique_oms()}
#' @param labels  Noms des périodes (mois/semaines)
#' @return Objet plotly
#' @export
plot_canal_epidemique <- function(canal, labels = NULL) {
  freq <- attr(canal, "freq") %||% nrow(canal)
  if (is.null(labels)) {
    labels <- if (freq == 12) {
      c("Jan","Fév","Mar","Avr","Mai","Jun",
        "Jul","Aoû","Sep","Oct","Nov","Déc")
    } else {
      paste0("S", seq_len(freq))
    }
  }

  plotly::plot_ly(x = labels) |>
    # Zone de sécurité (verte)
    plotly::add_ribbons(
      ymin = 0, ymax = ~canal$zone_securite,
      fillcolor = "rgba(28,153,80,0.15)", line = list(color = "transparent"),
      name = "Zone de sécurité", showlegend = TRUE
    ) |>
    # Zone d'alerte (jaune)
    plotly::add_ribbons(
      ymin = ~canal$zone_securite, ymax = ~canal$zone_alerte,
      fillcolor = "rgba(211,124,0,0.20)", line = list(color = "transparent"),
      name = "Zone d'alerte", showlegend = TRUE
    ) |>
    # Zone épidémique (rouge)
    plotly::add_ribbons(
      ymin = ~canal$zone_alerte, ymax = ~canal$zone_epidemique,
      fillcolor = "rgba(231,76,60,0.25)", line = list(color = "transparent"),
      name = "Zone épidémique", showlegend = TRUE
    ) |>
    # Médiane historique
    plotly::add_lines(
      y = ~canal$mediane,
      line = list(color = "#2c3e50", width = 1.5, dash = "dot"),
      name = "Médiane historique"
    ) |>
    # Année courante
    plotly::add_lines(
      y = ~canal$current,
      line = list(color = "#e74c3c", width = 3),
      name = "Année courante"
    ) |>
    # Points d'alerte
    plotly::add_markers(
      y = ~ifelse(canal$epidemie, canal$current, NA),
      marker = list(color = "#e74c3c", size = 10,
                    symbol = "triangle-up", line = list(color = "#c0392b", width = 2)),
      name = "Dépassement seuil épidémique"
    ) |>
    plotly::layout(
      xaxis = list(title = "", tickangle = -45),
      yaxis = list(title = "Cas", rangemode = "tozero"),
      hovermode = "x unified",
      legend = list(orientation = "h", y = -0.25)
    )
}


# =============================================================================
# 6. TBATS — Saisonnalités complexes
# =============================================================================
# Trigonometric + Box-Cox + ARMA + Trend + Seasonal
# Conçu pour les séries avec saisonnalités multiples (hebdo + annuelle)

#' Prévision TBATS
#'
#' @param ts_data Objet ts
#' @param h       Horizon de prévision
#' @return Liste standard de prévision
#' @export
prevoir_tbats <- function(ts_data, h = 12L) {
  if (!requireNamespace("forecast", quietly = TRUE))
    stop("Package 'forecast' requis pour TBATS.")

  fit  <- forecast::tbats(ts_data)
  prev <- forecast::forecast(fit, h = h, level = c(80, 95))

  lambda <- if (!is.null(fit$lambda)) round(fit$lambda, 3) else "none"

  list(
    mean       = as.numeric(prev$mean),
    lower80    = as.numeric(prev$lower[, 1]),
    upper80    = as.numeric(prev$upper[, 1]),
    lower95    = as.numeric(prev$lower[, 2]),
    upper95    = as.numeric(prev$upper[, 2]),
    model_name = paste0("TBATS (λ=", lambda, ")"),
    AIC        = round(fit$AIC, 1),
    BIC        = NA_real_
  )
}


# =============================================================================
# 7. NNETAR — Neural Network Autoregression
# =============================================================================

#' Prévision par réseau de neurones autorégressif (nnetar)
#'
#' @param ts_data Objet ts
#' @param h       Horizon de prévision
#' @param n_rep   Nombre de répétitions bootstrap pour les IC (défaut 50)
#' @return Liste standard de prévision
#' @export
prevoir_nnetar <- function(ts_data, h = 12L, n_rep = 50L) {
  if (!requireNamespace("forecast", quietly = TRUE))
    stop("Package 'forecast' requis pour nnetar.")

  fit  <- forecast::nnetar(ts_data)
  prev <- forecast::forecast(fit, h = h, level = c(80, 95),
                              PI = TRUE, npaths = n_rep)

  list(
    mean       = as.numeric(prev$mean),
    lower80    = as.numeric(prev$lower[, 1]),
    upper80    = as.numeric(prev$upper[, 1]),
    lower95    = as.numeric(prev$lower[, 2]),
    upper95    = as.numeric(prev$upper[, 2]),
    model_name = paste0("NNAR(", paste(fit$p, fit$P, fit$size, sep = ","), ")"),
    AIC        = NA_real_,
    BIC        = NA_real_
  )
}


# =============================================================================
# 8. ENSEMBLE PONDÉRÉ — Poids inversement proportionnels au RMSE
# =============================================================================
# Amélioration vs. moyenne simple : les modèles plus précis ont plus de poids.
# Poids estimés par backtesting k-fold (hors-échantillon).

#' Ensemble pondéré par performance backtesting
#'
#' @param ts_data Objet ts
#' @param h       Horizon de prévision
#' @param methodes Vecteur de méthodes à combiner (défaut : les 6 moteurs)
#' @return Liste standard de prévision, avec composante `weights`
#' @export
prevoir_ensemble_pondere <- function(ts_data,
                                     h = 12L,
                                     methodes = c("arima", "ets", "hw",
                                                   "glm_poisson", "tbats",
                                                   "nnetar")) {
  # Map nom → fonction
  fn_map <- list(
    arima       = prevoir_arima,
    ets         = prevoir_ets,
    hw          = prevoir_hw,
    glm_poisson = prevoir_glm_poisson,
    glm_nb      = prevoir_glm_nb,
    gam_nb      = prevoir_gam_nb,
    tbats       = prevoir_tbats,
    nnetar      = prevoir_nnetar
  )

  # ── Étape 1 : estimer les RMSE par backtesting 1 fold ─────────────────
  n    <- length(ts_data)
  freq <- stats::frequency(ts_data)
  h_bt <- min(h, floor(n * 0.15))
  if (h_bt < 2L) h_bt <- 2L
  train_end <- n - h_bt
  if (train_end < 12L) {
    # Pas assez de données pour backtester → poids égaux
    methodes_val <- methodes
    weights <- rep(1 / length(methodes), length(methodes))
    names(weights) <- methodes
  } else {
    train <- stats::ts(ts_data[seq_len(train_end)], frequency = freq)
    obs   <- as.numeric(ts_data[seq(train_end + 1, n)])

    rmse_vec <- setNames(rep(Inf, length(methodes)), methodes)
    for (m in methodes) {
      fn <- fn_map[[m]]
      if (is.null(fn)) next
      pred <- tryCatch(fn(train, length(obs)), error = function(e) NULL)
      if (!is.null(pred)) {
        rmse_vec[m] <- sqrt(mean((obs - pred$mean)^2, na.rm = TRUE))
      }
    }

    # Retirer les modèles qui ont échoué
    valid    <- rmse_vec[is.finite(rmse_vec)]
    if (length(valid) == 0) stop("Tous les modèles de l'ensemble ont échoué.")

    # Poids ∝ 1/RMSE² (inverse squared error weighting)
    w_raw   <- 1 / valid^2
    weights <- w_raw / sum(w_raw)
    methodes_val <- names(valid)
  }

  # ── Étape 2 : prévision complète avec chaque modèle ───────────────────
  preds <- list()
  for (m in methodes_val) {
    fn <- fn_map[[m]]
    if (is.null(fn)) next
    preds[[m]] <- tryCatch(fn(ts_data, h), error = function(e) NULL)
  }
  preds <- Filter(Negate(is.null), preds)

  if (length(preds) == 0) stop("Aucun modèle n'a produit de prévision.")

  # Recalibrer les poids si certains modèles ont échoué à la prévision
  w_final <- weights[names(preds)]
  w_final <- w_final / sum(w_final)

  # ── Étape 3 : moyenne pondérée ─────────────────────────────────────────
  combine <- function(field) {
    vals <- lapply(preds, `[[`, field)
    Reduce(`+`, Map(`*`, vals, w_final))
  }

  list(
    mean       = combine("mean"),
    lower80    = combine("lower80"),
    upper80    = combine("upper80"),
    lower95    = combine("lower95"),
    upper95    = combine("upper95"),
    model_name = paste0("Ensemble pondéré (", length(preds), " modèles)"),
    weights    = round(w_final, 3),
    models     = lapply(preds, function(p) list(model_name = p$model_name,
                                                 AIC = p$AIC)),
    AIC        = NA_real_,
    BIC        = NA_real_
  )
}


# =============================================================================
# 9. CUSUM — Détection séquentielle de changements
# =============================================================================
# Cumulative Sum : détecte un shift de la moyenne dans une série de comptages.
# Utilisé en contrôle qualité industriel, adapté à la surveillance épidémiologique.

#' Détection de changements par CUSUM
#'
#' @param counts Vecteur de comptages
#' @param target Valeur cible (NULL = moyenne des 2 premières années)
#' @param k      Allowance (sensibilité) — défaut 0.5 (1/2 écart-type)
#' @param h_cusum Decision interval (multiplicateur de sigma) — défaut 5
#' @return Liste : cusum_pos, cusum_neg, alarms, threshold
#' @export
detecter_cusum <- function(counts, target = NULL, k = 0.5, h_cusum = 5) {
  y <- as.numeric(counts)
  n <- length(y)

  if (is.null(target)) target <- mean(y[seq_len(min(n, 104))], na.rm = TRUE)
  sigma <- stats::sd(y[seq_len(min(n, 104))], na.rm = TRUE)
  if (is.na(sigma) || sigma == 0) sigma <- 1

  K <- k * sigma
  H <- h_cusum * sigma

  s_pos <- numeric(n)
  s_neg <- numeric(n)
  alarms <- logical(n)

  for (i in seq_len(n)) {
    s_pos[i] <- max(0, (if (i > 1) s_pos[i - 1] else 0) + y[i] - target - K)
    s_neg[i] <- max(0, (if (i > 1) s_neg[i - 1] else 0) - y[i] + target - K)
    alarms[i] <- s_pos[i] > H || s_neg[i] > H
  }

  list(
    cusum_pos = s_pos,
    cusum_neg = s_neg,
    alarms    = alarms,
    threshold = H,
    target    = target,
    n_alarms  = sum(alarms),
    method    = "CUSUM"
  )
}
