# =============================================================================
# R/utils_metrics.R
# Calculateur universel de métriques ML / Séries temporelles
# Malaria AI Decision System
#
# Métriques implémentées :
#   Erreur absolue   : ME, MAE, MdAE, MSE, RMSE, RMSLE
#   Erreur relative  : MAPE, MdAPE, MPE, SMAPE, MASE
#   Qualité d'ajust. : R², R² ajusté, Pearson r, Theil's U2
#   Direction        : DA (Directional Accuracy)
#   Intervalle (TS)  : Couverture IC 80%, Couverture IC 95%
# =============================================================================

#' Calcule l'ensemble des métriques de régression / prévision
#'
#' Fonction pure — aucune dépendance Shiny, compatible workers future.
#'
#' @param y_actual  Vecteur des valeurs observées (ensemble de test)
#' @param y_pred    Vecteur des valeurs prédites
#' @param y_train   Vecteur des valeurs d'entraînement (pour MASE)
#' @param freq      Saisonnalité (1 = non-saisonnière, 12 = mensuelle, 52 = hebdo)
#' @param n_params  Nombre de paramètres du modèle (pour R² ajusté)
#' @param lower80   Borne inférieure IC 80% (optionnel, séries temporelles)
#' @param upper80   Borne supérieure IC 80% (optionnel)
#' @param lower95   Borne inférieure IC 95% (optionnel)
#' @param upper95   Borne supérieure IC 95% (optionnel)
#' @return data.frame avec colonnes : metrique, valeur, categorie, interpretation
#' @export
calculer_metriques <- function(
    y_actual,
    y_pred,
    y_train  = NULL,
    freq     = 1L,
    n_params = NULL,
    lower80  = NULL,
    upper80  = NULL,
    lower95  = NULL,
    upper95  = NULL
) {
  stopifnot(length(y_actual) == length(y_pred))
  n       <- length(y_actual)
  resid   <- y_actual - y_pred
  eps     <- .Machine$double.eps   # éviter les divisions par zéro

  # ── 1. Métriques d'erreur absolue ──────────────────────────────────────────

  ME    <- mean(resid, na.rm = TRUE)
  MAE   <- mean(abs(resid), na.rm = TRUE)
  MdAE  <- median(abs(resid), na.rm = TRUE)
  MSE   <- mean(resid^2, na.rm = TRUE)
  RMSE  <- sqrt(MSE)
  RMSLE <- if (all(y_actual >= 0, na.rm = TRUE) &&
               all(y_pred   >= 0, na.rm = TRUE)) {
    sqrt(mean((log1p(pmax(y_actual, 0)) - log1p(pmax(y_pred, 0)))^2,
              na.rm = TRUE))
  } else NA_real_

  # ── 2. Métriques d'erreur relative ─────────────────────────────────────────

  nonzero  <- abs(y_actual) > eps
  denom_sp <- abs(y_actual) + abs(y_pred) + eps   # pour SMAPE

  MAPE  <- if (any(nonzero)) {
    mean(abs(resid[nonzero] / y_actual[nonzero]) * 100, na.rm = TRUE)
  } else NA_real_

  MdAPE <- if (any(nonzero)) {
    median(abs(resid[nonzero] / y_actual[nonzero]) * 100, na.rm = TRUE)
  } else NA_real_

  MPE   <- if (any(nonzero)) {
    mean(resid[nonzero] / y_actual[nonzero] * 100, na.rm = TRUE)
  } else NA_real_

  # SMAPE : symétrique, robuste aux séries avec zéros
  SMAPE <- mean(200 * abs(resid) / denom_sp, na.rm = TRUE)

  # MASE : MAE normalisé par l'erreur de la prévision naïve saisonnière
  # Pour données non-saisonnières (freq=1) : marche aléatoire (lag 1)
  MASE <- if (!is.null(y_train) && length(y_train) > freq) {
    naive_errors <- abs(diff(y_train, lag = max(1L, as.integer(freq))))
    naive_mae    <- mean(naive_errors, na.rm = TRUE)
    if (naive_mae > eps) MAE / naive_mae else NA_real_
  } else NA_real_

  # ── 3. Métriques de qualité d'ajustement ────────────────────────────────────

  ss_res <- sum(resid^2,                                    na.rm = TRUE)
  ss_tot <- sum((y_actual - mean(y_actual, na.rm = TRUE))^2, na.rm = TRUE)
  R2     <- if (ss_tot > eps) pmax(-1, 1 - ss_res / ss_tot) else NA_real_

  # R² ajusté utilise la taille du jeu d'entraînement (là où le modèle a été ajusté)
  n_tr   <- if (!is.null(y_train)) length(y_train) else n
  R2_adj <- if (!is.null(n_params) && !is.na(R2) && n_tr > n_params + 1) {
    1 - (1 - R2) * (n_tr - 1) / (n_tr - n_params - 1)
  } else NA_real_

  r_pearson <- tryCatch(
    cor(y_actual, y_pred, use = "complete.obs"),
    error = function(e) NA_real_
  )

  # Theil's U2 : RMSE modèle / RMSE prévision naïve (marche aléatoire)
  # U2 < 1 → le modèle bat la naïve ; U2 = 1 → équivalent ; U2 > 1 → moins bon
  Theil_U2 <- if (n > 1) {
    naive_rmse <- sqrt(mean(diff(y_actual)^2, na.rm = TRUE))
    if (naive_rmse > eps) RMSE / naive_rmse else NA_real_
  } else NA_real_

  # ── 4. Précision directionnelle ─────────────────────────────────────────────

  DA <- if (n > 1) {
    actual_dir <- sign(diff(y_actual))
    pred_dir   <- sign(diff(y_pred))
    mean(actual_dir == pred_dir, na.rm = TRUE) * 100
  } else NA_real_

  # ── 5. Couverture des intervalles de prédiction (séries temporelles) ────────

  Cov80 <- if (!is.null(lower80) && !is.null(upper80) &&
               length(lower80) == n) {
    mean(y_actual >= lower80 & y_actual <= upper80, na.rm = TRUE) * 100
  } else NA_real_

  Cov95 <- if (!is.null(lower95) && !is.null(upper95) &&
               length(lower95) == n) {
    mean(y_actual >= lower95 & y_actual <= upper95, na.rm = TRUE) * 100
  } else NA_real_

  # ── 6. Assembler le tableau de résultats ────────────────────────────────────

  data.frame(
    metrique = c(
      # Absolues
      "ME",  "MAE", "MdAE", "MSE",  "RMSE", "RMSLE",
      # Relatives
      "MAPE","MdAPE","MPE", "SMAPE","MASE",
      # Ajustement
      "R²",  "R² ajusté", "Pearson r", "Theil U2",
      # Direction
      "DA (%)",
      # Intervalles
      "Couverture IC 80%", "Couverture IC 95%"
    ),
    valeur = round(c(
      ME, MAE, MdAE, MSE, RMSE, RMSLE,
      MAPE, MdAPE, MPE, SMAPE, MASE,
      R2, R2_adj, r_pearson, Theil_U2,
      DA,
      Cov80, Cov95
    ), 4),
    categorie = c(
      rep("Erreur absolue", 6),
      rep("Erreur relative (%)", 5),
      rep("Qualité d'ajustement", 4),
      "Direction",
      rep("Couverture intervalles (%)", 2)
    ),
    sens = c(
      # ME : 0 est idéal (biais), MAE/MdAE/MSE/RMSE/RMSLE : min
      "↓ idéal = 0", "↓ min", "↓ min", "↓ min", "↓ min", "↓ min",
      # MAPE/MdAPE/|MPE|/SMAPE : min ; MASE < 1 = bon
      "↓ min", "↓ min", "↓ idéal = 0", "↓ min", "↓ < 1",
      # R², R² adj, Pearson : max (idéal = 1) ; Theil : min (< 1 = bon)
      "↑ max (1)", "↑ max (1)", "↑ max (1)", "↓ < 1",
      # DA : max
      "↑ max (100%)",
      # Couverture : idéal = valeur nominale
      "→ idéal 80%", "→ idéal 95%"
    ),
    stringsAsFactors = FALSE
  )
}


#' Formate le tableau de métriques pour l'affichage DT
#'
#' @param df_metrics Résultat de calculer_metriques()
#' @return DT::datatable configuré
#' @export
dt_metriques <- function(df_metrics) {
  # Retirer les lignes NA (ex. couverture IC si pas disponible)
  df <- df_metrics[!is.na(df_metrics$valeur), ]

  # Couleur conditionnelle sur R², MASE, Theil U2, DA, MAPE
  dt <- DT::datatable(
    df[, c("categorie", "metrique", "valeur", "sens")],
    colnames  = c("Catégorie", "Métrique", "Valeur", "Interprétation"),
    rownames  = FALSE,
    extensions = "RowGroup",
    options   = list(
      dom          = "t",
      pageLength   = 20,
      rowGroup     = list(dataSrc = 0),
      columnDefs   = list(list(visible = FALSE, targets = 0)),
      ordering     = FALSE
    )
  ) |>
    DT::formatRound("valeur", digits = 4) |>
    DT::formatStyle(
      "valeur",
      backgroundColor = DT::styleInterval(
        c(-Inf),   # coloration uniquement sur certaines métriques — voir ci-dessous
        c("white")
      )
    )

  dt
}


#' Version liste — pour usage dans les workers future
#'
#' Retourne les métriques clés sous forme de liste nommée (pas de data.frame)
#' Utile pour stocker dans rv$ et afficher dans les value boxes
#'
#' @param y_actual Vecteur observé
#' @param y_pred   Vecteur prédit
#' @param y_train  Vecteur d'entraînement
#' @param freq     Fréquence saisonnière
#' @param n_params Nombre de paramètres
#' @return Liste nommée de scalaires
#' @export
calculer_metriques_liste <- function(y_actual, y_pred,
                                      y_train = NULL, freq = 1L,
                                      n_params = NULL) {
  df <- calculer_metriques(y_actual, y_pred, y_train, freq, n_params)
  vals <- setNames(as.list(df$valeur), df$metrique)
  vals
}
