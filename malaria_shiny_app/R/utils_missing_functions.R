# =============================================================================
# R/utils_missing_functions.R
# Fonctions manquantes identifiées lors de l'audit du projet
# À sourcer APRÈS utils_ux.R et utils_performance.R
# Malaria AI Decision System
# =============================================================================
# Fonctions définies ici :
#   1. validate_data()              — utilisée dans mod_risque.R
#   2. calculer_metriques()         — utilisée dans mod_forecast.R et utils_metrics.R
#   3. get_config_module_defaut()   — alias de eget_config_module_defaut()
#                                    (correction du typo dans validation_module.R)
# =============================================================================


# ── 1. validate_data ──────────────────────────────────────────────────────────

#' Valide qu'un data frame est non nul, non vide et contient les colonnes requises
#'
#' Lance \code{shiny::validate()} avec un message lisible si les conditions
#' ne sont pas remplies. À utiliser en tête de \code{renderPlotly()},
#' \code{renderDT()}, etc.
#'
#' @param df       Data frame à valider
#' @param msg      Message affiché à l'utilisateur si le df est invalide
#' @param min_n    Nombre minimum de lignes attendues (défaut : 1)
#' @param colonnes Vecteur de noms de colonnes obligatoires (optionnel)
#' @return \code{df} (invisible) si valide ; sinon \code{shiny::validate()} arrête le rendu
#' @export
validate_data <- function(df,
                          msg      = "Aucune donnée disponible.",
                          min_n    = 1L,
                          colonnes = NULL) {
  shiny::validate(
    shiny::need(
      !is.null(df) && is.data.frame(df) && nrow(df) >= min_n,
      msg
    )
  )
  if (!is.null(colonnes) && length(colonnes) > 0) {
    manquantes <- setdiff(colonnes, names(df))
    shiny::validate(
      shiny::need(
        length(manquantes) == 0,
        paste0(
          "Colonnes requises manquantes : ",
          paste(manquantes, collapse = ", ")
        )
      )
    )
  }
  invisible(df)
}


# ── 2. calculer_metriques ─────────────────────────────────────────────────────

#' Calcule un ensemble complet de métriques de prévision
#'
#' Retourne un data.frame standardisé compatible avec \code{backtester()} dans
#' \code{mod_forecast.R} et avec \code{calculer_metriques_regression()} dans
#' \code{utils_metrics.R}.
#'
#' Métriques calculées :
#' \itemize{
#'   \item \strong{ME}    — Erreur moyenne (biais)
#'   \item \strong{MAE}   — Erreur absolue moyenne
#'   \item \strong{MdAE}  — Médiane des erreurs absolues
#'   \item \strong{RMSE}  — Racine de l'erreur quadratique moyenne
#'   \item \strong{MAPE}  — Erreur en pourcentage (valeurs non nulles)
#'   \item \strong{SMAPE} — MAPE symétrique
#'   \item \strong{MPE}   — Erreur relative moyenne (biais %)
#'   \item \strong{MASE}  — Rapport à la naïve saisonnière (si y_train fourni)
#'   \item \strong{DA}    — Accuracy directionnelle (%)
#'   \item \strong{Couverture IC 80\%} — Si IC fournis
#'   \item \strong{Couverture IC 95\%} — Si IC fournis
#' }
#'
#' @param y_actual  Vecteur numérique des valeurs réelles
#' @param y_pred    Vecteur numérique des prédictions (même longueur que y_actual)
#' @param y_train   Série d'entraînement (pour le calcul de la MASE ; optionnel)
#' @param freq      Fréquence de la série (pour la naïve saisonnière : 12 = mensuel,
#'                  52 = hebdomadaire ; défaut 1)
#' @param n_params  Non utilisé (conservé pour rétrocompatibilité avec l'appel
#'                  dans \code{utils_metrics.R})
#' @param lower80   Borne inférieure IC 80 \% (optionnel)
#' @param upper80   Borne supérieure IC 80 \% (optionnel)
#' @param lower95   Borne inférieure IC 95 \% (optionnel)
#' @param upper95   Borne supérieure IC 95 \% (optionnel)
#' @return data.frame avec colonnes : metrique, valeur, categorie, sens
#' @export
calculer_metriques <- function(y_actual,
                                y_pred,
                                y_train  = NULL,
                                freq     = 1L,
                                n_params = NULL,   # rétrocompatibilité
                                lower80  = NULL,
                                upper80  = NULL,
                                lower95  = NULL,
                                upper95  = NULL) {

  stopifnot(length(y_actual) == length(y_pred))

  e   <- y_actual - y_pred
  ae  <- abs(e)
  n   <- length(y_actual)

  # ── Erreurs absolues ────────────────────────────────────────────────────────
  me   <- mean(e,  na.rm = TRUE)
  mae  <- mean(ae, na.rm = TRUE)
  mdae <- stats::median(ae, na.rm = TRUE)
  rmse <- sqrt(mean(e^2, na.rm = TRUE))

  # ── Erreurs relatives ───────────────────────────────────────────────────────
  nz    <- !is.na(y_actual) & y_actual != 0
  mape  <- if (any(nz)) mean(ae[nz] / abs(y_actual[nz]), na.rm = TRUE) * 100 else NA_real_
  mpe   <- if (any(nz)) mean(e[nz]  / abs(y_actual[nz]), na.rm = TRUE) * 100 else NA_real_
  smape <- mean(
    2 * ae / (abs(y_actual) + abs(y_pred) + 1e-9),
    na.rm = TRUE
  ) * 100

  # ── MASE (Mean Absolute Scaled Error) ──────────────────────────────────────
  mase <- if (!is.null(y_train) && length(y_train) > freq) {
    naif_err <- mean(abs(diff(y_train, lag = freq)), na.rm = TRUE)
    if (naif_err > 0) mae / naif_err else NA_real_
  } else {
    NA_real_
  }

  # ── Directional Accuracy ────────────────────────────────────────────────────
  da <- if (n > 1) {
    dir_a <- sign(diff(y_actual)) == sign(diff(y_pred))
    mean(dir_a, na.rm = TRUE) * 100
  } else {
    NA_real_
  }

  # ── Couverture des intervalles de confiance ─────────────────────────────────
  cov80 <- if (!is.null(lower80) && !is.null(upper80) && length(lower80) == n) {
    mean(y_actual >= lower80 & y_actual <= upper80, na.rm = TRUE) * 100
  } else {
    NA_real_
  }
  cov95 <- if (!is.null(lower95) && !is.null(upper95) && length(lower95) == n) {
    mean(y_actual >= lower95 & y_actual <= upper95, na.rm = TRUE) * 100
  } else {
    NA_real_
  }

  data.frame(
    metrique = c(
      "ME", "MAE", "MdAE", "RMSE",
      "MAPE", "SMAPE", "MPE",
      "MASE", "DA (%)",
      "Couverture IC 80%", "Couverture IC 95%"
    ),
    valeur = round(c(
      me, mae, mdae, rmse,
      mape, smape, mpe,
      mase, da,
      cov80, cov95
    ), 4),
    categorie = c(
      rep("Erreur absolue", 4),
      rep("Erreur relative", 3),
      "Benchmark naïf",
      "Direction",
      "Couverture IC", "Couverture IC"
    ),
    sens = c(
      "\u2193", "\u2193", "\u2193", "\u2193",   # ME MAE MdAE RMSE : ↓ min
      "\u2193", "\u2193", "\u2194",              # MAPE SMAPE MPE
      "\u2193 (< 1)",                            # MASE
      "\u2191",                                  # DA : ↑ max
      "\u2248 80%", "\u2248 95%"                 # Couvertures
    ),
    stringsAsFactors = FALSE
  )
}


# ── 3. get_config_module_defaut ───────────────────────────────────────────────

#' Alias de \code{eget_config_module_defaut()} — corrige le typo de validation_module.R
#'
#' La fonction est définie dans \code{validation_module.R} sous le nom erroné
#' \code{eget_config_module_defaut} (lettre 'e' préfixée par erreur) mais
#' appelée sous son nom correct \code{get_config_module_defaut} à la ligne 26
#' du même fichier.  Cet alias rétablit la cohérence sans modifier l'original.
#'
#' @param nom_module Nom du module (ex : "predictions", "forecast", "regression")
#' @return Liste de configuration requise pour le module
#' @export
get_config_module_defaut <- function(nom_module) {
  # Délègue à la fonction mal nommée du fichier source
  if (exists("eget_config_module_defaut", mode = "function")) {
    return(eget_config_module_defaut(nom_module))
  }
  # Fallback si validation_module.R n'est pas encore chargé
  list(
    variables_requises      = list(),
    min_observations        = 10L,
    types_etude_compatibles = c("tous")
  )
}
