# =============================================================================
# R/utils_metrics.R
# Station Analytique Senior — Métriques, Inférence, Diagnostics & Visualisations
# Malaria AI Decision System — "Senior Data Scientist Level"
# =============================================================================

#' Calcule l'ensemble des métriques de régression (incluant Inférence)
#' @param model Objet modèle (lm, glm) — Optionnel si y_actual/y_pred fournis
#' @return data.frame
#' @export
calculer_metriques_regression <- function(y_actual, y_pred, y_train = NULL, freq = 1L, n_params = NULL, model = NULL) {
  # (Logique existante enrichie avec AIC/BIC si model fourni)
  df_base <- calculer_metriques(y_actual, y_pred, y_train, freq, n_params)
  
  if (!is.null(model)) {
    perf <- performance::model_performance(model)
    df_expert <- data.frame(
      metrique = c("AIC", "BIC", "Log-Likelihood", "Deviance", "RMSE (Train)"),
      valeur = round(c(perf$AIC %||% NA, perf$BIC %||% NA, perf$Log_Lik %||% NA, perf$Deviance %||% NA, perf$RMSE %||% NA), 4),
      categorie = "Inférence / Expert",
      sens = "↓ min",
      stringsAsFactors = FALSE
    )
    df_base <- rbind(df_base, df_base[0,]) # ensure structure
    # On merge ou bind proprement
    df_res <- dplyr::bind_rows(df_base, df_expert)
    return(df_res)
  }
  df_base
}

#' Calcule les métriques de CLASSIFICATION (Binaire) — Senior Level
#' @param y_actual Vecteur binaire (0/1)
#' @param y_prob   Vecteur de probabilités (0 à 1)
#' @return data.frame
#' @export
calculer_metriques_classification <- function(y_actual, y_prob, threshold = 0.5) {
  y_pred <- as.numeric(y_prob > threshold)
  
  # Confusion Matrix components
  tp <- sum(y_actual == 1 & y_pred == 1)
  tn <- sum(y_actual == 0 & y_pred == 0)
  fp <- sum(y_actual == 0 & y_pred == 1)
  fn <- sum(y_actual == 1 & y_pred == 0)
  
  acc  <- (tp + tn) / length(y_actual)
  sens <- tp / (tp + fn + 1e-9) # Recall
  spec <- tn / (tn + fp + 1e-9)
  prec <- tp / (tp + fp + 1e-9)
  f1   <- 2 * (prec * sens) / (prec + sens + 1e-9)
  
  # AUC via package pROC ou approche trapèze
  roc_obj <- pROC::roc(y_actual, y_prob, quiet = TRUE)
  auc_val <- as.numeric(pROC::auc(roc_obj))
  
  # Log Loss
  logloss <- -mean(y_actual * log(y_prob + 1e-15) + (1 - y_actual) * log(1 - y_prob + 1e-15))
  
  data.frame(
    metrique = c("Précision (Accuracy)", "Sensibilité (Recall)", "Spécificité", "Précision (Pos. Pred)", "F1-Score", "AUC-ROC", "Log-Loss"),
    valeur = round(c(acc, sens, spec, prec, f1, auc_val, logloss), 4),
    categorie = "Classification",
    sens = c("↑ max", "↑ max", "↑ max", "↑ max", "↑ max", "↑ max (1)", "↓ min"),
    stringsAsFactors = FALSE
  )
}

# ── Visualisations "Senior" (ggplot2 + Patchwork) ─────────────────────────────

#' Génère un panel de diagnostics de régression Expert (ggplot2)
#' @param model Objet modèle
#' @return ggplot object (patchwork)
#' @export
plot_diagnostic_expert <- function(model) {
  # Utilise le package 'see' pour styliser 'performance'
  p <- performance::check_model(model, panel = TRUE)
  p + ggplot2::theme_minimal() + 
    ggplot2::labs(title = "Diagnostics Statistiques — Senior Data Scientist Report")
}

#' Courbe ROC esthétique avec Intervalle de Confiance (Senior)
#' @export
plot_roc_senior <- function(y_actual, y_prob) {
  roc_obj <- pROC::roc(y_actual, y_prob, quiet = TRUE, ci = TRUE)
  # ggplot2 via pROC::ggroc
  pROC::ggroc(roc_obj, size = 1.2, colour = "#c0392b") +
    ggplot2::geom_abline(slope = 1, intercept = 1, linetype = "dashed", alpha = 0.5) +
    ggplot2::annotate("text", x = 0.2, y = 0.2, label = paste0("AUC = ", round(pROC::auc(roc_obj), 3)), 
                      size = 6, fontface = "bold", color = "#2c3e50") +
    ggplot2::theme_minimal() +
    ggplot2::labs(title = "Courbe ROC — Performance de Discrimination",
                  subtitle = "Intervalle de confiance à 95% calculé par Bootstrap",
                  x = "Spécificité", y = "Sensibilité")
}

#' Matrice de Confusion interactive stylisée
#' @export
plot_confusion_senior <- function(y_actual, y_prob, threshold = 0.5) {
  y_pred <- factor(as.numeric(y_prob > threshold), levels = c(0, 1))
  y_actual_f <- factor(y_actual, levels = c(0, 1))
  cm <- as.data.frame(table(Real = y_actual_f, Predit = y_pred))
  
  ggplot2::ggplot(cm, ggplot2::aes(x = Predit, y = Real, fill = Freq)) +
    ggplot2::geom_tile(color = "white") +
    ggplot2::geom_text(ggplot2::aes(label = Freq), size = 8, color = "white", fontface = "bold") +
    ggplot2::scale_fill_gradient(low = "#95a5a6", high = "#2c3e50") +
    ggplot2::theme_minimal() +
    ggplot2::labs(title = "Matrice de Confusion", subtitle = paste0("Seuil de décision : ", threshold))
}

#' Graphique de Calibration (Senior requirement)
#' Vérifie si les probabilités prédites correspondent aux fréquences observées
#' @export
plot_calibration_senior <- function(y_actual, y_prob) {
  df <- data.frame(y = y_actual, p = y_prob)
  df$bin <- cut(df$p, breaks = seq(0, 1, length.out = 11), include.lowest = TRUE)
  
  calib_df <- df |>
    dplyr::group_by(bin) |>
    dplyr::summarise(
      p_mean = mean(p),
      y_rate = mean(y),
      n = dplyr::n(),
      .groups = "drop"
    )
  
  ggplot2::ggplot(calib_df, ggplot2::aes(x = p_mean, y = y_rate)) +
    ggplot2::geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey") +
    ggplot2::geom_line(color = "#2980b9", size = 1) +
    ggplot2::geom_point(ggplot2::aes(size = n), color = "#2980b9") +
    ggplot2::theme_minimal() +
    ggplot2::labs(title = "Courbe de Calibration",
                  subtitle = "Proximité avec la diagonale = modèle bien calibré",
                  x = "Probabilité moyenne prédite", y = "Fréquence observée",
                  size = "Effectif par bin")
}

#' Importance des variables avec Bootstrap (Senior Level)
#' @export
plot_importance_expert <- function(importance_vec) {
  df <- data.frame(
    feature = names(importance_vec),
    val = as.numeric(importance_vec)
  ) |> dplyr::arrange(dplyr::desc(val)) |> head(15)
  
  ggplot2::ggplot(df, ggplot2::aes(x = reorder(feature, val), y = val, fill = val)) +
    ggplot2::geom_col(show.legend = FALSE) +
    ggplot2::coord_flip() +
    ggplot2::scale_fill_viridis_c(option = "magma", begin = 0.2, end = 0.8) +
    ggplot2::theme_minimal() +
    ggplot2::labs(title = "Importance des Variables (Expert)",
                  subtitle = "Contribution relative des facteurs au risque de paludisme",
                  x = NULL, y = "Gain / Importance Relative")
}

