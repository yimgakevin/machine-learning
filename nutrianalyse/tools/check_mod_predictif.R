# Vérifie le module Modélisation prédictive en isolation : pipeline GLM + RF,
# métriques binaires recalculées, CV groupé, multiclasse, ROC/PR/Lift,
# calibration, importance, seuil, permutation, apprentissage, stabilité,
# scoring batch, PDP et exports réels.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(predictifUI("pred"))
ids <- c(
  "pred-sel_outcome", "pred-outcome_info", "pred-sel_predictors",
  "pred-sel_group", "pred-models_ui", "pred-k_folds", "pred-train_pct",
  "pred-options_ui", "pred-run_pred", "pred-pipeline_info", "pred-kpi_panel",
  "pred-pred_tabs", "pred-metrics_dt", "pred-best_model_msg",
  "pred-metrics_bar", "pred-roc_info", "pred-roc_plot",
  "pred-sel_model_roc_ci", "pred-roc_ci_plot", "pred-auc_comparison",
  "pred-cv_fold_heatmap", "pred-pr_plot", "pred-sel_model_lift",
  "pred-gain_lift_plot", "pred-pr_reading", "pred-sel_model_cm",
  "pred-confusion_heatmap", "pred-confusion_metrics",
  "pred-sel_model_dist", "pred-pred_distribution", "pred-confusion_reading",
  "pred-sel_model_calib", "pred-calib_plot", "pred-calib_interpretation",
  "pred-sel_model_imp", "pred-import_plot", "pred-import_table",
  "pred-pdp_var_ui", "pred-pdp_model_ui", "pred-pdp_plot",
  "pred-sel_model_perm", "pred-n_perm", "pred-run_perm", "pred-perm_plot",
  "pred-perm_reading", "pred-perm_table", "pred-sel_model_lc", "pred-lc_folds",
  "pred-run_lc", "pred-lc_plot", "pred-lc_reading", "pred-threshold_info",
  "pred-sel_model_thresh", "pred-threshold_plot", "pred-threshold_result",
  "pred-n_seeds", "pred-run_seeds", "pred-stability_msg", "pred-stability_plot",
  "pred-stability_dt", "pred-dl_metrics", "pred-dl_roc_png",
  "pred-dl_predictions", "pred-dl_excel", "pred-dl_roc_300",
  "pred-dl_rapport_pdf", "pred-dl_model_rds", "pred-score_model_ui",
  "pred-score_file", "pred-run_score", "pred-score_info", "pred-score_preview",
  "pred-dl_scored"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_PREDICTIF_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_PREDICTIF_UI_OK |", length(ids), "IDs namespacés\n")

ui_text <- function(x) {
  if (is.list(x) && !is.null(x$html)) x <- x$html
  gsub("[[:space:]]+", " ", paste(as.character(x), collapse = ""))
}

plain_text <- function(x) {
  txt <- gsub("[[:space:]]+", " ", gsub("<[^>]+>", "", paste(as.character(x), collapse = " ")))
  txt <- gsub("&gt;", ">", txt, fixed = TRUE)
  txt <- gsub("&lt;", "<", txt, fixed = TRUE)
  txt <- gsub("&amp;", "&", txt, fixed = TRUE)
  txt <- gsub("\u2212", "-", txt, fixed = TRUE)
  gsub("[[:space:]]+", " ", txt)
}

expect_out <- function(output, name, classes = NULL) {
  val <- output[[name]]
  if (is.null(val)) stop("Sortie vide : ", name)
  if (!is.null(classes) && !inherits(val, classes)) {
    stop("Classe inattendue pour ", name, " : ",
         paste(class(val), collapse = "/"))
  }
  invisible(val)
}

expect_neutral <- function(output, name) {
  val <- tryCatch(output[[name]], error = function(e) e)
  if (is.null(val) || inherits(val, "shiny.silent.error")) return(invisible(NULL))
  stop("Sortie attendue vide : ", name, " (",
       paste(class(val), collapse = "/"), ")")
}

# plotly_empty() sérialise une trace scatter sentinelle x="x", y="y".
expect_empty_plotly <- function(output, name) {
  p <- tryCatch(json_out(output, name), error = function(e) {
    if (inherits(e, "shiny.silent.error")) return(NULL)
    stop(e)
  })
  if (is.null(p)) return(invisible(NULL))
  if (length(p$x$data) == 0) return(invisible(NULL))
  if (length(p$x$data) == 1) {
    tr <- p$x$data[[1]]
    xs <- as.character(unlist(tr$x)); ys <- as.character(unlist(tr$y))
    if (identical(tr$type, "scatter") &&
        identical(xs, "x") && identical(ys, "y"))
      return(invisible(NULL))
    if (identical(tr$type, "scatter") && length(xs) == 0 && length(ys) == 0)
      return(invisible(NULL))
  }
  stop("Sortie Plotly attendue vide : ", name)
}

json_out <- function(output, name) {
  jsonlite::fromJSON(as.character(expect_out(output, name)),
                     simplifyVector = FALSE)
}

trace_names <- function(p) {
  vapply(p$x$data, function(t) {
    if (is.null(t$name)) "" else as.character(t$name)
  }, character(1))
}

expect_num <- function(got, want, label, tol = 1e-8) {
  got <- as.numeric(got); want <- as.numeric(want)
  if (length(got) != length(want)) {
    stop(label, " : longueur ", length(got), " au lieu de ", length(want))
  }
  bad <- which(!(is.na(got) & is.na(want)) &
                 (is.na(got) | is.na(want) | abs(got - want) > tol))
  if (length(bad) > 0) {
    stop(label, " : valeur ", bad[1], " = ", got[bad[1]],
         " au lieu de ", want[bad[1]])
  }
  invisible(TRUE)
}

expect_contains <- function(txt, motif, label) {
  if (!grepl(motif, txt, fixed = TRUE)) {
    stop(label, " : motif absent : ", motif)
  }
  invisible(TRUE)
}

pr_points_ref <- function(obs, pred) {
  ord <- order(pred, decreasing = TRUE)
  obs_s <- obs[ord]
  tp <- cumsum(obs_s)
  fp <- cumsum(1 - obs_s)
  n_pos <- sum(obs_s)
  data.frame(recall = tp / n_pos, precision = tp / (tp + fp))
}

pr_auc_ref <- function(obs, pred) {
  pts <- pr_points_ref(obs, pred)
  if (nrow(pts) < 2) return(NA_real_)
  ord <- order(pts$recall)
  r <- pts$recall[ord]; p <- pts$precision[ord]
  uid <- !duplicated(r); r <- r[uid]; p <- p[uid]
  if (length(r) < 2) return(NA_real_)
  sum(diff(r) * (head(p, -1) + tail(p, -1)) / 2, na.rm = TRUE)
}

# Métriques binaires recalculées sans passer par metrics_table()
ref_binary <- function(td, pred_class, pred_prob, outcome_col = ".y") {
  obs <- as.numeric(td[[outcome_col]]) - 1
  ro <- pROC::roc(td[[outcome_col]], pred_prob,
                  levels = c("Negatif", "Positif"), quiet = TRUE)
  cm <- caret::confusionMatrix(pred_class, td[[outcome_col]],
                               positive = "Positif")
  tb <- cm$table
  TP <- unname(tb["Positif", "Positif"])
  TN <- unname(tb["Negatif", "Negatif"])
  FP <- unname(tb["Positif", "Negatif"])
  FN <- unname(tb["Negatif", "Positif"])
  sens <- unname(cm$byClass["Sensitivity"])
  spec <- unname(cm$byClass["Specificity"])
  denom <- sqrt((TP + FP) * (TP + FN) * (TN + FP) * (TN + FN))
  mcc <- if (!is.na(denom) && denom > 0) (TP * TN - FP * FN) / denom else NA_real_
  eps <- 1e-15
  pp_c <- pmax(pmin(pred_prob, 1 - eps), eps)
  list(
    AUC = as.numeric(ro$auc),
    PR_AUC = pr_auc_ref(obs, pred_prob),
    Accuracy = unname(cm$overall["Accuracy"]),
    Balanced_Acc = (sens + spec) / 2,
    Sens = sens,
    Spec = spec,
    VPP = unname(cm$byClass["Pos Pred Value"]),
    VPN = unname(cm$byClass["Neg Pred Value"]),
    F1 = unname(cm$byClass["F1"]),
    MCC = mcc,
    Kappa = unname(cm$overall["Kappa"]),
    Youden = sens + spec - 1,
    Brier = mean((pred_prob - obs)^2, na.rm = TRUE),
    LogLoss = -mean(obs * log(pp_c) + (1 - obs) * log(1 - pp_c), na.rm = TRUE)
  )
}

perm_ref <- function(res, model_name, n_perm = 10) {
  r <- res$results[[model_name]]
  td <- res$test_data
  preds <- intersect(res$predictors, names(td))
  score_td <- function(dat) {
    pp <- predict(r$fit, dat, type = "prob")[, "Positif"]
    as.numeric(pROC::auc(pROC::roc(dat$.y, pp, quiet = TRUE)))
  }
  base_metric <- score_td(td)
  set.seed(2847)
  out <- lapply(preds, function(var) {
    drops <- replicate(n_perm, {
      td_p <- td
      td_p[[var]] <- sample(td_p[[var]])
      base_metric - score_td(td_p)
    })
    data.frame(Variable = var, Importance = mean(drops), SD = sd(drops),
               Metrique = "AUC", stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, out)
  out[order(-out$Importance), , drop = FALSE]
}

set.seed(67)
n <- 140
d <- data.frame(
  retard = rbinom(n, 1, 0.38),
  age = round(runif(n, 6, 59), 1),
  sexe = sample(c("M", "F"), n, replace = TRUE),
  poids = round(rnorm(n, 12, 3), 2),
  taille = round(rnorm(n, 85, 12), 1),
  region = sample(c("Nord", "Sud", "Est"), n, replace = TRUE),
  stringsAsFactors = FALSE
)

ok <- tryCatch({
  # ══════════════════════════════════════════════════════════════════════
  # Scénario A : binaire GLM + RF, tous les onglets et exports
  # ══════════════════════════════════════════════════════════════════════
  shiny::testServer(
    predictifServer,
    args = list(
      df_f = shiny::reactive(d),
      map_cols = shiny::reactive(list()),
      lang = shiny::reactive("fr")
    ),
    {
      session$setInputs(
        outcome = "retard",
        predictors = c("age", "sexe", "poids", "taille"),
        models = c("glm", "rf"),
        k_folds = 3,
        train_pct = 70,
        run_pred = 1
      )
      session$flushReact()

      # ── Sélecteurs et options rendus ────────────────────────────────
      sel_out <- ui_text(expect_out(output, "sel_outcome"))
      expect_contains(sel_out, 'id="proxy1-outcome"', "Sélecteur cible")
      expect_contains(sel_out, 'value="retard"', "Sélecteur cible")

      sel_pred <- ui_text(expect_out(output, "sel_predictors"))
      expect_contains(sel_pred, 'id="proxy1-predictors"', "Sélecteur prédicteurs")
      for (v in c("age", "sexe", "poids", "taille", "region"))
        expect_contains(sel_pred, paste0('value="', v, '"'), "Prédicteur")

      sel_grp <- ui_text(expect_out(output, "sel_group"))
      expect_contains(sel_grp, 'id="proxy1-group"', "Sélecteur grappes")
      expect_contains(sel_grp, 'value="region"', "Sélecteur grappes")

      models_ui <- ui_text(expect_out(output, "models_ui"))
      expect_contains(models_ui, 'id="proxy1-models"', "Choix modèles")
      for (v in c("glm", "rf", "xgb"))
        expect_contains(models_ui, paste0('value="', v, '"'), "Modèle proposé")
      if (requireNamespace("kernlab", quietly = TRUE)) {
        expect_contains(models_ui, 'value="svm"', "Modèle proposé")
      } else if (grepl('value="svm"', models_ui, fixed = TRUE)) {
        stop("SVM proposé alors que kernlab est absent")
      }
      if (requireNamespace("class", quietly = TRUE))
        expect_contains(models_ui, 'value="knn"', "Modèle proposé")

      opts_ui <- ui_text(expect_out(output, "options_ui"))
      if (requireNamespace("ROSE", quietly = TRUE)) {
        expect_contains(opts_ui, 'id="proxy1-auto_balance"', "Option ROSE")
      } else {
        expect_contains(opts_ui, "ROSE non installé", "Option ROSE")
      }
      expect_contains(opts_ui, 'id="proxy1-optimal_threshold"', "Option seuil")

      outcome_info <- plain_text(expect_out(output, "outcome_info"))
      expect_contains(outcome_info, "Classification binaire", "Info cible")
      expect_contains(outcome_info, "2 classes : ", "Info cible")
      expect_contains(outcome_info, "0", "Info cible")
      expect_contains(outcome_info, "1", "Info cible")
      expect_contains(outcome_info, "15 métriques", "Info cible")

      for (sel in c("sel_model_cm", "sel_model_calib", "sel_model_imp",
                    "sel_model_thresh", "sel_model_lift", "sel_model_perm",
                    "sel_model_roc_ci", "sel_model_dist")) {
        txt <- ui_text(expect_out(output, sel))
        expect_contains(txt, paste0('id="proxy1-', sub("^sel_model_", "model_", sel), '"'),
                        paste("Sélecteur", sel))
        expect_contains(txt, 'value="Logistique"', sel)
        expect_contains(txt, 'value="Random Forest"', sel)
      }
      sel_lc <- ui_text(expect_out(output, "sel_model_lc"))
      expect_contains(sel_lc, 'id="proxy1-model_lc"', "Sélecteur courbes")
      expect_contains(sel_lc, 'value="glm"', "Sélecteur courbes")
      expect_contains(sel_lc, 'value="rf"', "Sélecteur courbes")

      # ── Pipeline et invariants ──────────────────────────────────────
      res <- pipeline_res()
      if (is.null(res) || length(res$results) != 2)
        stop("Pipeline binaire incomplet")
      if (!isTRUE(res$is_binary) || res$n_classes != 2)
        stop("Type de cible inattendu")
      if (res$n_train + res$n_test != n)
        stop("Split train/test incohérent")
      if (res$k_folds != 3 || isTRUE(res$grouped_cv))
        stop("CV inattendu")
      if (!all(c("Negatif", "Positif") %in% as.character(res$train_data$.y)))
        stop("Classes absentes de l'entraînement")
      if (!all(c("Negatif", "Positif") %in% as.character(res$test_data$.y)))
        stop("Classes absentes du test")

      mt <- metrics_table(res)
      bin_cols <- c("AUC", "PR_AUC", "Accuracy", "Balanced_Acc",
                    "Sensibilite", "Specificite", "VPP", "VPN", "F1",
                    "MCC", "Kappa", "Youden", "Brier", "LogLoss")
      want_cols <- c("Modele", bin_cols)
      if (!identical(names(mt), want_cols))
        stop("Colonnes binaires inattendues : ", paste(names(mt), collapse = "/"))
      if (nrow(mt) != 2) stop("Deux modèles attendus")

      refs <- lapply(res$results, function(r)
        ref_binary(res$test_data, r$pred_class, r$pred_prob))
      map <- c(AUC = "AUC", PR_AUC = "PR_AUC", Accuracy = "Accuracy",
               Balanced_Acc = "Balanced_Acc", Sensibilite = "Sens",
               Specificite = "Spec", VPP = "VPP", VPN = "VPN", F1 = "F1",
               MCC = "MCC", Kappa = "Kappa", Youden = "Youden",
               Brier = "Brier", LogLoss = "LogLoss")
      for (i in seq_len(nrow(mt))) {
        nm <- mt$Modele[i]
        r <- res$results[[nm]]
        if (is.null(r) || is.null(refs[[nm]])) stop("Modèle absent : ", nm)
        tb_ref <- table(
          factor(r$pred_class, levels = c("Negatif", "Positif")),
          factor(res$test_data$.y, levels = c("Negatif", "Positif"))
        )
        if (!identical(dim(tb_ref), dim(r$cm$table)) ||
            any(as.vector(tb_ref) != as.vector(r$cm$table)))
          stop("Matrice de confusion incohérente : ", nm)
        for (col in bin_cols) {
          got <- mt[[col]][i]
          want <- round(refs[[nm]][[map[[col]]]], 4)
          expect_num(got, want, paste0(nm, " / ", col), tol = 1e-9)
        }
      }

      # ── Bandeau pipeline, KPI, meilleur modèle, métriques ───────────
      info <- plain_text(expect_out(output, "pipeline_info"))
      expect_contains(info, "Binaire", "Bandeau pipeline")
      expect_contains(info, paste0(res$n_train, " train | ", res$n_test,
                                   " test | ", res$k_folds, " folds"),
                      "Bandeau pipeline")
      expect_contains(info, paste0(length(res$results), " modèle(s) : ",
                                   paste(names(res$results), collapse = ", ")),
                      "Bandeau pipeline")

      best <- mt[which.max(mt$AUC), , drop = FALSE]
      bv <- round(best$AUC, 3)
      kpi <- plain_text(expect_out(output, "kpi_panel"))
      expect_contains(kpi, paste0("Verdict : ", best$Modele, " \u2014 AUC = ", bv),
                      "KPI verdict")
      expect_contains(kpi, paste0(res$n_train, " / ", res$n_test), "KPI effectifs")
      expect_contains(kpi, paste0("\u00d7", res$imbalance_ratio), "KPI déséquilibre")
      prev <- mean(as.numeric(res$test_data$.y) - 1)
      expect_contains(kpi, paste0("PR-AUC = ", round(best$PR_AUC, 3),
                                  " vs hasard = ", round(prev, 3)),
                      "KPI PR-AUC")
      if (nrow(mt) >= 2) {
        second <- mt[order(-mt$AUC)[2], , drop = FALSE]
        expect_contains(kpi, paste0("Avance sur le 2e modèle (", second$Modele,
                                    ") : +", round(best$AUC - second$AUC, 3),
                                    " de AUC."), "KPI écart")
      }

      bm <- plain_text(expect_out(output, "best_model_msg"))
      expect_contains(bm, paste0("Meilleur modèle : ", best$Modele), "Meilleur modèle")
      expect_contains(bm, paste0("AUC = ", round(best$AUC, 4)), "Meilleur modèle")
      expect_contains(bm, paste0("MCC = ", round(best$MCC, 4)), "Meilleur modèle")
      expect_contains(bm, paste0("Brier = ", round(best$Brier, 4)), "Meilleur modèle")

      dt_txt <- plain_text(json_out(output, "metrics_dt")$x$container)
      for (col in want_cols) expect_contains(dt_txt, col, "DT métriques")

      bar <- json_out(output, "metrics_bar")
      cols_bar <- c("AUC", "PR_AUC", "F1", "MCC", "Kappa",
                    "Balanced_Acc", "Sensibilite", "Specificite")
      if (length(bar$x$data) != nrow(mt)) stop("Barres métriques incomplètes")
      for (i in seq_len(nrow(mt))) {
        expect_contains(trace_names(bar)[i], mt$Modele[i], "Barres métriques")
        # plotly encode une barre négative par y = |valeur| et base = valeur ;
        # une barre positive a base = 0 et y = valeur.
        yv <- as.numeric(unlist(bar$x$data[[i]]$y))
        bv <- as.numeric(unlist(bar$x$data[[i]]$base))
        vals <- ifelse(bv < 0, bv, yv)
        expect_num(vals, unlist(mt[i, cols_bar]),
                   paste0("Barres / ", mt$Modele[i]))
      }

      # ── ROC, IC, DeLong, folds, PR, gain/lift ──────────────────────
      rocp <- json_out(output, "roc_plot")
      if (length(rocp$x$data) != length(res$results) + 1)
        stop("Traces ROC inattendues")
      for (i in seq_along(res$results)) {
        nm <- names(res$results)[i]; r <- res$results[[nm]]
        expect_contains(trace_names(rocp)[i],
                        paste0(nm, " (AUC=", round(r$auc, 3), ")"), "ROC")
        # geom_line trie les points par FPR croissant.
        ord <- order(1 - r$roc$specificities)
        expect_num(unlist(rocp$x$data[[i]]$x),
                   (1 - r$roc$specificities)[ord], paste0("ROC x / ", nm))
        expect_num(unlist(rocp$x$data[[i]]$y),
                   r$roc$sensitivities[ord], paste0("ROC y / ", nm))
      }

      session$setInputs(model_roc_ci = "Logistique")
      session$flushReact()
      roc_ci <- json_out(output, "roc_ci_plot")
      if (length(roc_ci$x$data) < 1) stop("ROC IC vide")
      for (tr in roc_ci$x$data) {
        yy <- as.numeric(unlist(tr$y))
        if (length(yy) && (any(yy < -0.2, na.rm = TRUE) ||
                           any(yy > 1.2, na.rm = TRUE)))
          stop("ROC IC hors bornes plausibles")
      }

      auc_txt <- plain_text(expect_out(output, "auc_comparison"))
      nms <- names(res$results)
      dl <- pROC::roc.test(res$results[[nms[1]]]$roc,
                           res$results[[nms[2]]]$roc, method = "delong")
      expect_contains(auc_txt, paste0(nms[1], " vs ", nms[2]), "DeLong")
      expect_contains(auc_txt, paste0("p = ", format.pval(dl$p.value, digits = 4)),
                      "DeLong")

      cvp <- json_out(output, "cv_fold_heatmap")
      want_cv <- unlist(lapply(res$results, function(r) r$fit$resample$ROC))
      cv_lab <- as.numeric(sub(".*Score: ", "",
                               unlist(cvp$x$data[[1]]$text)))
      expect_num(cv_lab, want_cv, "Heatmap CV", tol = 1e-6)
      # plotly normalise z entre le minimum et le maximum des scores.
      z_cv <- as.numeric(unlist(cvp$x$data[[1]]$z))
      z_ref <- (want_cv - min(want_cv)) / diff(range(want_cv))
      expect_num(z_cv, z_ref, "Heatmap CV normalisée")

      prp <- json_out(output, "pr_plot")
      if (length(prp$x$data) < 3) stop("Traces PR incomplètes")
      obs <- as.numeric(res$test_data$.y) - 1
      for (i in seq_along(res$results)) {
        nm <- names(res$results)[i]; rr <- res$results[[nm]]
        pts <- pr_points_ref(obs, rr$pred_prob)
        expect_contains(trace_names(prp)[i],
                        paste0(nm, " (PR-AUC=", round(pr_auc_ref(obs, rr$pred_prob), 3), ")"),
                        "PR")
        expect_num(unlist(prp$x$data[[i]]$x), pts$recall,
                   paste0("PR rappel / ", nm))
        expect_num(unlist(prp$x$data[[i]]$y), pts$precision,
                   paste0("PR précision / ", nm))
      }
      base_y <- as.numeric(unlist(prp$x$data[[3]]$y))
      if (length(base_y) && any(abs(base_y - prev) > 1e-8))
        stop("Baseline PR incohérente")
      expect_contains(plain_text(prp$x$data[[4]]$text), "Baseline", "Baseline PR")

      session$setInputs(model_lift = "Logistique")
      session$flushReact()
      gl <- json_out(output, "gain_lift_plot")
      if (length(gl$x$data) != 4) stop("Traces gain/lift inattendues")
      r1 <- res$results[[1]]
      ord_g <- order(r1$pred_prob, decreasing = TRUE)
      obs_g <- obs[ord_g]; n_pos <- sum(obs_g)
      pct <- seq_len(length(obs)) / length(obs)
      gain <- cumsum(obs_g) / n_pos
      expect_num(unlist(gl$x$data[[1]]$x), c(0, pct), "Gain x")
      expect_num(unlist(gl$x$data[[1]]$y), c(0, gain), "Gain y")
      expect_num(unlist(gl$x$data[[3]]$x), pct, "Lift x")
      expect_num(unlist(gl$x$data[[3]]$y), gain / pct, "Lift y")

      prr <- plain_text(expect_out(output, "pr_reading"))
      bst_pr <- mt[which.max(mt$PR_AUC), , drop = FALSE]
      expect_contains(prr, paste0("PR-AUC de ", bst_pr$Modele, " = ",
                                  round(bst_pr$PR_AUC, 3)), "Lecture PR")
      expect_contains(prr, paste0("prévalence (", round(prev, 3), ")"),
                      "Lecture PR")

      # ── Matrice de confusion et distribution ───────────────────────
      session$setInputs(model_cm = "Logistique")
      session$flushReact()
      r_cm <- res$results$Logistique
      cf <- json_out(output, "confusion_heatmap")
      if (length(cf$x$data) != 2) stop("Heatmap confusion incomplète")
      expect_contains(as.character(cf$x$layout$title$text),
                      "Matrice de confusion \u2014 Logistique", "Titre confusion")
      cf_txt <- plain_text(unlist(cf$x$data[[1]]$text))
      for (ct in as.vector(r_cm$cm$table))
        expect_contains(cf_txt, paste0("N: ", ct), "Heatmap confusion")

      cm_txt <- plain_text(expect_out(output, "confusion_metrics"))
      ref_cm <- refs[["Logistique"]]
      for (lab in c("Accuracy", "Sensibilité", "Spécificité", "VPP", "VPN",
                    "F1", "Kappa", "AUC")) {
        val <- switch(lab,
          Accuracy = ref_cm$Accuracy, Sensibilité = ref_cm$Sens,
          Spécificité = ref_cm$Spec, VPP = ref_cm$VPP, VPN = ref_cm$VPN,
          F1 = ref_cm$F1, Kappa = ref_cm$Kappa, AUC = ref_cm$AUC)
        expect_contains(cm_txt, paste0(lab, " ", round(val, 4)), "Métriques confusion")
      }

      tb <- r_cm$cm$table
      TP <- unname(tb["Positif", "Positif"]); TN <- unname(tb["Negatif", "Negatif"])
      FP <- unname(tb["Positif", "Negatif"]); FN <- unname(tb["Negatif", "Positif"])
      cr <- plain_text(expect_out(output, "confusion_reading"))
      expect_contains(cr, paste0(FN, " positifs manqués sur ", TP + FN, " (",
                                 round(100 * FN / (TP + FN), 1), " %)"),
                      "Lecture confusion")
      expect_contains(cr, paste0(FP, " fausses alertes sur ", FP + TN,
                                 " négatifs (",
                                 round(100 * FP / (FP + TN), 1), " %)"),
                      "Lecture confusion")

      session$setInputs(model_dist = "Logistique")
      session$flushReact()
      dist <- json_out(output, "pred_distribution")
      if (length(dist$x$data) != 2) stop("Distribution incomplète")
      if (!identical(sort(trace_names(dist)), c("Negatif", "Positif")))
        stop("Légende de distribution inattendue")

      # ── Calibration ────────────────────────────────────────────────
      session$setInputs(model_calib = "Logistique")
      session$flushReact()
      cal <- json_out(output, "calib_plot")
      if (length(cal$x$data) != 3) stop("Calibration incomplète")
      r_cal <- res$results$Logistique
      df_cal <- data.frame(pred = r_cal$pred_prob, obs = obs) |>
        dplyr::mutate(decile = dplyr::ntile(pred, 10)) |>
        dplyr::group_by(decile) |>
        dplyr::summarise(moy_predit = mean(pred), moy_observe = mean(obs),
                         .groups = "drop")
      expect_num(unlist(cal$x$data[[3]]$x), df_cal$moy_predit, "Calibration x")
      expect_num(unlist(cal$x$data[[3]]$y), df_cal$moy_observe, "Calibration y")
      cal_txt <- plain_text(expect_out(output, "calib_interpretation"))
      hl_ref <- hosmer_lemeshow(obs, r_cal$pred_prob)
      expect_contains(cal_txt, paste0("Hosmer-Lemeshow p = ", round(hl_ref$p.value, 4)),
                      "Calibration")
      expect_contains(cal_txt, paste0("Brier = ", round(ref_cm$Brier, 3)),
                      "Calibration")
      cal_sub <- plain_text(c(as.character(cal$x$layout$title$text),
                              vapply(cal$x$layout$annotations,
                                     function(a) as.character(a$text), "")))
      expect_contains(cal_sub, paste0("Hosmer-Lemeshow p = ",
                                      round(hl_ref$p.value, 4)),
                      "Sous-titre calibration")

      # ── Importance varImp et PDP ───────────────────────────────────
      session$setInputs(model_imp = "Logistique")
      session$flushReact()
      imp_txt <- plain_text(json_out(output, "import_table")$x$container)
      for (col in c("Rang", "Variable", "Importance"))
        expect_contains(imp_txt, col, "DT importance")

      imp <- caret::varImp(r_cm$fit)$importance
      imp_vals <- if ("Overall" %in% names(imp)) imp$Overall else
        rowMeans(imp[, -1, drop = FALSE], na.rm = TRUE)
      imp_vars <- rownames(imp)
      ipp <- json_out(output, "import_plot")
      if (length(ipp$x$data) != length(imp_vars))
        stop("Barres d'importance incomplètes")
      imp_ticks <- as.character(unlist(ipp$x$layout$yaxis$ticktext))
      if (length(imp_ticks) != length(imp_vars))
        stop("Axe d'importance incomplet")
      # Barres horizontales : plotly encode la valeur dans `width`.
      got_vals <- vapply(ipp$x$data,
                         function(t) as.numeric(unlist(t$width))[1], 0)
      for (v in imp_vars) {
        pos <- match(v, imp_ticks)
        if (is.na(pos)) stop("Variable absente de l'axe d'importance : ", v)
        expect_num(got_vals[pos], imp_vals[match(v, imp_vars)],
                   paste0("Importance / ", v))
      }

      session$setInputs(pdp_var = "age", pdp_model = "Logistique")
      session$flushReact()
      pdp <- json_out(output, "pdp_plot")
      if (length(pdp$x$data) != 2) stop("PDP incomplet")
      x_age <- as.numeric(unlist(pdp$x$data[[1]]$x))
      if (length(x_age) != 20) stop("Grille PDP inattendue")
      if (any(!is.finite(x_age))) stop("Grille PDP non finie")
      nd <- res$train_data[rep(1, length(x_age)), , drop = FALSE]
      nd$age <- x_age
      want_pdp <- round(as.numeric(predict(r_cm$fit, nd, type = "prob")[, "Positif"]), 4)
      expect_num(unlist(pdp$x$data[[1]]$y), want_pdp, "PDP âge")

      pd_f <- calc_pdp(r_cm$fit, res$train_data, "sexe")
      if (is.null(pd_f) || nrow(pd_f) != 2) stop("PDP facteur indisponible")
      if (!identical(as.character(pd_f$Val), levels(droplevels(factor(res$train_data$sexe)))))
        stop("Niveaux PDP facteur inattendus")
      nd_f <- res$train_data[rep(1, 2), , drop = FALSE]
      nd_f$sexe <- factor(as.character(pd_f$Val),
                          levels = levels(res$train_data$sexe))
      want_f <- as.numeric(predict(r_cm$fit, nd_f, type = "prob")[, "Positif"])
      expect_num(pd_f$Prev, round(want_f, 4), "PDP facteur")

      # ── Seuil optimal ──────────────────────────────────────────────
      session$setInputs(model_thresh = "Logistique")
      session$flushReact()
      tp <- json_out(output, "threshold_plot")
      if (length(tp$x$data) != 5) stop("Traces seuil inattendues")
      cb <- pROC::coords(r_cm$roc, x = "all",
                         ret = c("threshold", "sensitivity", "specificity",
                                 "ppv", "npv"),
                         transpose = FALSE)
      cb <- cb[is.finite(cb$threshold), , drop = FALSE]
      bi <- which.max(cb$sensitivity + cb$specificity - 1)
      opt <- cb[bi, , drop = FALSE]
      youden <- opt$sensitivity + opt$specificity - 1
      ord_th <- order(cb$threshold, cb$sensitivity)
      gx <- as.numeric(unlist(tp$x$data[[1]]$x))
      gs <- as.numeric(unlist(tp$x$data[[1]]$y))
      gp <- as.numeric(unlist(tp$x$data[[2]]$y))
      gy <- as.numeric(unlist(tp$x$data[[3]]$y))
      og <- order(gx, gs)
      expect_num(gx[og], cb$threshold[ord_th], "Seuil x")
      expect_num(gs[og], cb$sensitivity[ord_th], "Seuil sens")
      expect_num(gp[og], cb$specificity[ord_th], "Seuil spec")
      expect_num(gy[og],
                 (cb$sensitivity + cb$specificity - 1)[ord_th], "Seuil Youden")
      expect_num(unlist(tp$x$data[[4]]$x), rep(opt$threshold, 2), "Seuil vertical")
      expect_contains(plain_text(tp$x$data[[5]]$text),
                      paste0("Optimal = ", round(opt$threshold, 3)), "Seuil annoté")

      th_txt <- plain_text(expect_out(output, "threshold_result"))
      expect_contains(th_txt, paste0("Seuil ", round(opt$threshold, 3)), "Seuil")
      expect_contains(th_txt, paste0("Sens. ", round(opt$sensitivity, 3)), "Seuil")
      expect_contains(th_txt, paste0("Spec. ", round(opt$specificity, 3)), "Seuil")
      expect_contains(th_txt, paste0("VPP ", round(opt$ppv, 3)), "Seuil")
      expect_contains(th_txt, paste0("VPN ", round(opt$npv, 3)), "Seuil")
      expect_contains(th_txt, paste0("Youden ", round(youden, 3)), "Seuil")

      # ── Permutation ────────────────────────────────────────────────
      session$setInputs(model_perm = "Logistique", n_perm = 10, run_perm = 1)
      session$flushReact()
      pi <- perm_imp_res()
      if (is.null(pi) || !identical(names(pi),
          c("Variable", "Importance", "SD", "Metrique")))
        stop("Table de permutation inattendue")
      if (nrow(pi) != length(res$predictors)) stop("Nombre de variables permutées")
      if (!all(pi$Metrique == "AUC")) stop("Métrique de permutation inattendue")
      pi_ref <- perm_ref(res, "Logistique", 10)
      if (!identical(as.character(pi$Variable), as.character(pi_ref$Variable)))
        stop("Ordre de permutation incohérent")
      expect_num(pi$Importance, pi_ref$Importance, "Permutation importance", 1e-10)
      expect_num(pi$SD, pi_ref$SD, "Permutation SD", 1e-10)

      perm_txt <- plain_text(json_out(output, "perm_table")$x$container)
      for (col in c("Variable", "Importance", "SD", "Metrique"))
        expect_contains(perm_txt, col, "DT permutation")

      permp <- json_out(output, "perm_plot")
      if (length(permp$x$data) != nrow(pi) + 1)
        stop("Traces de permutation inattendues")
      perm_ticks <- as.character(unlist(permp$x$layout$yaxis$ticktext))
      if (length(perm_ticks) != nrow(pi))
        stop("Axe de permutation incomplet")
      # Le nuage superposé porte les valeurs exactes ; les barres horizontales
      # n'exposent que |valeur| dans `width`.
      sc <- permp$x$data[[nrow(pi) + 1]]
      sx <- as.numeric(unlist(sc$x)); sy <- as.numeric(unlist(sc$y))
      for (i in seq_len(nrow(pi))) {
        pos <- match(pi$Variable[i], perm_ticks)
        if (is.na(pos)) stop("Variable absente de l'axe de permutation")
        j <- which(abs(sy - pos) < 1e-8)
        if (length(j) != 1) stop("Point de permutation introuvable")
        expect_num(sx[j], pi$Importance[i],
                   paste0("Permutation / ", pi$Variable[i]))
      }
      perm_read <- plain_text(expect_out(output, "perm_reading"))
      top1 <- pi[which.max(pi$Importance), , drop = FALSE]
      expect_contains(perm_read, paste0(top1$Variable, " (",
                                        round(top1$Importance, 3), ")"),
                      "Lecture permutation")

      # ── Courbes d'apprentissage ────────────────────────────────────
      session$setInputs(model_lc = "glm", lc_folds = 2, run_lc = 1)
      session$flushReact()
      lc <- lc_res()
      if (is.null(lc) || !identical(names(lc), c("Size", "Pct", "Train", "CV")))
        stop("Courbes d'apprentissage inattendues")
      pct_ref <- c(0.2, 0.4, 0.6, 0.8, 1.0)
      sizes_ref <- vapply(pct_ref, function(s) max(40, round(s * res$n_train)), 0)
      expect_num(lc$Size, sizes_ref, "Tailles courbes")
      expect_num(lc$Pct, pct_ref, "Proportions courbes")
      if (any(lc$Train < 0 | lc$Train > 1, na.rm = TRUE) ||
          any(lc$CV < 0 | lc$CV > 1, na.rm = TRUE))
        stop("Scores de courbes hors [0, 1]")
      if (lc$Size[nrow(lc)] != res$n_train)
        stop("Dernier point de courbe != n_train")

      lcp <- json_out(output, "lc_plot")
      if (length(lcp$x$data) < 2) stop("Traces de courbes incomplètes")
      lc_names <- trace_names(lcp)
      tr_tr <- which(grepl("Entra", lc_names))[1]
      tr_cv <- which(grepl("Validation", lc_names))[1]
      expect_num(unlist(lcp$x$data[[tr_tr]]$y), lc$Train, "Courbe train")
      expect_num(unlist(lcp$x$data[[tr_cv]]$y), lc$CV, "Courbe CV")

      lc_read <- plain_text(expect_out(output, "lc_reading"))
      gap <- lc$Train[nrow(lc)] - lc$CV[nrow(lc)]
      lab <- if (gap > 0.10) "Le modèle sur-apprend" else
        if (gap > 0.05) "Léger sur-apprentissage" else "Bonne généralisation"
      expect_contains(lc_read, paste0("CV = ", round(gap, 3), " au point 100 %"),
                      "Lecture courbes")
      expect_contains(lc_read, lab, "Lecture courbes")

      # ── Stabilité multi-seeds ──────────────────────────────────────
      session$setInputs(n_seeds = 3, run_seeds = 1)
      session$flushReact()
      sr <- seeds_res()
      if (is.null(sr) || !identical(names(sr),
          c("per_seed", "summary", "metric")))
        stop("Stabilité inattendue")
      if (!identical(sr$metric, "AUC")) stop("Métrique de stabilité")
      expect_num(sort(unique(sr$per_seed$Seed)), c(2847, 2864, 2881),
                 "Seeds de stabilité")
      if (nrow(sr$per_seed) != nrow(mt) * 3)
        stop("Nombre de scores de stabilité")
      sm_ref <- sr$per_seed |>
        dplyr::group_by(Modele) |>
        dplyr::summarise(
          N_seeds = dplyr::n(),
          Score_moyen = mean(Score, na.rm = TRUE),
          Score_sd = sd(Score, na.rm = TRUE),
          Score_min = min(Score), Score_max = max(Score),
          CV = Score_sd / pmax(Score_moyen, 1e-9), .groups = "drop"
        ) |>
        dplyr::arrange(dplyr::desc(Score_moyen))
      if (!identical(as.character(sr$summary$Modele),
                     as.character(sm_ref$Modele)))
        stop("Ordre de stabilité incohérent")
      for (col in c("N_seeds", "Score_moyen", "Score_sd", "Score_min",
                    "Score_max", "CV"))
        expect_num(sr$summary[[col]], sm_ref[[col]], paste0("Stabilité / ", col))

      stab <- plain_text(expect_out(output, "stability_msg"))
      top_s <- sr$summary[1, , drop = FALSE]
      expect_contains(stab, top_s$Modele, "Message stabilité")
      expect_contains(stab, paste0("AUC moyen = ", round(top_s$Score_moyen, 3),
                                   " \u00b1 ", round(top_s$Score_sd, 3)),
                      "Message stabilité")
      expect_contains(stab, paste0("min ", round(top_s$Score_min, 3),
                                   " / max ", round(top_s$Score_max, 3)),
                      "Message stabilité")
      stab_lab <- if (top_s$Score_sd < 0.02) "Variabilité faible" else
        "Variabilité notable"
      expect_contains(stab, stab_lab, "Message stabilité")

      splot <- json_out(output, "stability_plot")
      if (length(splot$x$data) < 2) stop("Traces de stabilité incomplètes")
      stab_dt <- plain_text(json_out(output, "stability_dt")$x$container)
      for (col in c("Modele", "N_seeds", "Score_moyen", "Score_sd",
                    "Score_min", "Score_max", "CV"))
        expect_contains(stab_dt, col, "DT stabilité")

      # ── Scoring batch ──────────────────────────────────────────────
      newd_ref <- data.frame(
        age = c(24, 31), sexe = c("M", "F"),
        poids = c(11.2, 13.4), taille = c(81, 92)
      )
      tmp <- tempfile(fileext = ".csv")
      write.csv(newd_ref, tmp, row.names = FALSE)
      session$setInputs(
        score_file = list(datapath = tmp, name = "nouvelles_observations.csv"),
        score_model = "Logistique", run_score = 1
      )
      session$flushReact()
      sc <- scored_res()
      if (is.null(sc) || sc$n != 2 ||
          !identical(sc$file, "nouvelles_observations.csv") ||
          !identical(sc$model, "Logistique"))
        stop("Scoring batch inattendu")
      newd <- read.csv(tmp, stringsAsFactors = TRUE, check.names = FALSE)
      want_pred <- as.character(predict(r_cm$fit, newd))
      want_prob <- round(as.numeric(predict(r_cm$fit, newd, type = "prob")[, "Positif"]), 4)
      if (!identical(as.character(sc$data$Prediction), want_pred))
        stop("Prédictions batch incohérentes")
      expect_num(sc$data$Probabilite, want_prob, "Probabilités batch")

      score_info <- plain_text(expect_out(output, "score_info"))
      expect_contains(score_info, "2 observations scorées", "Info scoring")
      expect_contains(score_info, "nouvelles_observations.csv", "Info scoring")
      expect_contains(score_info, "Modèle : Logistique", "Info scoring")

      score_dt <- plain_text(json_out(output, "score_preview")$x$container)
      for (col in c("age", "sexe", "poids", "taille", "Prediction",
                    "Probabilite"))
        expect_contains(score_dt, col, "Aperçu scoring")

      scored_csv <- read.csv(output$dl_scored, check.names = FALSE)
      if (nrow(scored_csv) != 2 ||
          !all(c("Prediction", "Probabilite") %in% names(scored_csv)))
        stop("Export scoring incohérent")
      expect_num(scored_csv$Probabilite, want_prob, "Export scoring")

      # Un fichier incomplet ne doit pas écraser le scoring précédent.
      bad <- tempfile(fileext = ".csv")
      write.csv(data.frame(age = 20), bad, row.names = FALSE)
      session$setInputs(
        score_file = list(datapath = bad, name = "incomplet.csv"),
        run_score = 2
      )
      session$flushReact()
      sc2 <- scored_res()
      if (is.null(sc2) || sc2$n != 2 ||
          !identical(sc2$file, "nouvelles_observations.csv"))
        stop("Le scoring a été écrasé par un fichier invalide")
      unlink(tmp); unlink(bad)

      score_ui <- ui_text(expect_out(output, "score_model_ui"))
      expect_contains(score_ui, 'id="proxy1-score_model"', "Sélecteur scoring")
      expect_contains(score_ui, 'value="Random Forest"', "Sélecteur scoring")
      pdp_ui <- ui_text(expect_out(output, "pdp_var_ui"))
      expect_contains(pdp_ui, 'id="proxy1-pdp_var"', "Sélecteur PDP")
      for (v in c("age", "poids", "taille"))
        expect_contains(pdp_ui, paste0('value="', v, '"'), "Sélecteur PDP")
      pdp_model_ui <- ui_text(expect_out(output, "pdp_model_ui"))
      expect_contains(pdp_model_ui, 'id="proxy1-pdp_model"', "Sélecteur PDP modèle")
      expect_contains(pdp_model_ui, 'value="Random Forest"', "Sélecteur PDP modèle")

      # ── Exports réels ──────────────────────────────────────────────
      met_csv <- output$dl_metrics
      if (is.null(met_csv) || !file.exists(met_csv))
        stop("Export métriques absent")
      met_read <- read.csv(met_csv, check.names = FALSE)
      if (!identical(names(met_read), names(mt)))
        stop("Colonnes de l'export métriques inattendues")
      for (col in bin_cols)
        expect_num(met_read[[col]], mt[[col]], paste0("CSV métriques / ", col))

      pred_csv <- output$dl_predictions
      if (is.null(pred_csv) || !file.exists(pred_csv))
        stop("Export prédictions absent")
      pred_read <- read.csv(pred_csv, check.names = FALSE)
      if (nrow(pred_read) != res$n_test)
        stop("Nombre de prédictions exportées incohérent")
      if (!all(c(".y", "Prediction", "Probabilite_Positif") %in% names(pred_read)))
        stop("Colonnes de prédictions exportées inattendues")
      if (!identical(as.character(pred_read$Prediction),
                     as.character(r_cm$pred_class)))
        stop("Prédictions exportées incohérentes")
      expect_num(pred_read$Probabilite_Positif, round(r_cm$pred_prob, 4),
                 "Probabilités exportées")

      xlsx <- output$dl_excel
      if (is.null(xlsx) || !file.exists(xlsx)) stop("Export Excel absent")
      sheets <- readxl::excel_sheets(xlsx)
      want_sheets <- c("Metriques", "Confusion_Logistique", "Importance_Logistique",
                       "Confusion_Random Forest", "Importance_Random Forest",
                       "Permutation", "Info")
      if (!identical(sheets, want_sheets))
        stop("Feuilles Excel inattendues : ", paste(sheets, collapse = "/"))
      met_x <- readxl::read_excel(xlsx, sheet = "Metriques")
      for (col in bin_cols)
        expect_num(unlist(met_x[[col]]), mt[[col]], paste0("Excel / ", col))
      conf_x <- as.data.frame(readxl::read_excel(xlsx, sheet = "Confusion_Logistique"))
      if (sum(conf_x$Freq) != res$n_test) stop("Excel confusion incohérent")
      perm_x <- readxl::read_excel(xlsx, sheet = "Permutation")
      if (nrow(perm_x) != nrow(pi)) stop("Excel permutation incohérent")
      info_x <- as.data.frame(readxl::read_excel(xlsx, sheet = "Info"))
      val_col <- info_x$Valeur[info_x$Param == "N_train"]
      if (length(val_col) != 1 || as.character(val_col) != as.character(res$n_train))
        stop("Feuille Info incohérente")

      png <- output$dl_roc_png
      if (is.null(png) || !file.exists(png)) stop("Export PNG ROC absent")
      if (file.info(png)$size < 20000) stop("PNG ROC trop petit")
      hdr <- as.integer(readBin(png, "raw", 4))
      if (!identical(hdr, c(137L, 80L, 78L, 71L))) stop("En-tête PNG invalide")

      png300 <- output$dl_roc_300
      if (is.null(png300) || !file.exists(png300)) stop("Export PNG 300 dpi absent")
      if (file.info(png300)$size < 50000) stop("PNG 300 dpi trop petit")

      pdf <- output$dl_rapport_pdf
      if (is.null(pdf) || !file.exists(pdf)) stop("Export PDF absent")
      if (file.info(pdf)$size < 5000) stop("PDF trop petit")
      if (!identical(as.integer(readBin(pdf, "raw", 4)),
                     c(37L, 80L, 68L, 70L)))
        stop("En-tête PDF invalide")

      rds <- output$dl_model_rds
      if (is.null(rds) || !file.exists(rds)) stop("Export RDS absent")
      obj <- readRDS(rds)
      if (!identical(obj$best_model, best$Modele)) stop("RDS : mauvais modèle")
      if (!identical(obj$outcome, res$outcome_col)) stop("RDS : cible inattendue")
      if (!identical(obj$predictors, res$predictors)) stop("RDS : prédicteurs")

      # Garde-fou : colonnes manquantes au scoring.
      e3 <- tryCatch(score_new_data(r_cm$fit, data.frame(sexe = "M"),
                                    res$predictors),
                     error = function(e) conditionMessage(e))
      if (!grepl("Colonnes manquantes", e3)) stop("Garde-fou scoring absent")

      # Sorties conditionnelles binaires : vides.
      expect_neutral(output, "roc_info")
      expect_neutral(output, "threshold_info")
    }
  )

  # ══════════════════════════════════════════════════════════════════════
  # Scénario B : CV groupé par grappes
  # ══════════════════════════════════════════════════════════════════════
  set.seed(91)
  n_g <- 140
  grappe <- rep(sprintf("G%02d", 1:20), each = 7)
  effet <- ifelse(as.integer(sub("G", "", grappe)) <= 12, 1.6, -1.6)
  d_group <- data.frame(
    retard = rbinom(n_g, 1, plogis(-0.2 + effet)),
    age = round(runif(n_g, 6, 59), 1),
    sexe = sample(c("M", "F"), n_g, replace = TRUE),
    poids = round(rnorm(n_g, 12, 3), 2),
    grappe = grappe,
    stringsAsFactors = FALSE
  )

  shiny::testServer(
    predictifServer,
    args = list(
      df_f = shiny::reactive(d_group),
      map_cols = shiny::reactive(list()),
      lang = shiny::reactive("fr")
    ),
    {
      session$setInputs(
        outcome = "retard",
        predictors = c("age", "sexe", "poids"),
        models = "glm",
        k_folds = 3,
        train_pct = 70,
        group = "grappe",
        run_pred = 1
      )
      session$flushReact()
      res <- pipeline_res()
      if (is.null(res) || !isTRUE(res$grouped_cv))
        stop("CV groupé non activé")
      if (!identical(res$group, "grappe")) stop("Grappe non transmise")
      if (res$n_groups + res$n_test_groups != 20)
        stop("Nombre de grappes incohérent")
      if (length(intersect(res$train_groups, res$test_groups)) != 0)
        stop("Grappes présentes dans train et test")
      if (!all(res$group_train %in% res$train_groups) ||
          !all(res$group_test %in% res$test_groups))
        stop("Affectation des grappes incohérente")
      if (!identical(res$balancing_skipped, res$imbalance_ratio > 2))
        stop("Indicateur ROSE incohérent")
      if (length(res$cv_folds) != 3) stop("Folds groupés incomplets")

      n_tr <- nrow(res$train_data)
      for (idx in res$cv_folds) {
        if (any(idx < 1 | idx > n_tr)) stop("Index de fold hors limites")
        val <- setdiff(seq_len(n_tr), idx)
        if (length(intersect(unique(res$group_train[idx]),
                             unique(res$group_train[val]))) != 0)
          stop("Grappe à cheval sur train et validation")
        for (gg in unique(res$group_train)) {
          pos <- which(res$group_train == gg)
          l <- length(intersect(pos, idx))
          if (!(l == 0 || l == length(pos)))
            stop("Grappe partiellement incluse dans un fold")
        }
        if (!all(c("Negatif", "Positif") %in% as.character(res$train_data$.y[idx])))
          stop("Classe absente d'un fold d'entraînement")
        if (!all(c("Negatif", "Positif") %in% as.character(res$train_data$.y[val])))
          stop("Classe absente d'un fold de validation")
      }

      info <- plain_text(expect_out(output, "pipeline_info"))
      expect_contains(info, paste0("CV groupé : ", res$n_groups, " grappes"),
                      "Bandeau groupé")
      if (isTRUE(res$balancing_skipped))
        expect_contains(info, "ROSE non appliqué (CV groupé)", "Bandeau groupé")

      kpi <- plain_text(expect_out(output, "kpi_panel"))
      expect_contains(kpi, paste0("\u00d7", res$imbalance_ratio), "KPI groupé")

      mt <- metrics_table(res)
      ref <- ref_binary(res$test_data, res$results$Logistique$pred_class,
                        res$results$Logistique$pred_prob)
      expect_num(mt$AUC[1], round(ref$AUC, 4), "AUC groupé")
      expect_num(mt$PR_AUC[1], round(ref$PR_AUC, 4), "PR-AUC groupé")
      expect_num(mt$Brier[1], round(ref$Brier, 4), "Brier groupé")
    }
  )

  # ══════════════════════════════════════════════════════════════════════
  # Scénario C : multiclasse, 9 métriques macro
  # ══════════════════════════════════════════════════════════════════════
  set.seed(83)
  n_m <- 150
  d_multi <- data.frame(
    statut = sample(c("Normal", "Modere", "Severe"), n_m, replace = TRUE,
                    prob = c(0.5, 0.3, 0.2)),
    age = round(runif(n_m, 6, 59), 1),
    sexe = sample(c("M", "F"), n_m, replace = TRUE),
    poids = round(rnorm(n_m, 12, 3), 2),
    stringsAsFactors = FALSE
  )

  shiny::testServer(
    predictifServer,
    args = list(
      df_f = shiny::reactive(d_multi),
      map_cols = shiny::reactive(list()),
      lang = shiny::reactive("fr")
    ),
    {
      session$setInputs(
        outcome = "statut",
        predictors = c("age", "sexe", "poids"),
        models = "glm",
        k_folds = 3,
        train_pct = 70,
        run_pred = 1
      )
      session$flushReact()
      res <- pipeline_res()
      if (is.null(res) || isTRUE(res$is_binary) || res$n_classes != 3)
        stop("Pipeline multiclasse inattendu")
      mt <- metrics_table(res)
      multi_cols <- c("Modele", "AUC_macro", "Accuracy", "Balanced_Acc",
                      "Sensibilite_macro", "Specificite_macro", "VPP_macro",
                      "F1_macro", "Kappa")
      if (!identical(names(mt), multi_cols))
        stop("Colonnes multiclasse inattendues : ", paste(names(mt), collapse = "/"))
      if (nrow(mt) != 1 || mt$Modele[1] != "Multinomiale")
        stop("Modèle multiclasse inattendu")

      r <- res$results$Multinomiale
      bc <- colMeans(r$cm$byClass, na.rm = TRUE)
      expect_num(mt$AUC_macro[1], round(as.numeric(r$roc$auc), 4), "AUC macro")
      expect_num(mt$Accuracy[1], round(unname(r$cm$overall["Accuracy"]), 4),
                 "Accuracy multiclasse")
      expect_num(mt$Balanced_Acc[1], round(unname(bc["Balanced Accuracy"]), 4),
                 "Balanced accuracy multiclasse")
      expect_num(mt$Sensibilite_macro[1], round(unname(bc["Sensitivity"]), 4),
                 "Sensibilité macro")
      expect_num(mt$Specificite_macro[1], round(unname(bc["Specificity"]), 4),
                 "Spécificité macro")
      expect_num(mt$VPP_macro[1], round(unname(bc["Pos Pred Value"]), 4),
                 "VPP macro")
      expect_num(mt$F1_macro[1], round(unname(bc["F1"]), 4), "F1 macro")
      expect_num(mt$Kappa[1], round(unname(r$cm$overall["Kappa"]), 4),
                 "Kappa multiclasse")

      info <- plain_text(expect_out(output, "outcome_info"))
      expect_contains(info, "Classification multiclasse (3 classes)", "Info multiclasse")
      expect_contains(info, "9 métriques", "Info multiclasse")

      roc_info <- plain_text(expect_out(output, "roc_info"))
      expect_contains(roc_info, "multiclasse", "Info ROC")
      expect_contains(roc_info, "AUC macro", "Info ROC")

      pr_read <- plain_text(expect_out(output, "pr_reading"))
      expect_contains(pr_read, "classification binaire uniquement", "Lecture PR")
      th_info <- plain_text(expect_out(output, "threshold_info"))
      expect_contains(th_info, "n'est disponible qu'en classification binaire",
                      "Info seuil")
      opts <- plain_text(expect_out(output, "options_ui"))
      expect_contains(opts, "ROSE et seuil optimal disponibles uniquement en binaire",
                      "Options multiclasse")

      expect_neutral(output, "roc_plot")
      expect_neutral(output, "pr_plot")
      expect_neutral(output, "calib_plot")
      expect_neutral(output, "threshold_plot")

      expect_empty_plotly(output, "pdp_plot")
      expect_neutral(output, "pred_distribution")

      bar <- json_out(output, "metrics_bar")
      if (length(bar$x$data) != 1) stop("Barres multiclasse incomplètes")
      cols_bar <- c("Accuracy", "Balanced_Acc", "F1_macro",
                    "Sensibilite_macro", "Kappa")
      yv <- as.numeric(unlist(bar$x$data[[1]]$y))
      bv <- as.numeric(unlist(bar$x$data[[1]]$base))
      vals <- ifelse(bv < 0, bv, yv)
      expect_num(vals, unlist(mt[1, cols_bar]), "Barres multiclasse")

      kpi <- plain_text(expect_out(output, "kpi_panel"))
      expect_contains(kpi, "Niveau du hasard = 0.333 (1 / 3 classes)", "KPI multiclasse")
      bm <- plain_text(expect_out(output, "best_model_msg"))
      expect_contains(bm, paste0("Accuracy = ", round(mt$Accuracy[1], 4)),
                      "Meilleur modèle multiclasse")

      dt_txt <- plain_text(json_out(output, "metrics_dt")$x$container)
      for (col in multi_cols) expect_contains(dt_txt, col, "DT multiclasse")
    }
  )

  # ══════════════════════════════════════════════════════════════════════
  # Scénario D : garde-fous des moteurs purs
  # ══════════════════════════════════════════════════════════════════════
  e1 <- tryCatch(
    run_predictive_pipeline(transform(d, retard = 1), "retard",
                            c("age", "sexe"), models = "glm", k_folds = 2,
                            allow_parallel = FALSE),
    error = function(e) conditionMessage(e)
  )
  if (!grepl("au moins 2 niveaux", e1))
    stop("Cible à un niveau non refusée : ", e1)

  if (!is.null(grouped_cv_folds(rep("A", 5), k = 3,
                                y = factor(rep(c("x", "y"), length.out = 5)))))
    stop("CV groupé avec une seule grappe accepté")
  if (!is.null(grouped_cv_folds(rep(c("A", "B", "C"), each = 4), k = 3,
                                y = factor(rep(c("x", "y", "z"), each = 4)))))
    stop("CV groupé sans classe complète accepté")

  g_valid <- rep(sprintf("G%02d", 1:8), each = 5)
  y_valid <- factor(rep(c("x", "y"), length.out = 40))
  folds <- grouped_cv_folds(g_valid, k = 4, seed = 123, y = y_valid)
  if (is.null(folds) || length(folds) != 4)
    stop("CV groupé valide non produit")
  for (idx in folds) {
    if (!all(c("x", "y") %in% y_valid[idx]) ||
        !all(c("x", "y") %in% y_valid[setdiff(seq_along(g_valid), idx)]))
      stop("Classes absentes d'un fold groupé")
    for (gg in unique(g_valid)) {
      pos <- which(g_valid == gg)
      l <- length(intersect(pos, idx))
      if (!(l == 0 || l == length(pos)))
        stop("Grappe partagée entre train et validation")
    }
  }

  d_bad <- data.frame(
    y = factor(c("A", "A", "B", "B")),
    g = c("G1", "G1", "G2", "G2"),
    x = 1:4
  )
  e2 <- tryCatch(
    run_predictive_pipeline(d_bad, "y", "x", models = "glm", k_folds = 2,
                            train_pct = 0.5, group = "g",
                            allow_parallel = FALSE),
    error = function(e) conditionMessage(e)
  )
  if (!grepl("Split groupé impossible", e2))
    stop("Split groupé impossible non refusé : ", e2)

  TRUE
}, error = function(e) {
  cat("CHECK_MOD_PREDICTIF_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (!isTRUE(ok)) quit(status = 1)

cat("CHECK_MOD_PREDICTIF_OK | 73 IDs UI, 61 sorties, 4 scénarios\n")
