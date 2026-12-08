library(dplyr)
library(tidyr)
library(caret)
source("../../utils.R", chdir = TRUE)
source("../../module_predictif.R", chdir = TRUE)

test_that("grouped_cv_folds garde les grappes entières et toutes les classes", {
  g <- rep(sprintf("G%02d", 1:8), each = 5)
  y <- factor(rep(c("x", "y"), length.out = 40))
  folds <- grouped_cv_folds(g, k = 4, seed = 123, y = y)

  expect_length(folds, 4)
  for (idx in folds) {
    val <- setdiff(seq_along(g), idx)
    expect_true(all(c("x", "y") %in% y[idx]))
    expect_true(all(c("x", "y") %in% y[val]))
    for (gg in unique(g)) {
      pos <- which(g == gg)
      included <- length(intersect(pos, idx))
      expect_true(included == 0 || included == length(pos))
    }
  }
  expect_identical(grouped_cv_folds(g, k = 4, seed = 123, y = y), folds)
})

test_that("grouped_cv_folds refuse une seule grappe ou des grappes pures", {
  expect_null(grouped_cv_folds(rep("A", 5), k = 3,
                               y = factor(rep(c("x", "y"), length.out = 5))))

  g_pur <- rep(c("A", "B", "C"), each = 4)
  y_pur <- factor(rep(c("x", "y", "z"), each = 4))
  expect_null(grouped_cv_folds(g_pur, k = 3, y = y_pur))
})

test_that("metrics_table binaire restitue les 14 métriques recalculées", {
  set.seed(1207)
  n <- 120
  d <- data.frame(
    outcome = factor(rbinom(n, 1, 0.4), labels = c("Non", "Oui")),
    x1 = rnorm(n),
    x2 = sample(c("A", "B"), n, replace = TRUE)
  )
  res <- run_predictive_pipeline(d, "outcome", c("x1", "x2"),
                                 models = "glm", k_folds = 2,
                                 allow_parallel = FALSE)
  mt <- metrics_table(res)
  expect_equal(nrow(mt), 1)
  expect_identical(names(mt), c(
    "Modele", "AUC", "PR_AUC", "Accuracy", "Balanced_Acc", "Sensibilite",
    "Specificite", "VPP", "VPN", "F1", "MCC", "Kappa", "Youden",
    "Brier", "LogLoss"
  ))

  r <- res$results$Logistique
  obs <- as.numeric(res$test_data$.y) - 1
  ro <- pROC::roc(res$test_data$.y, r$pred_prob,
                  levels = c("Negatif", "Positif"), quiet = TRUE)
  cm <- caret::confusionMatrix(r$pred_class, res$test_data$.y,
                               positive = "Positif")
  tb <- cm$table
  TP <- unname(tb["Positif", "Positif"]); TN <- unname(tb["Negatif", "Negatif"])
  FP <- unname(tb["Positif", "Negatif"]); FN <- unname(tb["Negatif", "Positif"])
  sens <- unname(cm$byClass["Sensitivity"])
  spec <- unname(cm$byClass["Specificity"])
  mcc_den <- sqrt((TP + FP) * (TP + FN) * (TN + FP) * (TN + FN))
  mcc <- if (mcc_den > 0) (TP * TN - FP * FN) / mcc_den else NA_real_

  ord <- order(r$pred_prob, decreasing = TRUE)
  obs_s <- obs[ord]
  tp <- cumsum(obs_s); fp <- cumsum(1 - obs_s)
  rec <- tp / sum(obs_s); prec <- tp / (tp + fp)
  o <- order(rec); rec <- rec[o]; prec <- prec[o]
  uid <- !duplicated(rec)
  pr_auc <- sum(diff(rec[uid]) *
                  (head(prec[uid], -1) + tail(prec[uid], -1)) / 2)

  eps <- 1e-15
  pp_c <- pmax(pmin(r$pred_prob, 1 - eps), eps)
  logloss <- -mean(obs * log(pp_c) + (1 - obs) * log(1 - pp_c))

  expect_equal(mt$AUC[1], round(as.numeric(ro$auc), 4), tolerance = 1e-7)
  expect_equal(mt$PR_AUC[1], round(pr_auc, 4), tolerance = 1e-7)
  expect_equal(mt$Accuracy[1], round(unname(cm$overall["Accuracy"]), 4),
               tolerance = 1e-7)
  expect_equal(mt$Balanced_Acc[1], round((sens + spec) / 2, 4),
               tolerance = 1e-7)
  expect_equal(mt$Sensibilite[1], round(sens, 4), tolerance = 1e-7)
  expect_equal(mt$Specificite[1], round(spec, 4), tolerance = 1e-7)
  expect_equal(mt$VPP[1], round(unname(cm$byClass["Pos Pred Value"]), 4),
               tolerance = 1e-7)
  expect_equal(mt$VPN[1], round(unname(cm$byClass["Neg Pred Value"]), 4),
               tolerance = 1e-7)
  expect_equal(mt$F1[1], round(unname(cm$byClass["F1"]), 4), tolerance = 1e-7)
  expect_equal(mt$MCC[1], round(mcc, 4), tolerance = 1e-7)
  expect_equal(mt$Kappa[1], round(unname(cm$overall["Kappa"]), 4),
               tolerance = 1e-7)
  expect_equal(mt$Youden[1], round(sens + spec - 1, 4), tolerance = 1e-7)
  expect_equal(mt$Brier[1], round(mean((r$pred_prob - obs)^2), 4),
               tolerance = 1e-7)
  expect_equal(mt$LogLoss[1], round(logloss, 4), tolerance = 1e-7)
})

test_that("metrics_table multiclasse restitue les 9 métriques macro", {
  set.seed(331)
  n <- 120
  d <- data.frame(
    outcome = factor(sample(c("A", "B", "C"), n, replace = TRUE)),
    x1 = rnorm(n),
    x2 = rnorm(n)
  )
  res <- run_predictive_pipeline(d, "outcome", c("x1", "x2"),
                                 models = "glm", k_folds = 2,
                                 allow_parallel = FALSE)
  expect_false(res$is_binary)
  expect_equal(res$n_classes, 3)
  mt <- metrics_table(res)
  expect_identical(names(mt), c(
    "Modele", "AUC_macro", "Accuracy", "Balanced_Acc", "Sensibilite_macro",
    "Specificite_macro", "VPP_macro", "F1_macro", "Kappa"
  ))
  expect_equal(mt$Modele[1], "Multinomiale")

  r <- res$results$Multinomiale
  bc <- colMeans(r$cm$byClass, na.rm = TRUE)
  expect_equal(mt$AUC_macro[1], round(as.numeric(r$roc$auc), 4),
               tolerance = 1e-7)
  expect_equal(mt$Accuracy[1],
               round(unname(r$cm$overall["Accuracy"]), 4), tolerance = 1e-7)
  expect_equal(mt$Balanced_Acc[1],
               round(unname(bc["Balanced Accuracy"]), 4), tolerance = 1e-7)
  expect_equal(mt$Sensibilite_macro[1],
               round(unname(bc["Sensitivity"]), 4), tolerance = 1e-7)
  expect_equal(mt$Specificite_macro[1],
               round(unname(bc["Specificity"]), 4), tolerance = 1e-7)
  expect_equal(mt$VPP_macro[1],
               round(unname(bc["Pos Pred Value"]), 4), tolerance = 1e-7)
  expect_equal(mt$F1_macro[1], round(unname(bc["F1"]), 4), tolerance = 1e-7)
  expect_equal(mt$Kappa[1],
               round(unname(r$cm$overall["Kappa"]), 4), tolerance = 1e-7)
})

test_that(".pr_points et .pr_auc suivent la définition précision-rappel", {
  obs <- c(1, 0, 1, 1, 0, 0, 1, 0)
  pred <- c(0.9, 0.8, 0.7, 0.6, 0.5, 0.4, 0.3, 0.2)
  pts <- .pr_points(obs, pred)

  ord <- order(pred, decreasing = TRUE)
  os <- obs[ord]
  tp <- cumsum(os); fp <- cumsum(1 - os)
  expect_equal(pts$recall, tp / sum(os))
  expect_equal(pts$precision, tp / (tp + fp))

  o <- order(pts$recall)
  rec <- pts$recall[o]; prec <- pts$precision[o]
  uid <- !duplicated(rec)
  ref <- sum(diff(rec[uid]) *
               (head(prec[uid], -1) + tail(prec[uid], -1)) / 2)
  expect_equal(.pr_auc(pts), ref)

  perfect <- .pr_points(c(1, 1, 1, 1, 0, 0, 0, 0),
                        c(0.9, 0.8, 0.7, 0.6, 0.5, 0.4, 0.3, 0.2))
  expect_gt(.pr_auc(perfect), .pr_auc(pts))

  none <- .pr_points(rep(0, 5), seq(0.1, 0.5, length.out = 5))
  expect_equal(nrow(none), 0)
  expect_true(is.na(.pr_auc(none)))
})

test_that("hosmer_lemeshow reproduit un cas de référence et reste stable", {
  hl <- hosmer_lemeshow(
    obs = c(0, 1, 0, 1, 1, 1),
    pred = c(0.1, 0.4, 0.35, 0.65, 0.8, 0.9),
    g = 3
  )
  expect_equal(hl$statistic, 2.7431101473, tolerance = 1e-9)
  expect_equal(hl$parameter, 1)
  expect_equal(hl$p.value, 0.0976744963, tolerance = 1e-9)
  expect_equal(hl$groups, 3)

  set.seed(4801)
  obs <- rbinom(80, 1, 0.45)
  pred <- runif(80)
  hl1 <- hosmer_lemeshow(obs, pred)
  per <- sample(80)
  hl2 <- hosmer_lemeshow(obs[per], pred[per])
  expect_equal(hl1, hl2)

  expect_error(hosmer_lemeshow(c(0, 1), c(0.2, 0.8)),
               "Effectif insuffisant")
  expect_error(hosmer_lemeshow(c(0, 1, 2), c(0.2, 0.5, 0.8)),
               "binaire")
})

test_that("calc_pdp calcule les effets marginaux numériques et facteurs", {
  set.seed(88)
  n <- 80
  d <- data.frame(
    y = factor(rbinom(n, 1, 0.5), labels = c("Negatif", "Positif")),
    age = runif(n, 6, 60),
    sexe = factor(sample(c("M", "F"), n, replace = TRUE))
  )
  fit <- caret::train(y ~ ., data = d, method = "glm", family = "binomial",
                      trControl = caret::trainControl(method = "none"))

  pd_age <- calc_pdp(fit, d, "age")
  expect_equal(nrow(pd_age), 20)
  expect_true(all(pd_age$Val >= min(d$age) - 1e-3 &
                    pd_age$Val <= max(d$age) + 1e-3))
  expect_true(all(pd_age$Prev >= 0 & pd_age$Prev <= 1))
  nd <- d[rep(1, 20), , drop = FALSE]
  nd$age <- pd_age$Val
  expect_equal(pd_age$Prev,
               round(as.numeric(predict(fit, nd, type = "prob")[, "Positif"]), 4),
               tolerance = 1e-9)

  pd_sexe <- calc_pdp(fit, d, "sexe")
  expect_equal(nrow(pd_sexe), 2)
  expect_setequal(as.character(pd_sexe$Val), c("F", "M"))
  nd2 <- d[rep(1, 2), , drop = FALSE]
  nd2$sexe <- factor(as.character(pd_sexe$Val), levels = levels(d$sexe))
  expect_equal(pd_sexe$Prev,
               round(as.numeric(predict(fit, nd2, type = "prob")[, "Positif"]), 4),
               tolerance = 1e-9)
})

test_that("score_new_data produit les prédictions et refuse les colonnes manquantes", {
  set.seed(99)
  n <- 70
  d <- data.frame(
    y = factor(rbinom(n, 1, 0.5), labels = c("Negatif", "Positif")),
    age = runif(n, 6, 60),
    sexe = factor(sample(c("M", "F"), n, replace = TRUE))
  )
  fit <- caret::train(y ~ ., data = d, method = "glm", family = "binomial",
                      trControl = caret::trainControl(method = "none"))
  newd <- data.frame(age = c(20, 35, 50), sexe = c("M", "F", "M"))

  sc <- score_new_data(fit, newd, c("age", "sexe"))
  expect_identical(names(sc), c("Prediction", "Probabilite"))
  expect_equal(nrow(sc), 3)
  expect_true(all(sc$Prediction %in% c("Negatif", "Positif")))
  expect_equal(sc$Probabilite,
               round(as.numeric(predict(fit, newd, type = "prob")[, "Positif"]), 4),
               tolerance = 1e-9)

  expect_error(score_new_data(fit, data.frame(age = 20), c("age", "sexe")),
               "Colonnes manquantes")
})

test_that("le pipeline refuse une cible à un niveau et un split groupé impossible", {
  set.seed(17)
  d <- data.frame(
    outcome = factor(rbinom(40, 1, 0.4), labels = c("Non", "Oui")),
    x1 = rnorm(40),
    g = rep(sprintf("G%02d", 1:8), each = 5)
  )
  d1 <- d
  d1$outcome <- factor("Oui")
  expect_error(
    run_predictive_pipeline(d1, "outcome", "x1", models = "glm",
                            k_folds = 2, allow_parallel = FALSE),
    "au moins 2 niveaux"
  )

  d_bad <- data.frame(
    outcome = factor(c("A", "A", "B", "B")),
    x = 1:4,
    g = c("G1", "G1", "G2", "G2")
  )
  expect_error(
    run_predictive_pipeline(d_bad, "outcome", "x", models = "glm",
                            k_folds = 2, train_pct = 0.5, group = "g",
                            allow_parallel = FALSE),
    "Split groupé impossible"
  )
})
