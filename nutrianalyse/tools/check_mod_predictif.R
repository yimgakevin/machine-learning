# Vérifie le module Modélisation prédictive en isolation : pipeline GLM + RF,
# puis les onglets avancés (permutation, apprentissage, seuil, stabilité,
# scoring, PDP, exports).
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(predictifUI("pred"))
ids <- c(
  "pred-sel_outcome", "pred-sel_predictors", "pred-models_ui",
  "pred-k_folds", "pred-train_pct", "pred-run_pred", "pred-kpi_panel",
  "pred-metrics_dt", "pred-metrics_bar", "pred-roc_plot",
  "pred-confusion_metrics", "pred-calib_plot", "pred-pipeline_info",
  "pred-run_perm", "pred-perm_plot", "pred-run_lc", "pred-lc_plot",
  "pred-threshold_plot", "pred-run_seeds", "pred-stability_plot",
  "pred-run_score", "pred-score_preview", "pred-pdp_plot"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_PREDICTIF_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_PREDICTIF_UI_OK |", length(ids), "IDs namespacés\n")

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
  shiny::testServer(
    predictifServer,
    args = list(
      df_f = shiny::reactive(d),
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

      session$setInputs(
        outcome = "retard",
        predictors = c("age", "sexe", "poids", "taille"),
        models = c("glm", "rf"),
        k_folds = 3,
        train_pct = 70,
        run_pred = 1
      )
      session$flushReact()

      res <- pipeline_res()
      if (is.null(res) || length(res$results) < 1)
        stop("Pipeline prédictif vide")

      # Les sélecteurs de modèle sont alimentés par le pipeline : les renseigner
      # après l'entraînement pour exercer les onglets ROC/confusion/calibration.
      session$setInputs(
        model_cm = "Logistique",
        model_calib = "Logistique",
        model_dist = "Logistique",
        model_imp = "Logistique",
        model_lift = "Logistique",
        model_thresh = "Logistique",
        model_roc_ci = "Logistique",
        sel_model_cm = "Logistique"
      )
      session$flushReact()

      expect_out("kpi_panel", "list")
      expect_out("metrics_dt", "json")
      expect_out("metrics_bar", "json")
      expect_out("roc_plot", "json")
      expect_out("roc_ci_plot", "json")
      expect_out("cv_fold_heatmap", "json")
      expect_out("pr_plot", "json")
      expect_out("pr_reading", "list")
      expect_out("gain_lift_plot", "json")
      expect_out("confusion_metrics", "list")
      expect_out("confusion_heatmap", "json")
      expect_out("confusion_reading", "list")
      expect_out("pred_distribution", "json")
      expect_out("calib_plot", "json")
      expect_out("calib_interpretation", "list")
      expect_out("best_model_msg", "list")
      expect_out("import_plot", "json")
      expect_out("import_table", "json")
      expect_out("threshold_plot", "json")
      expect_out("threshold_result", "list")
      expect_out("pipeline_info", "list")
      expect_out("score_model_ui", "list")
      expect_out("pdp_var_ui", "list")
      expect_out("pdp_model_ui", "list")
      if (length(res$results) >= 2) expect_out("auc_comparison", "list")

      # Importance par permutation
      session$setInputs(model_perm = "Logistique", n_perm = 10, run_perm = 1)
      session$flushReact()
      expect_out("perm_plot", "json")
      expect_out("perm_table", "json")
      expect_out("perm_reading", "list")

      # Courbes d'apprentissage
      session$setInputs(model_lc = "glm", lc_folds = 2, run_lc = 1)
      session$flushReact()
      expect_out("lc_plot", "json")
      expect_out("lc_reading", "list")

      # Stabilité multi-seeds
      session$setInputs(n_seeds = 3, run_seeds = 1)
      session$flushReact()
      expect_out("stability_msg", "list")
      expect_out("stability_plot", "json")
      expect_out("stability_dt", "json")

      # PDP (effet marginal)
      session$setInputs(pdp_var = "age", pdp_model = "Logistique")
      session$flushReact()
      expect_out("pdp_plot", "json")

      # Scoring batch sur un CSV temporaire
      tmp <- tempfile(fileext = ".csv")
      write.csv(
        data.frame(
          age = c(24, 31),
          sexe = c("M", "F"),
          poids = c(11.2, 13.4),
          taille = c(81, 92)
        ),
        tmp, row.names = FALSE
      )
      session$setInputs(
        score_file = list(datapath = tmp, name = "nouvelles_observations.csv"),
        score_model = "Logistique",
        run_score = 1
      )
      session$flushReact()
      expect_out("score_info", "list")
      expect_out("score_preview", "json")
      unlink(tmp)

      cat("pipeline           :", length(res$results), "modèle(s) |",
          if (isTRUE(res$is_binary)) "binaire" else "multiclasse", "\n")
      cat("onglets avancés    : permutation, apprentissage, seuil, stabilité, scoring, PDP OK\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_PREDICTIF_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_PREDICTIF_OK\n") else quit(status = 1)
