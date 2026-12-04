# Vérifie le module Modélisation prédictive en isolation avec un petit pipeline GLM.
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
  "pred-confusion_metrics", "pred-calib_plot", "pred-pipeline_info"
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
      session$setInputs(
        outcome = "retard",
        predictors = c("age", "sexe", "poids", "taille"),
        models = "glm",
        k_folds = 3,
        train_pct = 70,
        run_pred = 1
      )
      session$flushReact()

      # Les sélecteurs de modèle sont alimentés par le pipeline : les renseigner
      # après l'entraînement pour exercer les onglets ROC/confusion/calibration.
      session$setInputs(
        model_cm = "Logistique",
        model_calib = "Logistique",
        model_dist = "Logistique",
        model_imp = "Logistique",
        model_lift = "Logistique",
        model_thresh = "Logistique",
        sel_model_cm = "Logistique"
      )
      session$flushReact()

      cat("kpi_panel          :", class(output$kpi_panel)[1], "\n")
      cat("metrics_dt         :", class(output$metrics_dt)[1], "\n")
      cat("metrics_bar        :", class(output$metrics_bar)[1], "\n")
      cat("roc_plot           :", class(output$roc_plot)[1], "\n")
      cat("confusion_metrics  :", class(output$confusion_metrics)[1], "\n")
      cat("confusion_heatmap  :", class(output$confusion_heatmap)[1], "\n")
      cat("calib_plot         :", class(output$calib_plot)[1], "\n")
      cat("pipeline_info      :", class(output$pipeline_info)[1], "\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_PREDICTIF_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_PREDICTIF_OK\n") else quit(status = 1)
