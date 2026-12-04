# Vérifie le module Contrôle qualité automatique en isolation avec des mesures synthétiques.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(qualiteAutoUI("qc"))
ids <- c(
  "qc-run_qc", "qc-qc_status_badge", "qc-qc_score_global_panel",
  "qc-qc_flags_table", "qc-qc_completeness", "qc-qc_full_report",
  "qc-qc_download_report", "qc-qc_cluster_table"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_QUALITE_AUTO_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_QUALITE_AUTO_UI_OK |", length(ids), "IDs namespacés\n")

set.seed(73)
n <- 120
d <- data.frame(
  poids = round(rnorm(n, 12, 3), 1),
  taille = round(rnorm(n, 85, 12), 1),
  muac = round(rnorm(n, 140, 12), 1),
  age = round(runif(n, 6, 59), 0),
  sexe = sample(c("M", "F"), n, replace = TRUE),
  cluster = sample(paste0("C", 1:8), n, replace = TRUE),
  GAM = rbinom(n, 1, 0.12),
  .whz = rnorm(n, -0.8, 1.0),
  .haz = rnorm(n, -1.0, 1.2),
  .waz = rnorm(n, -0.9, 1.0),
  stringsAsFactors = FALSE
)
# Introduire une préférence de chiffres réaliste pour exercer le DPS.
d$poids <- round(d$poids)
d$taille <- round(d$taille)

ok <- tryCatch({
  shiny::testServer(
    qualiteAutoServer,
    args = list(
      df_f = shiny::reactive(d),
      map_cols = shiny::reactive(list(
        weight = "poids", height = "taille", muac = "muac",
        age = "age", sex = "sexe", cluster = "cluster"
      )),
      audit_log = NULL,
      lang = shiny::reactive("fr")
    ),
    {
      session$setInputs(run_qc = 1)
      session$flushReact()
      cat("qc_status_badge      :", class(output$qc_status_badge)[1], "\n")
      cat("qc_score_global_panel:", class(output$qc_score_global_panel)[1], "\n")
      cat("qc_flags_table       :", class(output$qc_flags_table)[1], "\n")
      cat("qc_completeness      :", class(output$qc_completeness)[1], "\n")
      cat("qc_full_report       :", class(output$qc_full_report)[1], "\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_QUALITE_AUTO_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_QUALITE_AUTO_OK\n") else quit(status = 1)
