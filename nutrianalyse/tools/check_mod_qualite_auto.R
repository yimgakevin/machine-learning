# Vérifie le module Contrôle qualité automatique en isolation.
# Couvre les 23 sorties : score global, flags SMART, complétude, digit
# preference (poids/taille/MUAC/âge), plausibilité, clusters et export.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(qualiteAutoUI("qc"))
ids <- c(
  "qc-run_qc", "qc-qc_status_badge", "qc-qc_score_global_panel",
  "qc-qc_flags_table", "qc-qc_completeness", "qc-qc_full_report",
  "qc-qc_download_report", "qc-qc_cluster_table", "qc-qc_cluster_plot",
  "qc-qc_dp_weight", "qc-qc_dp_height", "qc-qc_dp_muac", "qc-qc_dp_age",
  "qc-qc_weight_height", "qc-qc_age_height", "qc-qc_flags_summary",
  "qc-qc_completeness_table"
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

expect_out <- function(output, name, classes = NULL) {
  val <- output[[name]]
  if (is.null(val)) stop("Sortie vide : ", name)
  if (!is.null(classes) && !inherits(val, classes)) {
    stop("Classe inattendue pour ", name, " : ",
         paste(class(val), collapse = "/"))
  }
  invisible(val)
}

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

      res <- qc_results()
      if (is.null(res)) stop("Résultats qualité vides")
      if (is.null(res$quality_score)) stop("Score global absent")
      for (nm in c("dp_weight", "dp_height", "dp_muac", "dp_age",
                   "age_heaping", "cluster_analysis", "completeness", "flags")) {
        if (is.null(res[[nm]])) stop("Bloc qualité absent : ", nm)
      }

      # Score · flags · complétude · clusters
      expect_out(output, "qc_status_badge")
      expect_out(output, "qc_score_global_panel")
      expect_out(output, "qc_flags_table", "json")
      expect_out(output, "qc_flags_summary")
      expect_out(output, "qc_completeness", "json")
      expect_out(output, "qc_completeness_table", "json")
      expect_out(output, "qc_cluster_alert")
      expect_out(output, "qc_cluster_table", "json")
      expect_out(output, "qc_cluster_plot", "json")
      expect_out(output, "qc_full_report")

      # Digit preference : 4 graphiques + 4 lectures
      expect_out(output, "qc_dp_weight", "json")
      expect_out(output, "qc_dp_weight_result")
      expect_out(output, "qc_dp_height", "json")
      expect_out(output, "qc_dp_height_result")
      expect_out(output, "qc_dp_muac", "json")
      expect_out(output, "qc_dp_muac_result")
      expect_out(output, "qc_dp_age", "json")
      expect_out(output, "qc_dp_age_result")

      # Plausibilité poids/taille et âge/taille
      expect_out(output, "qc_weight_height", "json")
      expect_out(output, "qc_weight_height_result")
      expect_out(output, "qc_age_height", "json")
      expect_out(output, "qc_age_height_result")

      # Export CSV du rapport
      p <- expect_out(output, "qc_download_report", "character")
      if (!file.exists(p)) stop("Rapport CSV absent")
      rep <- utils::read.csv(p, check.names = FALSE)
      if (!"TOTAL" %in% rep$Critere) stop("Ligne TOTAL absente du rapport")

      cat("score qualité     :", res$quality_score$score, "/100 —",
          res$quality_score$classification$label, "\n")
      cat("digit preference  : poids", res$dp_weight$dps,
          "| taille", res$dp_height$dps,
          "| MUAC", res$dp_muac$dps, "| âge", res$dp_age$dps, "\n")
      cat("rapport CSV       :", nrow(rep), "lignes\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_QUALITE_AUTO_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) {
  cat("CHECK_MOD_QUALITE_AUTO_OK | 23 sorties\n")
} else {
  quit(status = 1)
}
