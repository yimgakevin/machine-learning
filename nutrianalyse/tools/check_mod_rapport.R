# Vérifie le module Rapport en isolation avec un aperçu et des statistiques clés.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(rapportUI("rapp"))
ids <- c(
  "rapp-rpt_title", "rapp-rpt_auteur", "rapp-rpt_org", "rapp-rpt_zone",
  "rapp-rpt_date", "rapp-rpt_sections", "rapp-rpt_include_interp",
  "rapp-rapport_preview", "rapp-stats_key_cards", "rapp-checklist_ui",
  "rapp-preview_plot_prev", "rapp-dl_word", "rapp-dl_pdf"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_RAPPORT_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_RAPPORT_UI_OK |", length(ids), "IDs namespacés\n")

set.seed(71)
n <- 80
d <- data.frame(
  GAM = rbinom(n, 1, 0.12),
  SAM = rbinom(n, 1, 0.03),
  MAM = rbinom(n, 1, 0.08),
  Stunting = rbinom(n, 1, 0.25),
  Underweight = rbinom(n, 1, 0.15),
  age = round(runif(n, 6, 59), 1),
  sexe = sample(c("M", "F"), n, replace = TRUE),
  region = sample(c("Nord", "Sud", "Est"), n, replace = TRUE),
  .whz = rnorm(n, -0.8, 1.1),
  stringsAsFactors = FALSE
)

ok <- tryCatch({
  shiny::testServer(
    rapportServer,
    args = list(
      df_f = shiny::reactive(d),
      map_cols = shiny::reactive(list()),
      mapped_data = shiny::reactive(d),
      lang = shiny::reactive("fr"),
      vars_num_fn = NULL,
      has_oms_fn = function() TRUE
    ),
    {
      session$setInputs(
        rpt_title = "Rapport nutritionnel synthétique",
        rpt_auteur = "Équipe Suivi-Évaluation",
        rpt_org = "DSAMID",
        rpt_zone = "Zone Nord",
        rpt_date = "Décembre 2026",
        rpt_sections = c("resume", "descriptif", "prevalence", "indicateurs", "conclusion"),
        rpt_include_plots = TRUE,
        rpt_include_interp = TRUE,
        rpt_include_refs = TRUE
      )
      session$flushReact()
      cat("rapport_preview    :", class(output$rapport_preview)[1], "\n")
      cat("stats_key_cards    :", class(output$stats_key_cards)[1], "\n")
      cat("checklist_ui       :", class(output$checklist_ui)[1], "\n")
      cat("preview_plot_prev  :", class(output$preview_plot_prev)[1], "\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_RAPPORT_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_RAPPORT_OK\n") else quit(status = 1)
