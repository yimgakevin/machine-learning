# Vérifie le module Épidémiologie en isolation avec des tables 2x2 synthétiques.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(epidemioUI("epi"))
ids <- c(
  "epi-sel_exposition", "epi-sel_outcome", "epi-sel_expositions_multi",
  "epi-sel_outcome_multi", "epi-sel_var_ord", "epi-sel_outcome_ca",
  "epi-sel_expo_mh", "epi-sel_out_mh", "epi-sel_strata_mh",
  "epi-res_2x2_table", "epi-plot_mesures_2x2", "epi-table_multi",
  "epi-ca_table", "epi-mh_strata_table"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_EPIDEMIO_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_EPIDEMIO_UI_OK |", length(ids), "IDs namespacés\n")

set.seed(83)
n <- 150
exposition <- rbinom(n, 1, 0.42)
region <- sample(c("Nord", "Sud", "Est"), n, replace = TRUE)
sexe <- sample(c("M", "F"), n, replace = TRUE)
p <- plogis(-2.1 + 0.9 * exposition + ifelse(region == "Nord", 0.4, 0))
d <- data.frame(
  exposition = exposition,
  GAM = rbinom(n, 1, p),
  sexe = sexe,
  region = region,
  niveau = sample(1:4, n, replace = TRUE),
  stringsAsFactors = FALSE
)

ok <- tryCatch({
  shiny::testServer(
    epidemioServer,
    args = list(
      df_f = shiny::reactive(d),
      map_cols = shiny::reactive(list()),
      lang = shiny::reactive("fr")
    ),
    {
      session$setInputs(
        var_expo = "exposition",
        var_out = "GAM",
        conf_level = 0.95,
        run_2x2 = 1,
        vars_multi = c("exposition", "sexe"),
        var_out_multi = "GAM",
        conf_multi = 0.95,
        multi_show_sig = FALSE,
        multi_sort_or = TRUE,
        run_multi = 1,
        var_ord = "niveau",
        var_out_ca = "GAM",
        run_ca = 1,
        expo_mh = "exposition",
        out_mh = "GAM",
        strata_mh = "region",
        run_mh = 1
      )
      session$flushReact()
      cat("res_2x2_table      :", class(output$res_2x2_table)[1], "\n")
      cat("plot_mesures_2x2   :", class(output$plot_mesures_2x2)[1], "\n")
      cat("table_multi        :", class(output$table_multi)[1], "\n")
      cat("ca_table           :", class(output$ca_table)[1], "\n")
      cat("mh_strata_table    :", class(output$mh_strata_table)[1], "\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_EPIDEMIO_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_EPIDEMIO_OK\n") else quit(status = 1)
