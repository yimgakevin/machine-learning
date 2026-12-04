# Vérifie le module Analyse de survie en isolation avec des durées synthétiques.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(survieUI("surv"))
ids <- c(
  "surv-sel_time", "surv-sel_event", "surv-sel_group", "surv-sel_covariates",
  "surv-run_km", "surv-run_cox", "surv-km_plot", "surv-life_table",
  "surv-cox_table", "surv-cox_forest", "surv-ph_summary"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_SURVIE_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_SURVIE_UI_OK |", length(ids), "IDs namespacés\n")

set.seed(79)
n <- 140
region <- sample(c("Nord", "Sud", "Est"), n, replace = TRUE)
age <- round(runif(n, 6, 59), 1)
sexe <- sample(c("M", "F"), n, replace = TRUE)
lp <- -1.2 + 0.02 * age + ifelse(region == "Nord", 0.7, 0) + ifelse(sexe == "M", 0.3, 0)
duree <- round(pmin(60, rexp(n, rate = exp(lp) / 25)), 1)
duree[duree <= 0] <- 0.5
deces <- rbinom(n, 1, plogis(-0.4 + 0.02 * age + ifelse(region == "Nord", 0.6, 0)))
d <- data.frame(
  duree = duree,
  deces = deces,
  region = region,
  age = age,
  sexe = sexe,
  stringsAsFactors = FALSE
)

ok <- tryCatch({
  shiny::testServer(
    survieServer,
    args = list(
      df_f = shiny::reactive(d),
      map_cols = shiny::reactive(list()),
      lang = shiny::reactive("fr")
    ),
    {
      session$setInputs(
        time_var = "duree",
        event_var = "deces",
        group_var = "region",
        cox_covars = c("age", "sexe"),
        run_km = 1,
        run_cox = 1
      )
      session$flushReact()
      cat("km_plot            :", class(output$km_plot)[1], "\n")
      cat("km_summary         :", class(output$km_summary)[1], "\n")
      cat("life_table         :", class(output$life_table)[1], "\n")
      cat("cox_table          :", class(output$cox_table)[1], "\n")
      cat("cox_forest         :", class(output$cox_forest)[1], "\n")
      cat("ph_summary         :", class(output$ph_summary)[1], "\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_SURVIE_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_SURVIE_OK\n") else quit(status = 1)
