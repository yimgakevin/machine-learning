# Vérifie le module Analyse de survie en isolation.
# Couvre Kaplan-Meier, Cox, hypothèse PH, diagnostics et exports.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(survieUI("surv"))
ids <- c(
  "surv-sel_time", "surv-sel_event", "surv-sel_group", "surv-sel_covariates",
  "surv-run_km", "surv-run_cox", "surv-km_plot", "surv-km_summary",
  "surv-km_interpretation", "surv-life_table", "surv-median_survival_cards",
  "surv-cox_table", "surv-cox_forest", "surv-cox_model_summary",
  "surv-ph_plot", "surv-ph_summary", "surv-schoenfeld_residuals",
  "surv-martingale_plot", "surv-deviance_plot", "surv-diagnostics_summary",
  "surv-dl_km_csv", "surv-dl_cox_csv", "surv-dl_km_png", "surv-dl_excel"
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

      km <- km_res()
      cox <- cox_res()
      if (is.null(km)) stop("Résultats Kaplan-Meier vides")
      if (is.null(cox)) stop("Résultats Cox vides")
      if (is.null(cox$ph_test)) stop("Test PH absent")

      # Sélecteurs dynamiques
      expect_out(output, "sel_time")
      expect_out(output, "sel_event")
      expect_out(output, "sel_group")
      expect_out(output, "sel_covariates")

      # Kaplan-Meier
      expect_out(output, "km_plot", "json")
      expect_out(output, "km_summary")
      expect_out(output, "km_interpretation")
      expect_out(output, "life_table", "json")
      expect_out(output, "median_survival_cards")

      # Cox et hypothèse PH
      expect_out(output, "cox_table", "json")
      expect_out(output, "cox_forest", "json")
      expect_out(output, "cox_model_summary")
      expect_out(output, "ph_plot", "json")
      expect_out(output, "ph_summary")

      # Diagnostics
      expect_out(output, "schoenfeld_residuals")
      expect_out(output, "martingale_plot", "json")
      expect_out(output, "deviance_plot", "json")
      expect_out(output, "diagnostics_summary")

      # Exports réels
      p_km <- expect_out(output, "dl_km_csv", "character")
      if (!file.exists(p_km)) stop("Export CSV KM absent")
      km_csv <- utils::read.csv(p_km, check.names = FALSE)
      if (nrow(km_csv) == 0) stop("Export CSV KM vide")

      p_cox <- expect_out(output, "dl_cox_csv", "character")
      if (!file.exists(p_cox)) stop("Export CSV Cox absent")
      cox_csv <- utils::read.csv(p_cox, check.names = FALSE)
      if (nrow(cox_csv) < 2) stop("Export CSV Cox incomplet")

      p_png <- expect_out(output, "dl_km_png", "character")
      if (!file.exists(p_png) || file.info(p_png)$size == 0)
        stop("Export PNG KM absent ou vide")

      p_xlsx <- expect_out(output, "dl_excel", "character")
      if (!file.exists(p_xlsx)) stop("Export Excel absent")
      sheets <- openxlsx::getSheetNames(p_xlsx)
      if (!all(c("Table de vie", "Cox HR", "Test PH") %in% sheets))
        stop("Feuilles Excel manquantes : ", paste(sheets, collapse = ", "))

      cat("Kaplan-Meier      :", km$n, "sujets |", km$n_events, "événements\n")
      cat("Cox               : C-index", cox$concordance, "| PH p =",
          cox$ph_test$table["GLOBAL", "p"], "\n")
      cat("exports           :", length(sheets), "feuille(s) Excel |",
          nrow(km_csv), "lignes KM |", nrow(cox_csv), "covariables\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_SURVIE_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) {
  cat("CHECK_MOD_SURVIE_OK | 22 sorties\n")
} else {
  quit(status = 1)
}
