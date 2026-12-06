# Vérifie le module Tests temporels en isolation : deux vagues synthétiques,
# cinq sélecteurs dynamiques, les tests appariés et l'analyse par zone.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(temporalTestsUI("temp"))
ids <- c(
  "temp-temporal_vague_col_ui", "temp-temporal_r1_ui", "temp-temporal_r2_ui",
  "temp-temporal_indicators_ui", "temp-temporal_zone_col_ui",
  "temp-temporal_method", "temp-temporal_alpha", "temp-temporal_by_zone",
  "temp-run_temporal_test", "temp-temporal_results_table",
  "temp-temporal_comparison_plot", "temp-temporal_interpretation",
  "temp-temporal_zone_table", "temp-temporal_zone_plot"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_TEMPORAL_TESTS_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_TEMPORAL_TESTS_UI_OK |", length(ids), "IDs namespacés\n")

ui_text <- function(x) {
  if (is.list(x) && !is.null(x$html)) x <- x$html
  paste(as.character(x), collapse = "")
}

set.seed(89)
n <- 120
round <- rep(c("R1", "R2"), each = 60)
region <- sample(c("Nord", "Sud", "Est"), n, replace = TRUE)
p <- ifelse(round == "R1", 0.10, 0.18) + ifelse(region == "Nord", 0.04, 0)
d <- data.frame(
  round = round,
  GAM = rbinom(n, 1, p),
  SAM = rbinom(n, 1, ifelse(round == "R1", 0.02, 0.035)),
  region = region,
  stringsAsFactors = FALSE
)

ok <- tryCatch({
  shiny::testServer(
    temporalTestsServer,
    args = list(
      df_f = shiny::reactive(d),
      map_cols = shiny::reactive(list(survey = "round", region = "region")),
      audit_log = NULL,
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

      # ── Sélecteurs dynamiques ────────────────────────────────────────────
      vague_ui <- ui_text(expect_out("temporal_vague_col_ui"))
      if (!grepl('id="proxy1-temporal_vague_col"', vague_ui, fixed = TRUE))
        stop("Sélecteur de vague non namespacé")

      session$setInputs(temporal_vague_col = "round")
      session$flushReact()

      r1_ui <- ui_text(expect_out("temporal_r1_ui"))
      r2_ui <- ui_text(expect_out("temporal_r2_ui"))
      for (ui in list(r1_ui, r2_ui)) {
        if (!grepl("R1", ui, fixed = TRUE) || !grepl("R2", ui, fixed = TRUE))
          stop("Choix de vague incomplet")
      }

      inds_ui <- ui_text(expect_out("temporal_indicators_ui"))
      for (motif in c('id="proxy1-temporal_indicators"', "GAM", "SAM")) {
        if (!grepl(motif, inds_ui, fixed = TRUE))
          stop("Sélecteur d'indicateurs incomplet : ", motif)
      }

      zone_ui <- ui_text(expect_out("temporal_zone_col_ui"))
      if (!grepl('id="proxy1-temporal_zone_col"', zone_ui, fixed = TRUE))
        stop("Sélecteur de zone non namespacé")
      if (!grepl("region", zone_ui, fixed = TRUE))
        stop("Colonne région absente du sélecteur de zone")

      statut <- ui_text(expect_out("temporal_status"))
      if (!grepl("2 vagues", statut, fixed = TRUE))
        stop("Statut des vagues incomplet")

      # ── Tests appariés ───────────────────────────────────────────────────
      session$setInputs(
        temporal_r1 = "R1",
        temporal_r2 = "R2",
        temporal_indicators = c("GAM", "SAM"),
        temporal_method = "auto",
        temporal_alpha = 0.05,
        temporal_by_zone = TRUE,
        temporal_zone_col = "region",
        run_temporal_test = 1
      )
      session$flushReact()

      panneau <- ui_text(expect_out("temporal_results_panel"))
      for (motif in c("GAM", "SAM")) {
        if (!grepl(motif, panneau, fixed = TRUE))
          stop("Cartes de résultats incomplètes : ", motif)
      }

      expect_out("temporal_results_table", "json")
      interp <- ui_text(expect_out("temporal_interpretation"))
      if (!grepl("GAM", interp, fixed = TRUE))
        stop("Interprétation temporelle incomplète")

      expect_out("temporal_comparison_plot", "json")
      expect_out("temporal_forest_plot", "json")
      expect_out("temporal_effect_plot", "json")

      # ── Analyse stratifiée par zone ──────────────────────────────────────
      zone_res <- ui_text(expect_out("temporal_zone_results"))
      if (!grepl("tests par zone", zone_res, fixed = TRUE))
        stop("Résumé par zone absent")
      expect_out("temporal_zone_table", "json")
      expect_out("temporal_zone_plot", "json")

      cat("vagues          : 2 | indicateurs : GAM, SAM | zones : 3\n")
      cat("sorties         : 5 sélecteurs, 1 statut, 5 résultats/plots, 3 zones\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_TEMPORAL_TESTS_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_TEMPORAL_TESTS_OK | 14 IDs UI, 15 sorties\n") else quit(status = 1)
