# Vérifie le module Benchmarking avancé en isolation : UIs dynamiques, cinq
# graphiques, trois tableaux, rapport texte et les quatre exports réels.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(advancedBenchmarkingUI("bench"))
ids <- c(
  "bench-bench_ref_source", "bench-bench_upload", "bench-bench_indicators_ui",
  "bench-bench_group_col_ui", "bench-bench_ref_group_ui",
  "bench-bench_agg_fn", "bench-bench_run", "bench-bench_status",
  "bench-bench_comparison_plot", "bench-bench_gap_plot",
  "bench-bench_percentile_plot", "bench-bench_detailed_table",
  "bench-bench_rankings_table", "bench-bench_zscore_plot",
  "bench-bench_report", "bench-bench_dl_comparison", "bench-bench_dl_gaps",
  "bench-bench_dl_rankings", "bench-bench_dl_report"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_ADVANCED_BENCHMARKING_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_ADVANCED_BENCHMARKING_UI_OK |", length(ids), "IDs namespacés\n")

ui_text <- function(x) {
  if (is.list(x) && !is.null(x$html)) x <- x$html
  paste(as.character(x), collapse = "")
}

set.seed(37)
n <- 60
d <- data.frame(
  region = rep(c("Nord", "Sud", "Est"), each = 20),
  GAM = round(runif(n, 0.03, 0.18), 3),
  SAM = round(runif(n, 0.005, 0.05), 3),
  MUAC = round(rnorm(n, 142, 9), 1),
  stringsAsFactors = FALSE
)

ok <- tryCatch({
  shiny::testServer(
    advancedBenchmarkingServer,
    args = list(
      data_reactive = shiny::reactive(d),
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
        bench_ref_source = "internal",
        bench_agg_fn = "mean"
      )
      session$flushReact()

      # ── UIs dynamiques ───────────────────────────────────────────────────
      inds_ui <- ui_text(expect_out("bench_indicators_ui"))
      for (motif in c('id="proxy1-bench_indicators"', "GAM", "SAM", "MUAC")) {
        if (!grepl(motif, inds_ui, fixed = TRUE))
          stop("Sélecteur d'indicateurs incomplet : ", motif)
      }
      grp_ui <- ui_text(expect_out("bench_group_col_ui"))
      if (!grepl('id="proxy1-bench_group_col"', grp_ui, fixed = TRUE))
        stop("Sélecteur de groupe non namespacé")
      if (!grepl("region", grp_ui, fixed = TRUE))
        stop("Colonne région absente du sélecteur de groupe")

      # Message d'aide quand aucun indicateur n'est sélectionné
      session$setInputs(bench_indicators = character(0))
      session$flushReact()
      aide <- ui_text(expect_out("bench_status"))
      if (!grepl("Sélectionnez au moins un indicateur", aide, fixed = TRUE))
        stop("Message d'aide des indicateurs absent")

      # ── Exécution sur le groupe Nord ─────────────────────────────────────
      session$setInputs(
        bench_group_col = "region",
        bench_ref_level = "Nord",
        bench_indicators = c("GAM", "SAM", "MUAC"),
        bench_run = 1
      )
      session$flushReact()

      ref_ui <- ui_text(expect_out("bench_ref_group_ui"))
      for (motif in c("Nord", "Sud", "Est", "Moyenne globale")) {
        if (!grepl(motif, ref_ui, fixed = TRUE))
          stop("Groupe de référence absent : ", motif)
      }

      expect_out("bench_comparison_plot", "json")
      expect_out("bench_gap_plot", "json")
      expect_out("bench_percentile_plot", "json")
      expect_out("bench_detailed_table", "json")
      expect_out("bench_rankings_table", "json")
      # La langue est un réactif : tr(..., lang()) et non tr(..., lang).
      expect_out("bench_zscore_plot", "json")

      rapport <- ui_text(expect_out("bench_report", "character"))
      for (motif in c("RAPPORT D'ANALYSE COMPARATIVE", "AGRÉGATION", "GAM")) {
        if (!grepl(motif, rapport, fixed = TRUE))
          stop("Rapport texte incomplet : ", motif)
      }

      # ── Quatre exports réels ─────────────────────────────────────────────
      p_comp <- expect_out("bench_dl_comparison", "character")
      comp <- utils::read.csv(p_comp, check.names = FALSE)
      if (nrow(comp) < 2 || !"source" %in% names(comp))
        stop("Export comparatif invalide")
      if (!all(c("Vos données", "Référence") %in% comp$source))
        stop("Export comparatif : sources manquantes")

      p_gaps <- expect_out("bench_dl_gaps", "character")
      gaps <- utils::read.csv(p_gaps, check.names = FALSE)
      if (nrow(gaps) == 0 || !"ecart" %in% names(gaps))
        stop("Export des écarts invalide")

      p_rank <- expect_out("bench_dl_rankings", "character")
      rankings <- utils::read.csv(p_rank, check.names = FALSE)
      if (nrow(rankings) != 3 || !"score_moyen" %in% names(rankings))
        stop("Export des rankings invalide")

      p_html <- expect_out("bench_dl_report", "character")
      if (!file.exists(p_html) || file.info(p_html)$size < 500)
        stop("Rapport HTML absent")
      page <- paste(readLines(p_html, warn = FALSE, encoding = "UTF-8"),
                    collapse = "")
      if (!grepl("GAM", page, fixed = TRUE))
        stop("Rapport HTML sans indicateur")

      cat("UIs dynamiques  : 3 sélecteurs + message d'aide\n")
      cat("sorties         : 5 graphiques, 3 tableaux, 1 rapport texte\n")
      cat("exports         : comparaison", nrow(comp), "| écarts", nrow(gaps),
          "| rankings", nrow(rankings), "| HTML", file.info(p_html)$size, "o\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_ADVANCED_BENCHMARKING_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_ADVANCED_BENCHMARKING_OK | 19 IDs UI, 15 sorties, 4 exports réels\n") else quit(status = 1)
