# Vérifie le module Z-scores en isolation avec des données synthétiques.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- paste(as.character(mod_zscore_ui("zscore")), collapse = "")
ids <- c(
  "zscore-zs_col_poids_ui", "zscore-zs_col_taille_ui", "zscore-zs_col_age_ui",
  "zscore-zs_col_sexe_ui", "zscore-zs_val_garcon", "zscore-zs_val_fille",
  "zscore-run_zscore", "zscore-zs_tabs", "zscore-zs_expert_cards",
  "zscore-zs_resume_table", "zscore-zs_strat_var", "zscore-zs_dist_whz",
  "zscore-zs_dist_haz", "zscore-zs_dist_waz", "zscore-zs_donut_gam",
  "zscore-zs_donut_retard", "zscore-zs_donut_insuf", "zscore-zs_stacked_bar",
  "zscore-zs_class_table", "zscore-zs_sex_whz", "zscore-zs_sex_haz",
  "zscore-zs_sex_waz", "zscore-zs_sex_table", "zscore-zs_dl_data",
  "zscore-zs_dl_xlsx", "zscore-zs_data_table", "zscore-zs_quality_expert_dashboard",
  "zscore-zs_flags_summary", "zscore-zs_flags_table", "zscore-zs_muac_kpi_row",
  "zscore-zs_muac_group_ui", "zscore-zs_muac_by_sex", "zscore-zs_muac_dist",
  "zscore-zs_muac_donut", "zscore-zs_muac_by_group", "zscore-zs_muac_vs_whz_panel",
  "zscore-zs_muac_table", "zscore-zs_age_indicator",
  "zscore-zs_age_boxplot", "zscore-zs_age_table", "zscore-zs_dl_rapport",
  "zscore-zs_dl_rapport_pdf", "zscore-zs_rapport_text"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_ZSCORE_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_ZSCORE_UI_OK |", length(ids), "IDs namespacés\n")

set.seed(23)
n <- 60
d <- data.frame(
  region = rep(c("Nord", "Sud"), each = n / 2),
  sexe = rep(c("M", "F"), length.out = n),
  poids = round(runif(n, 7, 16), 1),
  taille = round(runif(n, 65, 105), 1),
  age_mois = sample(6:59, n, replace = TRUE),
  muac = round(runif(n, 100, 150), 0),
  stringsAsFactors = FALSE
)
raw <- shiny::reactiveVal(d)
zsd <- shiny::reactiveVal(NULL)

ok <- tryCatch({
  shiny::testServer(
    mod_zscore_server,
    args = list(df_f = shiny::reactive(d), raw_data = raw, zs_data = zsd),
    {
      session$setInputs(
        zs_col_poids = "poids", zs_col_taille = "taille",
        zs_col_age = "age_mois", zs_col_sexe = "sexe",
        zs_val_garcon = "M", zs_val_fille = "F",
        zs_strat_var = "global", zs_age_indicator = "WHZ_calc",
        zs_muac_group_var = "region", zs_muac_by_sex = FALSE
      )
      cat("col_poids_ui :", class(output$zs_col_poids_ui)[1], "\n")
      cat("col_taille_ui:", class(output$zs_col_taille_ui)[1], "\n")
      cat("col_age_ui   :", class(output$zs_col_age_ui)[1], "\n")
      cat("col_sexe_ui  :", class(output$zs_col_sexe_ui)[1], "\n")

      session$setInputs(run_zscore = 1)

      expect_out <- function(name, classes = NULL) {
        val <- output[[name]]
        if (is.null(val)) stop("Sortie vide : ", name)
        if (!is.null(classes) && !inherits(val, classes)) {
          stop("Classe inattendue pour ", name, " : ",
               paste(class(val), collapse = "/"))
        }
        invisible(val)
      }

      # Sélecteur de position de mesure et groupe MUAC.
      if (!grepl('id="proxy1-zs_col_mesure"',
                  paste(as.character(output$zs_col_mesure_ui), collapse = ""),
                  fixed = TRUE))
        stop("Sélecteur de position de mesure absent")
      if (!grepl('id="proxy1-zs_muac_group_var"',
                  paste(as.character(output$zs_muac_group_ui), collapse = ""),
                  fixed = TRUE))
        stop("Sélecteur de groupe MUAC absent")

      res <- zsd()
      if (is.null(res) || !all(c("WHZ_calc", "HAZ_calc", "WAZ_calc") %in% names(res))) {
        stop("zs_data non alimenté après run_zscore")
      }
      cat("zs_data      :", nrow(res), "lignes |",
          sum(!is.na(res$WHZ_calc)), "WHZ valides\n")
      if (!all(c("WHZ_calc", "HAZ_calc", "WAZ_calc") %in% names(raw()))) {
        stop("injection WHZ_calc/HAZ_calc/WAZ_calc absente de raw_data")
      }
      cat("raw_data     : injection OK (n =", nrow(raw()), ")\n")

      # ── 6 sorties UI dynamiques ──────────────────────────────────────────
      ui_out <- c("zs_col_poids_ui", "zs_col_taille_ui", "zs_col_mesure_ui",
                  "zs_col_age_ui", "zs_col_sexe_ui", "zs_muac_group_ui")
      for (nm in ui_out) expect_out(nm)
      if (!grepl('id="proxy1-zs_col_poids"',
                  paste(as.character(output$zs_col_poids_ui), collapse = ""),
                  fixed = TRUE))
        stop("Sélecteur de poids non rendu")

      # ── 8 tableaux DT ────────────────────────────────────────────────────
      dt_out <- c("zs_resume_table", "zs_class_table", "zs_sex_table",
                  "zs_data_table", "zs_flags_table", "zs_quality_criteria_dt",
                  "zs_muac_table", "zs_age_table")
      for (nm in dt_out) expect_out(nm, "json")

      # ── 18 graphiques Plotly ─────────────────────────────────────────────
      plot_out <- c("zs_dist_whz", "zs_dist_haz", "zs_dist_waz",
                    "zs_donut_gam", "zs_donut_retard", "zs_donut_insuf",
                    "zs_stacked_bar", "zs_sex_whz", "zs_sex_haz", "zs_sex_waz",
                    "zs_spark_gam", "zs_spark_haz", "zs_spark_waz",
                    "zs_muac_dist", "zs_muac_donut", "zs_muac_by_group",
                    "zs_muac_vs_whz_plot", "zs_age_boxplot")
      for (nm in plot_out) expect_out(nm, "json")

      # ── 6 sorties HTML / cartes / rapports ───────────────────────────────
      ui_content <- c("zs_flags_summary", "zs_expert_cards",
                      "zs_quality_expert_dashboard", "zs_rapport_text",
                      "zs_muac_kpi_row", "zs_muac_vs_whz_panel")
      for (nm in ui_content) expect_out(nm)
      if (!grepl("proxy1-zs_muac_vs_whz_plot",
                 paste(as.character(output$zs_muac_vs_whz_panel), collapse = ""),
                 fixed = TRUE))
        stop("Panneau MUAC vs WHZ sans graphique")

      # ── 4 exports réels ─────────────────────────────────────────────────
      p_csv <- expect_out("zs_dl_data", "character")
      if (!file.exists(p_csv) || file.info(p_csv)$size == 0)
        stop("Export CSV Z-scores absent")
      csv <- utils::read.csv(p_csv, check.names = FALSE)
      if (nrow(csv) != n || !all(c("WHZ_calc", "HAZ_calc", "WAZ_calc") %in% names(csv)))
        stop("Export CSV Z-scores incorrect")

      p_xlsx <- expect_out("zs_dl_xlsx", "character")
      if (!file.exists(p_xlsx) || file.info(p_xlsx)$size == 0)
        stop("Export Excel Z-scores absent")
      feuilles <- readxl::excel_sheets(p_xlsx)
      if (!all(c("Z-scores", "Résumé") %in% feuilles))
        stop("Feuilles Excel manquantes : ", paste(feuilles, collapse = ", "))

      p_md <- expect_out("zs_dl_rapport", "character")
      if (!file.exists(p_md) || file.info(p_md)$size == 0)
        stop("Rapport Markdown absent")
      md <- paste(readLines(p_md, warn = FALSE), collapse = "\n")
      if (!grepl("Z-score", md, fixed = TRUE))
        stop("Rapport Markdown sans contenu Z-scores")

      p_pdf <- expect_out("zs_dl_rapport_pdf", "character")
      if (!file.exists(p_pdf) || file.info(p_pdf)$size == 0)
        stop("Rapport PDF (ou repli Markdown) absent")

      cat("sorties UI     :", length(ui_out), "sélecteurs rendus\n")
      cat("tableaux DT    :", length(dt_out), "tableaux JSON\n")
      cat("graphiques     :", length(plot_out), "Plotly JSON\n")
      cat("cartes/rapports:", length(ui_content), "sorties HTML\n")
      cat("exports        :", nrow(csv), "lignes CSV |", length(feuilles),
          "feuilles Excel | Markdown | PDF\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_ZSCORE_FAIL:", paste(conditionMessage(e), collapse = " | "), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_ZSCORE_OK | 42 sorties, 4 exports réels\n") else quit(status = 1)
