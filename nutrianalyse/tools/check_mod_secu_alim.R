# Vérifie le module sécurité alimentaire en isolation.
# Trois scénarios : (1) FCS depuis les groupes + scores pré-calculés,
# (2) FCS pré-calculé + rCSI/HDDS/HHS depuis les composantes,
# (3) état vide (guide + graphiques d'attente).
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(mod_secu_alim_ui("secu_alim"))
ids <- c(
  "secu_alim-sa_mode", "secu_alim-run_sa",
  "secu_alim-sa_summary_cards", "secu_alim-sa_verdict",
  "secu_alim-sa_fcs_stats", "secu_alim-sa_fcs_hist",
  "secu_alim-sa_rcsi_stats", "secu_alim-sa_hdds_groups",
  "secu_alim-sa_hhs_stats", "secu_alim-sa_severity_plot",
  "secu_alim-sa_strat_table", "secu_alim-sa_ipc_kpi_cards",
  "secu_alim-sa_household_table", "secu_alim-sa_dl_csv_hh",
  "secu_alim-sa_dl_xlsx", "secu_alim-sa_dl_csv_summary",
  "secu_alim-sa_fcs_composition_bar", "secu_alim-sa_radar",
  "secu_alim-sa_rcsi_components_plot", "secu_alim-sa_ipc_phases_plot",
  "secu_alim-sa_ipc_by_group_plot", "secu_alim-sa_ipc_table",
  "secu_alim-sa_rounds_plot", "secu_alim-sa_rounds_table",
  "secu_alim-sa_lcsi_plot", "secu_alim-sa_fies_plot",
  "secu_alim-sa_mddw_plot", "secu_alim-sa_oms_reading",
  "secu_alim-sa_export_info", "secu_alim-sa_strat_ui"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_SECU_ALIM_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_SECU_ALIM_UI_OK |", length(ids), "IDs namespacés\n")

set.seed(21)
n <- 48
d <- data.frame(
  # Scores pré-calculés
  FCS = round(runif(n, 8, 90), 1),
  rCSI = round(runif(n, 0, 50), 1),
  HDDS = sample(0:12, n, replace = TRUE),
  HHS = sample(0:6, n, replace = TRUE),
  # FCS : 8 groupes de fréquence (0-7 j/sem)
  fcs_cereales = sample(0:7, n, replace = TRUE),
  fcs_legumineuses = sample(0:3, n, replace = TRUE),
  fcs_legumes = sample(0:5, n, replace = TRUE),
  fcs_fruits = sample(0:3, n, replace = TRUE),
  fcs_viande = sample(0:4, n, replace = TRUE),
  fcs_lait = sample(0:3, n, replace = TRUE),
  fcs_sucre = sample(0:7, n, replace = TRUE),
  fcs_huile = sample(0:7, n, replace = TRUE),
  # rCSI : 5 stratégies (0-7 j/sem)
  rcsi_pref = sample(0:4, n, replace = TRUE),
  rcsi_borrow = sample(0:3, n, replace = TRUE),
  rcsi_meal = sample(0:4, n, replace = TRUE),
  rcsi_portion = sample(0:3, n, replace = TRUE),
  rcsi_adult = sample(0:2, n, replace = TRUE),
  # HDDS : 6 groupes binaires
  hdds_g1 = rbinom(n, 1, 0.85),
  hdds_g2 = rbinom(n, 1, 0.65),
  hdds_g3 = rbinom(n, 1, 0.55),
  hdds_g4 = rbinom(n, 1, 0.45),
  hdds_g5 = rbinom(n, 1, 0.35),
  hdds_g6 = rbinom(n, 1, 0.25),
  # HHS : 3 questions (0-2)
  hhs_nofood = sample(0:2, n, replace = TRUE),
  hhs_sleep = sample(0:2, n, replace = TRUE),
  hhs_wholeday = sample(0:2, n, replace = TRUE),
  # LCSI : familles de stratégies
  lcsi_stress = rbinom(n, 1, 0.30),
  lcsi_crisis = rbinom(n, 1, 0.20),
  lcsi_emerg = rbinom(n, 1, 0.10),
  # FIES · MDD-W
  FIES = sample(0:8, n, replace = TRUE),
  MDDW = sample(c("oui", "non"), n, replace = TRUE),
  # Stratification · rounds
  region = rep(c("Nord", "Sud"), n / 2),
  sexe = rep(c("M", "F"), n / 2),
  survey_round = rep(c("R1", "R2"), each = n / 2),
  stringsAsFactors = FALSE
)

vars_num <- setdiff(names(d)[vapply(d, is.numeric, logical(1))], "survey_round")
vars_cat <- c("region", "sexe", "survey_round", "MDDW")

# ── Scénario 1 : FCS depuis les groupes, rCSI/HDDS/HHS pré-calculés ────────
ok1 <- tryCatch({
  shiny::testServer(
    mod_secu_alim_server,
    args = list(
      df_f = shiny::reactive(d),
      vars_cat = shiny::reactive(vars_cat),
      vars_num = shiny::reactive(vars_num)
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
        sa_mode = "all",
        sa_fcs_precalc = "",
        sa_fcs_cereales = "fcs_cereales",
        sa_fcs_legumineuses = "fcs_legumineuses",
        sa_fcs_legumes = "fcs_legumes",
        sa_fcs_fruits = "fcs_fruits",
        sa_fcs_viande = "fcs_viande",
        sa_fcs_lait = "fcs_lait",
        sa_fcs_sucre = "fcs_sucre",
        sa_fcs_huile = "fcs_huile",
        sa_rcsi_precalc = "rCSI",
        sa_rcsi_prefere = "rcsi_pref",
        sa_rcsi_emprunter = "rcsi_borrow",
        sa_rcsi_repas = "rcsi_meal",
        sa_rcsi_portions = "rcsi_portion",
        sa_rcsi_adultes = "rcsi_adult",
        sa_hdds_precalc = "HDDS",
        sa_hdds_cols = c("hdds_g1", "hdds_g2", "hdds_g3",
                         "hdds_g4", "hdds_g5", "hdds_g6"),
        sa_hhs_precalc = "HHS",
        sa_hhs_nofood = "hhs_nofood",
        sa_hhs_sleep = "hhs_sleep",
        sa_hhs_wholeday = "hhs_wholeday",
        sa_lcsi_stress = "lcsi_stress",
        sa_lcsi_crisis = "lcsi_crisis",
        sa_lcsi_emerg = "lcsi_emerg",
        sa_lcsi_class = "",
        sa_fies_col = "FIES",
        sa_mddw_col = "MDDW",
        sa_strat_var = "region",
        sa_ipc_group_var = "region",
        run_sa = 1
      )
      session$flushReact()

      # Réactifs internes : tous les indicateurs sont calculés
      if (is.null(sa_res$fcs) || is.null(sa_res$fcs$detail))
        stop("FCS depuis les groupes non calculé")
      if (length(sa_res$fcs$detail) != 8)
        stop("FCS : détail attendu sur 8 groupes, obtenu ",
             length(sa_res$fcs$detail))
      if (is.null(sa_res$rcsi) || is.null(sa_res$hdds) || is.null(sa_res$hhs))
        stop("Indicateurs core manquants")
      if (is.null(sa_res$lcsi) || is.null(sa_res$fies) || is.null(sa_res$mddw))
        stop("Indicateurs OMS manquants")
      if (length(sa_res$fcs$score) != n || length(sa_res$hhs$score) != n)
        stop("Longueur des scores incohérente")
      if (is.null(calc_fcs_composition(sa_res$fcs)))
        stop("Composition FCS vide")
      if (is.null(sa_severity_r()) || is.null(sa_verdict_r()))
        stop("Indice de sévérité ou verdict vide")
      phases <- .ipc_phases_r()
      if (is.null(phases) || length(phases) != n)
        stop("Phases IPC absentes ou de mauvaise longueur")
      hh <- sa_household_r()
      if (is.null(hh) || nrow(hh) != n)
        stop("Table ménages absente ou incomplète")
      frames <- sa_frames_r()
      if (length(frames) < 8 || !"Menages" %in% names(frames))
        stop("Feuilles d'export incomplètes : ", paste(names(frames), collapse = ", "))

      # UI dynamiques
      ui_ids <- c(
        "sa_fcs_precalc_ui", "sa_fcs_cereales_ui", "sa_fcs_legumineuses_ui",
        "sa_fcs_legumes_ui", "sa_fcs_fruits_ui", "sa_fcs_viande_ui",
        "sa_fcs_lait_ui", "sa_fcs_sucre_ui", "sa_fcs_huile_ui",
        "sa_rcsi_prefere_ui", "sa_rcsi_emprunter_ui", "sa_rcsi_repas_ui",
        "sa_rcsi_portions_ui", "sa_rcsi_adultes_ui", "sa_hdds_cols_ui",
        "sa_hhs_nofood_ui", "sa_hhs_sleep_ui", "sa_hhs_wholeday_ui",
        "sa_hdds_precalc_ui", "sa_rcsi_precalc_ui", "sa_hhs_precalc_ui",
        "sa_lcsi_class_ui", "sa_lcsi_stress_ui", "sa_lcsi_crisis_ui",
        "sa_lcsi_emerg_ui", "sa_fies_col_ui", "sa_mddw_col_ui", "sa_strat_ui"
      )
      for (nm in ui_ids) expect_out(nm)

      # Synthèse · FCS · rCSI · HDDS · HHS
      expect_out("sa_verdict")
      expect_out("sa_summary_cards")
      expect_out("sa_severity_plot", "json")
      expect_out("sa_synthesis_reading")
      expect_out("sa_synthesis_details")
      expect_out("sa_fcs_donut", "json")
      expect_out("sa_fcs_hist", "json")
      expect_out("sa_fcs_stats", "json")
      expect_out("sa_rcsi_donut", "json")
      expect_out("sa_rcsi_hist", "json")
      expect_out("sa_rcsi_stats", "json")
      expect_out("sa_hdds_donut", "json")
      expect_out("sa_hdds_hist", "json")
      expect_out("sa_hdds_groups", "json")
      expect_out("sa_hhs_donut", "json")
      expect_out("sa_hhs_hist", "json")
      expect_out("sa_hhs_stats", "json")
      expect_out("sa_strat_plot", "json")
      expect_out("sa_strat_table", "json")

      # Couche experte : composition · radar · composantes rCSI · IPC · rounds
      expect_out("sa_fcs_composition_bar", "json")
      expect_out("sa_fcs_composition_table", "json")
      expect_out("sa_radar", "json")
      expect_out("sa_rcsi_components_plot", "json")
      expect_out("sa_rcsi_components_table", "json")
      expect_out("sa_ipc_kpi_cards")
      expect_out("sa_ipc_phases_plot", "json")
      expect_out("sa_ipc_by_group_plot", "json")
      expect_out("sa_ipc_table", "json")
      expect_out("sa_rounds_plot", "json")
      expect_out("sa_rounds_table", "json")
      expect_out("sa_fcs_reading")
      expect_out("sa_rcsi_reading")
      expect_out("sa_hdds_reading")
      expect_out("sa_hhs_reading")
      expect_out("sa_fcs_comp_reading")
      expect_out("sa_rcsi_comp_reading")
      expect_out("sa_strat_reading")
      expect_out("sa_ipc_reading")
      expect_out("sa_rounds_reading")

      # Indicateurs OMS
      expect_out("sa_lcsi_plot", "json")
      expect_out("sa_lcsi_table", "json")
      expect_out("sa_fies_plot", "json")
      expect_out("sa_fies_table", "json")
      expect_out("sa_mddw_plot", "json")
      expect_out("sa_oms_reading")
      expect_out("sa_household_table", "json")
      expect_out("sa_export_info")

      # Exports réels (downloadHandler -> fichier temporaire)
      p_hh <- expect_out("sa_dl_csv_hh", "character")
      if (!file.exists(p_hh)) stop("Export ménages CSV absent")
      hh_csv <- utils::read.csv2(p_hh, fileEncoding = "UTF-8")
      if (nrow(hh_csv) != n) stop("Export ménages CSV : ", nrow(hh_csv), " lignes")
      p_hh2 <- expect_out("sa_dl_csv_hh2", "character")
      if (!file.exists(p_hh2)) stop("Second export ménages CSV absent")
      p_sum <- expect_out("sa_dl_csv_summary", "character")
      if (!file.exists(p_sum)) stop("Export synthèse CSV absent")
      p_xlsx <- expect_out("sa_dl_xlsx", "character")
      if (!file.exists(p_xlsx)) stop("Export Excel absent")
      sheets <- openxlsx::getSheetNames(p_xlsx)
      if (!all(c("FCS", "rCSI", "HDDS", "HHS", "Menages") %in% sheets))
        stop("Feuilles Excel manquantes : ", paste(sheets, collapse = ", "))

      cat("scénario 1        : FCS groupes, rCSI/HDDS/HHS pré-calculés\n")
      cat("indicateurs       :", paste(c("FCS", "rCSI", "HDDS", "HHS",
                                         "LCSI", "FIES", "MDD-W"), collapse = " · "), "\n")
      cat("exports           :", length(sheets), "feuille(s) Excel |",
          nrow(hh_csv), "ménages\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_SECU_ALIM_FAIL (scénario 1):", conditionMessage(e), "\n")
  FALSE
})

# ── Scénario 2 : FCS pré-calculé, rCSI/HDDS/HHS depuis les composantes ─────
ok2 <- if (ok1) tryCatch({
  shiny::testServer(
    mod_secu_alim_server,
    args = list(
      df_f = shiny::reactive(d),
      vars_cat = shiny::reactive(vars_cat),
      vars_num = shiny::reactive(vars_num)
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
        sa_mode = "all",
        sa_fcs_precalc = "FCS",
        sa_rcsi_precalc = "",
        sa_rcsi_prefere = "rcsi_pref",
        sa_rcsi_emprunter = "rcsi_borrow",
        sa_rcsi_repas = "rcsi_meal",
        sa_rcsi_portions = "rcsi_portion",
        sa_rcsi_adultes = "rcsi_adult",
        sa_hdds_precalc = "",
        sa_hdds_cols = c("hdds_g1", "hdds_g2", "hdds_g3",
                         "hdds_g4", "hdds_g5", "hdds_g6"),
        sa_hhs_precalc = "",
        sa_hhs_nofood = "hhs_nofood",
        sa_hhs_sleep = "hhs_sleep",
        sa_hhs_wholeday = "hhs_wholeday",
        sa_lcsi_stress = "lcsi_stress",
        sa_lcsi_crisis = "lcsi_crisis",
        sa_lcsi_emerg = "lcsi_emerg",
        sa_fies_col = "FIES",
        sa_mddw_col = "MDDW",
        sa_strat_var = "region",
        sa_ipc_group_var = "region",
        run_sa = 1
      )
      session$flushReact()

      if (is.null(sa_res$fcs) || length(sa_res$fcs$score) != n)
        stop("FCS pré-calculé non repris")
      if (is.null(sa_res$rcsi) || length(sa_res$rcsi$score) != n)
        stop("rCSI depuis les composantes non calculé")
      if (is.null(sa_res$hdds) || sa_res$hdds$n_groups_used != 6)
        stop("HDDS depuis les groupes non calculé (groupes : ",
             sa_res$hdds$n_groups_used %||% "NULL", ")")
      if (is.null(sa_res$hhs) || length(sa_res$hhs$score) != n)
        stop("HHS depuis les composantes non calculé")
      if (length(sa_res$fcs$score) != length(sa_res$rcsi$score))
        stop("Longueurs FCS/rCSI incohérentes")

      expect_out("sa_fcs_donut", "json")
      expect_out("sa_fcs_stats", "json")
      expect_out("sa_rcsi_components_table", "json")
      expect_out("sa_hdds_groups", "json")
      expect_out("sa_hhs_stats", "json")
      expect_out("sa_summary_cards")

      cat("scénario 2        : FCS pré-calculé, rCSI/HDDS/HHS composantes\n")
      cat("HDDS              :", sa_res$hdds$n_groups_used, "groupes\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_SECU_ALIM_FAIL (scénario 2):", conditionMessage(e), "\n")
  FALSE
}) else FALSE

# ── Scénario 3 : état vide (guide + graphiques d'attente) ──────────────────
ok3 <- if (ok1) tryCatch({
  shiny::testServer(
    mod_secu_alim_server,
    args = list(
      df_f = shiny::reactive(d),
      vars_cat = shiny::reactive(vars_cat),
      vars_num = shiny::reactive(vars_num)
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
      expect_out("sa_synthesis_details")
      expect_out("sa_severity_plot", "json")
      expect_out("sa_lcsi_plot", "json")
      expect_out("sa_fies_plot", "json")
      expect_out("sa_mddw_plot", "json")
      if (!is.null(output$sa_verdict))
        stop("Le verdict devrait rester vide sans calcul")
      cat("scénario 3        : état vide et guides OK\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_SECU_ALIM_FAIL (scénario 3):", conditionMessage(e), "\n")
  FALSE
}) else FALSE

if (ok1 && ok2 && ok3) {
  cat("CHECK_MOD_SECU_ALIM_OK | 3 scénarios, 79 sorties\n")
} else {
  quit(status = 1)
}
