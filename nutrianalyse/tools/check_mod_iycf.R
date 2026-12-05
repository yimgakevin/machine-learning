# Vérifie le module IYCF en isolation.
# Scénario A : sans design, tous les indicateurs, strate/équité/rounds.
# Scénario B : design de sondage (grappes, strates, poids) et autre focus.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(mod_iycf_ui("iycf"))
ids <- c(
  "iycf-iycf_age_ui", "iycf-iycf_bfstatus_ui", "iycf-iycf_use_design",
  "iycf-iycf_ebf_ui", "iycf-iycf_mdd_ui", "iycf-run_iycf", "iycf-iycf_tabs",
  "iycf-iycf_verdict", "iycf-iycf_kpi", "iycf-iycf_gauge", "iycf-iycf_summary_table",
  "iycf-iycf_quality_summary", "iycf-iycf_child_table", "iycf-iycf_dl_xlsx",
  "iycf-iycf_export_info", "iycf-iycf_dashboard_plot", "iycf-iycf_bf_cascade_plot",
  "iycf-iycf_diet_plot", "iycf-iycf_risk_plot", "iycf-iycf_gap_plot",
  "iycf-iycf_strat_plot", "iycf-iycf_rounds_plot", "iycf-iycf_equity_plot",
  "iycf-iycf_age_plot", "iycf-iycf_mapping_table", "iycf-iycf_dl_csv_summary",
  "iycf-iycf_dl_csv_child"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_IYCF_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_IYCF_UI_OK |", length(ids), "IDs namespacés\n")

set.seed(17)
n <- 80
d <- data.frame(
  child_id = sprintf("C%03d", seq_len(n)),
  age_mois = sample(0:59, n, replace = TRUE),
  ebf = sample(c("oui", "non"), n, replace = TRUE),
  cbf = sample(c("oui", "non"), n, replace = TRUE),
  eibf = sample(c("oui", "non"), n, replace = TRUE),
  isf = sample(c("oui", "non"), n, replace = TRUE),
  mdd = sample(c("oui", "non"), n, replace = TRUE),
  mmf = sample(c("oui", "non"), n, replace = TRUE),
  mad = sample(c("oui", "non"), n, replace = TRUE),
  fer = sample(c("oui", "non"), n, replace = TRUE),
  vit_a = sample(c("oui", "non"), n, replace = TRUE),
  cpn4 = sample(c("oui", "non"), n, replace = TRUE),
  biberon = sample(c("oui", "non"), n, replace = TRUE),
  boisson_sucree = sample(c("oui", "non"), n, replace = TRUE),
  ultra_transforme = sample(c("oui", "non"), n, replace = TRUE),
  zero_legume_fruit = sample(c("oui", "non"), n, replace = TRUE),
  cluster = rep(1:8, length.out = n),
  strata = rep(c("Nord", "Sud"), length.out = n),
  poids_echantillon = round(runif(n, 0.6, 1.8), 2),
  survey_round = rep(c("R1", "R2"), each = n / 2),
  region = rep(c("Nord", "Sud", "Est"), length.out = n),
  child_sex = rep(c("M", "F"), length.out = n),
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

mapping_inputs <- list(
  iycf_age = "age_mois", iycf_ebf = "ebf", iycf_cbf = "cbf",
  iycf_eibf = "eibf", iycf_isf = "isf", iycf_mdd = "mdd", iycf_mmf = "mmf",
  iycf_mad = "mad", iycf_iron = "fer", iycf_vita = "vit_a", iycf_anc = "cpn4",
  iycf_bottle = "biberon", iycf_sweet = "boisson_sucree",
  iycf_upt = "ultra_transforme", iycf_zvf = "zero_legume_fruit",
  iycf_cluster = "cluster", iycf_strata = "strata",
  iycf_weights = "poids_echantillon"
)

# ── Scénario A : sans design ───────────────────────────────────────────────
ok1 <- tryCatch({
  shiny::testServer(mod_iycf_server, args = list(df_f = shiny::reactive(d)), {
    do.call(session$setInputs, c(mapping_inputs, list(
      iycf_use_design = FALSE,
      iycf_stratvar = "region",
      iycf_equity_var = "region",
      run_iycf = 1
    )))
    session$setInputs(iycf_focus = "eibf")
    session$flushReact()

    r <- iycf_res()
    if (is.null(r) || r$n_indicators < 10)
      stop("Indicateurs IYCF insuffisants : ",
           if (is.null(r)) "NULL" else r$n_indicators)
    g <- iycf_gap_r()
    if (is.null(g) || nrow(g) == 0) stop("Table des écarts vide")
    if (is.null(iycf_verdict_r())) stop("Verdict vide")
    if (is.null(iycf_strat_r())) stop("Stratification vide pour eibf")
    if (is.null(iycf_rounds_r())) stop("Rounds vides pour eibf")
    e <- iycf_equity_r()
    if (is.null(e) || nrow(e) == 0) stop("Équité vide")
    child <- iycf_child_r()
    if (is.null(child) || nrow(child) != n) stop("Table enfants incomplète")
    frames <- iycf_frames_r()
    if (length(frames) < 10)
      stop("Feuilles d'export insuffisantes : ", paste(names(frames), collapse = ", "))
    if (!all(c("Synthese", "Enfants", "Verdict", "Definitions") %in% names(frames)))
      stop("Feuilles clés manquantes : ", paste(names(frames), collapse = ", "))

    # UI dynamiques (22)
    ui_ids <- c(
      "iycf_age_ui", "iycf_cluster_ui", "iycf_strata_ui", "iycf_weights_ui",
      "iycf_bfstatus_ui", "iycf_ebf_ui", "iycf_cbf_ui", "iycf_eibf_ui",
      "iycf_isf_ui", "iycf_mdd_ui", "iycf_mmf_ui", "iycf_mad_ui",
      "iycf_iron_ui", "iycf_bottle_ui", "iycf_sweet_ui", "iycf_upt_ui",
      "iycf_zvf_ui", "iycf_vita_ui", "iycf_anc_ui", "iycf_stratvar_ui",
      "iycf_equity_var_ui", "iycf_focus_ui"
    )
    for (nm in ui_ids) expect_out(output, nm)

    # Synthèse · allaitement · alimentation · risques · écarts
    expect_out(output, "iycf_kpi")
    expect_out(output, "iycf_summary_table", "json")
    expect_out(output, "iycf_verdict")
    expect_out(output, "iycf_gauge", "json")
    expect_out(output, "iycf_reading_synth")
    expect_out(output, "iycf_dashboard_plot")
    expect_out(output, "iycf_reading_dash")
    expect_out(output, "iycf_bf_cascade_plot")
    expect_out(output, "iycf_reading_bf")
    expect_out(output, "iycf_diet_plot", "json")
    expect_out(output, "iycf_reading_diet")
    expect_out(output, "iycf_risk_plot", "json")
    expect_out(output, "iycf_reading_risks")
    expect_out(output, "iycf_gap_plot", "json")
    expect_out(output, "iycf_gap_table", "json")
    expect_out(output, "iycf_reading_gaps")

    # Strate · rounds · qualité · âge · équité
    expect_out(output, "iycf_strat_plot", "json")
    expect_out(output, "iycf_strat_table", "json")
    expect_out(output, "iycf_strat_test_out")
    expect_out(output, "iycf_reading_strat")
    expect_out(output, "iycf_rounds_plot", "json")
    expect_out(output, "iycf_rounds_table", "json")
    expect_out(output, "iycf_reading_rounds")
    expect_out(output, "iycf_quality_summary")
    expect_out(output, "iycf_quality_controls", "json")
    expect_out(output, "iycf_quality_indicators", "json")
    expect_out(output, "iycf_mapping_table", "json")
    expect_out(output, "iycf_reading_quality")
    expect_out(output, "iycf_age_plot")
    expect_out(output, "iycf_age_table", "json")
    expect_out(output, "iycf_reading_age")
    expect_out(output, "iycf_equity_plot", "json")
    expect_out(output, "iycf_equity_table", "json")
    expect_out(output, "iycf_reading_equity")

    # Enfants · exports réels
    expect_out(output, "iycf_child_table", "json")
    expect_out(output, "iycf_export_info")
    p_xlsx <- expect_out(output, "iycf_dl_xlsx", "character")
    if (!file.exists(p_xlsx)) stop("Export Excel absent")
    sheets <- openxlsx::getSheetNames(p_xlsx)
    if (!all(c("Synthese", "Enfants", "Verdict") %in% sheets))
      stop("Feuilles Excel manquantes : ", paste(sheets, collapse = ", "))
    p_child <- expect_out(output, "iycf_dl_csv_child", "character")
    if (!file.exists(p_child)) stop("Export enfants CSV absent")
    child_csv <- utils::read.csv2(p_child, fileEncoding = "UTF-8")
    if (nrow(child_csv) != n) stop("Export enfants CSV : ", nrow(child_csv), " lignes")
    p_sum <- expect_out(output, "iycf_dl_csv_summary", "character")
    if (!file.exists(p_sum)) stop("Export synthèse CSV absent")

    cat("scénario A        : sans design | focus eibf\n")
    cat("indicateurs       :", r$n_indicators, "| enfants :", r$n_children, "\n")
    cat("exports           :", length(sheets), "feuille(s) Excel |",
        nrow(child_csv), "enfants\n")
  })
  TRUE
}, error = function(e) {
  cat("MOD_IYCF_FAIL (scénario A):", conditionMessage(e), "\n")
  FALSE
})

# ── Scénario B : design de sondage ─────────────────────────────────────────
ok2 <- if (ok1) tryCatch({
  shiny::testServer(mod_iycf_server, args = list(df_f = shiny::reactive(d)), {
    do.call(session$setInputs, c(mapping_inputs, list(
      iycf_use_design = TRUE,
      iycf_stratvar = "child_sex",
      iycf_equity_var = "child_sex",
      run_iycf = 1
    )))
    session$setInputs(iycf_focus = "mdd")
    session$flushReact()

    r <- iycf_res()
    if (is.null(r) || is.null(r$design_info) || !isTRUE(r$design_info$enabled))
      stop("Design de sondage non activé")
    if (r$n_indicators < 10) stop("Indicateurs insuffisants avec design")
    if (is.null(r$quality) || is.null(r$quality$child))
      stop("Contrôles qualité absents avec design")
    s <- iycf_strat_r()
    if (is.null(s)) stop("Stratification vide pour mdd/child_sex")
    rt <- iycf_rounds_r()
    if (is.null(rt)) stop("Rounds vides pour mdd")
    if (nrow(iycf_equity_r()) == 0) stop("Équité vide avec design")

    expect_out(output, "iycf_kpi")
    expect_out(output, "iycf_gauge", "json")
    expect_out(output, "iycf_quality_summary")
    expect_out(output, "iycf_quality_controls", "json")
    expect_out(output, "iycf_strat_table", "json")
    expect_out(output, "iycf_rounds_table", "json")
    expect_out(output, "iycf_equity_table", "json")
    expect_out(output, "iycf_export_info")

    cat("scénario B        : design activé | focus mdd\n")
    cat("design            :", r$design_info$method %||% "survey", "|",
        r$design_info$n_design, "lignes couvertes\n")
  })
  TRUE
}, error = function(e) {
  cat("MOD_IYCF_FAIL (scénario B):", conditionMessage(e), "\n")
  FALSE
}) else FALSE

if (ok1 && ok2) {
  cat("CHECK_MOD_IYCF_OK | 2 scénarios, 61 sorties\n")
} else {
  quit(status = 1)
}
