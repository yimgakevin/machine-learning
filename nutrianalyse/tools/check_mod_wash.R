# Vérifie le module WASH en isolation : dix sélecteurs dynamiques, échelle JMP,
# plan de sondage, prévalences par strate, diffusion et exports réels.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(mod_wash_ui("wash"))
ids <- c(
  "wash-wash_source_ui", "wash-wash_time_ui", "wash-wash_qty_ui",
  "wash-wash_treat_ui", "wash-wash_latrine_ui", "wash-wash_shared_ui",
  "wash-wash_oda_ui", "wash-wash_hw_ui", "wash-wash_soap_ui",
  "wash-wash_hwsoap_ui", "wash-wash_strat_ui",
  "wash-wash_use_design", "wash-wash_cluster_ui", "wash-wash_strata_ui",
  "wash-wash_weights_ui", "wash-run_wash", "wash-wash_tabs", "wash-wash_kpi",
  "wash-wash_ladder_plot", "wash-wash_sources_table",
  "wash-wash_treatment_table", "wash-wash_expert_note",
  "wash-wash_expert_table", "wash-wash_expert_plot", "wash-wash_test_table",
  "wash-wash_quality_note", "wash-wash_quality_table", "wash-wash_mask_small",
  "wash-wash_dl_csv", "wash-wash_dl_xlsx", "wash-wash_export_info"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_WASH_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_WASH_UI_OK |", length(ids), "IDs namespacés\n")

ui_text <- function(x) {
  if (is.list(x) && !is.null(x$html)) x <- x$html
  paste(as.character(x), collapse = "")
}

set.seed(67)
region <- rep(c("Nord", "Sud", "Est", "Petit"), c(45, 45, 30, 8))
n <- length(region)
bern <- function(p) ifelse(runif(n) < p, "oui", "non")
p_water <- c(Nord = 0.90, Sud = 0.76, Est = 0.62, Petit = 0.55)[region]
water_source <- ifelse(
  runif(n) < p_water,
  sample(c("Robinet", "Forage/pompe", "Puits protégé"), n, replace = TRUE),
  sample(c("Rivière", "Source non protégée"), n, replace = TRUE)
)
d <- data.frame(
  region = region,
  cluster = paste0(region, "-C", ((seq_len(n) - 1) %% 3) + 1),
  poids_echantillon = round(runif(n, 0.6, 1.8), 2),
  water_source = water_source,
  water_time_min = sample(5:60, n, replace = TRUE),
  water_quantity_lpp = sample(8:25, n, replace = TRUE),
  water_treatment = ifelse(runif(n) < 0.45, "Chloration", "Aucun"),
  latrine_type = ifelse(runif(n) < 0.55, "Latrine améliorée ventilée",
                        "Latrine traditionnelle"),
  latrine_shared = ifelse(runif(n) < c(Nord = 0.20, Sud = 0.30, Est = 0.35,
                                       Petit = 0.50)[region], "oui", "non"),
  open_defecation = bern(c(Nord = 0.10, Sud = 0.20, Est = 0.28, Petit = 0.40)[region]),
  handwashing_facility = bern(c(Nord = 0.85, Sud = 0.75, Est = 0.65, Petit = 0.55)[region]),
  soap_available = bern(c(Nord = 0.80, Sud = 0.70, Est = 0.60, Petit = 0.50)[region]),
  handwash_soap = bern(c(Nord = 0.70, Sud = 0.60, Est = 0.55, Petit = 0.45)[region]),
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
  # ── Scénario A : Wilson, stratification région, masquage actif ────────────
  shiny::testServer(
    mod_wash_server,
    args = list(df_f = shiny::reactive(d)),
    {
      session$flushReact()
      selecteurs <- list(
        wash_source_ui  = c("wash_source", "water_source"),
        wash_time_ui    = c("wash_time", "water_time_min"),
        wash_qty_ui     = c("wash_qty", "water_quantity_lpp"),
        wash_treat_ui   = c("wash_treat", "water_treatment"),
        wash_latrine_ui = c("wash_latrine", "latrine_type"),
        wash_shared_ui  = c("wash_shared", "latrine_shared"),
        wash_oda_ui     = c("wash_oda", "open_defecation"),
        wash_hw_ui      = c("wash_hw", "handwashing_facility"),
        wash_soap_ui    = c("wash_soap", "soap_available"),
        wash_hwsoap_ui  = c("wash_hwsoap", "handwash_soap")
      )
      for (nm in names(selecteurs)) {
        txt <- ui_text(expect_out(output, nm))
        id <- paste0('id="proxy1-', selecteurs[[nm]][1], '"')
        if (!grepl(id, txt, fixed = TRUE))
          stop("Sélecteur non namespacé : ", nm)
        if (!grepl(selecteurs[[nm]][2], txt, fixed = TRUE))
          stop("Colonne attendue absente de ", nm, " : ", selecteurs[[nm]][2])
      }

      strat <- ui_text(expect_out(output, "wash_strat_ui"))
      if (!grepl('id="proxy1-wash_strat"', strat, fixed = TRUE))
        stop("Sélecteur de stratification non namespacé")
      if (!grepl("region", strat, fixed = TRUE))
        stop("Colonne région absente du sélecteur de stratification")

      for (nm in c("wash_cluster_ui", "wash_strata_ui", "wash_weights_ui"))
        expect_out(output, nm)
      cl <- ui_text(expect_out(output, "wash_cluster_ui"))
      st <- ui_text(expect_out(output, "wash_strata_ui"))
      wt <- ui_text(expect_out(output, "wash_weights_ui"))
      if (!grepl('id="proxy1-wash_cluster"', cl, fixed = TRUE) ||
          !grepl("cluster", cl, fixed = TRUE))
        stop("Sélecteur de grappe incomplet")
      if (!grepl('id="proxy1-wash_strata"', st, fixed = TRUE) ||
          !grepl("region", st, fixed = TRUE))
        stop("Sélecteur de strates incomplet")
      if (!grepl('id="proxy1-wash_weights"', wt, fixed = TRUE) ||
          !grepl("poids_echantillon", wt, fixed = TRUE))
        stop("Sélecteur de poids incomplet")

      session$setInputs(
        wash_source = "water_source",
        wash_time = "water_time_min",
        wash_qty = "water_quantity_lpp",
        wash_treat = "water_treatment",
        wash_latrine = "latrine_type",
        wash_shared = "latrine_shared",
        wash_oda = "open_defecation",
        wash_hw = "handwashing_facility",
        wash_soap = "soap_available",
        wash_hwsoap = "handwash_soap",
        wash_strat = "region",
        wash_use_design = FALSE,
        wash_mask_small = TRUE,
        run_wash = 1
      )
      session$flushReact()

      kpi <- ui_text(expect_out(output, "wash_kpi"))
      for (motif in c("Eau améliorée", "Eau ≤ 30 min", "Eau ≥ 15 L/p/j",
                      "Assainissement amélioré", "Lavage mains + savon", "DAL")) {
        if (!grepl(motif, kpi, fixed = TRUE))
          stop("Carte KPI absente : ", motif)
      }

      ladder <- expect_out(output, "wash_ladder_plot")
      if (!is.list(ladder) || length(ladder) == 0)
        stop("Échelle JMP vide")
      expect_out(output, "wash_sources_table", "json")
      expect_out(output, "wash_treatment_table", "json")

      note <- ui_text(expect_out(output, "wash_expert_note"))
      for (motif in c("Méthode", "Wilson", "strate : region")) {
        if (!grepl(motif, note, fixed = TRUE))
          stop("Note experte incomplète : ", motif)
      }
      expect_out(output, "wash_expert_table", "json")
      expect_out(output, "wash_expert_plot", "json")
      expect_out(output, "wash_test_table", "json")

      qual_note <- ui_text(expect_out(output, "wash_quality_note"))
      if (!grepl("Complétude", qual_note, fixed = TRUE))
        stop("Note de qualité incomplète")
      expect_out(output, "wash_quality_table", "json")

      info <- gsub("[[:space:]]+", " ", ui_text(expect_out(output, "wash_export_info")))
      if (!grepl("6 tableau(x)", info, fixed = TRUE))
        stop("Nombre de tableaux exportables inattendu : ", info)
      if (!grepl("activée", info, fixed = TRUE))
        stop("Règle de petits effectifs non signalée active")

      # ── Exports réels, masquage des petits effectifs ─────────────────────
      p_csv <- expect_out(output, "wash_dl_csv", "character")
      csv <- utils::read.csv(p_csv, check.names = FALSE, fileEncoding = "UTF-8")
      tables <- unique(csv$Table)
      for (t in c("Échelle JMP", "Sources", "Traitements", "Prévalences IC",
                  "Tests", "Qualité")) {
        if (!t %in% tables) stop("Tableau absent du CSV : ", t)
      }
      if (!any(csv$Groupe == "Petit", na.rm = TRUE))
        stop("Strate Petit absente du CSV")
      if (!any(grepl("n < 30", csv$Diffusion, fixed = TRUE)))
        stop("Masquage des petits effectifs non appliqué au CSV")

      p_xlsx <- expect_out(output, "wash_dl_xlsx", "character")
      sheets <- openxlsx::getSheetNames(p_xlsx)
      if (length(sheets) != 6 || !"Tests" %in% sheets)
        stop("Classeur Excel incomplet : ", paste(sheets, collapse = ", "))

      cat("scénario A      : Wilson | 4 strates | masquage actif\n")
      cat("sorties         : 10 sélecteurs, 1 strate, 3 contrôles de plan, 11 résultats\n")
      cat("exports         : CSV", nrow(csv), "lignes |", length(sheets),
          "feuilles Excel\n")
    }
  )

  # ── Scénario B : plan de sondage, estimation globale, masquage désactivé ──
  shiny::testServer(
    mod_wash_server,
    args = list(df_f = shiny::reactive(d)),
    {
      session$setInputs(
        wash_source = "water_source",
        wash_time = "water_time_min",
        wash_qty = "water_quantity_lpp",
        wash_treat = "water_treatment",
        wash_latrine = "latrine_type",
        wash_shared = "latrine_shared",
        wash_oda = "open_defecation",
        wash_hw = "handwashing_facility",
        wash_soap = "soap_available",
        wash_hwsoap = "handwash_soap",
        wash_strat = "",
        wash_use_design = TRUE,
        wash_cluster = "cluster",
        wash_strata = "region",
        wash_weights = "poids_echantillon",
        wash_mask_small = FALSE,
        run_wash = 1
      )
      session$flushReact()

      note <- ui_text(expect_out(output, "wash_expert_note"))
      for (motif in c("Design-based", "global")) {
        if (!grepl(motif, note, fixed = TRUE))
          stop("Note design-based incomplète : ", motif)
      }
      expect_out(output, "wash_expert_table", "json")
      expect_out(output, "wash_expert_plot", "json")

      info <- gsub("[[:space:]]+", " ", ui_text(expect_out(output, "wash_export_info")))
      if (!grepl("désactivée", info, fixed = TRUE))
        stop("Règle de petits effectifs non signalée inactive")

      p_csv <- expect_out(output, "wash_dl_csv", "character")
      csv <- utils::read.csv(p_csv, check.names = FALSE, fileEncoding = "UTF-8")
      if ("Diffusion" %in% names(csv))
        stop("Le masquage est resté actif malgré la case décochée")
      if (!any(grepl("Design-based", csv$Methode, fixed = TRUE)))
        stop("Méthode design-based absente de l'export")
      if (!any(!is.na(csv$DEFF)))
        stop("DEFF absent de l'export design-based")

      cat("scénario B      : design-based | global | masquage inactif\n")
      cat("export          :", nrow(csv), "lignes | DEFF calculé\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_WASH_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_WASH_OK | 31 IDs UI, 25 sorties, 2 exports réels\n") else quit(status = 1)
