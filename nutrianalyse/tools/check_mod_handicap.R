# Vérifie le module Handicap en isolation : six domaines Washington Group, seuil,
# radar, sévérité, prévalences par strate, diffusion et exports réels.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(mod_handicap_ui("handicap"))
ids <- c(
  "handicap-wg_voir_ui", "handicap-wg_entendre_ui", "handicap-wg_marcher_ui",
  "handicap-wg_memoire_ui", "handicap-wg_soins_ui", "handicap-wg_comm_ui",
  "handicap-wg_threshold", "handicap-wg_strat_ui",
  "handicap-wg_use_design", "handicap-wg_cluster_ui",
  "handicap-wg_strata_ui", "handicap-wg_weights_ui", "handicap-run_wg",
  "handicap-wg_tabs", "handicap-wg_kpi", "handicap-wg_domain_table",
  "handicap-wg_domain_plot", "handicap-wg_severity_plot",
  "handicap-wg_expert_note", "handicap-wg_expert_table",
  "handicap-wg_expert_plot", "handicap-wg_test_table",
  "handicap-wg_quality_note", "handicap-wg_quality_table",
  "handicap-wg_mask_small", "handicap-wg_dl_csv", "handicap-wg_dl_xlsx",
  "handicap-wg_export_info"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_HANDICAP_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_HANDICAP_UI_OK |", length(ids), "IDs namespacés\n")

ui_text <- function(x) {
  if (is.list(x) && !is.null(x$html)) x <- x$html
  paste(as.character(x), collapse = "")
}

set.seed(71)
region <- rep(c("Nord", "Sud", "Est", "Petit"), c(45, 45, 30, 8))
n <- length(region)
p_sev <- c(Nord = 0.08, Sud = 0.12, Est = 0.16, Petit = 0.22)[region]
wg_col <- function(sev) {
  u <- runif(n)
  ifelse(u < sev, ifelse(runif(n) < 0.75, 3, 4), sample(1:2, n, replace = TRUE))
}
d <- data.frame(
  handicap_voir = wg_col(p_sev),
  handicap_entendre = wg_col(p_sev * 0.9),
  handicap_marcher = wg_col(p_sev * 1.1),
  handicap_memoire = wg_col(p_sev * 0.8),
  handicap_soins_personnels = wg_col(p_sev * 0.6),
  handicap_communication = wg_col(p_sev * 0.7),
  region = region,
  cluster = paste0(region, "-C", ((seq_len(n) - 1) %% 3) + 1),
  poids_echantillon = round(runif(n, 0.6, 1.8), 2),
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
    mod_handicap_server,
    args = list(df_f = shiny::reactive(d)),
    {
      session$flushReact()
      selecteurs <- list(
        wg_voir_ui     = c("wg_voir", "handicap_voir"),
        wg_entendre_ui = c("wg_entendre", "handicap_entendre"),
        wg_marcher_ui  = c("wg_marcher", "handicap_marcher"),
        wg_memoire_ui  = c("wg_memoire", "handicap_memoire"),
        wg_soins_ui    = c("wg_soins", "handicap_soins_personnels"),
        wg_comm_ui     = c("wg_comm", "handicap_communication")
      )
      for (nm in names(selecteurs)) {
        txt <- ui_text(expect_out(output, nm))
        id <- paste0('id="proxy1-', selecteurs[[nm]][1], '"')
        if (!grepl(id, txt, fixed = TRUE))
          stop("Sélecteur non namespacé : ", nm)
        if (!grepl(selecteurs[[nm]][2], txt, fixed = TRUE))
          stop("Colonne attendue absente de ", nm, " : ", selecteurs[[nm]][2])
      }

      strat <- ui_text(expect_out(output, "wg_strat_ui"))
      if (!grepl('id="proxy1-wg_strat"', strat, fixed = TRUE))
        stop("Sélecteur de stratification non namespacé")
      if (!grepl("region", strat, fixed = TRUE))
        stop("Colonne région absente du sélecteur de stratification")

      for (nm in c("wg_cluster_ui", "wg_strata_ui", "wg_weights_ui"))
        expect_out(output, nm)
      cl <- ui_text(expect_out(output, "wg_cluster_ui"))
      st <- ui_text(expect_out(output, "wg_strata_ui"))
      wt <- ui_text(expect_out(output, "wg_weights_ui"))
      if (!grepl('id="proxy1-wg_cluster"', cl, fixed = TRUE) ||
          !grepl("cluster", cl, fixed = TRUE))
        stop("Sélecteur de grappe incomplet")
      if (!grepl('id="proxy1-wg_strata"', st, fixed = TRUE) ||
          !grepl("region", st, fixed = TRUE))
        stop("Sélecteur de strates incomplet")
      if (!grepl('id="proxy1-wg_weights"', wt, fixed = TRUE) ||
          !grepl("poids_echantillon", wt, fixed = TRUE))
        stop("Sélecteur de poids incomplet")

      session$setInputs(
        wg_voir = "handicap_voir",
        wg_entendre = "handicap_entendre",
        wg_marcher = "handicap_marcher",
        wg_memoire = "handicap_memoire",
        wg_soins = "handicap_soins_personnels",
        wg_comm = "handicap_communication",
        wg_threshold = 3,
        wg_strat = "region",
        wg_use_design = FALSE,
        wg_mask_small = TRUE,
        run_wg = 1
      )
      session$flushReact()

      kpi <- ui_text(expect_out(output, "wg_kpi"))
      for (motif in c("Prévalence du handicap", "Personnes avec handicap",
                      "6 domaines", "Beaucoup de difficultés")) {
        if (!grepl(motif, kpi, fixed = TRUE))
          stop("Carte KPI absente : ", motif)
      }

      expect_out(output, "wg_domain_table", "json")
      radar <- expect_out(output, "wg_domain_plot")
      if (!is.list(radar) || length(radar) == 0)
        stop("Radar des domaines vide")
      severite <- expect_out(output, "wg_severity_plot")
      if (!is.list(severite) || length(severite) == 0)
        stop("Graphique de sévérité vide")

      note <- gsub("[[:space:]]+", " ", ui_text(expect_out(output, "wg_expert_note")))
      for (motif in c("Méthode", "Wilson", "strate : region", "seuil : 3")) {
        if (!grepl(motif, note, fixed = TRUE))
          stop("Note experte incomplète : ", motif)
      }
      expect_out(output, "wg_expert_table", "json")
      expect_out(output, "wg_expert_plot", "json")
      expect_out(output, "wg_test_table", "json")

      qual_note <- ui_text(expect_out(output, "wg_quality_note"))
      if (!grepl("Distribution des scores WG", qual_note, fixed = TRUE))
        stop("Note de qualité incomplète")
      expect_out(output, "wg_quality_table", "json")

      info <- gsub("[[:space:]]+", " ", ui_text(expect_out(output, "wg_export_info")))
      if (!grepl("4 tableau(x)", info, fixed = TRUE))
        stop("Nombre de tableaux exportables inattendu : ", info)
      if (!grepl("activée", info, fixed = TRUE))
        stop("Règle de petits effectifs non signalée active")

      # ── Exports réels, masquage des petits effectifs ─────────────────────
      p_csv <- expect_out(output, "wg_dl_csv", "character")
      csv <- utils::read.csv(p_csv, check.names = FALSE, fileEncoding = "UTF-8")
      tables <- unique(csv$Table)
      for (t in c("Domaines", "Prévalences IC", "Tests", "Qualité")) {
        if (!t %in% tables) stop("Tableau absent du CSV : ", t)
      }
      if (!any(csv$Groupe == "Petit", na.rm = TRUE))
        stop("Strate Petit absente du CSV")
      if (!any(grepl("n < 30", csv$Diffusion, fixed = TRUE)))
        stop("Masquage des petits effectifs non appliqué au CSV")

      p_xlsx <- expect_out(output, "wg_dl_xlsx", "character")
      sheets <- openxlsx::getSheetNames(p_xlsx)
      if (length(sheets) != 4 || !"Tests" %in% sheets)
        stop("Classeur Excel incomplet : ", paste(sheets, collapse = ", "))

      cat("scénario A      : Wilson | 4 strates | masquage actif\n")
      cat("sorties         : 6 domaines, 1 seuil, 1 strate, 3 contrôles de plan, 9 résultats\n")
      cat("exports         : CSV", nrow(csv), "lignes |", length(sheets),
          "feuilles Excel\n")
    }
  )

  # ── Scénario B : plan de sondage, estimation globale, masquage désactivé ──
  shiny::testServer(
    mod_handicap_server,
    args = list(df_f = shiny::reactive(d)),
    {
      session$setInputs(
        wg_voir = "handicap_voir",
        wg_entendre = "handicap_entendre",
        wg_marcher = "handicap_marcher",
        wg_memoire = "handicap_memoire",
        wg_soins = "handicap_soins_personnels",
        wg_comm = "handicap_communication",
        wg_threshold = 3,
        wg_strat = "",
        wg_use_design = TRUE,
        wg_cluster = "cluster",
        wg_strata = "region",
        wg_weights = "poids_echantillon",
        wg_mask_small = FALSE,
        run_wg = 1
      )
      session$flushReact()

      note <- gsub("[[:space:]]+", " ", ui_text(expect_out(output, "wg_expert_note")))
      for (motif in c("Design-based", "global", "seuil : 3")) {
        if (!grepl(motif, note, fixed = TRUE))
          stop("Note design-based incomplète : ", motif)
      }
      expect_out(output, "wg_expert_table", "json")
      expect_out(output, "wg_expert_plot", "json")

      info <- gsub("[[:space:]]+", " ", ui_text(expect_out(output, "wg_export_info")))
      if (!grepl("3 tableau(x)", info, fixed = TRUE))
        stop("Nombre de tableaux design inattendu : ", info)
      if (!grepl("désactivée", info, fixed = TRUE))
        stop("Règle de petits effectifs non signalée inactive")

      p_csv <- expect_out(output, "wg_dl_csv", "character")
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
  cat("MOD_HANDICAP_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_HANDICAP_OK | 28 IDs UI, 20 sorties, 2 exports réels\n") else quit(status = 1)
