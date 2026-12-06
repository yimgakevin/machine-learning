# Vérifie le module Paludisme en isolation : huit sélecteurs dynamiques, plan de
# sondage, prévalences par strate, diffusion des petits effectifs et exports réels.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(mod_paludisme_ui("paludisme"))
ids <- c(
  "paludisme-palu_poss_ui", "paludisme-palu_use_ui", "paludisme-palu_access_ui",
  "paludisme-palu_nb_nets_ui", "paludisme-palu_hh_size_ui", "paludisme-palu_tdr_ui",
  "paludisme-palu_fever_ui", "paludisme-palu_strat_ui",
  "paludisme-palu_use_design", "paludisme-palu_cluster_ui",
  "paludisme-palu_strata_ui", "paludisme-palu_weights_ui",
  "paludisme-run_palu", "paludisme-palu_tabs", "paludisme-palu_kpi",
  "paludisme-palu_cascade_plot", "paludisme-palu_by_fever",
  "paludisme-palu_by_group", "paludisme-palu_expert_note",
  "paludisme-palu_expert_table", "paludisme-palu_expert_plot",
  "paludisme-palu_test_table", "paludisme-palu_quality_note",
  "paludisme-palu_quality_table", "paludisme-palu_mask_small",
  "paludisme-palu_dl_csv", "paludisme-palu_dl_xlsx",
  "paludisme-palu_export_info"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_PALUDISME_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_PALUDISME_UI_OK |", length(ids), "IDs namespacés\n")

ui_text <- function(x) {
  if (is.list(x) && !is.null(x$html)) x <- x$html
  paste(as.character(x), collapse = "")
}

set.seed(41)
region <- rep(c("Nord", "Sud", "Est", "Petit"), c(45, 45, 30, 8))
n <- length(region)
p_poss <- c(Nord = 0.86, Sud = 0.74, Est = 0.63, Petit = 0.55)[region]
p_tdr  <- c(Nord = 0.22, Sud = 0.14, Est = 0.30, Petit = 0.45)[region]
llin_possession <- ifelse(runif(n) < p_poss, "oui", "non")
llin_acces      <- ifelse(runif(n) < p_poss * 0.80, "oui", "non")
llin_utilisation <- ifelse(runif(n) < p_poss * 0.65, "oui", "non")
tdr_malaria <- ifelse(runif(n) < p_tdr, "positif", "negatif")
fievre <- ifelse(
  runif(n) < ifelse(tdr_malaria == "positif", 0.65, 0.22), "oui", "non"
)
d <- data.frame(
  llin_possession = llin_possession,
  llin_utilisation = llin_utilisation,
  llin_acces = llin_acces,
  nb_moustiquaires = sample(0:3, n, replace = TRUE),
  taille_menage = sample(2:8, n, replace = TRUE),
  tdr_malaria = tdr_malaria,
  fievre = fievre,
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
    mod_paludisme_server,
    args = list(df_f = shiny::reactive(d)),
    {
      session$flushReact()
      selecteurs <- list(
        palu_poss_ui    = c("palu_poss", "llin_possession"),
        palu_use_ui     = c("palu_use", "llin_utilisation"),
        palu_access_ui  = c("palu_access", "llin_acces"),
        palu_nb_nets_ui = c("palu_nb_nets", "nb_moustiquaires"),
        palu_hh_size_ui = c("palu_hh_size", "taille_menage"),
        palu_tdr_ui     = c("palu_tdr", "tdr_malaria"),
        palu_fever_ui   = c("palu_fever", "fievre"),
        palu_strat_ui   = c("palu_strat", "region")
      )
      for (nm in names(selecteurs)) {
        txt <- ui_text(expect_out(output, nm))
        id <- paste0('id="proxy1-', selecteurs[[nm]][1], '"')
        if (!grepl(id, txt, fixed = TRUE))
          stop("Sélecteur non namespacé : ", nm)
        if (!grepl(selecteurs[[nm]][2], txt, fixed = TRUE))
          stop("Colonne attendue absente de ", nm, " : ", selecteurs[[nm]][2])
      }

      for (nm in c("palu_cluster_ui", "palu_strata_ui", "palu_weights_ui"))
        expect_out(output, nm)
      cl <- ui_text(expect_out(output, "palu_cluster_ui"))
      st <- ui_text(expect_out(output, "palu_strata_ui"))
      wt <- ui_text(expect_out(output, "palu_weights_ui"))
      if (!grepl('id="proxy1-palu_cluster"', cl, fixed = TRUE) ||
          !grepl("cluster", cl, fixed = TRUE))
        stop("Sélecteur de grappe incomplet")
      if (!grepl('id="proxy1-palu_strata"', st, fixed = TRUE) ||
          !grepl("region", st, fixed = TRUE))
        stop("Sélecteur de strates incomplet")
      if (!grepl('id="proxy1-palu_weights"', wt, fixed = TRUE) ||
          !grepl("poids_echantillon", wt, fixed = TRUE))
        stop("Sélecteur de poids incomplet")

      session$setInputs(
        palu_poss = "llin_possession",
        palu_use = "llin_utilisation",
        palu_access = "llin_acces",
        palu_nb_nets = "nb_moustiquaires",
        palu_hh_size = "taille_menage",
        palu_tdr = "tdr_malaria",
        palu_fever = "fievre",
        palu_strat = "region",
        palu_use_design = FALSE,
        palu_mask_small = TRUE,
        run_palu = 1
      )
      session$flushReact()

      kpi <- ui_text(expect_out(output, "palu_kpi"))
      for (motif in c("Prévalence paludisme (TDR+)", "LLIN Possession",
                      "LLIN Utilisation", "LLIN Accès")) {
        if (!grepl(motif, kpi, fixed = TRUE))
          stop("Carte KPI absente : ", motif)
      }

      cascade <- expect_out(output, "palu_cascade_plot")
      if (!is.list(cascade) || length(cascade) == 0)
        stop("Graphique de cascade vide")
      expect_out(output, "palu_by_fever", "json")
      expect_out(output, "palu_by_group", "json")

      note <- ui_text(expect_out(output, "palu_expert_note"))
      for (motif in c("Méthode", "Wilson", "strate : region")) {
        if (!grepl(motif, note, fixed = TRUE))
          stop("Note experte incomplète : ", motif)
      }
      expect_out(output, "palu_expert_table", "json")
      expect_out(output, "palu_expert_plot", "json")
      expect_out(output, "palu_test_table", "json")

      qual_note <- ui_text(expect_out(output, "palu_quality_note"))
      if (!grepl("Complétude", qual_note, fixed = TRUE))
        stop("Note de qualité incomplète")
      expect_out(output, "palu_quality_table", "json")

      info <- gsub("[[:space:]]+", " ", ui_text(expect_out(output, "palu_export_info")))
      if (!grepl("6 tableau(x)", info, fixed = TRUE))
        stop("Nombre de tableaux exportables inattendu : ", info)
      if (!grepl("activée", info, fixed = TRUE))
        stop("Règle de petits effectifs non signalée active")

      # ── Exports réels, masquage des petits effectifs ─────────────────────
      p_csv <- expect_out(output, "palu_dl_csv", "character")
      csv <- utils::read.csv(p_csv, check.names = FALSE, fileEncoding = "UTF-8")
      tables <- unique(csv$Table)
      for (t in c("Cascade LLIN", "Prévalences IC", "Tests", "Qualité",
                  "TDR fièvre", "TDR groupe")) {
        if (!t %in% tables) stop("Tableau absent du CSV : ", t)
      }
      if (!any(csv$Groupe == "Petit", na.rm = TRUE))
        stop("Strate Petit absente du CSV")
      if (!any(grepl("n < 30", csv$Diffusion, fixed = TRUE)))
        stop("Masquage des petits effectifs non appliqué au CSV")

      p_xlsx <- expect_out(output, "palu_dl_xlsx", "character")
      sheets <- openxlsx::getSheetNames(p_xlsx)
      if (length(sheets) != 6 || !"Tests" %in% sheets)
        stop("Classeur Excel incomplet : ", paste(sheets, collapse = ", "))

      cat("scénario A      : Wilson | 4 strates | masquage actif\n")
      cat("sorties         : 8 sélecteurs, 3 contrôles de plan, 11 résultats\n")
      cat("exports         : CSV", nrow(csv), "lignes |", length(sheets),
          "feuilles Excel\n")
    }
  )

  # ── Scénario B : plan de sondage, estimation globale, masquage désactivé ──
  shiny::testServer(
    mod_paludisme_server,
    args = list(df_f = shiny::reactive(d)),
    {
      session$setInputs(
        palu_poss = "llin_possession",
        palu_use = "llin_utilisation",
        palu_access = "llin_acces",
        palu_nb_nets = "nb_moustiquaires",
        palu_hh_size = "taille_menage",
        palu_tdr = "tdr_malaria",
        palu_fever = "fievre",
        palu_strat = "",
        palu_use_design = TRUE,
        palu_cluster = "cluster",
        palu_strata = "region",
        palu_weights = "poids_echantillon",
        palu_mask_small = FALSE,
        run_palu = 1
      )
      session$flushReact()

      note <- ui_text(expect_out(output, "palu_expert_note"))
      for (motif in c("Design-based", "global", "DEFF")) {
        if (!grepl(motif, note, fixed = TRUE))
          stop("Note design-based incomplète : ", motif)
      }
      expect_out(output, "palu_expert_table", "json")
      expect_out(output, "palu_expert_plot", "json")

      info <- ui_text(expect_out(output, "palu_export_info"))
      if (!grepl("désactivée", info, fixed = TRUE))
        stop("Règle de petits effectifs non signalée inactive")

      p_csv <- expect_out(output, "palu_dl_csv", "character")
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
  cat("MOD_PALUDISME_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_PALUDISME_OK | 28 IDs UI, 22 sorties, 2 exports réels\n") else quit(status = 1)
