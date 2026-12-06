# Vérifie le module Mortalité en isolation : huit sélecteurs, CMR/U5MR, causes,
# pyramide, plan de sondage, diffusion et exports réels.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(mod_mortalite_ui("mortalite"))
ids <- c(
  "mortalite-mort_deaths_ui", "mortalite-mort_pop_start_ui",
  "mortalite-mort_pop_end_ui", "mortalite-mort_u5_pop_ui",
  "mortalite-mort_age_dec_ui", "mortalite-mort_cause_ui",
  "mortalite-mort_sex_dec_ui", "mortalite-mort_recall_ui",
  "mortalite-mort_recall_days", "mortalite-mort_strat_ui",
  "mortalite-mort_use_design", "mortalite-mort_cluster_ui",
  "mortalite-mort_strata_ui", "mortalite-mort_weights_ui",
  "mortalite-run_mort", "mortalite-mort_tabs", "mortalite-mort_kpi",
  "mortalite-mort_summary_table", "mortalite-mort_cause_plot",
  "mortalite-mort_cause_table", "mortalite-mort_pyramid_plot",
  "mortalite-mort_expert_note", "mortalite-mort_expert_table",
  "mortalite-mort_expert_plot", "mortalite-mort_test_table",
  "mortalite-mort_quality_note", "mortalite-mort_quality_table",
  "mortalite-mort_mask_small", "mortalite-mort_dl_csv",
  "mortalite-mort_dl_xlsx", "mortalite-mort_export_info"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_MORTALITE_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_MORTALITE_UI_OK |", length(ids), "IDs namespacés\n")

ui_text <- function(x) {
  if (is.list(x) && !is.null(x$html)) x <- x$html
  paste(as.character(x), collapse = "")
}

set.seed(83)
region <- rep(c("Nord", "Sud", "Est", "Petit"), c(45, 45, 30, 8))
n <- length(region)
deaths <- rbinom(n, 1, 0.06)
deaths[1:4] <- 1  # décès garantis pour les taux et les tests
age_dec <- sample(c(0.5, 1, 3, 8, 20, 45), n, replace = TRUE)
age_dec[1:4] <- c(0.5, 1, 3, 4)  # décès < 5 ans garantis
d <- data.frame(
  nb_deces = deaths,
  pop_debut = sample(80:150, n, replace = TRUE),
  pop_fin = sample(80:150, n, replace = TRUE),
  taille_menage_0_5 = sample(1:4, n, replace = TRUE),
  age_decede = age_dec,
  cause_deces = sample(c("Paludisme", "Diarrhée", "Autre"), n, replace = TRUE),
  sexe_decede = rep(c("M", "F"), length.out = n),
  recall_period = rep(90, n),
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
  # ── Scénario A : Poisson exact, stratification région, masquage actif ─────
  shiny::testServer(
    mod_mortalite_server,
    args = list(df_f = shiny::reactive(d)),
    {
      session$flushReact()
      selecteurs <- list(
        mort_deaths_ui    = c("mort_deaths", "nb_deces"),
        mort_pop_start_ui = c("mort_pop_start", "pop_debut"),
        mort_pop_end_ui   = c("mort_pop_end", "pop_fin"),
        mort_u5_pop_ui    = c("mort_u5_pop", "taille_menage_0_5"),
        mort_age_dec_ui   = c("mort_age_dec", "age_decede"),
        mort_cause_ui     = c("mort_cause", "cause_deces"),
        mort_sex_dec_ui   = c("mort_sex_dec", "sexe_decede"),
        mort_recall_ui    = c("mort_recall", "recall_period")
      )
      for (nm in names(selecteurs)) {
        txt <- ui_text(expect_out(output, nm))
        id <- paste0('id="proxy1-', selecteurs[[nm]][1], '"')
        if (!grepl(id, txt, fixed = TRUE))
          stop("Sélecteur non namespacé : ", nm)
        if (!grepl(selecteurs[[nm]][2], txt, fixed = TRUE))
          stop("Colonne attendue absente de ", nm, " : ", selecteurs[[nm]][2])
      }

      strat <- ui_text(expect_out(output, "mort_strat_ui"))
      if (!grepl('id="proxy1-mort_strat"', strat, fixed = TRUE))
        stop("Sélecteur de stratification non namespacé")
      if (!grepl("region", strat, fixed = TRUE))
        stop("Colonne région absente du sélecteur de stratification")

      for (nm in c("mort_cluster_ui", "mort_strata_ui", "mort_weights_ui"))
        expect_out(output, nm)
      cl <- ui_text(expect_out(output, "mort_cluster_ui"))
      st <- ui_text(expect_out(output, "mort_strata_ui"))
      wt <- ui_text(expect_out(output, "mort_weights_ui"))
      if (!grepl('id="proxy1-mort_cluster"', cl, fixed = TRUE) ||
          !grepl("cluster", cl, fixed = TRUE))
        stop("Sélecteur de grappe incomplet")
      if (!grepl('id="proxy1-mort_strata"', st, fixed = TRUE) ||
          !grepl("region", st, fixed = TRUE))
        stop("Sélecteur de strates incomplet")
      if (!grepl('id="proxy1-mort_weights"', wt, fixed = TRUE) ||
          !grepl("poids_echantillon", wt, fixed = TRUE))
        stop("Sélecteur de poids incomplet")

      session$setInputs(
        mort_deaths = "nb_deces",
        mort_pop_start = "pop_debut",
        mort_pop_end = "pop_fin",
        mort_u5_pop = "taille_menage_0_5",
        mort_age_dec = "age_decede",
        mort_cause = "cause_deces",
        mort_sex_dec = "sexe_decede",
        mort_recall = "recall_period",
        mort_recall_days = 90,
        mort_strat = "region",
        mort_use_design = FALSE,
        mort_mask_small = TRUE,
        run_mort = 1
      )
      session$flushReact()

      kpi <- ui_text(expect_out(output, "mort_kpi"))
      for (motif in c("CMR (décès/10 000/jour)", "U5MR (décès/10 000/jour)",
                      "IC 95%")) {
        if (!grepl(motif, kpi, fixed = TRUE))
          stop("Carte KPI absente : ", motif)
      }

      expect_out(output, "mort_summary_table", "json")
      cause_plot <- expect_out(output, "mort_cause_plot")
      if (!is.list(cause_plot) || length(cause_plot) == 0)
        stop("Graphique des causes vide")
      expect_out(output, "mort_cause_table", "json")
      pyramid <- expect_out(output, "mort_pyramid_plot")
      if (!is.list(pyramid) || length(pyramid) == 0)
        stop("Pyramide des décès vide")

      note <- ui_text(expect_out(output, "mort_expert_note"))
      for (motif in c("Méthode", "Poisson exact", "strate : region")) {
        if (!grepl(motif, note, fixed = TRUE))
          stop("Note experte incomplète : ", motif)
      }
      expect_out(output, "mort_expert_table", "json")
      expect_out(output, "mort_expert_plot", "json")
      expect_out(output, "mort_test_table", "json")

      qual_note <- ui_text(expect_out(output, "mort_quality_note"))
      if (!grepl("Complétude des décès", qual_note, fixed = TRUE))
        stop("Note de qualité incomplète")
      expect_out(output, "mort_quality_table", "json")

      info <- gsub("[[:space:]]+", " ", ui_text(expect_out(output, "mort_export_info")))
      if (!grepl("5 tableau(x)", info, fixed = TRUE))
        stop("Nombre de tableaux exportables inattendu : ", info)
      if (!grepl("activée", info, fixed = TRUE))
        stop("Règle de petits effectifs non signalée active")

      # ── Exports réels, masquage des petits effectifs ─────────────────────
      p_csv <- expect_out(output, "mort_dl_csv", "character")
      csv <- utils::read.csv(p_csv, check.names = FALSE, fileEncoding = "UTF-8")
      tables <- unique(csv$Table)
      for (t in c("Synthèse", "Taux IC", "Tests", "Causes", "Qualité")) {
        if (!t %in% tables) stop("Tableau absent du CSV : ", t)
      }
      if (!any(csv$Groupe == "Petit", na.rm = TRUE))
        stop("Strate Petit absente du CSV")
      if (!any(grepl("1-4 cas", csv$Diffusion, fixed = TRUE)))
        stop("Masquage des cas 1-4 non appliqué au CSV")

      p_xlsx <- expect_out(output, "mort_dl_xlsx", "character")
      sheets <- openxlsx::getSheetNames(p_xlsx)
      if (length(sheets) != 5 || !"Tests" %in% sheets)
        stop("Classeur Excel incomplet : ", paste(sheets, collapse = ", "))

      cat("scénario A      : Poisson exact | 4 strates | masquage actif\n")
      cat("sorties         : 8 sélecteurs, 1 strate, 3 contrôles de plan, 11 résultats\n")
      cat("exports         : CSV", nrow(csv), "lignes |", length(sheets),
          "feuilles Excel\n")
    }
  )

  # ── Scénario B : plan de sondage, estimation globale, masquage désactivé ──
  shiny::testServer(
    mod_mortalite_server,
    args = list(df_f = shiny::reactive(d)),
    {
      session$setInputs(
        mort_deaths = "nb_deces",
        mort_pop_start = "pop_debut",
        mort_pop_end = "pop_fin",
        mort_u5_pop = "taille_menage_0_5",
        mort_age_dec = "age_decede",
        mort_cause = "cause_deces",
        mort_sex_dec = "sexe_decede",
        mort_recall = "recall_period",
        mort_recall_days = 90,
        mort_strat = "",
        mort_use_design = TRUE,
        mort_cluster = "cluster",
        mort_strata = "region",
        mort_weights = "poids_echantillon",
        mort_mask_small = FALSE,
        run_mort = 1
      )
      session$flushReact()

      note <- ui_text(expect_out(output, "mort_expert_note"))
      for (motif in c("Design-based (svyratio)", "global")) {
        if (!grepl(motif, note, fixed = TRUE))
          stop("Note design-based incomplète : ", motif)
      }
      expect_out(output, "mort_expert_table", "json")
      expect_out(output, "mort_expert_plot", "json")

      info <- gsub("[[:space:]]+", " ", ui_text(expect_out(output, "mort_export_info")))
      if (!grepl("4 tableau(x)", info, fixed = TRUE))
        stop("Nombre de tableaux design inattendu : ", info)
      if (!grepl("désactivée", info, fixed = TRUE))
        stop("Règle de petits effectifs non signalée inactive")

      p_csv <- expect_out(output, "mort_dl_csv", "character")
      csv <- utils::read.csv(p_csv, check.names = FALSE, fileEncoding = "UTF-8")
      if ("Diffusion" %in% names(csv))
        stop("Le masquage est resté actif malgré la case décochée")
      if (!any(grepl("Design-based (svyratio)", csv$Methode, fixed = TRUE)))
        stop("Méthode design-based absente de l'export")

      cat("scénario B      : design-based | global | masquage inactif\n")
      cat("export          :", nrow(csv), "lignes | svyratio\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_MORTALITE_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_MORTALITE_OK | 31 IDs UI, 23 sorties, 2 exports réels\n") else quit(status = 1)
