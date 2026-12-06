# Vérifie le module Anémie en isolation : quatre sélecteurs dynamiques, KPI,
# distribution Hb, classification OMS, plan de sondage et exports réels.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(mod_anemie_ui("anemie"))
ids <- c(
  "anemie-anem_hb_ui", "anemie-anem_alt_ui", "anemie-anem_smoke_ui",
  "anemie-anem_preg_ui", "anemie-anem_pop", "anemie-anem_strat_ui",
  "anemie-anem_use_design", "anemie-anem_cluster_ui",
  "anemie-anem_strata_ui", "anemie-anem_weights_ui", "anemie-run_anem",
  "anemie-anem_tabs", "anemie-anem_kpi", "anemie-anem_summary_table",
  "anemie-anem_hb_dist", "anemie-anem_donut", "anemie-anem_expert_note",
  "anemie-anem_expert_table", "anemie-anem_expert_plot",
  "anemie-anem_test_table", "anemie-anem_quality_note",
  "anemie-anem_quality_table", "anemie-anem_mask_small",
  "anemie-anem_dl_csv", "anemie-anem_dl_xlsx", "anemie-anem_export_info"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_ANEMIE_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_ANEMIE_UI_OK |", length(ids), "IDs namespacés\n")

ui_text <- function(x) {
  if (is.list(x) && !is.null(x$html)) x <- x$html
  paste(as.character(x), collapse = "")
}

set.seed(29)
region <- rep(c("Nord", "Sud", "Est", "Petit"), c(45, 45, 30, 8))
n <- length(region)
hb <- round(rnorm(n, 10.7, 1.6), 1)
hb[1:6] <- c(5.8, 6.1, 6.4, 6.6, 6.8, 6.9)  # cas sévères garantis
d <- data.frame(
  hemoglobine = hb,
  altitude = sample(c(0, 500, 1500, 2500), n, replace = TRUE),
  fumeur = sample(c("oui", "non"), n, replace = TRUE),
  enceinte = sample(c("oui", "non"), n, replace = TRUE),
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
    mod_anemie_server,
    args = list(df_f = shiny::reactive(d)),
    {
      session$flushReact()
      selecteurs <- list(
        anem_hb_ui    = c("anem_hb", "hemoglobine"),
        anem_alt_ui   = c("anem_alt", "altitude"),
        anem_smoke_ui = c("anem_smoke", "fumeur"),
        anem_preg_ui  = c("anem_preg", "enceinte")
      )
      for (nm in names(selecteurs)) {
        txt <- ui_text(expect_out(output, nm))
        id <- paste0('id="proxy1-', selecteurs[[nm]][1], '"')
        if (!grepl(id, txt, fixed = TRUE))
          stop("Sélecteur non namespacé : ", nm)
        if (!grepl(selecteurs[[nm]][2], txt, fixed = TRUE))
          stop("Colonne attendue absente de ", nm, " : ", selecteurs[[nm]][2])
      }

      strat <- ui_text(expect_out(output, "anem_strat_ui"))
      if (!grepl('id="proxy1-anem_strat"', strat, fixed = TRUE))
        stop("Sélecteur de stratification non namespacé")
      if (!grepl("region", strat, fixed = TRUE))
        stop("Colonne région absente du sélecteur de stratification")

      for (nm in c("anem_cluster_ui", "anem_strata_ui", "anem_weights_ui"))
        expect_out(output, nm)
      cl <- ui_text(expect_out(output, "anem_cluster_ui"))
      st <- ui_text(expect_out(output, "anem_strata_ui"))
      wt <- ui_text(expect_out(output, "anem_weights_ui"))
      if (!grepl('id="proxy1-anem_cluster"', cl, fixed = TRUE) ||
          !grepl("cluster", cl, fixed = TRUE))
        stop("Sélecteur de grappe incomplet")
      if (!grepl('id="proxy1-anem_strata"', st, fixed = TRUE) ||
          !grepl("region", st, fixed = TRUE))
        stop("Sélecteur de strates incomplet")
      if (!grepl('id="proxy1-anem_weights"', wt, fixed = TRUE) ||
          !grepl("poids_echantillon", wt, fixed = TRUE))
        stop("Sélecteur de poids incomplet")

      session$setInputs(
        anem_hb = "hemoglobine",
        anem_alt = "altitude",
        anem_smoke = "fumeur",
        anem_preg = "enceinte",
        anem_pop = "enfant_6_59",
        anem_strat = "region",
        anem_use_design = FALSE,
        anem_mask_small = TRUE,
        run_anem = 1
      )
      session$flushReact()

      kpi <- ui_text(expect_out(output, "anem_kpi"))
      for (motif in c("Hb moyenne", "Anémie totale", "Anémie sévère",
                      "IC95 Wilson")) {
        if (!grepl(motif, kpi, fixed = TRUE))
          stop("Carte KPI absente : ", motif)
      }

      expect_out(output, "anem_summary_table", "json")
      dist <- expect_out(output, "anem_hb_dist")
      if (!is.list(dist) || length(dist) == 0)
        stop("Distribution Hb vide")
      expect_out(output, "anem_donut", "json")

      note <- ui_text(expect_out(output, "anem_expert_note"))
      for (motif in c("Méthode", "Wilson", "strate : region")) {
        if (!grepl(motif, note, fixed = TRUE))
          stop("Note experte incomplète : ", motif)
      }
      expect_out(output, "anem_expert_table", "json")
      expect_out(output, "anem_expert_plot", "json")
      expect_out(output, "anem_test_table", "json")

      qual_note <- ui_text(expect_out(output, "anem_quality_note"))
      if (!grepl("Contrôle de complétude", qual_note, fixed = TRUE))
        stop("Note de qualité incomplète")
      expect_out(output, "anem_quality_table", "json")

      info <- gsub("[[:space:]]+", " ", ui_text(expect_out(output, "anem_export_info")))
      if (!grepl("4 tableau(x)", info, fixed = TRUE))
        stop("Nombre de tableaux exportables inattendu : ", info)
      if (!grepl("activée", info, fixed = TRUE))
        stop("Règle de petits effectifs non signalée active")

      # ── Exports réels, masquage des petits effectifs ─────────────────────
      p_csv <- expect_out(output, "anem_dl_csv", "character")
      csv <- utils::read.csv(p_csv, check.names = FALSE, fileEncoding = "UTF-8")
      tables <- unique(csv$Table)
      for (t in c("Synthèse", "Prévalences IC", "Tests", "Qualité")) {
        if (!t %in% tables) stop("Tableau absent du CSV : ", t)
      }
      if (!any(csv$Groupe == "Petit", na.rm = TRUE))
        stop("Strate Petit absente du CSV")
      if (!any(grepl("n < 30", csv$Diffusion, fixed = TRUE)))
        stop("Masquage des petits effectifs non appliqué au CSV")

      p_xlsx <- expect_out(output, "anem_dl_xlsx", "character")
      sheets <- openxlsx::getSheetNames(p_xlsx)
      if (length(sheets) != 4 || !"Tests" %in% sheets)
        stop("Classeur Excel incomplet : ", paste(sheets, collapse = ", "))

      cat("scénario A      : Wilson | 4 strates | masquage actif\n")
      cat("sorties         : 4 sélecteurs, 1 strate, 3 contrôles de plan, 11 résultats\n")
      cat("exports         : CSV", nrow(csv), "lignes |", length(sheets),
          "feuilles Excel\n")
    }
  )

  # ── Scénario B : plan de sondage, estimation globale, masquage désactivé ──
  shiny::testServer(
    mod_anemie_server,
    args = list(df_f = shiny::reactive(d)),
    {
      session$setInputs(
        anem_hb = "hemoglobine",
        anem_alt = "altitude",
        anem_smoke = "fumeur",
        anem_preg = "enceinte",
        anem_pop = "enfant_6_59",
        anem_strat = "",
        anem_use_design = TRUE,
        anem_cluster = "cluster",
        anem_strata = "region",
        anem_weights = "poids_echantillon",
        anem_mask_small = FALSE,
        run_anem = 1
      )
      session$flushReact()

      note <- ui_text(expect_out(output, "anem_expert_note"))
      for (motif in c("Design-based", "global", "DEFF")) {
        if (!grepl(motif, note, fixed = TRUE))
          stop("Note design-based incomplète : ", motif)
      }
      expect_out(output, "anem_expert_table", "json")
      expect_out(output, "anem_expert_plot", "json")

      info <- gsub("[[:space:]]+", " ", ui_text(expect_out(output, "anem_export_info")))
      if (!grepl("3 tableau(x)", info, fixed = TRUE))
        stop("Nombre de tableaux design inattendu : ", info)
      if (!grepl("désactivée", info, fixed = TRUE))
        stop("Règle de petits effectifs non signalée inactive")

      p_csv <- expect_out(output, "anem_dl_csv", "character")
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
  cat("MOD_ANEMIE_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_ANEMIE_OK | 26 IDs UI, 19 sorties, 2 exports réels\n") else quit(status = 1)
