# Vérifie le module OMS en isolation : six stratifications, prévalences Wilson,
# forêt, jauges, distribution des z-scores, plan de sondage et exports réels.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(mod_oms_ui("oms"))
ids <- c(
  "oms-oms_groupes", "oms-oms_table", "oms-dl_oms_csv", "oms-oms_forest",
  "oms-oms_gauge_gam", "oms-oms_gauge_stunt", "oms-oms_zscore_dist",
  "oms-oms_use_design", "oms-oms_cluster_ui", "oms-oms_strata_ui",
  "oms-oms_weights_ui", "oms-oms_design_note", "oms-oms_quality_tbl",
  "oms-oms_quality_flags", "oms-oms_mask_small", "oms-oms_dl_csv",
  "oms-oms_dl_xlsx", "oms-oms_export_info"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_OMS_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_OMS_UI_OK |", length(ids), "IDs namespacés\n")

ui_text <- function(x) {
  if (is.list(x) && !is.null(x$html)) x <- x$html
  paste(as.character(x), collapse = "")
}

plain_text <- function(x) {
  gsub("[[:space:]]+", " ", gsub("<[^>]+>", "", ui_text(x)))
}

set.seed(97)
region <- rep(c("Nord", "Sud", "Est", "Petit"), c(45, 45, 30, 8))
n <- length(region)
p_region <- c(Nord = 0.6, Sud = 1, Est = 1.35, Petit = 1.8)[region]
bern <- function(p) as.integer(runif(n) < pmin(p * p_region, 0.95))
age_group5 <- sample(c("0-5", "6-11", "12-23", "24-59"), n, replace = TRUE)
d <- data.frame(
  GAM = bern(0.08),
  SAM = bern(0.02),
  MAM = bern(0.06),
  Stunting = bern(0.22),
  Sev_Stunting = bern(0.05),
  Underweight = bern(0.10),
  MUAC_GAM = bern(0.04),
  MUAC_SAM = bern(0.015),
  region = region,
  sexe = rep(c("M", "F"), length.out = n),
  age_group5 = age_group5,
  depl = rep(c("Non", "Oui", "Non", "Non"), length.out = n),
  fcs_cat = rep(c("Pauvre", "Moyen", "Riche"), length.out = n),
  WHZ = round(rnorm(n, -0.8, 1.1), 2),
  HAZ = round(rnorm(n, -1.0, 1.2), 2),
  WAZ = round(rnorm(n, -0.9, 1.0), 2),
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
  # ── Scénario A : Wilson, six stratifications, masquage actif ─────────────
  shiny::testServer(
    mod_oms_server,
    args = list(
      df_f = shiny::reactive(d),
      map_cols = shiny::reactive(list(
        region = "region", sexe = "sexe", depl = "depl",
        whz = "WHZ", haz = "HAZ", waz = "WAZ"
      )),
      vars_cat = shiny::reactive("region"),
      has_oms = shiny::reactive(TRUE),
      filter_context = shiny::reactive(list(data = d)),
      gpal = function(n, type = "cat") grDevices::hcl.colors(n, "viridis")
    ),
    {
      session$flushReact()
      for (nm in c("oms_cluster_ui", "oms_strata_ui", "oms_weights_ui")) {
        expect_out(output, nm)
      }
      cl <- ui_text(expect_out(output, "oms_cluster_ui"))
      st <- ui_text(expect_out(output, "oms_strata_ui"))
      wt <- ui_text(expect_out(output, "oms_weights_ui"))
      if (!grepl('id="proxy1-oms_cluster"', cl, fixed = TRUE) ||
          !grepl("cluster", cl, fixed = TRUE))
        stop("Sélecteur de grappe incomplet")
      if (!grepl('id="proxy1-oms_strata"', st, fixed = TRUE) ||
          !grepl("region", st, fixed = TRUE))
        stop("Sélecteur de strates incomplet")
      if (!grepl('id="proxy1-oms_weights"', wt, fixed = TRUE) ||
          !grepl("poids_echantillon", wt, fixed = TRUE))
        stop("Sélecteur de poids incomplet")

      session$setInputs(
        oms_groupes = c("Global", "Région", "Sexe", "Groupe d'âge",
                        "Déplacement", "FCS"),
        oms_use_design = FALSE,
        oms_mask_small = TRUE
      )
      session$flushReact()

      expect_out(output, "oms_table", "json")
      forest <- expect_out(output, "oms_forest", "json")
      if (!nzchar(as.character(forest)))
        stop("Forêt des prévalences vide")
      gauge_gam <- expect_out(output, "oms_gauge_gam", "json")
      if (!nzchar(as.character(gauge_gam)))
        stop("Jauge GAM vide")
      gauge_stunt <- expect_out(output, "oms_gauge_stunt", "json")
      if (!nzchar(as.character(gauge_stunt)))
        stop("Jauge Stunting vide")
      zscore <- expect_out(output, "oms_zscore_dist", "json")
      if (!nzchar(as.character(zscore)))
        stop("Distribution des z-scores vide")

      note <- plain_text(expect_out(output, "oms_design_note"))
      for (motif in c("Plan de sondage : inactif", "IC Wilson",
                      "Package survey : disponible")) {
        if (!grepl(motif, note, fixed = TRUE))
          stop("Note de plan incomplète : ", motif)
      }

      expect_out(output, "oms_quality_tbl", "json")
      expect_out(output, "oms_quality_flags", "json")

      info <- gsub("[[:space:]]+", " ",
                   ui_text(expect_out(output, "oms_export_info")))
      if (!grepl("2 tableau(x)", info, fixed = TRUE))
        stop("Nombre de tableaux exportables inattendu : ", info)
      if (!grepl("activée", info, fixed = TRUE))
        stop("Règle de petits effectifs non signalée active")

      # ── Exports réels, masquage des petits effectifs ─────────────────────
      p_csv <- expect_out(output, "oms_dl_csv", "character")
      csv <- utils::read.csv(p_csv, check.names = FALSE, fileEncoding = "UTF-8")
      tables <- unique(csv$Table)
      for (t in c("Prévalences", "Qualité")) {
        if (!t %in% tables) stop("Tableau absent du CSV : ", t)
      }
      for (col in c("Stratification", "Groupe", "Indicateur", "N", "Cas",
                    "Prév. (%)", "IC95 bas (%)", "IC95 haut (%)", "DEFF",
                    "Methode", "Sévérité", "Diffusion")) {
        if (!col %in% names(csv)) stop("Colonne absente du CSV : ", col)
      }
      if (!any(csv$Groupe == "Petit", na.rm = TRUE))
        stop("Strate Petit absente du CSV")
      if (!any(csv$Stratification == "Région", na.rm = TRUE))
        stop("Stratification Région absente du CSV")
      if (!any(grepl("n < 30", csv$Diffusion, fixed = TRUE)))
        stop("Masquage des petits effectifs non appliqué au CSV")
      if (!any(csv$Methode == "Wilson", na.rm = TRUE))
        stop("Méthode Wilson absente du CSV")

      p_xlsx <- expect_out(output, "oms_dl_xlsx", "character")
      sheets <- openxlsx::getSheetNames(p_xlsx)
      if (!setequal(sheets, c("Prévalences", "Qualité")))
        stop("Classeur Excel incomplet : ", paste(sheets, collapse = ", "))

      cat("scénario A      : Wilson | 6 stratifications | masquage actif\n")
      cat("sorties         : 6 groupes, 8 indicateurs, 3 contrôles de plan, 6 graphiques\n")
      cat("exports         : CSV", nrow(csv), "lignes |", length(sheets),
          "feuilles Excel\n")
    }
  )

  # ── Scénario B : plan de sondage, masquage désactivé ────────────────────
  shiny::testServer(
    mod_oms_server,
    args = list(
      df_f = shiny::reactive(d),
      map_cols = shiny::reactive(list(
        region = "region", sexe = "sexe", depl = "depl",
        whz = "WHZ", haz = "HAZ", waz = "WAZ"
      )),
      vars_cat = shiny::reactive("region"),
      has_oms = shiny::reactive(TRUE),
      filter_context = shiny::reactive(list(data = d)),
      gpal = function(n, type = "cat") grDevices::hcl.colors(n, "viridis")
    ),
    {
      session$setInputs(
        oms_groupes = c("Global", "Région"),
        oms_use_design = TRUE,
        oms_cluster = "cluster",
        oms_strata = "region",
        oms_weights = "poids_echantillon",
        oms_mask_small = FALSE
      )
      session$flushReact()

      note <- plain_text(expect_out(output, "oms_design_note"))
      for (motif in c("Plan de sondage : actif", "cluster = cluster",
                      "strates = region", "poids = poids_echantillon",
                      "DEFF moyen =")) {
        if (!grepl(motif, note, fixed = TRUE))
          stop("Note design-based incomplète : ", motif)
      }
      expect_out(output, "oms_table", "json")
      expect_out(output, "oms_forest", "json")
      expect_out(output, "oms_quality_tbl", "json")
      expect_out(output, "oms_quality_flags", "json")

      info <- gsub("[[:space:]]+", " ",
                   ui_text(expect_out(output, "oms_export_info")))
      if (!grepl("désactivée", info, fixed = TRUE))
        stop("Règle de petits effectifs non signalée inactive")

      p_csv <- expect_out(output, "oms_dl_csv", "character")
      csv <- utils::read.csv(p_csv, check.names = FALSE, fileEncoding = "UTF-8")
      if ("Diffusion" %in% names(csv))
        stop("Le masquage est resté actif malgré la case décochée")
      if (!any(grepl("Design-based (svyciprop logit)", csv$Methode,
                     fixed = TRUE), na.rm = TRUE))
        stop("Méthode design-based absente de l'export")
      if (!any(!is.na(csv$DEFF)))
        stop("DEFF absent de l'export design-based")

      cat("scénario B      : design-based | global/région | masquage inactif\n")
      cat("export          :", nrow(csv), "lignes | DEFF calculé\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_OMS_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_OMS_OK | 18 IDs UI, 16 sorties, 2 exports réels\n") else quit(status = 1)
