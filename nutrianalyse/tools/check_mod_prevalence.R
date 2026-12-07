# Vérifie le module Prévalences SMART en isolation : plan de sondage, DEFF,
# prévalences globales et par strate, moyennes SA, comparaison de designs,
# ICC, diagnostics et exports CSV/ENA réels.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(mod_prevalence_ui("prevalence"))
ids <- c(
  "prevalence-sp_col_cluster_ui", "prevalence-sp_col_strata_ui",
  "prevalence-sp_col_weights_ui", "prevalence-sp_indicators_ui",
  "prevalence-sp_stratifications_ui", "prevalence-run_prevalence",
  "prevalence-sp_design_info", "prevalence-sp_global_table_html",
  "prevalence-sp_forest_global", "prevalence-sp_strat_table",
  "prevalence-sp_forest_strat", "prevalence-sp_full_table",
  "prevalence-dl_smart_table", "prevalence-dl_smart_ena",
  "prevalence-sp_means_sa_cols_ui", "prevalence-sp_means_group_ui",
  "prevalence-sp_means_forest", "prevalence-sp_means_table",
  "prevalence-sp_cmp_inds", "prevalence-sp_cmp_forest",
  "prevalence-sp_cmp_table", "prevalence-sp_icc_table",
  "prevalence-sp_deff_bar", "prevalence-sp_diag_alerts",
  "prevalence-sp_cluster_sizes_hist", "prevalence-sp_cluster_sizes_table"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_PREVALENCE_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_PREVALENCE_UI_OK |", length(ids), "IDs namespacés\n")

ui_text <- function(x) {
  if (is.list(x) && !is.null(x$html)) x <- x$html
  gsub("[[:space:]]+", " ", paste(as.character(x), collapse = ""))
}

set.seed(37)
n <- 60
cluster <- rep(paste0("C", 1:6), each = 10)
region <- rep(c("Nord", "Sud"), each = 30)
sexe <- rep(c("M", "F"), length.out = n)
assign_cases <- function(k) {
  idx <- unique(round(seq(1, n, length.out = k)))
  x <- integer(n); x[idx] <- 1L; x
}
d <- data.frame(
  GAM = assign_cases(10),
  SAM = assign_cases(2),
  MAG_muac = assign_cases(5),
  Stunting = assign_cases(15),
  Underweight = assign_cases(9),
  cluster = cluster,
  region = region,
  sexe = sexe,
  poids_sond = round(runif(n, 0.6, 1.8), 2),
  FCS = round(runif(n, 10, 80), 1),
  rCSI = round(runif(n, 0, 40), 1),
  HDDS = round(runif(n, 2, 12), 1),
  HHS = round(runif(n, 0, 6), 1),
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

expect_neutral <- function(output, name) {
  val <- tryCatch(output[[name]], error = function(e) e)
  if (is.null(val) || inherits(val, "shiny.silent.error")) return(invisible(NULL))
  stop("Sortie attendue vide : ", name, " (",
       paste(class(val), collapse = "/"), ")")
}

ok <- tryCatch({
  # ── Scénario A : grappes + strates + poids, trois designs ───────────────
  shiny::testServer(
    mod_prevalence_server,
    args = list(
      df_f = shiny::reactive(d),
      vars_cat = shiny::reactive(c("cluster", "region", "sexe")),
      vars_num = shiny::reactive(c("FCS", "rCSI", "HDDS", "HHS", "poids_sond"))
    ),
    {
      session$flushReact()
      selecteurs <- list(
        sp_col_cluster_ui        = c("sp_col_cluster", "cluster"),
        sp_col_strata_ui         = c("sp_col_strata", "region"),
        sp_col_weights_ui        = c("sp_col_weights", "poids_sond"),
        sp_indicators_ui         = c("sp_indicators", "GAM"),
        sp_stratifications_ui    = c("sp_stratifications", "sexe"),
        sp_means_sa_cols_ui      = c("sp_means_sa_cols", "FCS"),
        sp_means_group_ui        = c("sp_means_group_var", "region")
      )
      for (nm in names(selecteurs)) {
        txt <- ui_text(expect_out(output, nm))
        if (!grepl(paste0('id="proxy1-', selecteurs[[nm]][1], '"'), txt,
                   fixed = TRUE))
          stop("Sélecteur non namespacé : ", nm)
        if (!grepl(selecteurs[[nm]][2], txt, fixed = TRUE))
          stop("Colonne attendue absente de ", nm, " : ", selecteurs[[nm]][2])
      }

      session$setInputs(
        sp_col_cluster = "cluster",
        sp_col_strata = "region",
        sp_col_weights = "poids_sond",
        sp_indicators = c("GAM", "SAM", "MAG_muac", "Stunting", "Underweight"),
        sp_stratifications = c("region", "sexe"),
        sp_cmp_inds = c("GAM", "MAG_muac"),
        sp_means_sa_cols = c("FCS", "rCSI", "HDDS", "HHS"),
        sp_means_group_var = "",
        run_prevalence = 1
      )
      session$flushReact()

      design <- ui_text(expect_out(output, "sp_design_info"))
      for (motif in c("DESIGN DU PLAN DE SONDAGE", "Observations", "Clusters (PSU)",
                      "Strates", "Poids d'échantillonnage", "Oui",
                      "survey::svydesign (design-based)")) {
        if (!grepl(motif, design, fixed = TRUE))
          stop("Info design incomplète : ", motif)
      }

      global_tbl <- ui_text(expect_out(output, "sp_global_table_html"))
      for (motif in c("GAM", "SAM", "MAG_muac", "Stunting", "Underweight",
                      "Classification OMS", "Critique")) {
        if (!grepl(motif, global_tbl, fixed = TRUE))
          stop("Tableau global incomplet : ", motif)
      }
      expect_out(output, "sp_forest_global", "json")

      strat_tbl <- expect_out(output, "sp_strat_table", "json")
      for (motif in c("Strate", "Groupe", "Indicateur", "Prévalence (%)",
                      "IC bas", "IC haut", "DEFF")) {
        if (!grepl(motif, as.character(strat_tbl), fixed = TRUE))
          stop("Tableau par strate incomplet : ", motif)
      }
      expect_out(output, "sp_forest_strat", "json")

      full_tbl <- expect_out(output, "sp_full_table", "json")
      for (motif in c("Strate", "Groupe", "Prévalence (%)")) {
        if (!grepl(motif, as.character(full_tbl), fixed = TRUE))
          stop("Tableau complet incomplet : ", motif)
      }

      # ── Export CSV avec masquage des cas 1-4 ────────────────────────────
      p_csv <- expect_out(output, "dl_smart_table", "character")
      csv <- utils::read.csv(p_csv, check.names = FALSE, fileEncoding = "UTF-8")
      for (col in c("Strate", "Groupe", "Indicateur", "N", "N cas",
                    "Prévalence (%)", "ES (%)", "IC bas", "IC haut", "DEFF",
                    "Diffusion")) {
        if (!col %in% names(csv)) stop("Colonne absente du CSV : ", col)
      }
      if (!all(c("Global", "region", "sexe") %in% csv$Strate))
        stop("Strates globales ou stratifiées absentes du CSV")
      if (!all(c("Tous", "Nord", "Sud", "M", "F") %in% csv$Groupe))
        stop("Groupes région/sexe absents du CSV")
      sam_global <- csv[csv$Strate == "Global" & csv$Indicateur == "SAM", ]
      if (nrow(sam_global) != 1 ||
          !grepl("1-4 cas", sam_global$Diffusion, fixed = TRUE))
        stop("Masquage des cas 1-4 non appliqué au CSV")
      if (!is.na(sam_global$`Prévalence (%)`))
        stop("Prévalence SAM non masquée malgré 2 cas")

      # ── Export ENA/SMART réel ───────────────────────────────────────────
      p_ena <- expect_out(output, "dl_smart_ena", "character")
      ena <- utils::read.csv(p_ena, check.names = FALSE, fileEncoding = "UTF-8")
      for (col in c("Strate", "Groupe", "Indicateur", "N", "N cas",
                    "Prévalence (%)", "ES (%)", "IC bas", "IC haut", "DEFF",
                    "Classification_OMS", "n_eff")) {
        if (!col %in% names(ena)) stop("Colonne absente de l'export ENA : ", col)
      }
      gam_global <- ena[ena$Strate == "Global" & ena$Indicateur == "GAM", ]
      if (nrow(gam_global) != 1 || gam_global$Classification_OMS != "Critique")
        stop("Classification OMS critique absente de l'export ENA")
      if (!is.finite(gam_global$n_eff) || gam_global$n_eff <= 0)
        stop("Effectif effectif absent de l'export ENA")

      # ── Moyennes SA design-based ────────────────────────────────────────
      expect_out(output, "sp_means_forest", "json")
      means_tbl <- expect_out(output, "sp_means_table", "json")
      for (motif in c("Indicateur", "Moyenne", "IC bas", "IC haut", "DEFF",
                      "N effectif")) {
        if (!grepl(motif, as.character(means_tbl), fixed = TRUE))
          stop("Tableau des moyennes incomplet : ", motif)
      }

      # ── Comparaison de designs ──────────────────────────────────────────
      expect_out(output, "sp_cmp_forest", "json")
      cmp_tbl <- expect_out(output, "sp_cmp_table", "json")
      for (motif in c("Design", "Stratifié + Grappes", "Grappes seules",
                      "SRS (naïf)", "Largeur IC (pts)", "N effectif")) {
        if (!grepl(motif, as.character(cmp_tbl), fixed = TRUE))
          stop("Comparaison de designs incomplète : ", motif)
      }

      # ── ICC & DEFF ──────────────────────────────────────────────────────
      icc_tbl <- expect_out(output, "sp_icc_table", "json")
      for (motif in c("ICC", "DEFF théorique", "K (grappes)", "N total",
                      "Interprétation")) {
        if (!grepl(motif, as.character(icc_tbl), fixed = TRUE))
          stop("Table ICC incomplète : ", motif)
      }
      deff_bar <- expect_out(output, "sp_deff_bar", "json")
      if (!grepl("DEFF = 1 (SRS)", as.character(deff_bar), fixed = TRUE))
        stop("Repère DEFF = 1 absent du graphique")

      # ── Diagnostics du plan ─────────────────────────────────────────────
      diag <- ui_text(expect_out(output, "sp_diag_alerts"))
      for (motif in c("Grappes (PSU)", "Taille min", "Taille max",
                      "Taille moyenne", "CV taille (%)", "PSU outliers",
                      "Plan de sondage validé")) {
        if (!grepl(motif, diag, fixed = TRUE))
          stop("Diagnostics incomplets : ", motif)
      }
      expect_out(output, "sp_cluster_sizes_hist", "json")
      sizes_tbl <- expect_out(output, "sp_cluster_sizes_table", "json")
      for (motif in c("Cluster", "N")) {
        if (!grepl(motif, as.character(sizes_tbl), fixed = TRUE))
          stop("Table des tailles de grappe incomplète : ", motif)
      }

      cat("scénario A      : grappes + strates + poids | 5 indicateurs\n")
      cat("sorties         : global, 2 strates, moyennes, 3 designs, ICC, diagnostics\n")
      cat("exports         : CSV", nrow(csv), "lignes | ENA", nrow(ena), "lignes\n")
    }
  )

  # ── Scénario B : sans grappe, diagnostics neutralisés, SRS seul ─────────
  shiny::testServer(
    mod_prevalence_server,
    args = list(
      df_f = shiny::reactive(d),
      vars_cat = shiny::reactive(c("cluster", "region", "sexe")),
      vars_num = shiny::reactive(c("FCS", "rCSI", "HDDS", "HHS", "poids_sond"))
    ),
    {
      session$setInputs(
        sp_col_cluster = "",
        sp_col_strata = "",
        sp_col_weights = "",
        sp_indicators = "GAM",
        sp_stratifications = character(0),
        sp_cmp_inds = "GAM",
        sp_means_sa_cols = "FCS",
        sp_means_group_var = "region",
        run_prevalence = 1
      )
      session$flushReact()

      design <- ui_text(expect_out(output, "sp_design_info"))
      if (!grepl("survey::svydesign (design-based)", design, fixed = TRUE))
        stop("Méthode SRS absente de l'info design")

      diag <- ui_text(expect_out(output, "sp_diag_alerts"))
      if (!grepl("Sélectionnez une variable Cluster", diag, fixed = TRUE))
        stop("Placeholder des diagnostics absent sans grappe")
      expect_neutral(output, "sp_cluster_sizes_hist")
      expect_neutral(output, "sp_cluster_sizes_table")
      expect_neutral(output, "sp_icc_table")

      expect_out(output, "sp_forest_global", "json")
      cmp_tbl <- expect_out(output, "sp_cmp_table", "json")
      if (!grepl("SRS (naïf)", as.character(cmp_tbl), fixed = TRUE))
        stop("Design SRS absent de la comparaison")
      expect_out(output, "sp_deff_bar", "json")

      means_tbl <- expect_out(output, "sp_means_table", "json")
      if (!grepl("Groupe", as.character(means_tbl), fixed = TRUE))
        stop("Moyennes groupées par région incomplètes")

      p_csv <- expect_out(output, "dl_smart_table", "character")
      csv <- utils::read.csv(p_csv, check.names = FALSE, fileEncoding = "UTF-8")
      if (!"Diffusion" %in% names(csv))
        stop("Colonne Diffusion absente du CSV sans grappe")
      if (!all(csv$Diffusion == "Libre"))
        stop("Masquage inattendu sans petite strate")

      p_ena <- expect_out(output, "dl_smart_ena", "character")
      ena <- utils::read.csv(p_ena, check.names = FALSE, fileEncoding = "UTF-8")
      if (!"Classification_OMS" %in% names(ena))
        stop("Classification OMS absente de l'export ENA sans grappe")

      cat("scénario B      : sans grappe | SRS | diagnostics neutralisés\n")
      cat("exports         : CSV et ENA toujours disponibles\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_PREVALENCE_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_PREVALENCE_OK | 26 IDs UI, 24 sorties, 2 exports réels\n") else quit(status = 1)
