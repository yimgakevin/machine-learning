# Vérifie les modules univarié et bivarié en isolation : sélecteurs,
# graphiques, statistiques expertes (IC, design, qualité), tests automatiques,
# tailles d'effet, tests multiples BH et exports CSV/XLSX réels.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

# ── UI : IDs namespacés ──────────────────────────────────────────────────────
check_ui <- function(label, html, ids) {
  for (id in ids) {
    if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
      cat(label, "UI_FAIL: ID manquant", id, "\n")
      quit(status = 1)
    }
  }
  cat(label, "UI_OK |", length(ids), "IDs namespacés\n")
}

check_ui("MOD_UNI", as.character(mod_uni_ui("uni")), c(
  "uni-uni_type", "uni-uni_var_ui", "uni-uni_pal", "uni-uni_lbl",
  "uni-uni_interactive", "uni-uni_use_design", "uni-uni_cluster_ui",
  "uni-uni_strata_ui", "uni-uni_weights_ui", "uni-uni_stats_tbl",
  "uni-uni_plot_ui", "uni-uni_dl_plot", "uni-uni_expert_note",
  "uni-uni_expert_tbl", "uni-uni_mod_tbl", "uni-uni_quality_tbl",
  "uni-uni_mask_small", "uni-uni_dl_csv", "uni-uni_dl_xlsx",
  "uni-uni_export_info"
))
check_ui("MOD_BIV", as.character(mod_biv_ui("biv")), c(
  "biv-biv_type", "biv-biv_x_ui", "biv-biv_y_ui", "biv-biv_pal",
  "biv-biv_test_result", "biv-biv_interpretation", "biv-biv_plot",
  "biv-biv_dl_plot", "biv-biv_effect_note", "biv-biv_effect_tbl",
  "biv-biv_multi_note", "biv-biv_multi_tbl", "biv-biv_mask_small",
  "biv-biv_dl_csv", "biv-biv_dl_xlsx", "biv-biv_export_info"
))

ui_text <- function(x) {
  if (is.list(x) && !is.null(x$html)) x <- x$html
  gsub("[[:space:]]+", " ", paste(as.character(x), collapse = ""))
}
plain_text <- function(x) {
  gsub("[[:space:]]+", " ", gsub("<[^>]+>", "", paste(as.character(x), collapse = "")))
}

# ── Données synthétiques ─────────────────────────────────────────────────────
set.seed(123)
n <- 90
region <- rep(c("A", "B", "C"), each = 30)
sexe <- rep(c("M", "F"), length.out = n)
age_group5 <- rep(c("0-5", "6-11", "12-23", "24-35", "36-59"), each = 18)
cluster <- rep(paste0("C", 1:9), each = 10)
d <- data.frame(
  region = region,
  sexe = sexe,
  age_group5 = age_group5,
  cluster = cluster,
  poids_echantillon = round(runif(n, 0.5, 2), 2),
  WHZ = round(rnorm(n, -0.4, 1.0), 2),
  HAZ = round(rnorm(n, -0.6, 1.1), 2),
  WAZ = round(rnorm(n, -0.5, 1.0), 2),
  age = sample(6:59, n, replace = TRUE),
  stringsAsFactors = FALSE
)

vars_cat_r <- shiny::reactive(c("region", "sexe", "age_group5"))
vars_num_r <- shiny::reactive(c("WHZ", "HAZ", "WAZ", "age"))
gpal_r <- function(n, type = "cat") grDevices::hcl.colors(n, "viridis")

expect_out <- function(output, name, classes = NULL) {
  val <- output[[name]]
  if (is.null(val)) stop("Sortie vide : ", name)
  if (!is.null(classes) && !inherits(val, classes)) {
    stop("Classe inattendue pour ", name, " : ",
         paste(class(val), collapse = "/"))
  }
  invisible(val)
}

# ── Module univarié ─────────────────────────────────────────────────────────
ok_uni <- tryCatch({
  # Scénario A : variable catégorielle, sans plan de sondage
  shiny::testServer(
    mod_uni_server,
    args = list(
      df_f = shiny::reactive(d),
      vars_cat = vars_cat_r,
      vars_cat_pie = vars_cat_r,
      vars_num = vars_num_r,
      gpal = gpal_r,
      gprimary = function() "#0077B6",
      gsecondary = function() "#F77F00",
      global_palette = shiny::reactive(NULL)
    ),
    {
      session$setInputs(
        uni_type = "barplot", uni_var = "region",
        uni_pal = "Auto (Global)", uni_lbl = TRUE, uni_interactive = FALSE
      )
      session$flushReact()

      var_ui <- ui_text(expect_out(output, "uni_var_ui"))
      for (motif in c('id="proxy1-uni_var"', 'value="region" selected',
                      'value="sexe"', 'value="age_group5"')) {
        if (!grepl(motif, var_ui, fixed = TRUE))
          stop("Sélecteur de variable incomplet : ", motif)
      }

      stats_tbl <- plain_text(expect_out(output, "uni_stats_tbl"))
      for (motif in c("Modalité N %", "A 30 33.3", "B 30 33.3",
                      "C 30 33.3")) {
        if (!grepl(motif, stats_tbl, fixed = TRUE))
          stop("Statistiques catégorielles incomplètes : ", motif)
      }

      plot <- as.character(expect_out(output, "uni_plot_out", "json"))
      for (motif in c("Distribution de region", "A", "B", "C")) {
        if (!grepl(motif, plot, fixed = TRUE))
          stop("Graphique univarié incomplet : ", motif)
      }
      p_png <- expect_out(output, "uni_dl_plot", "character")
      if (!file.exists(p_png) || file.size(p_png) < 1000)
        stop("Export PNG univarié invalide")
      unlink(p_png)

      note <- plain_text(expect_out(output, "uni_expert_note"))
      for (motif in c("Variable : region", "type : catégorielle",
                      "Sans pondération", "Wilson")) {
        if (!grepl(motif, note, fixed = TRUE))
          stop("Note experte incomplète : ", motif)
      }

      expert_tbl <- as.character(expect_out(output, "uni_expert_tbl", "json"))
      for (col in c("Modalite", "N", "Cas", "Prév. (%)", "IC bas (%)",
                    "IC haut (%)", "DEFF", "Methode")) {
        if (!grepl(col, expert_tbl, fixed = TRUE))
          stop("Table experte catégorielle incomplète : ", col)
      }
      mod_tbl <- as.character(expect_out(output, "uni_mod_tbl", "json"))
      if (!grepl("Prév. (%)", mod_tbl, fixed = TRUE))
        stop("Table des modalités incomplète")

      quality_tbl <- as.character(expect_out(output, "uni_quality_tbl", "json"))
      for (col in c("Variable", "Type", "N valides", "Manquants",
                    "% manquants", "Modalités", "Valeurs extrêmes (3 IQR)")) {
        if (!grepl(col, quality_tbl, fixed = TRUE))
          stop("Table de qualité incomplète : ", col)
      }

      info <- plain_text(expect_out(output, "uni_export_info"))
      for (motif in c("2 tableau(x)", "Modalités IC", "Qualité", "activée")) {
        if (!grepl(motif, info, fixed = TRUE))
          stop("Information d'export uni incomplète : ", motif)
      }

      p_csv <- expect_out(output, "uni_dl_csv", "character")
      csv <- utils::read.csv(p_csv, check.names = FALSE, fileEncoding = "UTF-8")
      if (!setequal(unique(csv$Table), c("Modalités IC", "Qualité")))
        stop("Tableaux absents du CSV uni : ",
             paste(unique(csv$Table), collapse = ", "))
      for (col in c("Modalite", "N", "Cas", "Prév. (%)", "IC bas (%)",
                    "IC haut (%)", "DEFF", "Methode", "Diffusion")) {
        if (!col %in% names(csv)) stop("Colonne absente du CSV uni : ", col)
      }
      if (!all(csv$Diffusion == "Libre"))
        stop("Masquage inattendu pour des strates de 30 observations")
      if (!all(csv$Methode[csv$Table == "Modalités IC"] == "Wilson"))
        stop("Méthode Wilson absente du CSV uni")

      p_xlsx <- expect_out(output, "uni_dl_xlsx", "character")
      sheets <- openxlsx::getSheetNames(p_xlsx)
      if (!setequal(sheets, c("Modalités IC", "Qualité")))
        stop("Classeur Excel uni incomplet : ", paste(sheets, collapse = ", "))

      cat("uni A           : barplot région | 3 modalités | export Wilson\n")
    }
  )

  # Scénario B : variable numérique, plan de sondage actif
  shiny::testServer(
    mod_uni_server,
    args = list(
      df_f = shiny::reactive(d),
      vars_cat = vars_cat_r,
      vars_cat_pie = vars_cat_r,
      vars_num = vars_num_r,
      gpal = gpal_r,
      gprimary = function() "#0077B6",
      gsecondary = function() "#F77F00",
      global_palette = shiny::reactive(NULL)
    ),
    {
      session$setInputs(
        uni_type = "histo", uni_var = "WHZ",
        uni_pal = "Auto (Global)", uni_lbl = TRUE, uni_interactive = FALSE,
        uni_use_design = TRUE, uni_cluster = "cluster",
        uni_strata = "region", uni_weights = "poids_echantillon"
      )
      session$flushReact()

      var_ui <- ui_text(expect_out(output, "uni_var_ui"))
      for (motif in c('id="proxy1-uni_var"', 'value="WHZ" selected',
                      'value="HAZ"', 'value="age"')) {
        if (!grepl(motif, var_ui, fixed = TRUE))
          stop("Sélecteur numérique incomplet : ", motif)
      }
      for (nm in c("uni_cluster_ui", "uni_strata_ui", "uni_weights_ui")) {
        txt <- ui_text(expect_out(output, nm))
        if (!grepl('id="proxy1-', txt, fixed = TRUE))
          stop("Contrôle de design non namespacé : ", nm)
      }

      stats_tbl <- plain_text(expect_out(output, "uni_stats_tbl"))
      for (motif in c("Statistique Valeur", "N valides 90",
                      paste0("Moyenne ", round(mean(d$WHZ), 4)))) {
        if (!grepl(motif, stats_tbl, fixed = TRUE))
          stop("Statistiques numériques incomplètes : ", motif)
      }

      plot <- as.character(expect_out(output, "uni_plot_out", "json"))
      if (!grepl("Densité", plot, fixed = TRUE))
        stop("Histogramme univarié incomplet")

      note <- plain_text(expect_out(output, "uni_expert_note"))
      for (motif in c("Variable : WHZ", "type : numérique",
                      "Plan de sondage actif", "pondérées", "design-based")) {
        if (!grepl(motif, note, fixed = TRUE))
          stop("Note experte avec design incomplète : ", motif)
      }

      e <- uni_expert()
      for (motif in c("Moyenne pondérée", "IC95 pondéré — bas",
                      "IC95 pondéré — haut")) {
        if (!motif %in% e$summary$Mesure)
          stop("Résumé pondéré incomplet : ", motif)
      }
      if (nrow(e$modalities) != 0)
        stop("Modalités inattendues pour une variable numérique")

      expert_tbl <- as.character(expect_out(output, "uni_expert_tbl", "json"))
      for (col in c("Mesure", "Valeur")) {
        if (!grepl(col, expert_tbl, fixed = TRUE))
          stop("Table experte numérique incomplète : ", col)
      }
      mod_tbl <- as.character(expect_out(output, "uni_mod_tbl", "json"))
      if (!grepl("Message", mod_tbl, fixed = TRUE))
        stop("Table de renvoi numérique incomplète")

      info <- plain_text(expect_out(output, "uni_export_info"))
      for (motif in c("2 tableau(x)", "Résumé", "Qualité")) {
        if (!grepl(motif, info, fixed = TRUE))
          stop("Information d'export numérique incomplète : ", motif)
      }

      p_csv <- expect_out(output, "uni_dl_csv", "character")
      csv <- utils::read.csv(p_csv, check.names = FALSE, fileEncoding = "UTF-8")
      if (!setequal(unique(csv$Table), c("Résumé", "Qualité")))
        stop("Tableaux absents du CSV numérique : ",
             paste(unique(csv$Table), collapse = ", "))
      if (!any(csv$Mesure == "Moyenne pondérée", na.rm = TRUE))
        stop("Moyenne pondérée absente du CSV numérique")

      p_xlsx <- expect_out(output, "uni_dl_xlsx", "character")
      sheets <- openxlsx::getSheetNames(p_xlsx)
      if (!setequal(sheets, c("Résumé", "Qualité")))
        stop("Classeur Excel numérique incomplet : ",
             paste(sheets, collapse = ", "))

      cat("uni B           : histogramme WHZ | plan grappes/strates/poids\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_UNI_FAIL:", conditionMessage(e), "\n")
  FALSE
})

# ── Module bivarié ──────────────────────────────────────────────────────────
ok_biv <- tryCatch({
  # Scénario A : quali × quali, association nulle contrôlée
  shiny::testServer(
    mod_biv_server,
    args = list(
      df_f = shiny::reactive(d),
      vars_cat = vars_cat_r,
      vars_num = vars_num_r,
      gpal = gpal_r,
      global_palette = shiny::reactive(NULL)
    ),
    {
      session$setInputs(
        biv_type = "dodge", biv_x = "region", biv_y = "sexe",
        biv_pal = "Auto (Global)"
      )
      session$flushReact()

      x_ui <- ui_text(expect_out(output, "biv_x_ui"))
      for (motif in c('id="proxy1-biv_x"', 'value="region" selected',
                      'value="sexe"', 'value="age_group5"')) {
        if (!grepl(motif, x_ui, fixed = TRUE))
          stop("Sélecteur X catégoriel incomplet : ", motif)
      }
      y_ui <- ui_text(expect_out(output, "biv_y_ui"))
      for (motif in c('id="proxy1-biv_y"', 'value="sexe" selected')) {
        if (!grepl(motif, y_ui, fixed = TRUE))
          stop("Sélecteur Y catégoriel incomplet : ", motif)
      }

      test_txt <- ui_text(expect_out(output, "biv_test_result"))
      for (motif in c("Test : Test du Chi²", "p-valeur : 1")) {
        if (!grepl(motif, test_txt, fixed = TRUE))
          stop("Test automatique incomplet : ", motif)
      }
      interp_raw <- ui_text(expect_out(output, "biv_interpretation"))
      interp <- plain_text(expect_out(output, "biv_interpretation"))
      for (motif in c("alerte-box")) {
        if (!grepl(motif, interp_raw, fixed = TRUE))
          stop("Interprétation bivariée incomplète : ", motif)
      }
      for (motif in c("χ²", "Pas d'association NS")) {
        if (!grepl(motif, interp, fixed = TRUE))
          stop("Interprétation bivariée incomplète : ", motif)
      }

      plot <- as.character(expect_out(output, "biv_plot", "json"))
      for (motif in c("region", "sexe", "Effectif")) {
        if (!grepl(motif, plot, fixed = TRUE))
          stop("Barplot groupé incomplet : ", motif)
      }

      eff_note <- plain_text(expect_out(output, "biv_effect_note"))
      for (motif in c("region", "sexe", "V de Cramér")) {
        if (!grepl(motif, eff_note, fixed = TRUE))
          stop("Note des tailles d'effet incomplète : ", motif)
      }

      eff <- biv_effects()
      if (!identical(eff$Mesure, c("Chi²", "ddl", "p", "V de Cramér", "N")))
        stop("Lignes des tailles d'effet inattendues")
      if (any(abs(eff$Valeur - c(0, 2, 1, 0, 90)) > 1e-9))
        stop("Valeurs des tailles d'effet inattendues : ",
             paste(eff$Valeur, collapse = "/"))

      multi <- biv_multi()
      if (is.null(multi) || nrow(multi) != 6)
        stop("Nombre de tests multiples inattendu : ", nrow(multi))
      multi_note <- plain_text(expect_out(output, "biv_multi_note"))
      for (motif in c("Tests de sexe", paste0(nrow(multi), " tests"),
                      "Benjamini-Hochberg")) {
        if (!grepl(motif, multi_note, fixed = TRUE))
          stop("Note des tests multiples incomplète : ", motif,
               " | ", multi_note)
      }
      multi_tbl <- as.character(expect_out(output, "biv_multi_tbl", "json"))
      for (col in c("Variable", "Test", "Statistique", "ddl", "p",
                    "p ajusté (BH)", "Significatif 5 %")) {
        if (!grepl(col, multi_tbl, fixed = TRUE))
          stop("Table des tests multiples incomplète : ", col)
      }

      info <- plain_text(expect_out(output, "biv_export_info"))
      for (motif in c("2 tableau(x)", "Tailles d'effet", "Tests multiples BH")) {
        if (!grepl(motif, info, fixed = TRUE))
          stop("Information d'export biv incomplète : ", motif)
      }

      p_csv <- expect_out(output, "biv_dl_csv", "character")
      csv <- utils::read.csv(p_csv, check.names = FALSE, fileEncoding = "UTF-8")
      if (!setequal(unique(csv$Table), c("Tailles d'effet", "Tests multiples BH")))
        stop("Tableaux absents du CSV biv : ",
             paste(unique(csv$Table), collapse = ", "))
      for (col in c("Mesure", "Valeur", "Variable", "p", "p ajusté (BH)")) {
        if (!col %in% names(csv)) stop("Colonne absente du CSV biv : ", col)
      }
      if (!any(csv$Mesure == "V de Cramér", na.rm = TRUE))
        stop("Taille d'effet absente du CSV biv")

      p_xlsx <- expect_out(output, "biv_dl_xlsx", "character")
      sheets <- openxlsx::getSheetNames(p_xlsx)
      if (!setequal(sheets, c("Tailles d'effet", "Tests multiples BH")))
        stop("Classeur Excel biv incomplet : ", paste(sheets, collapse = ", "))

      cat("biv A           : chi² nul contrôlé | V de Cramér = 0 | 6 tests BH\n")
    }
  )

  # Scénario B : quanti × quanti, le sélecteur X doit proposer les numériques
  shiny::testServer(
    mod_biv_server,
    args = list(
      df_f = shiny::reactive(d),
      vars_cat = vars_cat_r,
      vars_num = vars_num_r,
      gpal = gpal_r,
      global_palette = shiny::reactive(NULL)
    ),
    {
      session$setInputs(
        biv_type = "scatter", biv_x = "WHZ", biv_y = "HAZ",
        biv_z = "region", biv_pal = "Auto (Global)"
      )
      session$flushReact()

      x_ui <- ui_text(expect_out(output, "biv_x_ui"))
      for (motif in c('id="proxy1-biv_x"', "Variable X (continue)",
                      'value="WHZ" selected', 'value="HAZ"', 'value="age"')) {
        if (!grepl(motif, x_ui, fixed = TRUE))
          stop("Sélecteur X numérique incomplet : ", motif)
      }
      y_ui <- ui_text(expect_out(output, "biv_y_ui"))
      for (motif in c('id="proxy1-biv_y"', "Variable Y (continue)",
                      'value="HAZ" selected')) {
        if (!grepl(motif, y_ui, fixed = TRUE))
          stop("Sélecteur Y numérique incomplet : ", motif)
      }

      plot <- as.character(expect_out(output, "biv_plot", "json"))
      for (motif in c("WHZ", "HAZ")) {
        if (!grepl(motif, plot, fixed = TRUE))
          stop("Nuage de points incomplet : ", motif)
      }
      p_png <- expect_out(output, "biv_dl_plot", "character")
      if (!file.exists(p_png) || file.size(p_png) < 1000)
        stop("Export PNG bivarié invalide")
      unlink(p_png)

      test_txt <- ui_text(expect_out(output, "biv_test_result"))
      for (motif in c("Test :", "p-valeur :")) {
        if (!grepl(motif, test_txt, fixed = TRUE))
          stop("Test quanti × quanti incomplet : ", motif)
      }
      interp <- plain_text(expect_out(output, "biv_interpretation"))
      if (!grepl("corrélation", interp, ignore.case = TRUE))
        stop("Interprétation de corrélation absente")

      eff <- biv_effects()
      if (!all(c("r Pearson", "ρ Spearman") %in% eff$Mesure) || nrow(eff) != 5)
        stop("Tailles d'effet quantitatives incomplètes")
      eff_tbl <- as.character(expect_out(output, "biv_effect_tbl", "json"))
      for (col in c("Mesure", "Valeur")) {
        if (!grepl(col, eff_tbl, fixed = TRUE))
          stop("Table des tailles d'effet incomplète : ", col)
      }

      multi <- biv_multi()
      if (is.null(multi) || nrow(multi) != 6)
        stop("Nombre de tests multiples (HAZ) inattendu : ", nrow(multi))
      expect_out(output, "biv_multi_tbl", "json")

      info <- plain_text(expect_out(output, "biv_export_info"))
      if (!grepl("2 tableau(x)", info, fixed = TRUE))
        stop("Information d'export quanti × quanti incomplète")

      cat("biv B           : nuage WHZ × HAZ | X numérique | r Pearson\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_BIV_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok_uni && ok_biv) {
  cat("CHECK_MOD_UNI_BIV_OK | 36 IDs UI, 30 sorties, 4 scénarios\n")
} else {
  quit(status = 1)
}
