# Vérifie le module Qualité SMART en isolation : sélecteurs dynamiques,
# flags, score de plausibilité, digit preference, age heaping, SD par équipe
# et complétude. Deux scénarios : données complètes puis colonnes absentes.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(mod_qualite_ui("qualite"))
ids <- c(
  "qualite-sq_col_whz_ui", "qualite-sq_col_haz_ui", "qualite-sq_col_waz_ui",
  "qualite-sq_col_muac_ui", "qualite-sq_col_sex_ui", "qualite-sq_col_age_ui",
  "qualite-sq_col_weight_ui", "qualite-sq_col_height_ui",
  "qualite-sq_col_team_ui", "qualite-sq_dp_var_ui",
  "qualite-run_qualite", "qualite-sq_plausibility_html",
  "qualite-sq_flags_table", "qualite-sq_flags_plot",
  "qualite-sq_dp_table", "qualite-sq_dp_plot",
  "qualite-sq_age_summary", "qualite-sq_age_plot",
  "qualite-sq_team_table", "qualite-sq_team_plot",
  "qualite-sq_completude_table"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_QUALITE_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_QUALITE_UI_OK |", length(ids), "IDs namespacés\n")

ui_text <- function(x) {
  if (is.list(x) && !is.null(x$html)) x <- x$html
  gsub("[[:space:]]+", " ", paste(as.character(x), collapse = ""))
}
plain_text <- function(x) gsub("<[^>]+>", "", ui_text(x))

set.seed(37)
n <- 120
mk_team <- function(k, mu, s) {
  z <- rnorm(k)
  (z - mean(z)) / sd(z) * s + mu
}
equipe <- rep(c("E1", "E2", "E3", "E4"), each = 30)
WHZ <- c(mk_team(30, -0.4, 1.00), mk_team(30, -0.4, 0.95),
         mk_team(30, -0.4, 1.15), mk_team(30, -0.4, 1.50))
WHZ[91:92] <- c(-7, 8)              # deux flags WHZ dans l'équipe E4
HAZ <- rnorm(n, -0.7, 1.2); HAZ[3] <- 9      # un flag HAZ
WAZ <- rnorm(n, -0.5, 1.0)                    # aucun flag WAZ
MUAC <- 100L + rep(0:9, length.out = n)       # chiffres uniformes
MUAC[6] <- 60L                                  # un flag MUAC
d <- data.frame(
  WHZ = WHZ, HAZ = HAZ, WAZ = WAZ, MUAC = MUAC,
  sexe = rep(c("M", "F"), n / 2),
  age_mois = rep(6:59, length.out = n),
  poids = round(rnorm(n, 12, 3), 1),
  taille = round(rnorm(n, 85, 10), 1),
  equipe = equipe,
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
  # ── Scénario A : toutes les colonnes, données complètes ────────────────
  shiny::testServer(
    mod_qualite_server,
    args = list(
      df_f = shiny::reactive(d),
      vars_cat = shiny::reactive(c("sexe", "equipe")),
      vars_num = shiny::reactive(c("WHZ", "HAZ", "WAZ", "MUAC", "age_mois",
                                   "poids", "taille"))
    ),
    {
      session$flushReact()

      selecteurs <- list(
        sq_col_whz_ui    = c("sq_col_whz", "WHZ"),
        sq_col_haz_ui    = c("sq_col_haz", "HAZ"),
        sq_col_waz_ui    = c("sq_col_waz", "WAZ"),
        sq_col_muac_ui   = c("sq_col_muac", "MUAC"),
        sq_col_sex_ui    = c("sq_col_sex", "sexe"),
        sq_col_age_ui    = c("sq_col_age", "age_mois"),
        sq_col_weight_ui = c("sq_col_weight", "poids"),
        sq_col_height_ui = c("sq_col_height", "taille"),
        sq_col_team_ui   = c("sq_col_team", "equipe"),
        sq_dp_var_ui     = c("sq_dp_var", "WHZ")
      )
      for (nm in names(selecteurs)) {
        txt <- ui_text(expect_out(output, nm))
        if (!grepl(paste0('id="proxy1-', selecteurs[[nm]][1], '"'), txt,
                   fixed = TRUE))
          stop("Sélecteur non namespacé : ", nm)
        motif <- paste0('value="', selecteurs[[nm]][2], '" selected')
        if (!grepl(motif, txt, fixed = TRUE))
          stop("Détection automatique absente de ", nm, " : ",
               selecteurs[[nm]][2])
      }

      session$setInputs(
        sq_col_whz = "WHZ", sq_col_haz = "HAZ", sq_col_waz = "WAZ",
        sq_col_muac = "MUAC", sq_col_sex = "sexe", sq_col_age = "age_mois",
        sq_col_weight = "poids", sq_col_height = "taille",
        sq_col_team = "equipe", sq_dp_var = "MUAC", run_qualite = 1
      )
      session$flushReact()

      # ── Flags SMART : comptes exacts et qualités ────────────────────────
      fs <- sq_results$flags_summary
      if (is.null(fs) || nrow(fs) != 6) stop("Synthèse des flags absente")
      attendu_n <- c(2L, 1L, 0L, 1L, 4L, 120L)
      if (!identical(fs$`N flaggé`, attendu_n))
        stop("Comptes de flags inattendus : ",
             paste(fs$`N flaggé`, collapse = "/"))
      if (!identical(fs$Qualité[1], "🟡 Acceptable"))
        stop("Qualité WHZ inattendue : ", fs$Qualité[1])
      if (any(fs$Qualité[2:5] != "🟢 Excellent"))
        stop("Qualités des flags HAZ/WAZ/MUAC globaux inattendues")
      if (!identical(fs$Qualité[6], "—"))
        stop("Ligne Total observations sans tiret de qualité")
      flags_json <- as.character(expect_out(output, "sq_flags_table", "json"))
      for (col in c("Indicateur", "N flaggé", "% flaggé", "Seuil", "Qualité")) {
        if (!grepl(col, flags_json, fixed = TRUE))
          stop("Table des flags incomplète : ", col)
      }
      flags_plot <- as.character(expect_out(output, "sq_flags_plot", "json"))
      for (motif in c("Distribution WHZ avec zones de flags SMART")) {
        if (!grepl(motif, flags_plot, fixed = TRUE))
          stop("Graphique des flags incomplet : ", motif)
      }

      # ── Digit preference : chiffres des unités pour MUAC entier ────────
      dp <- sq_results$dp
      if (is.null(dp) || is.null(dp$freq)) stop("Digit preference absente")
      if (!identical(dp$freq$N, c(13L, 12L, 12L, 12L, 12L, 11L, 12L, 12L, 12L, 12L)))
        stop("Distribution des chiffres MUAC inattendue : ",
             paste(dp$freq$N, collapse = "/"))
      if (abs(dp$dps - 0.33) > 1e-9)
        stop("DPS MUAC inattendu (chiffres des unités non utilisés) : ", dp$dps)
      if (!grepl("Excellent", dp$quality, fixed = TRUE))
        stop("Qualité DPS MUAC inattendue : ", dp$quality)
      dp_json <- as.character(expect_out(output, "sq_dp_table", "json"))
      for (motif in c("Chiffre", "Attendu %", "Écart", "DPS = 0.33")) {
        if (!grepl(motif, dp_json, fixed = TRUE))
          stop("Table digit preference incomplète : ", motif)
      }
      dp_plot <- as.character(expect_out(output, "sq_dp_plot", "json"))
      for (motif in c("Digit Preference — MUAC", "Attendu 10%")) {
        if (!grepl(motif, dp_plot, fixed = TRUE))
          stop("Graphique digit preference incomplet : ", motif)
      }

      # ── Age heaping : ratio 1.0 sur une distribution uniforme ──────────
      ah <- sq_results$age_heap
      if (is.null(ah) || is.na(ah$index)) stop("Age heaping absent")
      if (abs(ah$index - 1) > 1e-9)
        stop("Ratio age heaping inattendu : ", ah$index)
      if (!identical(ah$pct_round, 16.7) || !identical(ah$expected_pct, 16.7))
        stop("Pourcentages age heaping inattendus")
      age_txt <- plain_text(expect_out(output, "sq_age_summary"))
      for (motif in c("RATIO AGE HEAPING", "16.7", "% sur multiples de 6",
                      "attendu : 16.7%", "Excellent (ratio ≤ 1.3)",
                      "Ratio ≤ 1.3 : Excellent")) {
        if (!grepl(motif, age_txt, fixed = TRUE))
          stop("Résumé age heaping incomplet : ", motif)
      }
      age_plot <- as.character(expect_out(output, "sq_age_plot", "json"))
      if (!grepl("Distribution des âges — Détection Age Heaping", age_plot,
                 fixed = TRUE))
        stop("Graphique age heaping incomplet")

      # ── SD par équipe : trois équipes OK, une hors norme ───────────────
      sdt <- sq_results$sd_team
      if (is.null(sdt) || nrow(sdt$table) != 4) stop("SD par équipe absentes")
      if (!identical(sdt$table$Équipe, c("E1", "E2", "E3", "E4")))
        stop("Ordre des équipes inattendu")
      if (any(abs(sdt$table$SD[1:3] - c(1, 0.95, 1.15)) > 1e-9))
        stop("SD des équipes E1-E3 inattendues : ",
             paste(sdt$table$SD, collapse = "/"))
      if (sdt$table$SD[4] <= 1.3)
        stop("L'équipe E4 devrait être hors norme : ", sdt$table$SD[4])
      if (!identical(sdt$table$Qualité, c("🟢 OK", "🟢 OK", "🟢 OK", "🔴 Problème")))
        stop("Qualités par équipe inattendues")
      if (!identical(sdt$quality, "🔴 Problème détecté"))
        stop("Synthèse SD par équipe inattendue : ", sdt$quality)
      if (abs(sdt$sd_global - round(sd(d$WHZ), 3)) > 1e-9)
        stop("SD globale inattendue : ", sdt$sd_global)
      team_json <- as.character(expect_out(output, "sq_team_table", "json"))
      for (motif in c("Équipe", "Écart vs global", "Qualité",
                      paste0("SD global = ", sdt$sd_global))) {
        if (!grepl(motif, team_json, fixed = TRUE))
          stop("Table SD par équipe incomplète : ", motif)
      }
      team_plot <- as.character(expect_out(output, "sq_team_plot", "json"))
      for (motif in c("Écart-type WHZ par équipe",
                      paste0("SD global = ", sdt$sd_global))) {
        if (!grepl(motif, team_plot, fixed = TRUE))
          stop("Graphique SD par équipe incomplet : ", motif)
      }

      # ── Complétude : neuf variables, toutes complètes ──────────────────
      cp <- sq_results$completude
      if (is.null(cp) || nrow(cp) != 9) stop("Table de complétude incomplète")
      if (!identical(cp$Variable,
                     c("WHZ", "HAZ", "WAZ", "MUAC", "sexe", "age_mois",
                       "poids", "taille", "equipe")))
        stop("Variables de complétude inattendues")
      if (any(cp$`% complet` != 100))
        stop("Complétude attendue à 100% pour le scénario A")
      if (any(cp$Qualité != "🟢 Excellent"))
        stop("Qualité de complétude inattendue")
      cp_json <- as.character(expect_out(output, "sq_completude_table", "json"))
      for (motif in c("Variable", "N valide", "N manquant", "% complet",
                      "🟢 Excellent")) {
        if (!grepl(motif, cp_json, fixed = TRUE))
          stop("Table de complétude incomplète : ", motif)
      }

      # ── Score de plausibilité : dix critères, somme cohérente ──────────
      pl <- sq_results$plaus
      if (is.null(pl)) stop("Score de plausibilité absent")
      if (pl$n_criteres != 10 || length(pl$scores) != 10)
        stop("Nombre de critères de plausibilité inattendu : ", pl$n_criteres)
      pen <- sum(vapply(pl$scores, function(s) s$penalty, numeric(1)))
      if (pl$total_penalty != pen)
        stop("Pénalité totale incohérente : ", pl$total_penalty, " vs ", pen)
      if (pl$score_global != min(100, pen))
        stop("Score global incohérent : ", pl$score_global)
      if (pl$score_global != 24)
        stop("Score de plausibilité attendu 24, obtenu ", pl$score_global)
      if (!identical(pl$classification, "🟡 ACCEPTABLE (15-24)"))
        stop("Classification inattendue : ", pl$classification)
      if (!identical(pl$scores$flags$valeur, "1.67%"))
        stop("Valeur du critère flags inattendue : ", pl$scores$flags$valeur)
      if (!identical(pl$scores$sd_team$valeur, "1 équipe(s) hors [0.7-1.3]"))
        stop("Valeur du critère équipes inattendue")
      if (!identical(pl$scores$sex_ratio$valeur, "1 (60G / 60F)"))
        stop("Ratio garçons/filles inattendu : ", pl$scores$sex_ratio$valeur)
      if (!identical(pl$scores$completude$valeur, "100%"))
        stop("Valeur du critère complétude inattendue")
      plaus_txt <- plain_text(expect_out(output, "sq_plausibility_html"))
      for (motif in c("SCORE DE PLAUSIBILITÉ SMART", "10 critères évalués",
                      "Pénalité totale : 24 points", "SCORE TOTAL",
                      "1. Flags WHZ hors [-5;+5]", "2. Écart-type WHZ",
                      "4. Digit preference (poids)", "5. Age heaping (multiples de 6)",
                      "6. Ratio garçons/filles", "7. Complétude des mesures anthropo",
                      "10. Homogénéité SD par équipe", "ACCEPTABLE")) {
        if (!grepl(motif, plaus_txt, fixed = TRUE))
          stop("Score de plausibilité incomplet : ", motif)
      }

      cat("scénario A      : 9 variables | 4 flags | 1 équipe hors norme\n")
      cat("score           :", pl$score_global, "points -", pl$classification,
          "| DPS MUAC", dp$dps, "| ratio âge", ah$index, "\n")
    }
  )

  # ── Scénario B : colonnes âge/équipe absentes, complétude dégradée ─────
  set.seed(41)
  n2 <- 120
  WHZ2 <- rnorm(n2, -0.3, 1.0); WHZ2[111:120] <- NA
  HAZ2 <- rnorm(n2, -0.6, 1.1); HAZ2[109:120] <- NA
  d2 <- data.frame(
    WHZ = WHZ2,
    HAZ = HAZ2,
    MUAC = 90L + rep(0:9, length.out = n2),
    sexe = c(rep(c("M", "F"), 30), rep(NA_character_, 60)),
    stringsAsFactors = FALSE
  )

  shiny::testServer(
    mod_qualite_server,
    args = list(
      df_f = shiny::reactive(d2),
      vars_cat = shiny::reactive("sexe"),
      vars_num = shiny::reactive(c("WHZ", "HAZ", "MUAC"))
    ),
    {
      session$setInputs(
        sq_col_whz = "WHZ", sq_col_haz = "HAZ", sq_col_waz = "",
        sq_col_muac = "MUAC", sq_col_sex = "sexe", sq_col_age = "",
        sq_col_weight = "", sq_col_height = "", sq_col_team = "",
        sq_dp_var = "MUAC", run_qualite = 1
      )
      session$flushReact()

      # DP entier : chiffres uniformes, DPS nul
      dp <- sq_results$dp
      if (is.null(dp) || dp$dps != 0)
        stop("DPS nul attendu pour MUAC uniforme : ", dp$dps)

      # Age heaping absent → placeholder, pas de calcul
      age_txt <- plain_text(expect_out(output, "sq_age_summary"))
      for (motif in c("Sélectionnez la colonne Âge (mois)",
                      "lancez le contrôle")) {
        if (!grepl(motif, age_txt, fixed = TRUE))
          stop("Placeholder age heaping incomplet : ", motif)
      }
      age_plot <- as.character(expect_out(output, "sq_age_plot", "json"))
      if (!grepl("Sélectionnez la colonne Âge", age_plot, fixed = TRUE))
        stop("Graphique âge sans placeholder")
      if (!is.null(sq_results$age_heap))
        stop("Age heaping calculé sans colonne d'âge")

      # SD par équipe absentes → sorties neutralisées
      if (!is.null(sq_results$sd_team)) stop("SD par équipe calculées sans équipe")
      expect_neutral(output, "sq_team_table")
      expect_neutral(output, "sq_team_plot")

      # Complétude : quatre variables, quatre niveaux de qualité
      cp <- sq_results$completude
      if (is.null(cp) || nrow(cp) != 4)
        stop("Complétude attendue sur quatre variables")
      if (!identical(cp$Variable, c("WHZ", "HAZ", "MUAC", "sexe")))
        stop("Variables de complétude inattendues en scénario B")
      if (any(abs(cp$`% complet` - c(91.7, 90, 100, 50)) > 1e-9))
        stop("Taux de complétude inattendus : ",
             paste(cp$`% complet`, collapse = "/"))
      if (!identical(cp$Qualité,
                     c("🟡 Acceptable", "🟡 Acceptable", "🟢 Excellent",
                       "🔴 Sérieux")))
        stop("Qualités de complétude inattendues")
      cp_json <- as.character(expect_out(output, "sq_completude_table", "json"))
      for (motif in c("N manquant", "% complet")) {
        if (!grepl(motif, cp_json, fixed = TRUE))
          stop("Table de complétude B incomplète : ", motif)
      }

      # Flags : aucun flag, total 120
      fs <- sq_results$flags_summary
      if (!identical(fs$`N flaggé`, c(0L, 0L, 0L, 0L, 0L, 120L)))
        stop("Flags inattendus en scénario B : ",
             paste(fs$`N flaggé`, collapse = "/"))

      # Score : sept critères, sans digit preference, âge ni équipe
      pl <- sq_results$plaus
      if (pl$n_criteres != 7)
        stop("Nombre de critères attendu 7, obtenu ", pl$n_criteres)
      if (!identical(names(pl$scores),
                     c("flags", "sd_whz", "mean_whz", "skewness", "kurtosis",
                       "sex_ratio", "completude")))
        stop("Critères de plausibilité inattendus : ",
             paste(names(pl$scores), collapse = "/"))
      pen <- sum(vapply(pl$scores, function(s) s$penalty, numeric(1)))
      if (pl$score_global != min(100, pen))
        stop("Score global B incohérent")
      if (!identical(pl$scores$completude$valeur, "93.9%"))
        stop("Complétude anthropo attendue 93.9%, obtenue ",
             pl$scores$completude$valeur)
      plaus_txt <- plain_text(expect_out(output, "sq_plausibility_html"))
      if (!grepl("7 critères évalués", plaus_txt, fixed = TRUE))
        stop("Décompte des critères absent du score B")
      if (grepl("Digit preference", plaus_txt, fixed = TRUE))
        stop("Critère digit preference calculé sans colonne de poids")

      expect_out(output, "sq_flags_table", "json")
      expect_out(output, "sq_flags_plot", "json")
      expect_out(output, "sq_dp_table", "json")
      expect_out(output, "sq_dp_plot", "json")

      cat("scénario B      : sans âge ni équipe | complétude 50-100%\n")
      cat("score           :", pl$score_global, "points -", pl$n_criteres,
          "critères | sorties équipe neutralisées\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_QUALITE_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) {
  cat("CHECK_MOD_QUALITE_OK | 21 IDs UI, 20 sorties, 2 scénarios\n")
} else {
  quit(status = 1)
}
