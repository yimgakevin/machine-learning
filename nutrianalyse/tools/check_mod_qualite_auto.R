# Vérifie le module Contrôle Qualité Automatique : score pondéré, flags,
# complétude, digit preference (4 variables), cohérence, anomalies par cluster,
# rapport et export CSV. Deux scénarios : complet, puis colonnes absentes et
# données insuffisantes.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(qualiteAutoUI("qc"))
ids <- c(
  "qc-run_qc", "qc-qc_status_badge", "qc-qc_score_global_panel",
  "qc-qc_dp_weight", "qc-qc_dp_weight_result", "qc-qc_dp_height",
  "qc-qc_dp_height_result", "qc-qc_dp_muac", "qc-qc_dp_muac_result",
  "qc-qc_dp_age", "qc-qc_dp_age_result", "qc-qc_age_height",
  "qc-qc_age_height_result", "qc-qc_weight_height",
  "qc-qc_weight_height_result", "qc-qc_flags_table", "qc-qc_flags_summary",
  "qc-qc_cluster_alert", "qc-qc_cluster_table", "qc-qc_cluster_plot",
  "qc-qc_completeness", "qc-qc_completeness_table", "qc-qc_full_report",
  "qc-qc_download_report"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_QUALITE_AUTO_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_QUALITE_AUTO_UI_OK |", length(ids), "IDs namespacés\n")

ui_text <- function(x) {
  if (is.list(x) && !is.null(x$html)) x <- x$html
  gsub("[[:space:]]+", " ", paste(as.character(x), collapse = ""))
}
plain_text <- function(x) {
  gsub("[[:space:]]+", " ", gsub("<[^>]+>", "", paste(as.character(x), collapse = "")))
}

mk <- function(k, mu, sigma) {
  z <- rnorm(k)
  (z - mean(z)) / sd(z) * sigma + mu
}

set.seed(73)
n <- 120
age <- rep(6:59, length.out = n)
taille <- round(45 + 1.2 * age + rnorm(n, 0, 3))
poids <- round(2 + 0.12 * taille + rnorm(n, 0, 1.2))
muac <- round(90 + 1.0 * age + rnorm(n, 0, 8), 1)
cluster <- rep(paste0("C", 1:8), each = 15)
# Clusters 7 et 8 construits sans dépasser ±5 : aucun flag SMART ne doit
# apparaître, seule la dispersion/la moyenne déclenche l'anomalie.
# Cluster 7 : 12 valeurs à 1 et 3 à 5 -> moyenne 1,8, écart-type ~1,66 (critique).
# Cluster 8 : 8 valeurs à -2 et 7 à 2 -> moyenne 0,1, écart-type ~2 (suspect).
whz_parts <- c(lapply(1:6, function(i) mk(15, -0.4, 1.0)),
               list(c(rep(1, 12), rep(5, 3)), c(rep(-2, 8), rep(2, 7))))
d <- data.frame(
  poids = poids,
  taille = taille,
  muac = muac,
  age = age,
  sexe = rep(c("M", "F"), n / 2),
  cluster = cluster,
  GAM = rbinom(n, 1, 0.12),
  .whz = unlist(whz_parts),
  .haz = mk(n, -1.0, 1.2),
  .waz = mk(n, -0.9, 1.0),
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

dp_score <- function(dps) {
  if (is.na(dps)) 10
  else if (dps <= 7) 20
  else if (dps <= 12) 15
  else if (dps <= 20) 8
  else 0
}

ok <- tryCatch({
  # ── Scénario A : toutes les colonnes, deux clusters anomaliques ─────────
  shiny::testServer(
    qualiteAutoServer,
    args = list(
      df_f = shiny::reactive(d),
      map_cols = shiny::reactive(list(
        weight = "poids", height = "taille", muac = "muac",
        age = "age", sex = "sexe", cluster = "cluster"
      )),
      audit_log = NULL,
      lang = shiny::reactive("fr")
    ),
    {
      session$setInputs(run_qc = 1)
      session$flushReact()

      res <- qc_results()
      if (is.null(res)) stop("Résultats qualité vides")
      for (nm in c("dp_weight", "dp_height", "dp_muac", "dp_age",
                   "age_heaping", "cluster_analysis", "completeness", "flags",
                   "quality_score")) {
        if (is.null(res[[nm]])) stop("Bloc qualité absent : ", nm)
      }

      # ── Digit preference : DPS recalculé depuis les fréquences ──────────
      for (nm in c("dp_weight", "dp_height", "dp_muac", "dp_age")) {
        dp <- res[[nm]]
        if (dp$n != 120) stop("Effectif DPS inattendu pour ", nm, " : ", dp$n)
        freq <- dp$freq
        if (nrow(freq) != 10 || sum(freq$Freq) != 120)
          stop("Fréquences DPS incomplètes pour ", nm)
        dps_recalc <- round(sum(abs(freq$Freq - 120 / 10)) / 120 * 100, 1)
        if (abs(dp$dps - dps_recalc) > 1e-9)
          stop("DPS incohérent pour ", nm, " : ", dp$dps, " vs ", dps_recalc)
        attendu <- if (dp$dps <= 7) "Bon (0–7)"
                   else if (dp$dps <= 12) "Acceptable (8–12)"
                   else if (dp$dps <= 20) "Problématique (13–20)"
                   else "Sérieux (>20)"
        if (!identical(dp$classification, attendu))
          stop("Classification DPS inattendue pour ", nm, " : ", dp$classification)
      }

      # ── Age heaping : indices recalculés ────────────────────────────────
      ah <- res$age_heaping
      if (abs(ah$index_6 - round(mean(age %% 6 == 0) * 100, 1)) > 1e-9)
        stop("Indice multiple de 6 incohérent")
      if (abs(ah$index_12 - round(mean(age %% 12 == 0) * 100, 1)) > 1e-9)
        stop("Indice multiple de 12 incohérent")
      if (!identical(ah$classification, "Acceptable"))
        stop("Classification age heaping inattendue : ", ah$classification)

      # ── Score global : composantes et somme ─────────────────────────────
      qs <- res$quality_score
      if (!identical(names(qs$scores),
                     c("completude", "dp_poids", "dp_taille", "flags", "sd_whz")))
        stop("Composantes du score inattendues : ",
             paste(names(qs$scores), collapse = "/"))
      if (qs$scores$completude != 25)
        stop("Score de complétude attendu à 25")
      if (qs$scores$flags != 20)
        stop("Score de flags attendu à 20 (aucun flag)")
      if (qs$scores$dp_poids != dp_score(res$dp_weight$dps))
        stop("Score DPS poids incohérent")
      if (qs$scores$dp_taille != dp_score(res$dp_height$dps))
        stop("Score DPS taille incohérent")
      sd_whz <- sd(d$.whz)
      sd_score <- if (sd_whz >= 0.8 && sd_whz <= 1.2) 15
                  else if (sd_whz >= 0.7 && sd_whz <= 1.3) 10
                  else if (sd_whz >= 0.6 && sd_whz <= 1.5) 5
                  else 0
      if (qs$scores$sd_whz != sd_score)
        stop("Score SD WHZ incohérent : ", qs$scores$sd_whz, " vs ", sd_score)
      if (qs$total != sum(unlist(qs$scores)))
        stop("Total du score incohérent")
      if (qs$max != 100) stop("Maximum du score attendu à 100 : ", qs$max)
      if (qs$score != round(qs$total / qs$max * 100, 0))
        stop("Score global incohérent : ", qs$score)
      attendu_label <- if (qs$score >= 80) "EXCELLENT"
                       else if (qs$score >= 60) "BON"
                       else if (qs$score >= 40) "PROBLÉMATIQUE"
                       else "SÉRIEUX"
      if (!identical(qs$classification$label, attendu_label))
        stop("Classification du score inattendue : ", qs$classification$label)

      # ── Flags SMART : trois indicateurs, aucun flag ─────────────────────
      fl <- res$flags
      if (nrow(fl) != 3 || !identical(fl$Indicateur, c("WHZ", "HAZ", "WAZ")))
        stop("Lignes de flags inattendues")
      if (any(fl$N != 120) || any(fl$Flags_abs != 0) || any(fl$Pct_flags != 0))
        stop("Flags inattendus alors que les z-scores sont bornés")
      flags_tbl <- as.character(expect_out(output, "qc_flags_table", "json"))
      for (col in c("Indicateur", "N", "Flags_abs", "Pct_flags", "Mean", "SD")) {
        if (!grepl(col, flags_tbl, fixed = TRUE))
          stop("Table des flags incomplète : ", col)
      }
      flags_txt <- plain_text(expect_out(output, "qc_flags_summary"))
      for (motif in c("0 flags sur 360 mesures (0%)", "Seuil SMART")) {
        if (!grepl(motif, flags_txt, fixed = TRUE))
          stop("Résumé des flags incomplet : ", motif)
      }

      # ── Complétude : neuf variables mappées à 100 % ─────────────────────
      cp <- res$completeness
      if (nrow(cp) != 9) stop("Complétude attendue sur neuf variables")
      if (any(cp$Pct_complet != 100) || any(cp$N_manquant != 0))
        stop("Complétude attendue à 100 % pour le scénario A")
      cp_tbl <- as.character(expect_out(output, "qc_completeness_table", "json"))
      for (col in c("Variable", "Colonne", "N_total", "N_valide",
                    "N_manquant", "Pct_complet")) {
        if (!grepl(col, cp_tbl, fixed = TRUE))
          stop("Table de complétude incomplète : ", col)
      }
      cp_plot <- as.character(expect_out(output, "qc_completeness", "json"))
      for (motif in c("Complétude (%)", "Poids", "Taille", "WHZ")) {
        if (!grepl(motif, cp_plot, fixed = TRUE))
          stop("Graphique de complétude incomplet : ", motif)
      }

      # ── Anomalies par cluster : six OK, une critique, une suspecte ──────
      ca <- res$cluster_analysis
      if (nrow(ca) != 8) stop("Huit clusters attendus")
      if (!identical(ca$Cluster, paste0("C", 1:8)))
        stop("Ordre des clusters inattendu")
      if (any(ca$N != 15)) stop("Tailles de cluster inattendues")
      if (any(ca$whz_flags != 0)) stop("Flags de cluster inattendus")
      if (any(!is.na(ca$DP_poids)))
        stop("DPS de cluster calculé sous le seuil de 30 observations")
      if (!identical(ca$Anomalie, c(rep(0, 6), 4, 2)))
        stop("Scores d'anomalie inattendus : ",
             paste(ca$Anomalie, collapse = "/"))
      if (!identical(ca$Statut,
                     c(rep("🟢 OK", 6), "🔴 CRITIQUE", "🟠 SUSPECT")))
        stop("Statuts de cluster inattendus")
      alert <- plain_text(expect_out(output, "qc_cluster_alert"))
      for (motif in c("1 cluster(s) CRITIQUE(S)", "1 suspect(s)")) {
        if (!grepl(motif, alert, fixed = TRUE))
          stop("Alerte cluster incomplète : ", motif)
      }
      cl_tbl <- as.character(expect_out(output, "qc_cluster_table", "json"))
      for (col in c("Cluster", "N", "whz_mean", "whz_sd", "whz_flags",
                    "DP_poids", "Anomalie", "Statut")) {
        if (!grepl(col, cl_tbl, fixed = TRUE))
          stop("Table cluster incomplète : ", col)
      }
      cl_plot <- as.character(expect_out(output, "qc_cluster_plot", "json"))
      for (motif in c("Clusters: Moyenne vs SD du WHZ", "CRITIQUE", "SUSPECT")) {
        if (!grepl(motif, cl_plot, fixed = TRUE))
          stop("Graphique cluster incomplet : ", motif)
      }

      # ── Cohérence poids/taille et âge/taille ────────────────────────────
      for (nm in c("qc_weight_height", "qc_age_height")) {
        expect_out(output, nm, "json")
      }
      wh_txt <- plain_text(expect_out(output, "qc_weight_height_result"))
      if (!grepl("Cohérence satisfaisante", wh_txt, fixed = TRUE))
        stop("Cohérence poids/taille non satisfaisante : ", wh_txt)
      ah_txt <- plain_text(expect_out(output, "qc_age_height_result"))
      if (!grepl("Cohérence satisfaisante", ah_txt, fixed = TRUE))
        stop("Cohérence âge/taille non satisfaisante : ", ah_txt)
      for (nm in c("qc_weight_height_result", "qc_age_height_result")) {
        if (!grepl("Corrélation: r =", plain_text(expect_out(output, nm)),
                   fixed = TRUE))
          stop("Corrélation absente de ", nm)
      }

      # ── Digit preference : quatre graphiques et quatre lectures ─────────
      for (nm in c("qc_dp_weight", "qc_dp_height", "qc_dp_muac", "qc_dp_age")) {
        expect_out(output, nm, "json")
      }
      for (nm in c("qc_dp_weight_result", "qc_dp_height_result",
                   "qc_dp_muac_result", "qc_dp_age_result")) {
        txt <- plain_text(expect_out(output, nm))
        for (motif in c("DPS =", "Classification:", "Chi² p=")) {
          if (!grepl(motif, txt, fixed = TRUE))
            stop("Lecture DPS incomplète pour ", nm, " : ", motif)
        }
      }
      dp_titles <- c(
        qc_dp_weight = "Distribution des derniers chiffres — Poids",
        qc_dp_height = "Distribution des derniers chiffres — Taille",
        qc_dp_muac   = "Distribution des derniers chiffres — MUAC",
        qc_dp_age    = "Distribution des derniers chiffres — Âge"
      )
      for (nm in names(dp_titles)) {
        js <- as.character(expect_out(output, nm, "json"))
        if (!grepl(dp_titles[[nm]], js, fixed = TRUE))
          stop("Titre DPS absent de ", nm)
      }

      # ── Bandeau, panneau de score et rapport complet ────────────────────
      badge <- plain_text(expect_out(output, "qc_status_badge"))
      badge <- gsub(" ?/100", "/100", badge)
      if (!grepl(paste0(qs$score, "/100"), badge, fixed = TRUE))
        stop("Score absent du badge : ", badge)
      panel <- plain_text(expect_out(output, "qc_score_global_panel"))
      for (motif in c("Score Qualité SMART — Résultat de l'Audit", "/100",
                      qs$classification$label, "Complétude", "DP Poids",
                      "DP Taille", "Flags SMART", "SD WHZ")) {
        if (!grepl(motif, panel, fixed = TRUE))
          stop("Panneau de score incomplet : ", motif)
      }
      report <- plain_text(expect_out(output, "qc_full_report"))
      for (motif in c("Rapport d'Audit Qualité SMART",
                      paste0("Score global: ", qs$score, "/100"),
                      "1. Score de Qualité Global", "Complétude variables clés",
                      "2. Digit Preference",
                      paste0("Poids: DPS=", res$dp_weight$dps),
                      paste0("Taille: DPS=", res$dp_height$dps),
                      paste0("MUAC: DPS=", res$dp_muac$dps),
                      paste0("Âge: DPS=", res$dp_age$dps))) {
        if (!grepl(motif, report, fixed = TRUE))
          stop("Rapport complet incomplet : ", motif)
      }

      # ── Export CSV : cinq critères + TOTAL ──────────────────────────────
      p <- expect_out(output, "qc_download_report", "character")
      rep <- utils::read.csv(p, check.names = FALSE, fileEncoding = "UTF-8")
      if (!identical(names(rep), c("Critere", "Score", "Detail")))
        stop("Colonnes du rapport CSV inattendues")
      if (nrow(rep) != 6 || rep$Critere[6] != "TOTAL")
        stop("Ligne TOTAL ou nombre de critères inattendu")
      if (!identical(sort(rep$Critere[1:5]),
                     sort(c("completude", "dp_poids", "dp_taille", "flags",
                            "sd_whz"))))
        stop("Critères du rapport CSV inattendus")
      if (rep$Score[rep$Critere == "TOTAL"] != qs$score)
        stop("Score TOTAL du CSV incohérent")
      if (rep$Detail[rep$Critere == "TOTAL"] != qs$classification$label)
        stop("Classification TOTAL du CSV incohérente")

      cat("scénario A      : score", qs$score, "/100 -", qs$classification$label,
          "| 1 critique + 1 suspect\n")
      cat("digit preference: poids", res$dp_weight$dps, "| taille",
          res$dp_height$dps, "| MUAC", res$dp_muac$dps, "| âge", res$dp_age$dps,
          "\n")
    }
  )

  # ── Scénario B : colonnes absentes, données insuffisantes ─────────────
  set.seed(91)
  n2 <- 120
  poids2 <- c(round(rnorm(20, 12, 3), 1), rep(NA_real_, 100))
  age2 <- c(rep(6:45, length.out = 40), rep(NA_real_, 80))
  d2 <- data.frame(
    poids = poids2,
    age = age2,
    sexe = rep(c("M", "F"), n2 / 2),
    stringsAsFactors = FALSE
  )

  shiny::testServer(
    qualiteAutoServer,
    args = list(
      df_f = shiny::reactive(d2),
      map_cols = shiny::reactive(list(
        weight = "poids", height = NULL, muac = NULL,
        age = "age", sex = "sexe", cluster = NULL
      )),
      audit_log = NULL,
      lang = shiny::reactive("fr")
    ),
    {
      session$setInputs(run_qc = 1)
      session$flushReact()

      res <- qc_results()
      if (is.null(res)) stop("Résultats qualité vides en scénario B")

      # DP insuffisant : 20 valeurs < 30
      dpw <- res$dp_weight
      if (!is.na(dpw$dps) || dpw$classification != "Insuffisant")
        stop("DPS poids attendu insuffisant avec 20 valeurs")
      if (!is.null(dpw$freq)) stop("Fréquences DPS inattendues si insuffisant")
      dpw_txt <- plain_text(expect_out(output, "qc_dp_weight_result"))
      if (!grepl("Données insuffisantes pour ce test", dpw_txt, fixed = TRUE))
        stop("Message DPS insuffisant absent : ", dpw_txt)
      dpw_plot <- as.character(expect_out(output, "qc_dp_weight", "json"))
      if (!grepl("Données insuffisantes", dpw_plot, fixed = TRUE))
        stop("Graphique DPS insuffisant incomplet")

      # Age heaping insuffisant : 40 valeurs < 50
      ah <- res$age_heaping
      if (ah$classification != "Insuffisant" || !is.null(ah$index_6))
        stop("Age heaping attendu insuffisant avec 40 valeurs")

      # Sorties sans hauteur, MUAC, ni cluster : neutralisées
      for (nm in c("qc_dp_height", "qc_dp_height_result", "qc_dp_muac",
                   "qc_dp_muac_result", "qc_weight_height",
                   "qc_weight_height_result", "qc_age_height",
                   "qc_age_height_result", "qc_flags_table",
                   "qc_flags_summary", "qc_cluster_table", "qc_cluster_plot")) {
        expect_neutral(output, nm)
      }
      alert <- plain_text(expect_out(output, "qc_cluster_alert"))
      if (!grepl("Pas de colonne cluster/grappe détectée", alert, fixed = TRUE))
        stop("Placeholder cluster absent")

      # Complétude : variables non mappées à 0 %
      cp <- res$completeness
      if (nrow(cp) != 9) stop("Neuf lignes de complétude attendues")
      attendu <- c(Poids = 16.7, Taille = 0, Age = 33.3, Sexe = 100,
                   MUAC = 0, Cluster = 0, WHZ = 0, HAZ = 0, WAZ = 0)
      if (any(abs(cp$Pct_complet - attendu[cp$Variable]) > 1e-9))
        stop("Taux de complétude inattendus en scénario B : ",
             paste(cp$Pct_complet, collapse = "/"))
      cp_json <- as.character(expect_out(output, "qc_completeness_table", "json"))
      if (!grepl("Pct_complet", cp_json, fixed = TRUE))
        stop("Table de complétude B incomplète")

      # Score : complétude + DPS poids uniquement, maximum 45
      qs <- res$quality_score
      if (!identical(names(qs$scores), c("completude", "dp_poids")))
        stop("Composantes du score B inattendues : ",
             paste(names(qs$scores), collapse = "/"))
      if (qs$scores$completude != 12)
        stop("Complétude attendue à 12 points (50 %) : ", qs$scores$completude)
      if (qs$scores$dp_poids != 10)
        stop("DPS insuffisant attendu à 10 points : ", qs$scores$dp_poids)
      if (qs$max != 45)
        stop("Maximum du score B attendu à 45 : ", qs$max)
      if (qs$total != 22 || qs$score != 49)
        stop("Score B attendu 22/45 = 49, obtenu ", qs$total, "/", qs$max,
             " = ", qs$score)
      if (qs$classification$label != "PROBLÉMATIQUE")
        stop("Classification B inattendue : ", qs$classification$label)

      panel <- plain_text(expect_out(output, "qc_score_global_panel"))
      if (grepl("Flags SMART", panel, fixed = TRUE))
        stop("Critère flags affiché sans colonnes de z-scores")
      report <- plain_text(expect_out(output, "qc_full_report"))
      if (!grepl("Complétude variables clés", report, fixed = TRUE) ||
          !grepl("Digit Preference Poids", report, fixed = TRUE))
        stop("Rapport B incomplet")

      p <- expect_out(output, "qc_download_report", "character")
      rep <- utils::read.csv(p, check.names = FALSE, fileEncoding = "UTF-8")
      if (nrow(rep) != 3 || rep$Critere[3] != "TOTAL" ||
          rep$Score[3] != 49)
        stop("Rapport CSV B incohérent")

      cat("scénario B      : score 49/100 - PROBLÉMATIQUE | DPS et âge insuffisants\n")
      cat("sorties         : hauteur, MUAC, cluster et flags neutralisés\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_QUALITE_AUTO_FAIL:", conditionMessage(e), "\n")
  if (!is.null(conditionCall(e))) print(conditionCall(e))
  FALSE
})

if (ok) {
  cat("CHECK_MOD_QUALITE_AUTO_OK | 24 IDs UI, 23 sorties, 2 scénarios\n")
} else {
  quit(status = 1)
}
