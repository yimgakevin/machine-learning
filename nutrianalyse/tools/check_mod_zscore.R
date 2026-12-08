#!/usr/bin/env Rscript
# Vérifie le module Z-scores en isolation et recalcule ses moteurs experts :
# formule LMS/SD23, flags SMART, résumé, qualité 10 critères, MUAC/Wilson,
# tranches d'âge, narratifs, rapport et exports réels.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

# ── Helpers de vérification ──────────────────────────────────────────────────
fail <- function(...) stop(paste0(...), call. = FALSE)

ok_true <- function(cond, msg) {
  if (!isTRUE(cond)) fail(msg)
}

almost <- function(actual, expected, tol = 1e-8, msg = "valeurs différentes") {
  cmp <- all.equal(actual, expected, tolerance = tol, check.attributes = FALSE)
  if (!isTRUE(cmp)) {
    fail(msg, " | ", paste(utils::head(cmp, 4), collapse = " ; "))
  }
}

expect_contains <- function(text, needle, msg) {
  if (!grepl(needle, text, fixed = TRUE)) fail(msg, " (motif absent : ", needle, ")")
}

ui_text <- function(x) {
  if (is.null(x)) return("")
  if (is.list(x) && !is.null(x$html)) x <- x$html
  paste(as.character(x), collapse = "")
}

plain_text <- function(x) {
  txt <- gsub("<[^>]+>", " ", ui_text(x))
  txt <- gsub("&gt;", ">", txt, fixed = TRUE)
  txt <- gsub("&lt;", "<", txt, fixed = TRUE)
  txt <- gsub("&amp;", "&", txt, fixed = TRUE)
  gsub("[[:space:]]+", " ", txt)
}

plotly_payload <- function(json) {
  pj <- jsonlite::fromJSON(json, simplifyVector = FALSE)
  if (!is.null(pj$x)) pj <- pj$x
  pj
}

plotly_traces <- function(json) {
  plotly_payload(json)$data
}

trace_name <- function(tr) {
  nm <- tr$name
  if (is.null(nm)) "" else as.character(nm)[1]
}

trace_values <- function(tr, field) {
  as.numeric(unlist(tr[[field]]))
}

layout_title <- function(json) {
  pj <- plotly_payload(json)
  as.character(pj$layout$title$text %||% "")
}

is_neutral <- function(x) is.null(x) || inherits(x, "shiny.silent.error")

is_empty_plotly <- function(val) {
  if (is.null(val) || inherits(val, "shiny.silent.error")) return(TRUE)
  if (!inherits(val, "json")) return(FALSE)
  tr <- plotly_traces(val)
  if (length(tr) == 0) return(TRUE)
  all(vapply(tr, function(t) {
    identical(as.character(t$x), "x") && identical(as.character(t$y), "y")
  }, logical(1)))
}

expect_neutral <- function(expr, msg) {
  val <- tryCatch(expr, error = function(e) e)
  if (is.null(val) || inherits(val, "shiny.silent.error")) return(invisible(NULL))
  fail(msg, " (sortie inattendue : ", paste(class(val), collapse = "/"), ")")
}

# Recalcul LMS indépendant, y compris l'ajustement OMS SD23.
z_lms_ref <- function(y, L, M, S, sd23 = TRUE) {
  z <- rep(NA_real_, length(y))
  valid <- !is.na(y) & !is.na(L) & !is.na(M) & !is.na(S) & y > 0 & M > 0
  i1 <- valid & abs(L) > 1e-10
  z[i1] <- ((y[i1] / M[i1])^L[i1] - 1) / (L[i1] * S[i1])
  i0 <- valid & abs(L) <= 1e-10
  z[i0] <- log(y[i0] / M[i0]) / S[i0]
  if (!isTRUE(sd23)) return(z)
  adj <- valid & abs(L) > 1e-10
  sd3p <- sd2p <- sd3n <- sd2n <- rep(NA_real_, length(y))
  sd3p[adj] <- M[adj] * (1 + L[adj] * S[adj] * 3)^(1 / L[adj])
  sd2p[adj] <- M[adj] * (1 + L[adj] * S[adj] * 2)^(1 / L[adj])
  sd3n[adj] <- M[adj] * (1 + L[adj] * S[adj] * (-3))^(1 / L[adj])
  sd2n[adj] <- M[adj] * (1 + L[adj] * S[adj] * (-2))^(1 / L[adj])
  hi <- adj & !is.na(z) & z > 3 & abs(sd3p - sd2p) > 1e-10
  lo <- adj & !is.na(z) & z < -3 & abs(sd2n - sd3n) > 1e-10
  z[hi] <- 3 + (y[hi] - sd3p[hi]) / (sd3p[hi] - sd2p[hi])
  z[lo] <- -3 + (y[lo] - sd3n[lo]) / (sd2n[lo] - sd3n[lo])
  z
}

# ── 1. IDs UI namespacés ─────────────────────────────────────────────────────
html <- paste(as.character(mod_zscore_ui("zscore")), collapse = "")
ids <- c(
  "zscore-zs_col_poids_ui", "zscore-zs_col_taille_ui", "zscore-zs_col_age_ui",
  "zscore-zs_col_sexe_ui", "zscore-zs_val_garcon", "zscore-zs_val_fille",
  "zscore-run_zscore", "zscore-zs_tabs", "zscore-zs_expert_cards",
  "zscore-zs_resume_table", "zscore-zs_strat_var", "zscore-zs_dist_whz",
  "zscore-zs_dist_haz", "zscore-zs_dist_waz", "zscore-zs_donut_gam",
  "zscore-zs_donut_retard", "zscore-zs_donut_insuf", "zscore-zs_stacked_bar",
  "zscore-zs_class_table", "zscore-zs_sex_whz", "zscore-zs_sex_haz",
  "zscore-zs_sex_waz", "zscore-zs_sex_table", "zscore-zs_dl_data",
  "zscore-zs_dl_xlsx", "zscore-zs_data_table", "zscore-zs_quality_expert_dashboard",
  "zscore-zs_flags_summary", "zscore-zs_flags_table", "zscore-zs_muac_kpi_row",
  "zscore-zs_muac_group_ui", "zscore-zs_muac_by_sex", "zscore-zs_muac_dist",
  "zscore-zs_muac_donut", "zscore-zs_muac_by_group", "zscore-zs_muac_vs_whz_panel",
  "zscore-zs_muac_table", "zscore-zs_age_indicator",
  "zscore-zs_age_boxplot", "zscore-zs_age_table", "zscore-zs_dl_rapport",
  "zscore-zs_dl_rapport_pdf", "zscore-zs_rapport_text"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_ZSCORE_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_ZSCORE_UI_OK |", length(ids), "IDs namespacés\n")

# ══════════════════════════════════════════════════════════════════════════════
# SCÉNARIO A — population standard, tous les moteurs et exports
# ══════════════════════════════════════════════════════════════════════════════
set.seed(23)
n <- 60
d <- data.frame(
  region = rep(c("Nord", "Sud"), each = n / 2),
  sexe = rep(c("M", "F"), length.out = n),
  poids = round(stats::runif(n, 7, 16), 1),
  taille = round(stats::runif(n, 65, 105), 1),
  age_mois = sample(6:59, n, replace = TRUE),
  muac = round(stats::runif(n, 100, 150), 0),
  stringsAsFactors = FALSE
)
# Trois valeurs extrêmes déterministes pour exercer les flags SMART.
d$poids[1:3] <- c(35, 7, 40)
d$taille[1:3] <- c(70, 40, 60)
d$age_mois[1:3] <- c(30, 30, 6)
d$muac[1] <- 110

raw <- shiny::reactiveVal(d)
zsd <- shiny::reactiveVal(NULL)

# Références indépendantes calculées hors Shiny.
ref_whz <- vapply(seq_len(nrow(d)), function(i) {
  a <- d$age_mois[i]
  t <- d$taille[i]
  lms <- if (a >= 24) {
    interp_lms(if (d$sexe[i] == "M") WFH_BOYS else WFH_GIRLS, "height", t)
  } else {
    interp_lms(if (d$sexe[i] == "M") WFL_BOYS else WFL_GIRLS, "length", t)
  }
  z_lms_ref(d$poids[i], lms$L, lms$M, lms$S, sd23 = TRUE)
}, numeric(1))
ref_haz <- vapply(seq_len(nrow(d)), function(i) {
  lms <- interp_lms(if (d$sexe[i] == "M") HFA_BOYS else HFA_GIRLS, "age", d$age_mois[i])
  z_lms_ref(d$taille[i], lms$L, lms$M, lms$S, sd23 = FALSE)
}, numeric(1))
ref_waz <- vapply(seq_len(nrow(d)), function(i) {
  lms <- interp_lms(if (d$sexe[i] == "M") WFA_BOYS else WFA_GIRLS, "age", d$age_mois[i])
  z_lms_ref(d$poids[i], lms$L, lms$M, lms$S, sd23 = TRUE)
}, numeric(1))

resume_ref <- function(z, lo, hi) {
  z <- z[!is.na(z)]
  c(N = length(z),
    Moyenne = round(mean(z), 3),
    SD = round(stats::sd(z), 3),
    Mediane = round(stats::median(z), 3),
    m3 = round(100 * mean(z < -3), 1),
    m2 = round(100 * mean(z < -2), 1),
    p2 = round(100 * mean(z > 2), 1),
    flags = round(100 * mean(z < lo | z > hi), 1))
}

ok <- tryCatch({
  shiny::testServer(
    mod_zscore_server,
    args = list(df_f = shiny::reactive(d), raw_data = raw, zs_data = zsd),
    {
      session$setInputs(
        zs_col_poids = "poids", zs_col_taille = "taille",
        zs_col_age = "age_mois", zs_col_sexe = "sexe",
        zs_col_mesure = "",
        zs_val_garcon = "M", zs_val_fille = "F",
        zs_strat_var = "sexe", zs_age_indicator = "WHZ_calc",
        zs_muac_group_var = "region", zs_muac_by_sex = FALSE
      )
      session$flushReact()
      session$setInputs(run_zscore = 1)
      session$flushReact()

      # ── Sélecteurs dynamiques ───────────────────────────────────────────
      ui_out <- c("zs_col_poids_ui", "zs_col_taille_ui", "zs_col_mesure_ui",
                  "zs_col_age_ui", "zs_col_sexe_ui", "zs_muac_group_ui")
      for (nm in ui_out) {
        if (is.null(output[[nm]])) fail("Sortie UI vide : ", nm)
      }
      expect_contains(ui_text(output$zs_col_poids_ui), 'id="proxy1-zs_col_poids"',
                      "Sélecteur de poids non rendu")
      expect_contains(ui_text(output$zs_col_mesure_ui), 'id="proxy1-zs_col_mesure"',
                      "Sélecteur de position non rendu")
      expect_contains(ui_text(output$zs_muac_group_ui), 'id="proxy1-zs_muac_group_var"',
                      "Sélecteur de groupe MUAC non rendu")

      res <- zsd()
      if (is.null(res)) fail("zs_data non alimenté après run_zscore")
      if (nrow(res) != nrow(d)) fail("zs_data ne conserve pas toutes les lignes")

      # ── Moteur LMS : comparaison indépendante ligne à ligne ─────────────
      almost(res$WHZ_calc, ref_whz, 1e-10, "WHZ recalculé différent du moteur LMS")
      almost(res$HAZ_calc, ref_haz, 1e-10, "HAZ recalculé différent du moteur LMS")
      almost(res$WAZ_calc, ref_waz, 1e-10, "WAZ recalculé différent du moteur LMS")

      # ── Flags SMART et classification OMS ───────────────────────────────
      almost(res$flag_WHZ, !is.na(ref_whz) & (ref_whz < -5 | ref_whz > 5),
             0, "Flags WHZ incorrects")
      almost(res$flag_HAZ, !is.na(ref_haz) & (ref_haz < -6 | ref_haz > 6),
             0, "Flags HAZ incorrects")
      almost(res$flag_WAZ, !is.na(ref_waz) & (ref_waz < -6 | ref_waz > 5),
             0, "Flags WAZ incorrects")
      ok_true(sum(res$flag_WHZ) >= 1 && sum(res$flag_HAZ) >= 1 && sum(res$flag_WAZ) >= 1,
              "Les valeurs extrêmes ne déclenchent pas les trois familles de flags")

      class_gam_ref <- ifelse(is.na(ref_whz), NA_character_,
        ifelse(ref_whz < -3, "MAS (Malnutrition Aiguë Sévère)",
          ifelse(ref_whz < -2, "MAM (Malnutrition Aiguë Modérée)", "Normal")))
      class_haz_ref <- ifelse(is.na(ref_haz), NA_character_,
        ifelse(ref_haz < -3, "Retard sévère",
          ifelse(ref_haz < -2, "Retard modéré", "Normal")))
      class_waz_ref <- ifelse(is.na(ref_waz), NA_character_,
        ifelse(ref_waz < -3, "Insuffisance sévère",
          ifelse(ref_waz < -2, "Insuffisance modérée", "Normal")))
      ok_true(identical(res$class_GAM, class_gam_ref), "Classification GAM incorrecte")
      ok_true(identical(res$class_retard, class_haz_ref), "Classification HAZ incorrecte")
      ok_true(identical(res$class_insuf, class_waz_ref), "Classification WAZ incorrecte")

      # ── Résumé recalculé ────────────────────────────────────────────────
      resume <- resume_zscores(res)
      ok_true(nrow(resume) == 3, "Le résumé doit contenir WHZ, HAZ et WAZ")
      for (i in seq_len(3)) {
        ind <- resume$Indicateur[i]
        exp_row <- switch(ind,
          WHZ = resume_ref(ref_whz, -5, 5),
          HAZ = resume_ref(ref_haz, -6, 6),
          WAZ = resume_ref(ref_waz, -6, 5))
        got <- c(resume$N[i], resume$Moyenne[i], resume$`Écart-type`[i],
                 resume$Médiane[i], resume$`% < -3 SD`[i], resume$`% < -2 SD`[i],
                 resume$`% > 2 SD`[i], resume$`% Flags`[i])
        almost(got, unname(exp_row), 1e-10, paste("Résumé incorrect pour", ind))
      }

      # ── Qualité experte : 10 critères recalculés ────────────────────────
      quality <- zs_expert_quality()
      if (is.null(quality)) fail("zs_expert_quality non alimenté")
      cs <- quality$criteria_scores
      ok_true(nrow(cs) == 10, "La qualité experte doit produire 10 critères")
      almost(quality$score_global, round(mean(cs$Score), 1), 1e-10,
             "Score global différent de la moyenne des critères")
      cls_ref <- if (quality$score_global >= 90) "Excellent"
                 else if (quality$score_global >= 75) "Bon"
                 else if (quality$score_global >= 60) "Acceptable"
                 else "Problématique"
      ok_true(identical(quality$classification, cls_ref),
              "Classification du score global incorrecte")

      whz <- ref_whz[!is.na(ref_whz)]
      haz <- ref_haz[!is.na(ref_haz)]
      waz <- ref_waz[!is.na(ref_waz)]

      sd_whz <- stats::sd(whz)
      score1 <- if (sd_whz > 0.8 && sd_whz < 1.2) 100
                else if (sd_whz > 0.7 && sd_whz < 1.3) 80
                else max(40, 100 - 20 * abs(sd_whz - 1))
      almost(cs$Score[1], score1, 1e-10, "Critère 1 (écart-type) incorrect")

      decimals <- (whz * 10) %% 10
      tf <- table(floor(decimals))
      entropy <- -sum((tf / length(decimals)) * log(tf / length(decimals) + 1e-10))
      digit_pct <- min(100, (entropy / log(10)) * 100)
      score2 <- if (digit_pct > 80) 100 else if (digit_pct > 60) 70 else 40
      almost(cs$Score[2], score2, 1e-10, "Critère 2 (digit preference) incorrect")

      ages <- d$age_mois[!is.na(d$age_mois)]
      pct_round <- 100 * mean(ages %in% c(0, 5, 10, 12, 24, 36, 48, 60))
      score3 <- if (pct_round < 20) 100 else if (pct_round < 35) 75 else 40
      almost(cs$Score[3], score3, 1e-10, "Critère 3 (age heaping) incorrect")

      pct_m <- 100 * mean(toupper(trimws(d$sexe)) %in%
                            c("M", "MALE", "MASCULIN", "GARCON", "1", "BOY"))
      score4 <- if (pct_m >= 45 && pct_m <= 55) 100
                else if (pct_m >= 40 && pct_m <= 60) 80 else 50
      almost(cs$Score[4], score4, 1e-10, "Critère 4 (sex ratio) incorrect")

      idx <- !is.na(ref_whz) & !is.na(ref_haz) & !is.na(ref_waz)
      r_mean <- mean(c(
        stats::cor(ref_whz[idx], ref_haz[idx]),
        stats::cor(ref_whz[idx], ref_waz[idx]),
        stats::cor(ref_haz[idx], ref_waz[idx])
      ), na.rm = TRUE)
      score5 <- if (r_mean > 0.4) 100 else if (r_mean > 0.2) 75 else 40
      almost(cs$Score[5], score5, 1e-10, "Critère 5 (corrélations) incorrect")

      n_flags <- sum(res$flag_WHZ) + sum(res$flag_HAZ) + sum(res$flag_WAZ)
      pct_flagged <- 100 * n_flags / (sum(idx) * 3)
      score6 <- if (pct_flagged < 1) 100
                else if (pct_flagged < 5) 80
                else max(30, 80 - 10 * pct_flagged)
      almost(cs$Score[6], score6, 1e-10, "Critère 6 (flags) incorrect")

      pct_complete <- 100 * mean(c(mean(!is.na(ref_whz)),
                                   mean(!is.na(ref_haz)),
                                   mean(!is.na(ref_waz))))
      score7 <- if (pct_complete > 95) 100
                else if (pct_complete > 90) 85
                else if (pct_complete > 80) 70 else 40
      almost(cs$Score[7], score7, 1e-10, "Critère 7 (complétude) incorrect")

      p_sw <- stats::shapiro.test(whz)$p.value
      score8 <- if (p_sw > 0.05) 100 else if (p_sw > 0.01) 75 else 50
      almost(cs$Score[8], score8, 1e-10, "Critère 8 (normalité) incorrect")

      skew <- e1071::skewness(whz, na.rm = TRUE)
      kurt <- e1071::kurtosis(whz, na.rm = TRUE)
      score9 <- if (abs(skew) < 0.5 && abs(kurt) < 1) 100
                else if (abs(skew) < 1 && abs(kurt) < 3) 80 else 60
      almost(cs$Score[9], score9, 1e-10, "Critère 9 (skew/kurtosis) incorrect")
      almost(cs$Score[10], 100, 1e-10, "Critère 10 (équipes) devrait être N/A ici")
      expect_contains(cs$Note[10], "pas de colonne", "Critère 10 sans mention d'absence d'équipe")

      # ── Narratifs cliniques ─────────────────────────────────────────────
      narr <- zs_expert_narratives()
      if (is.null(narr)) fail("zs_expert_narratives non alimenté")
      pct_gam <- round(100 * mean(whz < -2), 1)
      pct_sam <- round(100 * mean(whz < -3), 1)
      pct_haz <- round(100 * mean(haz < -2), 1)
      pct_waz <- round(100 * mean(waz < -2), 1)
      almost(narr$pct_gam, pct_gam, 1e-10, "Prévalence GAM du narratif incorrecte")
      almost(narr$pct_haz, pct_haz, 1e-10, "Prévalence HAZ du narratif incorrecte")
      almost(narr$pct_waz, pct_waz, 1e-10, "Prévalence WAZ du narratif incorrecte")
      expect_contains(narr$GAM, paste0("malnutrition aiguë = ", pct_gam, "%"),
                      "Narratif GAM sans prévalence")
      expect_contains(narr$HAZ, paste0("retard de croissance = ", pct_haz, "%"),
                      "Narratif HAZ sans prévalence")
      expect_contains(narr$WAZ, paste0("insuffisance pondérale = ", pct_waz, "%"),
                      "Narratif WAZ sans prévalence")
      expect_contains(narr$GAM, paste0(pct_sam, "% sévère"),
                      "Narratif GAM sans décomposition sévère")

      # ── MUAC : bornes, prévalences et Wilson ────────────────────────────
      muac <- d$muac[!is.na(d$muac)]
      muac_cls <- calc_muac_class(c(114.9, 115, 124.9, 125, 134.9, 135, NA))
      ok_true(identical(muac_cls,
        c("MAS (< 115mm)", "MAM (115–124mm)", "MAM (115–124mm)",
          "Risque (125–134mm)", "Risque (125–134mm)", "Normal (≥ 135mm)", NA_character_)),
        "Bornes MUAC 115/125/135 incorrectes")

      summ <- calc_muac_summary(muac)
      ok_true(nrow(summ) == 1, "Résumé MUAC global attendu sur une ligne")
      n_mag <- sum(muac < 125); n_mas <- sum(muac < 115)
      n_mam <- sum(muac >= 115 & muac < 125); n_tot <- length(muac)
      almost(summ$N, n_tot, 0, "N MUAC incorrect")
      almost(c(summ$N_MAS, summ$N_MAM, summ$N_MAG),
             c(n_mas, n_mam, n_mag), 0, "Comptes MUAC incorrects")
      ci <- wilson_ci(n_mag, n_tot)
      almost(c(summ$MAG_CI_lo, summ$MAG_CI_hi),
             c(round(ci[["lower"]], 1), round(ci[["upper"]], 1)), 1e-10,
             "IC Wilson MUAC incorrect")

      summ_grp <- calc_muac_summary(muac, d$region[!is.na(d$muac)])
      ok_true(nrow(summ_grp) == 2, "Résumé MUAC par région attendu sur deux lignes")
      for (g in c("Nord", "Sud")) {
        z_g <- muac[d$region[!is.na(d$muac)] == g]
        row <- summ_grp[summ_grp$groupe == g, ]
        almost(row$N, length(z_g), 0, paste("N MUAC incorrect pour", g))
        almost(row$N_MAG, sum(z_g < 125), 0, paste("MAG incorrect pour", g))
      }

      kpi <- plain_text(output$zs_muac_kpi_row)
      expect_contains(kpi, paste0(round(100 * n_mag / n_tot, 1), "%"),
                      "KPI MUAC sans pourcentage MAG")
      expect_contains(kpi, paste0("n=", n_mag, "/", n_tot),
                      "KPI MUAC sans effectif MAG")
      expect_contains(kpi, paste0("[", round(ci[["lower"]], 1), "–",
                                  round(ci[["upper"]], 1), "%]"),
                      "KPI MUAC sans intervalle de Wilson")

      donut_muac <- plotly_traces(output$zs_muac_donut)
      ok_true(length(donut_muac) == 1, "Donut MUAC attendu sur une trace")
      almost(trace_values(donut_muac[[1]], "values"),
             c(n_mas, n_mam, sum(muac >= 125 & muac < 135), sum(muac >= 135)),
             0, "Valeurs du donut MUAC incorrectes")

      # ── Tranches d'âge ─────────────────────────────────────────────────
      age_tbl <- calc_zscore_by_age_group(res)
      ok_true(!is.null(age_tbl) && nrow(age_tbl) == 5,
              "Table âge attendue sur cinq tranches")
      almost(sum(age_tbl$N), nrow(res), 0, "Somme des effectifs par âge incorrecte")
      age_groups <- cut(d$age_mois, c(-Inf, 12, 24, 36, 48, Inf),
                        labels = c("6–11 mois", "12–23 mois", "24–35 mois",
                                   "36–47 mois", "48–59 mois"), right = FALSE)
      for (g in levels(age_groups)) {
        row <- age_tbl[as.character(age_tbl$age_group) == g, ]
        almost(row$N, sum(age_groups == g, na.rm = TRUE), 0,
               paste("Effectif incorrect pour", g))
        z_g <- ref_whz[age_groups == g]
        almost(row$WHZ_calc_pct_m2, round(100 * mean(z_g < -2, na.rm = TRUE), 1),
               1e-10, paste("Prévalence WHZ incorrecte pour", g))
      }

      # ── Rapport expert et exports ───────────────────────────────────────
      report <- zs_expert_report()
      if (is.null(report)) fail("zs_expert_report non alimenté")
      expect_contains(report, paste0("- **GAM (WHZ < -2)** : ", pct_gam, "%"),
                      "Rapport sans prévalence GAM")
      expect_contains(report, paste0("- **Stunting (HAZ < -2)** : ", pct_haz, "%"),
                      "Rapport sans prévalence HAZ")
      expect_contains(report, paste0("**Score global : ", quality$score_global,
                                     "/100 (", quality$classification, ")**"),
                      "Rapport sans score qualité")
      expect_contains(report, "10. Team SD Consistency",
                      "Rapport sans le dixième critère")

      p_csv <- output$zs_dl_data
      if (!is.character(p_csv) || !file.exists(p_csv) || file.info(p_csv)$size == 0)
        fail("Export CSV Z-scores absent")
      csv <- utils::read.csv(p_csv, check.names = FALSE)
      ok_true(nrow(csv) == n, "Export CSV Z-scores : lignes incorrectes")
      almost(csv$WHZ_calc, res$WHZ_calc, 1e-12, "Export CSV : WHZ altéré")
      almost(csv$HAZ_calc, res$HAZ_calc, 1e-12, "Export CSV : HAZ altéré")
      almost(csv$WAZ_calc, res$WAZ_calc, 1e-12, "Export CSV : WAZ altéré")

      p_xlsx <- output$zs_dl_xlsx
      if (!is.character(p_xlsx) || !file.exists(p_xlsx) || file.info(p_xlsx)$size == 0)
        fail("Export Excel Z-scores absent")
      feuilles <- readxl::excel_sheets(p_xlsx)
      ok_true(all(c("Z-scores", "Résumé") %in% feuilles),
              "Feuilles Excel manquantes")
      x_data <- readxl::read_excel(p_xlsx, sheet = "Z-scores")
      ok_true(nrow(x_data) == n, "Feuille Z-scores : lignes incorrectes")
      almost(x_data$WHZ_calc, res$WHZ_calc, 1e-12, "Feuille Z-scores : WHZ altéré")
      x_resume <- readxl::read_excel(p_xlsx, sheet = "Résumé")
      ok_true(nrow(x_resume) == 3, "Feuille Résumé : lignes incorrectes")
      almost(x_resume$N, resume$N, 0, "Feuille Résumé : effectifs incorrects")
      almost(x_resume$Moyenne, resume$Moyenne, 1e-10,
             "Feuille Résumé : moyennes incorrectes")
      almost(x_resume$`% < -2 SD`, resume$`% < -2 SD`, 1e-10,
             "Feuille Résumé : prévalences incorrectes")

      p_md <- output$zs_dl_rapport
      if (!is.character(p_md) || !file.exists(p_md) || file.info(p_md)$size == 0)
        fail("Rapport Markdown absent")
      md <- paste(readLines(p_md, warn = FALSE), collapse = "\n")
      ok_true(identical(trimws(md), trimws(report)),
              "Le Markdown exporté diffère du rapport affiché")

      p_pdf <- output$zs_dl_rapport_pdf
      if (!is.character(p_pdf) || !file.exists(p_pdf) || file.info(p_pdf)$size == 0)
        fail("Rapport PDF (ou repli Markdown) absent")

      # ── Tableaux DT et graphiques Plotly ────────────────────────────────
      dt_out <- c("zs_resume_table", "zs_class_table", "zs_sex_table",
                  "zs_data_table", "zs_flags_table", "zs_quality_criteria_dt",
                  "zs_muac_table", "zs_age_table")
      for (nm in dt_out) {
        val <- output[[nm]]
        if (is.null(val)) fail("Tableau DT vide : ", nm)
        if (!inherits(val, "json")) fail("Tableau DT non JSON : ", nm)
      }
      expect_contains(output$zs_resume_table, "Indicateur", "Tableau résumé sans colonne Indicateur")
      expect_contains(output$zs_class_table, "Classification", "Tableau classification sans colonne Classification")
      expect_contains(output$zs_flags_table, "flag_WHZ", "Tableau flags sans colonne flag_WHZ")
      expect_contains(output$zs_muac_table, "IC lo MAG", "Tableau MUAC sans IC Wilson")

      plot_out <- c("zs_dist_whz", "zs_dist_haz", "zs_dist_waz",
                    "zs_donut_gam", "zs_donut_retard", "zs_donut_insuf",
                    "zs_stacked_bar", "zs_sex_whz", "zs_sex_haz", "zs_sex_waz",
                    "zs_spark_gam", "zs_spark_haz", "zs_spark_waz",
                    "zs_muac_dist", "zs_muac_donut", "zs_muac_by_group",
                    "zs_muac_vs_whz_plot", "zs_age_boxplot")
      for (nm in plot_out) {
        val <- output[[nm]]
        if (is.null(val)) fail("Graphique Plotly vide : ", nm)
        if (!inherits(val, "json")) fail("Graphique Plotly non JSON : ", nm)
      }

      for (nm in c("zs_dist_whz", "zs_dist_haz", "zs_dist_waz")) {
        tr <- plotly_traces(output[[nm]])
        ok_true(length(tr) >= 3,
                paste(nm, ": histogrammes stratifiés et courbe de référence attendus"))
        nms <- vapply(tr, trace_name, character(1))
        ok_true(any(nms == "M") && any(nms == "F"),
                paste(nm, ": strates M/F absentes"))
      }

      stacked <- Filter(function(tr) identical(as.character(tr$type), "bar"),
                        plotly_traces(output$zs_stacked_bar))
      ok_true(length(stacked) == 3, "Barres empilées : trois classifications attendues")
      expected_stack <- list(
        Normal = c(round(100 * mean(ref_whz >= -2, na.rm = TRUE), 1),
                   round(100 * mean(ref_haz >= -2, na.rm = TRUE), 1),
                   round(100 * mean(ref_waz >= -2, na.rm = TRUE), 1)),
        `Modéré (≤ -2)` = c(round(100 * mean(ref_whz < -2 & ref_whz >= -3, na.rm = TRUE), 1),
                            round(100 * mean(ref_haz < -2 & ref_haz >= -3, na.rm = TRUE), 1),
                            round(100 * mean(ref_waz < -2 & ref_waz >= -3, na.rm = TRUE), 1)),
        `Sévère (< -3)` = c(round(100 * mean(ref_whz < -3, na.rm = TRUE), 1),
                            round(100 * mean(ref_haz < -3, na.rm = TRUE), 1),
                            round(100 * mean(ref_waz < -3, na.rm = TRUE), 1))
      )
      for (tr in stacked) {
        nm <- trace_name(tr)
        if (!nm %in% names(expected_stack)) fail("Trace inattendue : ", nm)
        almost(trace_values(tr, "y"), expected_stack[[nm]], 1e-10,
               paste("Barres empilées :", nm, "incorrect"))
      }

      donut_gam <- plotly_traces(output$zs_donut_gam)
      ok_true(length(donut_gam) == 1, "Donut GAM attendu sur une trace")
      tab_gam <- table(res$class_GAM[!is.na(res$class_GAM)])
      almost(sum(trace_values(donut_gam[[1]], "values")), sum(tab_gam), 0,
             "Donut GAM : effectif total incorrect")
      almost(trace_values(donut_gam[[1]], "values"),
             as.numeric(tab_gam[names(tab_gam)]), 0,
             "Donut GAM : répartition incorrecte")

      # ── Cartes et dashboard HTML ───────────────────────────────────────
      cards <- plain_text(output$zs_expert_cards)
      expect_contains(cards, paste0(pct_gam, "%"), "Cartes expert sans GAM")
      expect_contains(cards, paste0(pct_haz, "%"), "Cartes expert sans HAZ")
      expect_contains(cards, paste0(pct_waz, "%"), "Cartes expert sans WAZ")
      expect_contains(cards, "malnutrition aiguë", "Carte GAM sans narratif")

      dashboard <- plain_text(output$zs_quality_expert_dashboard)
      expect_contains(dashboard, paste0(round(quality$score_global), "/100"),
                      "Dashboard qualité sans score")
      expect_contains(dashboard, quality$classification,
                      "Dashboard qualité sans classification")

      flags_html <- plain_text(output$zs_flags_summary)
      expect_contains(flags_html, paste0("Total flags SMART : ", n_flags),
                      "Résumé des flags sans total")
      expect_contains(flags_html, paste0("WHZ flags (|Z|>5) : ", sum(res$flag_WHZ)),
                      "Résumé des flags sans WHZ")

      rapport_ui <- plain_text(output$zs_rapport_text)
      expect_contains(rapport_ui, "Rapport Expert Z-scores OMS 2006",
                      "Rapport HTML sans titre")
      expect_contains(rapport_ui, paste0(pct_gam, "%"),
                      "Rapport HTML sans prévalence GAM")

      cat("scénario A   :", length(ui_out), "sélecteurs |", length(dt_out),
          "tableaux |", length(plot_out), "graphiques | 6 cartes/rapports | 4 exports\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_ZSCORE_FAIL [A]:", paste(conditionMessage(e), collapse = " | "), "\n")
  FALSE
})
if (!ok) quit(status = 1)

# ══════════════════════════════════════════════════════════════════════════════
# SCÉNARIO B — position de mesure et bascule WFL/WFH à 24 mois
# ══════════════════════════════════════════════════════════════════════════════
d2 <- data.frame(
  poids = c(9.5, 10.2, 11.0, 12.4, 13.1, 14.2, 8.8, 9.9),
  taille = c(72, 74, 76, 82, 85, 88, 70, 73),
  age_mois = c(12, 12, 15, 30, 36, 42, 9, 18),
  sexe = c("M", "F", "M", "F", "M", "F", "M", "F"),
  position = c("h", "l", "l", "h", "l", "h", "couché", "debout"),
  stringsAsFactors = FALSE
)
pos2 <- normaliser_position_mesure(d2$position)
taille_std2 <- standardiser_taille_oms(d2$taille, d2$age_mois, pos2)
almost(taille_std2, c(72.7, 74, 76, 82, 84.3, 88, 70, 73.7), 1e-12,
       "Standardisation de la taille (position) incorrecte")

ref_whz2 <- vapply(seq_len(nrow(d2)), function(i) {
  a <- d2$age_mois[i]
  lms <- if (a >= 24) {
    interp_lms(if (d2$sexe[i] == "M") WFH_BOYS else WFH_GIRLS,
               "height", taille_std2[i])
  } else {
    interp_lms(if (d2$sexe[i] == "M") WFL_BOYS else WFL_GIRLS,
               "length", taille_std2[i])
  }
  z_lms_ref(d2$poids[i], lms$L, lms$M, lms$S, sd23 = TRUE)
}, numeric(1))
ref_haz2 <- vapply(seq_len(nrow(d2)), function(i) {
  lms <- interp_lms(if (d2$sexe[i] == "M") HFA_BOYS else HFA_GIRLS,
                    "age", d2$age_mois[i])
  z_lms_ref(taille_std2[i], lms$L, lms$M, lms$S, sd23 = FALSE)
}, numeric(1))

raw2 <- shiny::reactiveVal(d2)
zsd2 <- shiny::reactiveVal(NULL)

ok <- tryCatch({
  shiny::testServer(
    mod_zscore_server,
    args = list(df_f = shiny::reactive(d2), raw_data = raw2, zs_data = zsd2),
    {
      session$setInputs(
        zs_col_poids = "poids", zs_col_taille = "taille",
        zs_col_age = "age_mois", zs_col_sexe = "sexe",
        zs_col_mesure = "position",
        zs_val_garcon = "M", zs_val_fille = "F",
        zs_strat_var = "global", zs_age_indicator = "HAZ_calc",
        zs_muac_group_var = "", zs_muac_by_sex = FALSE
      )
      session$flushReact()
      session$setInputs(run_zscore = 1)
      session$flushReact()

      res <- zsd2()
      if (is.null(res)) fail("Scénario B : zs_data non alimenté")
      almost(res$WHZ_calc, ref_whz2, 1e-10,
             "WHZ avec position de mesure différent du recalcul")
      almost(res$HAZ_calc, ref_haz2, 1e-10,
             "HAZ avec position de mesure différent du recalcul")

      # Les deux enfants de 12 mois mesurés debout/couché ne doivent pas
      # produire la même taille standardisée.
      ok_true(taille_std2[1] != d2$taille[1] && taille_std2[2] == d2$taille[2],
              "La position debout avant 24 mois n'ajuste pas la taille")
      ok_true(taille_std2[5] != d2$taille[5] && taille_std2[4] == d2$taille[4],
              "La position couchée après 24 mois n'ajuste pas la taille")

      expect_contains(ui_text(output$zs_col_mesure_ui), 'id="proxy1-zs_col_mesure"',
                      "Sélecteur de position absent en scénario B")

      # Aucune colonne MUAC : les sorties MUAC doivent rester neutres.
      expect_neutral(output$zs_muac_kpi_row, "KPI MUAC sans colonne MUAC")
      expect_neutral(output$zs_muac_table, "Tableau MUAC sans colonne MUAC")
      expect_neutral(output$zs_muac_dist, "Distribution MUAC sans colonne MUAC")
      expect_neutral(output$zs_muac_donut, "Donut MUAC sans colonne MUAC")
      expect_neutral(output$zs_muac_vs_whz_plot, "MUAC vs WHZ sans colonne MUAC")

      # Le rapport reste produit et cite la qualité recalculée.
      report <- zs_expert_report()
      if (is.null(report)) fail("Scénario B : rapport expert absent")
      expect_contains(report, "Rapport Expert Z-scores OMS 2006",
                      "Scénario B : rapport sans titre")

      cat("scénario B   : position de mesure et bascule WFL/WFH vérifiées\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_ZSCORE_FAIL [B]:", paste(conditionMessage(e), collapse = " | "), "\n")
  FALSE
})
if (!ok) quit(status = 1)

# ══════════════════════════════════════════════════════════════════════════════
# SCÉNARIO C — garde-fous : sexe unique, âge absent, MUAC insuffisant
# ══════════════════════════════════════════════════════════════════════════════
set.seed(41)
d3 <- data.frame(
  poids = round(stats::runif(12, 9, 13), 1),
  taille = round(stats::runif(12, 75, 95), 1),
  sexe = rep("F", 12),
  muac = c(110, 118, 124, 131, rep(NA, 8)),
  stringsAsFactors = FALSE
)
d3$poids[1] <- 30
d3$taille[1] <- 80
raw3 <- shiny::reactiveVal(d3)
zsd3 <- shiny::reactiveVal(NULL)

ok <- tryCatch({
  shiny::testServer(
    mod_zscore_server,
    args = list(df_f = shiny::reactive(d3), raw_data = raw3, zs_data = zsd3),
    {
      session$setInputs(
        zs_col_poids = "poids", zs_col_taille = "taille",
        zs_col_age = "", zs_col_sexe = "sexe", zs_col_mesure = "",
        zs_val_garcon = "M", zs_val_fille = "F",
        zs_strat_var = "global", zs_age_indicator = "WHZ_calc",
        zs_muac_group_var = "", zs_muac_by_sex = FALSE
      )
      session$flushReact()
      session$setInputs(run_zscore = 1)
      session$flushReact()

      res <- zsd3()
      if (is.null(res)) fail("Scénario C : zs_data non alimenté")
      ok_true(all(is.na(res$HAZ_calc)), "HAZ devrait être NA sans colonne âge")
      ok_true(all(is.na(res$WAZ_calc)), "WAZ devrait être NA sans colonne âge")
      ok_true(sum(res$flag_WHZ, na.rm = TRUE) >= 1,
              "Le poids extrême ne déclenche pas de flag WHZ")

      quality <- zs_expert_quality()
      if (is.null(quality)) fail("Scénario C : qualité experte absente")
      cs <- quality$criteria_scores
      almost(cs$Score[3], 100, 1e-10, "Critère âge devrait être N/A sans âge")
      expect_contains(cs$Note[3], "pas de colonne âge",
                      "Critère âge sans mention d'absence")
      almost(cs$Score[4], 50, 1e-10, "Sex ratio 100% filles devrait être problématique")
      expect_contains(cs$Note[4], "M=0", "Critère sex ratio sans pourcentage masculin")
      ok_true(any(vapply(quality$anomalies, function(a) grepl("Sex ratio", a$type),
                         logical(1))),
              "Anomalie de sex ratio non signalée")

      age_tbl <- calc_zscore_by_age_group(res)
      ok_true(is.null(age_tbl), "Table âge devrait être NULL sans colonne âge")
      expect_neutral(output$zs_age_table, "Tableau âge sans colonne âge")
      age_plot <- tryCatch(output$zs_age_boxplot, error = function(e) e)
      ok_true(is_empty_plotly(age_plot),
              "Boxplot âge sans colonne âge devrait rester vide")

      dist <- plotly_traces(output$zs_muac_dist)
      ok_true(length(dist) >= 1, "Distribution MUAC absente avec 4 valeurs")
      expect_contains(layout_title(output$zs_muac_dist), "Données MUAC insuffisantes",
                      "Distribution MUAC insuffisante sans avertissement")

      donut <- plotly_traces(output$zs_muac_donut)
      almost(sum(trace_values(donut[[1]], "values")), 4, 0,
             "Donut MUAC : effectif attendu de 4")

      flags_html <- plain_text(output$zs_flags_summary)
      expect_contains(flags_html, paste0("Total flags SMART : ",
                                         sum(res$flag_WHZ, na.rm = TRUE)),
                      "Scénario C : total de flags incorrect")

      cat("scénario C   : garde-fous sexe/âge/MUAC vérifiés\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_ZSCORE_FAIL [C]:", paste(conditionMessage(e), collapse = " | "), "\n")
  FALSE
})
if (!ok) quit(status = 1)

# ══════════════════════════════════════════════════════════════════════════════
# SCÉNARIO D — moteurs purs et garde-fous hors Shiny
# ══════════════════════════════════════════════════════════════════════════════
ok <- tryCatch({
  # Normalisation des positions et standardisation dans les deux sens.
  pos <- normaliser_position_mesure(c("1", "2", "Couché", "DEBOUT", "x", NA))
  ok_true(identical(pos, c("l", "h", "l", "h", NA, NA)),
          "normaliser_position_mesure incorrect")
  almost(standardiser_taille_oms(c(80, 80, 80, 80), c(12, 24, 12, 24),
                                 c("h", "h", "l", "l")),
         c(80.7, 80, 80, 79.3), 1e-12,
         "standardiser_taille_oms (deux sens) incorrect")
  almost(standardiser_taille_oms(c(80, 80), c(12, 30), NULL, ajust_couche = TRUE),
         c(80, 79.3), 1e-12, "Repli ajust_couche incorrect")
  almost(standardiser_taille_oms(c(80, 80), c(12, 30), c(NA, NA)),
         c(80, 80), 1e-12, "Position NA ne doit rien ajuster")

  # Détection automatique des colonnes.
  det <- detect_zscore_columns(names(d))
  ok_true(identical(det$poids, "poids") && identical(det$taille, "taille") &&
            identical(det$age, "age_mois") && identical(det$sexe, "sexe"),
          "Détection automatique des colonnes incorrecte")
  ok_true(identical(detect_zscore_columns(names(d2))$mesure, "position"),
          "Détection de la position de mesure incorrecte")

  # MUAC : bornes, résumé vide et IC Wilson.
  almost(calc_muac_summary(numeric(0))$N, numeric(0), 0,
         "MUAC vide devrait produire un résumé vide")
  summ <- calc_muac_summary(c(110, 120, 130, 140, NA))
  almost(c(summ$N, summ$N_MAS, summ$N_MAM, summ$N_MAG, summ$N_Risque, summ$N_Normal),
         c(4, 1, 1, 2, 1, 1), 0, "Résumé MUAC global incorrect")
  ci <- wilson_ci(2, 4)
  almost(c(summ$MAG_CI_lo, summ$MAG_CI_hi),
         c(round(ci[["lower"]], 1), round(ci[["upper"]], 1)), 1e-10,
         "IC Wilson du résumé MUAC incorrect")

  # Qualité : critère 10 (homogénéité des SD entre équipes).
  qdat <- data.frame(
    WHZ_calc = c(rep(c(-1, 1), 5), rep(c(-1, 1), 5)),
    HAZ_calc = rep(c(-0.5, 0.5), 10),
    WAZ_calc = rep(c(-0.5, 0.5), 10),
    age_mois = rep(24, 20),
    sexe = rep(c("M", "F"), 10),
    equipe = rep(c("A", "B"), each = 10),
    stringsAsFactors = FALSE
  )
  q_hom <- calc_quality_score_expert(qdat, col_team = "equipe")
  almost(q_hom$criteria_scores$Score[10], 100, 1e-10,
         "Équipes homogènes : critère 10 devrait valoir 100")
  expect_contains(q_hom$criteria_scores$Note[10], "homogène",
                  "Équipes homogènes : note sans homogénéité")

  qdat$WHZ_calc[11:20] <- rep(c(-8, 8), 5)
  q_het <- calc_quality_score_expert(qdat, col_team = "equipe")
  almost(q_het$criteria_scores$Score[10], 50, 1e-10,
         "Équipes hétérogènes : critère 10 devrait valoir 50")
  expect_contains(q_het$criteria_scores$Note[10], "Hétérogène",
                  "Équipes hétérogènes : note sans hétérogénéité")

  # Narratifs : seuils OMS exacts.
  narr_gam <- gen_narrative_kpi("GAM", 15, 4, 11, 0, 1, 2, 100, 95)
  expect_contains(narr_gam, "CRITIQUE", "Seuil GAM 15% non critique")
  expect_contains(narr_gam, "seuil d'alerte OMS (15%)",
                  "Narratif GAM sans seuil 15%")
  narr_haz <- gen_narrative_kpi("HAZ", 40, 12, 28, -1, 1.2, 3, 100, 95)
  expect_contains(narr_haz, "CRITIQUE", "Seuil HAZ 40% non critique")
  narr_waz <- gen_narrative_kpi("WAZ", 30, 8, 22, -1, 1.1, 0, 100, 95)
  expect_contains(narr_waz, "CRITIQUE", "Seuil WAZ 30% non critique")
  narr_ok <- gen_narrative_kpi("GAM", 4.9, 0, 4.9, 0, 1, 0, 100, 95)
  expect_contains(narr_ok, "ACCEPTABLE", "Seuil GAM <5% non acceptable")
  expect_contains(narr_ok, "données cohérentes", "Narratif sans mention de cohérence")

  # Rapport : anomalies et situation critique.
  dz <- d
  dz$WHZ_calc <- ref_whz
  dz$HAZ_calc <- ref_haz
  dz$WAZ_calc <- ref_waz
  q_crit <- list(
    score_global = 55, classification = "Problématique",
    criteria_scores = tibble::tibble(
      Critère = paste("Critère", 1:10), Score = rep(55, 10),
      Note = rep("test", 10), Sévérité = rep("Sérieux", 10)
    ),
    anomalies = list(list(type = "Test", interpretation = "Anomalie de test")),
    color = "#d32f2f"
  )
  rep <- gen_rapport_expert(dz, NULL, q_crit)
  expect_contains(rep, "Situation critique", "Rapport sans situation critique")
  expect_contains(rep, "Anomalie de test", "Rapport sans anomalie")
  expect_contains(rep, "Score global : 55/100", "Rapport sans score global")

  TRUE
}, error = function(e) {
  cat("MOD_ZSCORE_FAIL [D]:", paste(conditionMessage(e), collapse = " | "), "\n")
  FALSE
})
if (!ok) quit(status = 1)

cat("CHECK_MOD_ZSCORE_OK | 42 sorties, 4 exports réels, 4 scénarios\n")
