# Vérifie le module Tests temporels en isolation : sélecteurs, tests de
# proportions (chi², Fisher), correction Holm, analyse par zone, et les sept
# onglets expert (moyennes continues, DID, tendances, CUSUM, bootstrap, heatmap,
# trajectoires). Les valeurs sont recalculées avec les fonctions de base ou les
# moteurs statistiques sous-jacents sur les mêmes données.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(temporalTestsUI("temp"))
ids <- paste0("temp-", c(
  # Configuration et résultats principaux
  "temporal_status", "temporal_vague_col_ui", "temporal_r1_ui", "temporal_r2_ui",
  "temporal_indicators_ui", "temporal_zone_col_ui", "temporal_method",
  "temporal_alpha", "temporal_by_zone", "run_temporal_test",
  "temporal_results_panel", "temporal_tabs", "temporal_results_table",
  "temporal_interpretation", "temporal_comparison_plot",
  "temporal_forest_plot", "temporal_effect_plot", "temporal_zone_results",
  "temporal_zone_table", "temporal_zone_plot",
  # Onglet 1 — moyennes continues
  "temp_cont_vars_ui", "temp_cont_conf", "run_temp_continu",
  "temp_cont_table", "temp_cont_forest", "temp_cont_summary",
  # Onglet 2 — difference-in-differences
  "did_outcome_ui", "did_group_ui", "did_treat_ui", "did_control_ui",
  "run_did", "did_estimate_box", "did_coef_table", "did_plot",
  "did_cells_table", "did_summary",
  # Onglet 3 — tendances multi-vagues
  "trend_vars_ui", "trend_order_ui", "run_trend", "trend_summary_table",
  "trend_var_selector_ui", "trend_plot", "trend_interpretation",
  # Onglet 4 — CUSUM
  "cusum_var_ui", "cusum_zone_ui", "cusum_k", "cusum_h", "cusum_target",
  "run_cusum", "cusum_alert_box", "cusum_plot", "cusum_table", "cusum_summary",
  # Onglet 5 — bootstrap temporel
  "boot_temp_vars_ui", "boot_temp_n", "boot_temp_conf", "run_boot_temp",
  "boot_temp_table", "boot_temp_forest", "boot_temp_summary",
  # Onglet 6 — heatmap multivariée
  "hm_vars_ui", "hm_show", "run_heatmap", "hm_plot", "hm_summary",
  # Onglet 7 — trajectoires par zone
  "traj_var_ui", "traj_zone_ui", "run_trajectory", "traj_plot",
  "traj_anomaly_table", "traj_summary"
))
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_TEMPORAL_TESTS_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_TEMPORAL_TESTS_UI_OK |", length(ids), "IDs namespacés\n")

ui_text <- function(x) {
  if (is.list(x) && !is.null(x$html)) x <- x$html
  gsub("[[:space:]]+", " ", paste(as.character(x), collapse = ""))
}
plain_text <- function(x) {
  txt <- gsub("[[:space:]]+", " ", gsub("<[^>]+>", "", paste(as.character(x), collapse = "")))
  txt <- gsub("&gt;", ">", txt, fixed = TRUE)
  txt <- gsub("&lt;", "<", txt, fixed = TRUE)
  gsub("&amp;", "&", txt, fixed = TRUE)
}
same_num <- function(a, b, tol = 1e-8) {
  a <- as.numeric(a); b <- as.numeric(b)
  if (length(a) != length(b)) return(FALSE)
  if (length(a) == 0) return(TRUE)
  all((is.na(a) & is.na(b)) |
        (!is.na(a) & !is.na(b) & abs(a - b) <= tol))
}
dt_schema <- function(val) {
  j <- jsonlite::fromJSON(as.character(val), simplifyVector = FALSE)
  plain_text(j$x$container)
}
expect_cols <- function(val, cols, label) {
  txt <- dt_schema(val)
  for (col in cols) {
    if (!grepl(col, txt, fixed = TRUE))
      stop(label, " : colonne absente ", col)
  }
}

checked <- new.env(parent = emptyenv())
checked$n <- 0L

# ── Données : trois vagues, trois zones, deux groupes d'intervention ───────
set.seed(2026)
n <- 210
round <- rep(c("R1", "R2", "R3"), each = 70)
region <- sample(c("Nord", "Sud", "Est"), n, replace = TRUE)
intervention <- ifelse(region == "Nord", "Traitement", "Controle")
age <- round(runif(n, 6, 59), 1)
wave_num <- as.integer(sub("R", "", round))
fcs <- round(35 + 4 * wave_num + ifelse(region == "Nord", -3, 0) +
               rnorm(n, 0, 6), 1)
gam_p <- c(0.08, 0.18, 0.30)[wave_num] + ifelse(region == "Nord", 0.05, 0)
GAM <- rbinom(n, 1, gam_p)
SAM <- rbinom(n, 1, 0.03)
d <- data.frame(
  round = round,
  region = region,
  intervention = intervention,
  age = age,
  fcs = fcs,
  GAM = GAM,
  SAM = SAM,
  stringsAsFactors = FALSE
)
d2v <- d[d$round %in% c("R1", "R2"), ]

# ── Attentes indépendantes ──────────────────────────────────────────────────
exp_prop <- function(d1, d2, var, method = "auto") {
  x1 <- d1[[var]]; x1 <- x1[!is.na(x1)]
  x2 <- d2[[var]]; x2 <- x2[!is.na(x2)]
  n1 <- length(x1); n2 <- length(x2)
  if (n1 < 5 || n2 < 5) return(list(error = TRUE))
  k1 <- sum(x1 == 1); k2 <- sum(x2 == 1)
  p1 <- k1 / n1; p2 <- k2 / n2
  mat <- matrix(c(k1, n1 - k1, k2, n2 - k2), nrow = 2, byrow = TRUE)
  if (method == "auto") method <- if (min(mat) < 5) "fisher" else "chi2"
  if (method == "fisher") {
    ft <- fisher.test(mat)
    stat <- NA; p <- ft$p.value
    or <- as.numeric(round(ft$estimate, 3))
    or_ci <- as.numeric(round(ft$conf.int, 3))
    label <- "Fisher exact"
  } else if (method == "z_test") {
    pt <- prop.test(c(k1, k2), c(n1, n2), correct = TRUE)
    stat <- as.numeric(round(pt$statistic, 3)); p <- pt$p.value
    or <- NA; or_ci <- c(NA, NA)
    label <- "Z-test (prop.test avec correction Yates)"
  } else {
    ct <- chisq.test(mat, correct = TRUE)
    stat <- as.numeric(round(ct$statistic, 3)); p <- ct$p.value
    or <- NA; or_ci <- c(NA, NA)
    label <- "Chi-carré (Yates)"
  }
  diff <- p2 - p1
  se <- sqrt(p1 * (1 - p1) / n1 + p2 * (1 - p2) / n2)
  h <- 2 * asin(sqrt(p2)) - 2 * asin(sqrt(p1))
  list(
    n1 = n1, n2 = n2, k1 = k1, k2 = k2, p1 = round(p1 * 100, 2),
    p2 = round(p2 * 100, 2), diff_pp = round(diff * 100, 2),
    ci_lo = round((diff - 1.96 * se) * 100, 2),
    ci_hi = round((diff + 1.96 * se) * 100, 2),
    se = round(se * 100, 3), method = label, statistic = stat,
    p = p, p_formatted = format.pval(p, digits = 4),
    h = round(h, 3),
    h_label = if (abs(h) < 0.2) "Négligeable" else if (abs(h) < 0.5) "Petit"
              else if (abs(h) < 0.8) "Moyen" else "Grand",
    sig = if (p < 0.001) "Très significatif (***)"
          else if (p < 0.01) "Significatif (**)"
          else if (p < 0.05) "Significatif (*)"
          else if (p < 0.10) "Tendance (†)"
          else "Non significatif (ns)",
    stars = if (p < 0.001) "***" else if (p < 0.01) "**"
            else if (p < 0.05) "*" else if (p < 0.10) "†" else "ns",
    direction = if (diff > 0) "↗ Augmentation"
                else if (diff < 0) "↘ Diminution" else "→ Stable",
    or = or, or_ci = or_ci
  )
}
exp_zone <- function(d1, d2, var, zone_col) {
  zones <- sort(intersect(unique(d1[[zone_col]]), unique(d2[[zone_col]])))
  zones <- zones[!is.na(zones)]
  out <- list()
  for (z in zones) {
    s1 <- d1[d1[[zone_col]] == z & !is.na(d1[[zone_col]]), ]
    s2 <- d2[d2[[zone_col]] == z & !is.na(d2[[zone_col]]), ]
    if (nrow(s1) < 5 || nrow(s2) < 5) next
    r <- exp_prop(s1, s2, var)
    if (isTRUE(r$error)) next
    r$zone <- as.character(z)
    out[[length(out) + 1]] <- r
  }
  if (length(out) > 1) {
    p_adj <- p.adjust(sapply(out, `[[`, "p"), method = "holm")
    for (i in seq_along(out)) {
      out[[i]]$p_adj <- p_adj[i]
      out[[i]]$p_adj_formatted <- format.pval(p_adj[i], digits = 4)
    }
  }
  out
}

gam_exp <- exp_prop(d[d$round == "R1", ], d[d$round == "R3", ], "GAM")
sam_exp <- exp_prop(d[d$round == "R1", ], d[d$round == "R3", ], "SAM")
if (isTRUE(gam_exp$error) || isTRUE(sam_exp$error))
  stop("Attentes de proportions invalides")
if (gam_exp$method != "Chi-carré (Yates)" || sam_exp$method != "Fisher exact")
  stop("Les méthodes attendues ne sont pas chi² puis Fisher")
adj_exp <- p.adjust(c(gam_exp$p, sam_exp$p), method = "holm")

# ── Scénario A : trois vagues et les sept onglets expert ────────────────────
ok <- tryCatch({
  audit_entries <- list()
  shiny::testServer(
    temporalTestsServer,
    args = list(
      df_f = shiny::reactive(d),
      map_cols = shiny::reactive(list(survey = "round", region = "region")),
      audit_log = function(entry) {
        audit_entries[[length(audit_entries) + 1]] <<- entry
      },
      lang = shiny::reactive("fr")
    ),
    {
      expect_out <- function(name, classes = NULL) {
        val <- output[[name]]
        if (is.null(val)) stop("Sortie vide : ", name)
        if (!is.null(classes) && !inherits(val, classes)) {
          stop("Classe inattendue pour ", name, " : ",
               paste(class(val), collapse = "/"))
        }
        checked$n <- checked$n + 1L
        invisible(val)
      }
      expect_neutral <- function(name) {
        val <- tryCatch(output[[name]], error = function(e) e)
        if (is.null(val) || inherits(val, "shiny.silent.error")) return(invisible(NULL))
        stop("Sortie attendue vide : ", name, " (",
             paste(class(val), collapse = "/"), ")")
      }

      # ── Sélecteurs et statut ────────────────────────────────────────────
      status_ui <- plain_text(expect_out("temporal_status"))
      if (!grepl("3 vagues dans 'round'", status_ui, fixed = TRUE))
        stop("Statut des vagues inattendu : ", status_ui)

      vague_ui <- ui_text(expect_out("temporal_vague_col_ui"))
      for (motif in c('id="proxy1-temporal_vague_col"', 'value="round" selected',
                      'value="region"', 'value="intervention"')) {
        if (!grepl(motif, vague_ui, fixed = TRUE))
          stop("Sélecteur de vague incomplet : ", motif)
      }

      session$setInputs(temporal_vague_col = "round")
      session$flushReact()

      r1_ui <- ui_text(expect_out("temporal_r1_ui"))
      r2_ui <- ui_text(expect_out("temporal_r2_ui"))
      for (motif in c('value="R1" selected', 'value="R2"', 'value="R3"')) {
        if (!grepl(motif, r1_ui, fixed = TRUE))
          stop("Vague 1 incomplète : ", motif)
      }
      for (motif in c('value="R3" selected', 'value="R1"', 'value="R2"')) {
        if (!grepl(motif, r2_ui, fixed = TRUE))
          stop("Vague 2 incomplète : ", motif)
      }

      inds_ui <- ui_text(expect_out("temporal_indicators_ui"))
      for (motif in c('id="proxy1-temporal_indicators"', "GAM", "SAM")) {
        if (!grepl(motif, inds_ui, fixed = TRUE))
          stop("Sélecteur d'indicateurs incomplet : ", motif)
      }

      zone_ui <- ui_text(expect_out("temporal_zone_col_ui"))
      for (motif in c('id="proxy1-temporal_zone_col"', 'value="region" selected',
                      'value="intervention"')) {
        if (!grepl(motif, zone_ui, fixed = TRUE))
          stop("Sélecteur de zone incomplet : ", motif)
      }

      # ── Tests principaux : chi², Fisher et Holm ─────────────────────────
      session$setInputs(
        temporal_r1 = "R1",
        temporal_r2 = "R3",
        temporal_indicators = c("GAM", "SAM"),
        temporal_method = "auto",
        temporal_alpha = 0.05,
        temporal_by_zone = TRUE,
        temporal_zone_col = "region",
        run_temporal_test = 1
      )
      session$flushReact()

      res <- test_results()
      if (length(res) != 2 || !identical(sapply(res, `[[`, "indicator"),
                                         c("GAM", "SAM")))
        stop("Deux résultats GAM/SAM attendus")
      for (i in 1:2) {
        e <- if (i == 1) gam_exp else sam_exp
        got <- res[[i]]
        for (col in c("n1", "n2", "k1", "k2", "p1", "p2", "diff_pp",
                      "diff_ci_lo", "diff_ci_hi", "se", "effect_size_h")) {
          want <- switch(col,
            diff_ci_lo = "ci_lo", diff_ci_hi = "ci_hi",
            effect_size_h = "h", col)
          if (!same_num(got[[col]], e[[want]]))
            stop("Proportion ", got$indicator, " : ", col, " incohérent")
        }
        if (!identical(got$method, e$method))
          stop("Méthode inattendue pour ", got$indicator, " : ", got$method)
        if (!same_num(got$statistic, e$statistic, 1e-12))
          stop("Statistique incohérente pour ", got$indicator)
        if (!same_num(got$p_value, e$p, 1e-12))
          stop("p-value incohérente pour ", got$indicator)
        if (!identical(got$p_formatted, e$p_formatted) ||
            !identical(got$significance, e$sig) ||
            !identical(got$stars, e$stars) ||
            !identical(got$effect_interpretation, e$h_label) ||
            !identical(got$direction, e$direction))
          stop("Libellés incohérents pour ", got$indicator)
        if (!same_num(got$p_adjusted, adj_exp[i], 1e-12))
          stop("p ajustée Holm incohérente pour ", got$indicator)
        if (i == 2) {
          if (!same_num(got$or, e$or) ||
              !same_num(got$or_ci[1], e$or_ci[1]) ||
              !same_num(got$or_ci[2], e$or_ci[2]))
            stop("Odds ratio Fisher incohérent")
        }
      }

      if (length(audit_entries) != 1)
        stop("Une entrée d'audit attendue, obtenu ", length(audit_entries))
      audit <- audit_entries[[1]]
      n_sig <- sum(c(gam_exp$p, sam_exp$p) < 0.05)
      if (!identical(audit$action, "temporal_test") ||
          !identical(audit$module, "Tests Temporels") ||
          !identical(audit$details,
                     paste0("2 indicateurs testés (R1 vs R3) — ",
                            n_sig, " significatifs")))
        stop("Entrée d'audit incohérente : ", audit$details)

      panneau <- plain_text(expect_out("temporal_results_panel"))
      for (motif in c(paste0("Résultats: ", n_sig, "/2 tests significatifs"),
                      "Seuil α = 0.05", "Correction Holm-Bonferroni appliquée",
                      "GAM", "SAM", gam_exp$stars, sam_exp$stars,
                      paste0(gam_exp$p1, "%"), paste0(gam_exp$p2, "%"))) {
        if (!grepl(motif, panneau, fixed = TRUE))
          stop("Panneau de résultats incomplet : ", motif)
      }

      tbl <- expect_out("temporal_results_table", "json")
      expect_cols(tbl, c("Indicateur", "Prev V1 (%)", "n V1", "Prev V2 (%)",
                         "n V2", "Diff (pp)", "IC95 bas", "IC95 haut",
                         "Methode", "p-value", "p ajuste", "Cohen h", "Effet",
                         "Significativite", "Direction"),
                  "Table des proportions")

      interp <- plain_text(expect_out("temporal_interpretation"))
      for (motif in c(
        paste0("La prévalence est passée de ", gam_exp$p1, "% (V1, n=",
               gam_exp$n1, ") à ", gam_exp$p2, "% (V2, n=", gam_exp$n2, ")"),
        paste0("variation de +", gam_exp$diff_pp, " points de pourcentage"),
        paste0("(IC95: [", gam_exp$ci_lo, " ; ", gam_exp$ci_hi, "])"),
        if (gam_exp$p < 0.05) "Cette différence est statistiquement significative"
        else "Cette différence n'est pas statistiquement significative",
        "L'absence de significativité peut être due",
        "correction de Holm-Bonferroni", "FWER"
      )) {
        if (!grepl(motif, interp, fixed = TRUE))
          stop("Interprétation incomplète : ", motif)
      }

      for (nm in c("temporal_comparison_plot", "temporal_forest_plot",
                   "temporal_effect_plot")) {
        txt <- as.character(expect_out(nm, "json"))
        for (motif in c("GAM", "SAM")) {
          if (!grepl(motif, txt, fixed = TRUE))
            stop(nm, " : indicateur absent ", motif)
        }
      }
      comp <- as.character(output$temporal_comparison_plot)
      for (motif in c("Prévalence (%)", "V1", "V2"))
        if (!grepl(motif, comp, fixed = TRUE)) stop("Comparaison incomplète : ", motif)
      forest <- as.character(output$temporal_forest_plot)
      for (motif in c("Différence (points de pourcentage)", "Significatif",
                      "Non significatif"))
        if (!grepl(motif, forest, fixed = TRUE)) stop("Forest incomplet : ", motif)
      effect <- as.character(output$temporal_effect_plot)
      for (motif in c("Cohen's h (valeur absolue)", "Effet"))
        if (!grepl(motif, effect, fixed = TRUE)) stop("Effet incomplet : ", motif)

      # ── Analyse par zone : Holm par indicateur ──────────────────────────
      zr <- zone_results()
      if (length(zr) != 2 || !identical(names(zr), c("GAM", "SAM")))
        stop("Résultats par zone attendus pour GAM et SAM")
      zone_exp <- list(
        GAM = exp_zone(d[d$round == "R1", ], d[d$round == "R3", ], "GAM", "region"),
        SAM = exp_zone(d[d$round == "R1", ], d[d$round == "R3", ], "SAM", "region")
      )
      for (ind in c("GAM", "SAM")) {
        if (length(zr[[ind]]) != length(zone_exp[[ind]]))
          stop("Nombre de zones incohérent pour ", ind)
        for (i in seq_along(zone_exp[[ind]])) {
          e <- zone_exp[[ind]][[i]]; got <- zr[[ind]][[i]]
          if (!identical(got$zone, e$zone) ||
              !same_num(got$p1, e$p1) || !same_num(got$p2, e$p2) ||
              !same_num(got$diff_pp, e$diff_pp) ||
              !same_num(got$p_value, e$p, 1e-12) ||
              !same_num(got$p_adjusted, e$p_adj, 1e-12))
            stop("Résultat par zone incohérent : ", ind, " / ", e$zone)
        }
      }
      n_zone_tests <- sum(sapply(zr, length))
      n_zone_sig <- sum(sapply(zr, function(x)
        sum(sapply(x, function(r) !is.na(r$p_value) && r$p_value < 0.05))))
      zone_res_txt <- plain_text(expect_out("temporal_zone_results"))
      for (motif in c(paste0(n_zone_tests, " tests par zone — ",
                             n_zone_sig, " significatifs"),
                      "Correction Holm appliquée par indicateur")) {
        if (!grepl(motif, zone_res_txt, fixed = TRUE))
          stop("Résumé par zone incomplet : ", motif)
      }
      ztbl <- expect_out("temporal_zone_table", "json")
      expect_cols(ztbl, c("Indicateur", "Zone", "V1 (%)", "V2 (%)", "Diff (pp)",
                          "p-value", "p ajusté", "Direction", "Cohen h"),
                  "Table par zone")
      zplot <- as.character(expect_out("temporal_zone_plot", "json"))
      for (motif in c("Différence (pp)", "Est", "Nord", "Sud"))
        if (!grepl(motif, zplot, fixed = TRUE)) stop("Zone plot incomplet : ", motif)

      # ── Expert 1 : moyennes continues ───────────────────────────────────
      cont_ui <- ui_text(expect_out("temp_cont_vars_ui"))
      for (motif in c('id="proxy1-temp_cont_vars"', 'value="age"',
                      'value="fcs"'))
        if (!grepl(motif, cont_ui, fixed = TRUE))
          stop("Sélecteur continu incomplet : ", motif)

      session$setInputs(
        temp_cont_vars = c("age", "fcs"),
        temp_cont_conf = 0.95,
        run_temp_continu = 1
      )
      session$flushReact()

      cont <- temp_cont_res()
      if (is.null(cont) || nrow(cont) != 2)
        stop("Deux comparaisons continues attendues")
      for (i in 1:2) {
        var <- c("age", "fcs")[i]
        x1 <- na.omit(d[[var]][d$round == "R1"])
        x2 <- na.omit(d[[var]][d$round == "R3"])
        tt <- t.test(x2, x1, conf.level = 0.95)
        sp <- sqrt(((length(x1) - 1) * sd(x1)^2 +
                      (length(x2) - 1) * sd(x2)^2) /
                     (length(x1) + length(x2) - 2))
        cd <- (mean(x2) - mean(x1)) / sp
        if (!identical(cont$Variable[i], var) ||
            !same_num(cont$n_V1[i], length(x1)) ||
            !same_num(cont$n_V2[i], length(x2)) ||
            !same_num(cont$Moy_V1[i], round(mean(x1), 2)) ||
            !same_num(cont$ET_V1[i], round(sd(x1), 2)) ||
            !same_num(cont$Moy_V2[i], round(mean(x2), 2)) ||
            !same_num(cont$ET_V2[i], round(sd(x2), 2)) ||
            !same_num(cont$Diff_moy[i], round(mean(x2) - mean(x1), 2)) ||
            !same_num(cont$IC_lo[i], round(tt$conf.int[1], 2)) ||
            !same_num(cont$IC_hi[i], round(tt$conf.int[2], 2)) ||
            !same_num(cont$t_stat[i], round(as.numeric(tt$statistic), 3)) ||
            !same_num(cont$p_t[i], tt$p.value, 1e-12) ||
            !same_num(cont$Cohen_d[i], round(cd, 3)))
          stop("Comparaison continue incohérente : ", var)
        if (!is.finite(cont$d_IC_lo[i]) || !is.finite(cont$d_IC_hi[i]) ||
            cont$d_IC_lo[i] > cont$d_IC_hi[i])
          stop("IC bootstrap de Cohen d invalide : ", var)
      }
      n_cont_sig <- sum(cont$p_t < 0.05)
      ctable <- expect_out("temp_cont_table", "json")
      expect_cols(ctable, c("Variable", "n_V1", "Moy_V1", "ET_V1", "n_V2",
                            "Moy_V2", "ET_V2", "Diff_moy", "IC_lo", "IC_hi",
                            "p_t", "p_wilcox", "Cohen_d", "d_IC_lo",
                            "d_IC_hi", "Effet"), "Table continue")
      csum <- plain_text(expect_out("temp_cont_summary"))
      for (motif in c(paste0(n_cont_sig, "/2 variables avec différence ",
                             "significative (α=0.05)"),
                      "Welch t-test", "Wilcoxon rank-sum",
                      "Cohen d avec IC bootstrap"))
        if (!grepl(motif, csum, fixed = TRUE))
          stop("Résumé continu incomplet : ", motif)
      cforest <- as.character(expect_out("temp_cont_forest", "json"))
      for (motif in c("Différence des moyennes (V2 - V1)", "age", "fcs",
                      "Significatif"))
        if (!grepl(motif, cforest, fixed = TRUE))
          stop("Forest continu incomplet : ", motif)

      # ── Expert 2 : difference-in-differences ────────────────────────────
      group_ui <- ui_text(expect_out("did_group_ui"))
      for (motif in c('id="proxy1-did_group_col"', 'value="region"',
                      'value="intervention"'))
        if (!grepl(motif, group_ui, fixed = TRUE))
          stop("Sélecteur de groupe DID incomplet : ", motif)
      session$setInputs(did_group_col = "intervention")
      session$flushReact()
      treat_ui <- ui_text(expect_out("did_treat_ui"))
      control_ui <- ui_text(expect_out("did_control_ui"))
      if (!grepl('value="Traitement" selected', treat_ui, fixed = TRUE) ||
          !grepl('value="Controle" selected', control_ui, fixed = TRUE))
        stop("Labels DID par défaut inattendus")

      session$setInputs(
        did_outcome = "fcs",
        did_treat_label = "Traitement",
        did_control_label = "Controle",
        run_did = 1
      )
      session$flushReact()

      did <- did_res()
      if (is.null(did) || !is.null(did$error)) stop("Résultat DID vide")
      dd <- d[d$round %in% c("R1", "R3") &
                d$intervention %in% c("Traitement", "Controle"), ]
      dd <- dd[!is.na(dd$fcs) & !is.na(dd$round) & !is.na(dd$intervention), ]
      dd$post <- as.integer(dd$round == "R3")
      dd$treat <- as.integer(dd$intervention == "Traitement")
      dd$y <- dd$fcs
      fit <- lm(y ~ post * treat, data = dd)
      sm <- summary(fit)
      co <- broom::tidy(fit, conf.int = TRUE)
      did_row <- co[co$term == "post:treat", ]
      if (!same_num(did$did_estimate, round(did_row$estimate, 3)) ||
          !same_num(did$did_ci[1], round(did_row$conf.low, 3)) ||
          !same_num(did$did_ci[2], round(did_row$conf.high, 3)) ||
          !same_num(did$did_p, did_row$p.value, 1e-12) ||
          !same_num(did$r_squared, round(sm$r.squared, 4)) ||
          !same_num(did$adj_r_squared, round(sm$adj.r.squared, 4)) ||
          !same_num(did$n_total, nrow(dd)))
        stop("Estimateur DID incohérent")
      cells_exp <- dd |>
        dplyr::group_by(treat, post) |>
        dplyr::summarise(mean_y = mean(y), sd_y = sd(y), n = dplyr::n(),
                         .groups = "drop")
      for (i in seq_len(nrow(cells_exp))) {
        if (!same_num(did$cells$mean_y[i], cells_exp$mean_y[i], 1e-12) ||
            !same_num(did$cells$sd_y[i], cells_exp$sd_y[i], 1e-12) ||
            !same_num(did$cells$n[i], cells_exp$n[i]))
          stop("Cellules DID incohérentes ligne ", i)
      }
      did_box <- plain_text(expect_out("did_estimate_box"))
      for (motif in c("Estimateur DID", as.character(did$did_estimate),
                      paste0("[", did$did_ci[1], " ; ", did$did_ci[2], "]"),
                      "Non significatif",
                      format.pval(did$did_p, digits = 4)))
        if (!grepl(motif, did_box, fixed = TRUE))
          stop("Encadré DID incomplet : ", motif)
      dcoef <- expect_out("did_coef_table", "json")
      expect_cols(dcoef, c("term", "estimate", "std.error", "statistic",
                           "p.value", "conf.low", "conf.high"),
                  "Table des coefficients DID")
      dcells <- expect_out("did_cells_table", "json")
      expect_cols(dcells, c("Groupe", "Période", "Moyenne", "ET", "n"),
                  "Table des cellules DID")
      dplot <- as.character(expect_out("did_plot", "json"))
      for (motif in c("fcs", "Traitement", "Controle", "R1", "R3"))
        if (!grepl(motif, dplot, fixed = TRUE))
          stop("Graphique DID incomplet : ", motif)
      dsum <- plain_text(expect_out("did_summary"))
      for (motif in c(
        paste0("L'estimateur DID de ", did$did_estimate, " (IC95: [",
               did$did_ci[1], " ; ", did$did_ci[2], "]) est non significatif"),
        paste0("Le modèle explique ", did$r_squared * 100, "% de la variance"),
        paste0("N total = ", did$n_total),
        "Y = β₀ + β₁·Post + β₂·Traitement + β₃·Post×Traitement"
      ))
        if (!grepl(motif, dsum, fixed = TRUE))
          stop("Synthèse DID incomplète : ", motif)

      # ── Expert 3 : tendances multi-vagues ───────────────────────────────
      trend_ui <- ui_text(expect_out("trend_vars_ui"))
      for (motif in c('id="proxy1-trend_vars"', 'value="age"', 'value="fcs"'))
        if (!grepl(motif, trend_ui, fixed = TRUE))
          stop("Sélecteur de tendance incomplet : ", motif)
      order_ui <- plain_text(expect_out("trend_order_ui"))
      if (!grepl("Détecté : R1 → R2 → R3", order_ui, fixed = TRUE))
        stop("Ordre des vagues inattendu : ", order_ui)

      session$setInputs(trend_vars = c("GAM", "age", "fcs"), run_trend = 1)
      session$flushReact()

      tr <- trend_res()
      if (is.null(tr) || !is.null(tr$error) ||
          !identical(names(tr$results), c("GAM", "age", "fcs")))
        stop("Trois tendances attendues")
      if (tr$n_rounds != 3) stop("Trois vagues attendues dans les tendances")
      # Cochran-Armitage sur GAM
      ks <- sapply(c("R1", "R2", "R3"), function(r)
        sum(d$GAM[d$round == r]))
      ns <- sapply(c("R1", "R2", "R3"), function(r)
        sum(d$round == r))
      ca <- prop.trend.test(ks, ns)
      gtr <- tr$results$GAM
      if (!same_num(gtr$trend_tests$cochran_armitage$chi2,
                    round(as.numeric(ca$statistic), 3)) ||
          !same_num(gtr$trend_tests$cochran_armitage$p_value, ca$p.value, 1e-12) ||
          !is.null(gtr$trend_tests$jonckheere))
        stop("Tendance Cochran-Armitage incohérente")
      # Jonckheere + régression linéaire sur fcs
      est <- sapply(c("R1", "R2", "R3"), function(r)
        round(mean(d$fcs[d$round == r]), 2))
      lin <- lm(est ~ seq_along(est))
      slin <- summary(lin)
      jt <- clinfun::jonckheere.test(d$fcs, as.numeric(factor(d$round,
                                  levels = c("R1", "R2", "R3"))),
                                  alternative = "two.sided")
      ftr <- tr$results$fcs
      for (motif in c("slope", "r_squared", "p_value")) {
        expected <- switch(motif,
          slope = round(coef(lin)[2], 3),
          r_squared = round(slin$r.squared, 3),
          p_value = slin$coefficients[2, 4])
        if (!same_num(ftr$trend_tests$linear[[motif]], expected, 1e-12))
          stop("Régression linéaire incohérente : ", motif)
      }
      if (!same_num(ftr$trend_tests$jonckheere$statistic,
                    round(as.numeric(jt$statistic), 3)) ||
          !same_num(ftr$trend_tests$jonckheere$p_value, jt$p.value, 1e-12))
        stop("Jonckheere-Terpstra incohérent")
      for (v in c("GAM", "age", "fcs")) {
        r <- tr$results[[v]]
        binary <- all(na.omit(d[[v]]) %in% c(0, 1))
        est_v <- sapply(c("R1", "R2", "R3"), function(rr) {
          x <- na.omit(d[[v]][d$round == rr])
          if (binary) round(mean(x) * 100, 2) else round(mean(x), 2)
        })
        if (!same_num(r$first, est_v[1]) || !same_num(r$last, est_v[3]))
          stop("Première ou dernière valeur incohérente : ", v)
        if (!identical(r$direction,
                       if (r$last > r$first) "↗ Tendance haussière"
                       else if (r$last < r$first) "↘ Tendance baissière"
                       else "→ Stable"))
          stop("Direction incohérente : ", v)
      }
      if (!identical(gtr$direction, "↗ Tendance haussière") ||
          !identical(ftr$direction, "↗ Tendance haussière"))
        stop("Directions attendues à la hausse")

      ttable <- expect_out("trend_summary_table", "json")
      expect_cols(ttable, c("Variable", "Type", "Rounds", "Premier", "Dernier",
                            "Variation (%)", "Direction", "Pente", "R²",
                            "p (tendance)", "p (linéaire)", "Methode"),
                  "Table des tendances")
      tsel <- ui_text(expect_out("trend_var_selector_ui"))
      if (!grepl('id="proxy1-trend_plot_var"', tsel, fixed = TRUE) ||
          !grepl('value="GAM"', tsel, fixed = TRUE))
        stop("Sélecteur de variable de tendance incomplet")

      session$setInputs(trend_plot_var = "fcs")
      session$flushReact()
      tplot <- as.character(expect_out("trend_plot", "json"))
      for (motif in c("fcs", "Moyenne", "IC: [", "R1", "R3"))
        if (!grepl(motif, tplot, fixed = TRUE))
          stop("Graphique de tendance incomplet : ", motif)
      tinterp <- plain_text(expect_out("trend_interpretation"))
      for (motif in c(
        paste0("Cochran-Armitage χ²=", round(as.numeric(ca$statistic), 3),
               ", p=", format.pval(ca$p.value, digits = 4)),
        paste0("Jonckheere-Terpstra JT=", round(as.numeric(jt$statistic), 3),
               ", p=", format.pval(jt$p.value, digits = 4)),
        paste0("Régression linéaire : pente=", round(coef(lin)[2], 3),
               ", R²=", round(slin$r.squared, 3),
               ", p=", format.pval(slin$coefficients[2, 4], digits = 4))
      ))
        if (!grepl(motif, tinterp, fixed = TRUE))
          stop("Interprétation de tendance incomplète : ", motif)

      # ── Expert 4 : CUSUM global puis par zone ───────────────────────────
      cusum_ui <- ui_text(expect_out("cusum_var_ui"))
      if (!grepl('id="proxy1-cusum_var"', cusum_ui, fixed = TRUE) ||
          !grepl('value="fcs"', cusum_ui, fixed = TRUE))
        stop("Sélecteur CUSUM incomplet")
      czone_ui <- ui_text(expect_out("cusum_zone_ui"))
      for (motif in c('id="proxy1-cusum_zone_col"', "__none__", 'value="region"'))
        if (!grepl(motif, czone_ui, fixed = TRUE))
          stop("Sélecteur de zone CUSUM incomplet : ", motif)

      exp_cusum <- function(sub, label, k, h) {
        vals <- sapply(c("R1", "R2", "R3"), function(r) {
          x <- na.omit(sub$fcs[sub$round == r])
          mean(x)
        })
        ns <- sapply(c("R1", "R2", "R3"), function(r)
          sum(sub$round == r & !is.na(sub$fcs)))
        mu0 <- mean(vals); sigma <- sd(vals)
        if (sigma == 0) sigma <- 1
        K <- k * sigma; H <- h * sigma
        shi <- numeric(3); slo <- numeric(3)
        ahi <- logical(3); alo <- logical(3)
        for (i in 1:3) {
          prev_hi <- if (i > 1) shi[i - 1] else 0
          prev_lo <- if (i > 1) slo[i - 1] else 0
          shi[i] <- max(0, prev_hi + (vals[i] - mu0) - K)
          slo[i] <- max(0, prev_lo - (vals[i] - mu0) - K)
          ahi[i] <- shi[i] > H; alo[i] <- slo[i] > H
        }
        data.frame(Zone = label, Round = c("R1", "R2", "R3"), n = ns,
                   Valeur = round(vals, 2), Ref = round(mu0, 2),
                   Ecart = round(vals - mu0, 2),
                   CUSUM_haut = round(shi, 2), CUSUM_bas = round(slo, 2),
                   Seuil_H = round(H, 2), Alerte_hausse = ahi,
                   Alerte_baisse = alo, stringsAsFactors = FALSE)
      }

      session$setInputs(
        cusum_var = "fcs",
        cusum_zone_col = "__none__",
        cusum_k = 0.5,
        cusum_h = 0.5,
        cusum_target = NA_real_,
        run_cusum = 1
      )
      session$flushReact()
      cu <- cusum_res()
      if (is.null(cu) || !is.null(cu$error)) stop("CUSUM global vide")
      ce <- exp_cusum(d, "Global", 0.5, 0.5)
      if (nrow(cu$cusum) != 3) stop("Trois points CUSUM attendus")
      for (i in 1:3) {
        for (col in c("n", "Valeur", "Ref", "Ecart", "CUSUM_haut",
                      "CUSUM_bas", "Seuil_H")) {
          if (!same_num(cu$cusum[[col]][i], ce[[col]][i], 1e-12))
            stop("CUSUM incohérent : ", col, " ligne ", i)
        }
        if (!identical(cu$cusum$Alerte_hausse[i], ce$Alerte_hausse[i]) ||
            !identical(cu$cusum$Alerte_baisse[i], ce$Alerte_baisse[i]))
          stop("Alerte CUSUM incohérente ligne ", i)
      }
      n_alerts_exp <- sum(ce$Alerte_hausse | ce$Alerte_baisse)
      if (!same_num(cu$n_alerts, n_alerts_exp))
        stop("Nombre d'alertes CUSUM incohérent")
      alert_txt <- plain_text(expect_out("cusum_alert_box"))
      if (!grepl(paste0(n_alerts_exp, " ALERTE(S) détectée(s)"), alert_txt,
                 fixed = TRUE))
        stop("Encadré d'alerte CUSUM incomplet : ", alert_txt)
      ctable2 <- expect_out("cusum_table", "json")
      expect_cols(ctable2, c("Zone", "Round", "n", "Valeur", "Ref", "Ecart",
                             "CUSUM_haut", "CUSUM_bas", "Seuil_H",
                             "Alerte_hausse", "Alerte_baisse"), "Table CUSUM")
      cplot <- as.character(expect_out("cusum_plot", "json"))
      for (motif in c("CUSUM — fcs", "CUSUM (hausse)", "Round", "Global"))
        if (!grepl(motif, cplot, fixed = TRUE))
          stop("Graphique CUSUM incomplet : ", motif)
      csum2 <- plain_text(expect_out("cusum_summary"))
      for (motif in c("k=0.5", "h=0.5", "Cumulative Sum", "seuil de décision"))
        if (!grepl(motif, csum2, fixed = TRUE))
          stop("Synthèse CUSUM incomplète : ", motif)

      session$setInputs(cusum_zone_col = "region", run_cusum = 2)
      session$flushReact()
      cuz <- cusum_res()
      if (is.null(cuz) || nrow(cuz$cusum) != 9)
        stop("Neuf points CUSUM par zone attendus")
      zones <- sort(unique(d$region))
      cez <- do.call(rbind, lapply(zones, function(z)
        exp_cusum(d[d$region == z, ], z, 0.5, 0.5)))
      if (!identical(cuz$cusum$Zone, cez$Zone) ||
          !same_num(cuz$n_alerts, sum(cez$Alerte_hausse | cez$Alerte_baisse)))
        stop("CUSUM par zone incohérent")
      for (i in seq_len(nrow(cez))) {
        for (col in c("n", "Valeur", "Ref", "Ecart", "CUSUM_haut",
                      "CUSUM_bas", "Seuil_H")) {
          if (!same_num(cuz$cusum[[col]][i], cez[[col]][i], 1e-12))
            stop("CUSUM zone incohérent : ", col, " ligne ", i)
        }
      }

      # ── Expert 5 : bootstrap temporel ───────────────────────────────────
      boot_ui <- ui_text(expect_out("boot_temp_vars_ui"))
      for (motif in c('id="proxy1-boot_temp_vars"', 'value="age"',
                      'value="fcs"'))
        if (!grepl(motif, boot_ui, fixed = TRUE))
          stop("Sélecteur bootstrap incomplet : ", motif)

      set.seed(4242)
      boot_exp <- run_bootstrap_temporal(d, "round", "R1", "R3",
                                         c("age", "fcs"), n_boot = 500,
                                         conf_level = 0.95)
      set.seed(4242)
      session$setInputs(
        boot_temp_vars = c("age", "fcs"),
        boot_temp_n = 500,
        boot_temp_conf = 0.95,
        run_boot_temp = 1
      )
      session$flushReact()
      boot <- boot_temp_res()
      if (is.null(boot) || nrow(boot) != 2)
        stop("Deux lignes bootstrap attendues")
      for (col in setdiff(names(boot_exp), "Variable")) {
        if (any(abs(boot[[col]] - boot_exp[[col]]) > 1e-12, na.rm = TRUE))
          stop("Bootstrap incohérent : ", col)
      }
      if (!identical(boot$Variable, c("age", "fcs")))
        stop("Variables bootstrap inattendues")
      btable <- expect_out("boot_temp_table", "json")
      expect_cols(btable, c("Variable", "n_V1", "n_V2", "Stat_V1", "Stat_V2",
                            "Diff_obs", "Boot_moy", "Boot_ET", "IC_perc_lo",
                            "IC_perc_hi", "IC_bca_lo", "IC_bca_hi", "Biais",
                            "p_boot"), "Table bootstrap")
      bforest <- as.character(expect_out("boot_temp_forest", "json"))
      for (motif in c("IC BCa", "p boot", "Différence (V2 - V1)", "age", "fcs"))
        if (!grepl(motif, bforest, fixed = TRUE))
          stop("Forest bootstrap incomplet : ", motif)
      bsum <- plain_text(expect_out("boot_temp_summary"))
      n_boot_sig <- sum(boot$p_boot < 0.05, na.rm = TRUE)
      for (motif in c(paste0(n_boot_sig, "/2 variables significatives"),
                      "p bootstrap < 0.05", "Rééchantillonnages : 500.",
                      "percentile", "BCa"))
        if (!grepl(motif, bsum, fixed = TRUE))
          stop("Synthèse bootstrap incomplète : ", motif)

      # ── Expert 6 : heatmap multivariée ──────────────────────────────────
      hm_ui <- ui_text(expect_out("hm_vars_ui"))
      for (motif in c('id="proxy1-hm_vars"', 'value="age"', 'value="fcs"'))
        if (!grepl(motif, hm_ui, fixed = TRUE))
          stop("Sélecteur heatmap incomplet : ", motif)

      session$setInputs(
        hm_vars = c("GAM", "age", "fcs"),
        hm_show = "changes",
        run_heatmap = 1
      )
      session$flushReact()
      hm <- hm_res()
      if (is.null(hm)) stop("Heatmap vide")
      rounds <- c("R1", "R2", "R3")
      vars <- c("GAM", "age", "fcs")
      val_exp <- matrix(NA_real_, nrow = 3, ncol = 3,
                        dimnames = list(vars, rounds))
      for (v in vars) {
        binary <- all(na.omit(d[[v]]) %in% c(0, 1))
        for (r in rounds) {
          x <- na.omit(d[[v]][d$round == r])
          val_exp[v, r] <- if (binary) round(mean(x) * 100, 1)
                           else round(mean(x), 1)
        }
      }
      for (v in vars) for (r in rounds)
        if (!same_num(hm$values[v, r], val_exp[v, r]))
          stop("Valeur heatmap incohérente : ", v, " / ", r)
      pairs <- c("R1 → R2", "R2 → R3")
      for (v in vars) {
        binary <- all(na.omit(d[[v]]) %in% c(0, 1))
        for (j in 1:2) {
          x1 <- na.omit(d[[v]][d$round == rounds[j]])
          x2 <- na.omit(d[[v]][d$round == rounds[j + 1]])
          pv <- if (binary) {
            ct <- chisq.test(matrix(c(sum(x1 == 1), sum(x1 == 0),
                                      sum(x2 == 1), sum(x2 == 0)),
                                    nrow = 2, byrow = TRUE), correct = TRUE)
            ct$p.value
          } else suppressWarnings(wilcox.test(x2, x1)$p.value)
          if (!same_num(hm$p_values[v, j], round(pv, 4), 1e-12))
            stop("p-value heatmap incohérente : ", v, " / ", pairs[j])
          star <- if (pv < 0.001) "***" else if (pv < 0.01) "**"
                  else if (pv < 0.05) "*" else ""
          if (!identical(hm$significance[v, j], star))
            stop("Étoile heatmap incohérente : ", v, " / ", pairs[j])
          if (!same_num(hm$changes[v, j], round(hm$values[v, rounds[j + 1]] -
                                                 hm$values[v, rounds[j]], 1)))
            stop("Variation heatmap incohérente : ", v, " / ", pairs[j])
        }
      }
      hplot <- as.character(expect_out("hm_plot", "json"))
      for (motif in c("Variation", "GAM", "fcs", "R1 → R2", "R2 → R3"))
        if (!grepl(motif, hplot, fixed = TRUE))
          stop("Heatmap incomplète : ", motif)
      hsum <- plain_text(expect_out("hm_summary"))
      n_hm_sig <- sum(hm$significance != "", na.rm = TRUE)
      for (motif in c(paste0(n_hm_sig, "/6 transitions significatives"),
                      "3 indicateurs × 3 vagues", "Chi² (binaire)",
                      "Wilcoxon (continu)"))
        if (!grepl(motif, hsum, fixed = TRUE))
          stop("Synthèse heatmap incomplète : ", motif)

      session$setInputs(hm_show = "values")
      session$flushReact()
      hplot2 <- as.character(output$hm_plot)
      if (!grepl("Valeur", hplot2, fixed = TRUE))
        stop("Heatmap en valeurs attendue")

      # ── Expert 7 : trajectoires par zone ────────────────────────────────
      traj_ui <- ui_text(expect_out("traj_var_ui"))
      if (!grepl('id="proxy1-traj_var"', traj_ui, fixed = TRUE) ||
          !grepl('value="fcs"', traj_ui, fixed = TRUE))
        stop("Sélecteur de trajectoire incomplet")
      tzone_ui <- ui_text(expect_out("traj_zone_ui"))
      for (motif in c('id="proxy1-traj_zone_col"', 'value="region" selected'))
        if (!grepl(motif, tzone_ui, fixed = TRUE))
          stop("Sélecteur de zone de trajectoire incomplet : ", motif)

      session$setInputs(
        traj_var = "fcs",
        traj_zone_col = "region",
        run_trajectory = 1
      )
      session$flushReact()
      tj <- traj_res()
      if (is.null(tj) || length(tj$zones) != 3 || length(tj$rounds) != 3)
        stop("Trajectoires attendues sur trois zones et trois vagues")
      nat_exp <- sapply(rounds, function(r) round(mean(d$fcs[d$round == r]), 2))
      if (!same_num(tj$national$Valeur, nat_exp))
        stop("Moyenne nationale incohérente")
      for (z in tj$zones) {
        for (r in rounds) {
          expected <- round(mean(d$fcs[d$region == z & d$round == r]), 2)
          got <- tj$trajectories$Valeur[tj$trajectories$Zone == z &
                                          tj$trajectories$Round == r]
          if (!same_num(got, expected))
            stop("Trajectoire incohérente : ", z, " / ", r)
        }
      }
      chg <- sapply(tj$zones, function(z) {
        v <- tj$trajectories$Valeur[tj$trajectories$Zone == z]
        round(v[3] - v[1], 2)
      })
      nat_chg <- round(nat_exp[3] - nat_exp[1], 2)
      div <- round(abs(chg - nat_chg), 2)
      if (!same_num(tj$anomalies$Changement, chg[order(-div)]) ||
          !same_num(tj$anomalies$Divergence, sort(div, decreasing = TRUE)) ||
          !identical(tj$anomalies$Rang, 1:3) ||
          !identical(tj$anomalies$Zone, names(sort(div, decreasing = TRUE))))
        stop("Classement des zones divergentes incohérent")
      tjplot <- as.character(expect_out("traj_plot", "json"))
      for (motif in c("Trajectoires — fcs", "Moyenne nationale", "R1", "R3"))
        if (!grepl(motif, tjplot, fixed = TRUE))
          stop("Graphique de trajectoires incomplet : ", motif)
      tanom <- expect_out("traj_anomaly_table", "json")
      expect_cols(tanom, c("Zone", "Changement", "Changement_national",
                           "Divergence", "Rang"), "Table des anomalies")
      tsum <- plain_text(expect_out("traj_summary"))
      top_zone <- tj$anomalies$Zone[1]
      for (motif in c("3 zones suivies sur 3 vagues",
                      paste0("la plus divergente de la tendance nationale est : ",
                             top_zone)))
        if (!grepl(motif, tsum, fixed = TRUE))
          stop("Synthèse des trajectoires incomplète : ", motif)

      cat("proportions     : GAM", gam_exp$p_formatted, "| SAM",
          sam_exp$p_formatted, "| Holm", paste(round(adj_exp, 4),
                                               collapse = "/"), "\n")
      cat("zones           :", n_zone_tests, "tests |", n_zone_sig,
          "significatifs |", length(zr$GAM), "zones\n")
      cat("continu         :", n_cont_sig, "/2 significatifs | Cohen d fcs",
          cont$Cohen_d[2], "\n")
      cat("DID             :", did$did_estimate, "| IC [", did$did_ci[1], ";",
          did$did_ci[2], "] | p", format.pval(did$did_p, digits = 4), "\n")
      cat("tendances       : CA", round(as.numeric(ca$statistic), 3),
          "| JT", round(as.numeric(jt$statistic), 3),
          "| pente fcs", round(coef(lin)[2], 3), "\n")
      cat("CUSUM           :", cu$n_alerts, "alerte(s) globale(s) |",
          cuz$n_alerts, "par zone\n")
      cat("bootstrap       :", n_boot_sig, "/2 significatifs |",
          nrow(boot), "lignes\n")
      cat("heatmap         :", n_hm_sig, "/6 transitions significatives\n")
      cat("trajectoires    : zone la plus divergente", top_zone, "\n")
    }
  )

  # ── Scénario B : deux vagues, un indicateur, sans zone ────────────────────
  shiny::testServer(
    temporalTestsServer,
    args = list(
      df_f = shiny::reactive(d2v),
      map_cols = shiny::reactive(list(survey = "round", region = "region")),
      audit_log = NULL,
      lang = shiny::reactive("fr")
    ),
    {
      expect_out <- function(name, classes = NULL) {
        val <- output[[name]]
        if (is.null(val)) stop("Sortie vide : ", name)
        if (!is.null(classes) && !inherits(val, classes)) {
          stop("Classe inattendue pour ", name, " : ",
               paste(class(val), collapse = "/"))
        }
        checked$n <- checked$n + 1L
        invisible(val)
      }
      expect_neutral <- function(name) {
        val <- tryCatch(output[[name]], error = function(e) e)
        if (is.null(val) || inherits(val, "shiny.silent.error")) return(invisible(NULL))
        stop("Sortie attendue vide : ", name)
      }

      session$setInputs(
        temporal_vague_col = "round",
        temporal_r1 = "R1",
        temporal_r2 = "R2",
        temporal_indicators = "GAM",
        temporal_method = "auto",
        temporal_alpha = 0.10,
        temporal_by_zone = FALSE,
        temporal_zone_col = "region",
        run_temporal_test = 1
      )
      session$flushReact()

      e <- exp_prop(d2v[d2v$round == "R1", ], d2v[d2v$round == "R2", ], "GAM")
      if (isTRUE(e$error)) stop("Attente GAM R1/R2 invalide")
      res <- test_results()
      if (length(res) != 1 || !same_num(res[[1]]$p_value, e$p, 1e-12))
        stop("Résultat unique GAM attendu")
      if (!is.null(res[[1]]$p_adjusted) ||
          !identical(res[[1]]$p_formatted, e$p_formatted))
        stop("Aucune correction Holm attendue avec un seul test")

      panneau <- plain_text(expect_out("temporal_results_panel"))
      n_sig <- as.integer(e$p < 0.05)
      if (!grepl(paste0("Résultats: ", n_sig, "/1 tests significatifs"), panneau,
                 fixed = TRUE) ||
          !grepl("Seuil α = 0.1", panneau, fixed = TRUE) ||
          grepl("Correction Holm-Bonferroni", panneau, fixed = TRUE))
        stop("Panneau du scénario à deux vagues incohérent")

      table2 <- expect_out("temporal_results_table", "json")
      expect_cols(table2, c("Indicateur", "Prev V1 (%)", "n V1", "Prev V2 (%)",
                            "n V2", "Diff (pp)", "IC95 bas", "IC95 haut",
                            "Methode", "p-value", "p ajuste", "Cohen h",
                            "Effet", "Significativite", "Direction"),
                  "Table deux vagues")

      interp2 <- plain_text(expect_out("temporal_interpretation"))
      if (!grepl(e$p_formatted, interp2, fixed = TRUE) ||
          grepl("correction de Holm-Bonferroni", interp2, fixed = TRUE))
        stop("Interprétation du scénario à deux vagues incohérente")

      if (!is.null(zone_results())) stop("Aucun résultat par zone attendu")
      zone_msg <- plain_text(expect_out("temporal_zone_results"))
      if (!grepl("Activez 'Analyse stratifiée par zone'", zone_msg,
                 fixed = TRUE))
        stop("Invitation à activer l'analyse par zone absente")
      expect_neutral("temporal_zone_table")
      expect_neutral("temporal_zone_plot")

      # Tendance à deux vagues : Cochran-Armitage seulement
      session$setInputs(trend_vars = "GAM", run_trend = 1)
      session$flushReact()
      tr2 <- trend_res()
      if (is.null(tr2) || is.null(tr2$results$GAM))
        stop("Tendance GAM à deux vagues vide")
      if (!is.null(tr2$results$GAM$trend_tests$jonckheere) ||
          !is.null(tr2$results$GAM$trend_tests$linear))
        stop("Jonckheere et régression linéaire doivent être absents à deux vagues")
      ks2 <- sapply(c("R1", "R2"), function(r) sum(d2v$GAM[d2v$round == r]))
      ns2 <- sapply(c("R1", "R2"), function(r) sum(d2v$round == r))
      ca2 <- prop.trend.test(ks2, ns2)
      if (!same_num(tr2$results$GAM$trend_tests$cochran_armitage$p_value,
                    ca2$p.value, 1e-12))
        stop("Cochran-Armitage à deux vagues incohérent")
      t2table <- expect_out("trend_summary_table", "json")
      expect_cols(t2table, c("Variable", "Type", "Rounds", "p (tendance)",
                             "Methode"), "Tendance deux vagues")
      expect_out("trend_var_selector_ui")
      session$setInputs(trend_plot_var = "GAM")
      session$flushReact()
      expect_out("trend_plot", "json")
      interp_t2 <- plain_text(expect_out("trend_interpretation"))
      if (grepl("Jonckheere-Terpstra", interp_t2, fixed = TRUE) ||
          grepl("Régression linéaire", interp_t2, fixed = TRUE))
        stop("Interprétation à deux vagues doit rester sans JT ni régression")

      cat("scénario B      : 2 vagues | 1 indicateur | sans zone | CA seul\n")
    }
  )

  # ── Scénario C : garde-fous des moteurs ───────────────────────────────────
  small <- data.frame(g = c(1, 0, 1, 0, 0, 1), stringsAsFactors = FALSE)
  p_small <- test_temporal_proportion(small[1:3, , drop = FALSE],
                                      small[4:6, , drop = FALSE], "g")
  if (is.null(p_small$error) ||
      !grepl("Effectifs insuffisants", p_small$error))
    stop("Garde-fou n < 5 du test de proportion absent")

  did_same <- run_did_analysis(d, "round", "R1", "R3", "fcs", "intervention",
                               "Traitement", "Traitement")
  if (is.null(did_same$error) ||
      !grepl("identiques", did_same$error))
    stop("Garde-fou des labels DID identiques absent")
  did_small <- run_did_analysis(d[1:15, ], "round", "R1", "R3", "fcs",
                                "intervention", "Traitement", "Controle")
  if (is.null(did_small$error) || !grepl("n < 20", did_small$error))
    stop("Garde-fou n < 20 du DID absent")

  tr_one <- run_trend_analysis(d[d$round == "R1", ], "round", "GAM")
  if (is.null(tr_one$error) || !grepl("Au moins 2 vagues", tr_one$error))
    stop("Garde-fou d'une seule vague de tendance absent")
  cu_one <- run_cusum_analysis(d[d$round == "R1", ], "round", "fcs")
  if (is.null(cu_one$error) || !grepl("insuffisantes", cu_one$error))
    stop("Garde-fou d'une seule vague CUSUM absent")
  bo_small <- run_bootstrap_temporal(d[1:15, ], "round", "R1", "R2", "age",
                                     n_boot = 50)
  if (!all(is.na(bo_small$Diff_obs)) || !all(is.na(bo_small$IC_bca_lo)))
    stop("Garde-fou n < 10 du bootstrap absent")
  hm_one <- build_temporal_heatmap(d[d$round == "R1", ], "round", "GAM")
  if (!is.null(hm_one$changes) || !is.null(hm_one$significance))
    stop("Garde-fou d'une seule vague de heatmap absent")
  tj_one <- run_zone_trajectory(d[d$round == "R1", ], "round", "fcs", "region")
  if (!is.null(tj_one$anomalies))
    stop("Garde-fou d'une seule vague de trajectoire absent")

  cat("scénario C      : 7 garde-fous moteurs vérifiés\n")
  TRUE
}, error = function(e) {
  cat("MOD_TEMPORAL_TESTS_FAIL:", conditionMessage(e), "\n")
  if (!is.null(conditionCall(e))) print(conditionCall(e))
  FALSE
})

if (ok) {
  cat("CHECK_MOD_TEMPORAL_TESTS_OK |", length(ids), "IDs UI,",
      checked$n, "sorties, 3 scénarios\n")
} else {
  quit(status = 1)
}
