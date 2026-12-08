# Vérifie le module descriptif en isolation : tableau OMS stratifié, matrice de
# corrélation, scores Z, puis les sept moteurs experts (bootstrap, robustesse,
# normalité, outliers, distributions, profil par groupe, corrélations ajustées),
# l'export Word réel et les garde-fous sur données courtes.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(mod_descoms_ui("descoms"))
ids <- c(
  "descoms-desc_by_ui", "descoms-desc_vars_ui", "descoms-desc_add_p",
  "descoms-dl_gt", "descoms-desc_gt_out", "descoms-desc_corr_plot",
  "descoms-desc_zscore_plot", "descoms-desc_expert_tabs",
  "descoms-desc_boot_var_ui", "descoms-run_desc_boot", "descoms-desc_boot_table",
  "descoms-desc_robust_var_ui", "descoms-run_desc_robust", "descoms-desc_robust_table",
  "descoms-desc_norm_var_ui", "descoms-run_desc_norm", "descoms-desc_norm_table",
  "descoms-desc_outlier_var_ui", "descoms-run_desc_outlier", "descoms-desc_outlier_table",
  "descoms-desc_distfit_var_ui", "descoms-run_desc_distfit", "descoms-desc_distfit_table",
  "descoms-desc_profile_vars_ui", "descoms-run_desc_profile", "descoms-desc_profile_table",
  "descoms-desc_cor_adv_vars_ui", "descoms-run_desc_cor_adv", "descoms-desc_cor_adv_table"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_DESCOMS_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_DESCOMS_UI_OK |", length(ids), "IDs namespacés\n")

plain_text <- function(x) {
  txt <- paste(as.character(x), collapse = " ")
  txt <- gsub("<[^>]+>", "", txt)
  txt <- gsub("&gt;", ">", txt, fixed = TRUE)
  txt <- gsub("&lt;", "<", txt, fixed = TRUE)
  txt <- gsub("&amp;", "&", txt, fixed = TRUE)
  txt <- gsub("\u2212", "-", txt, fixed = TRUE)
  txt <- gsub("\u2013", "-", txt, fixed = TRUE)
  gsub("[[:space:]]+", " ", txt)
}
ui_text <- function(x) {
  if (is.list(x) && !is.null(x$html)) x <- x$html
  gsub("[[:space:]]+", " ", paste(as.character(x), collapse = " "))
}
same_num <- function(a, b, tol = 1e-8) {
  a <- as.numeric(a); b <- as.numeric(b)
  if (length(a) != length(b)) return(FALSE)
  if (length(a) == 0) return(TRUE)
  all((is.na(a) & is.na(b)) |
        (!is.na(a) & !is.na(b) & abs(a - b) <= tol))
}
plotly_json <- function(val) {
  jsonlite::fromJSON(as.character(val), simplifyVector = FALSE)
}
expect_neutral <- function(expr, label) {
  val <- tryCatch(expr, error = function(e) e)
  if (inherits(val, "shiny.silent.error")) return(invisible(val))
  if (is.null(val)) return(invisible(NULL))
  stop(label, " : sortie inattendue ", paste(class(val), collapse = "/"))
}
format_num <- function(x, digits = 1) sprintf(paste0("%.", digits, "f"), x)

set.seed(61)
n <- 50
d <- data.frame(
  WHZ = rnorm(n, -0.3, 1.1),
  HAZ = rnorm(n, -0.6, 1.2),
  WAZ = rnorm(n, -0.4, 1.0),
  age_mois = sample(6:59, n, replace = TRUE),
  sexe = rep(c("M", "F"), n / 2),
  region = rep(c("Nord", "Sud"), length.out = n),
  stringsAsFactors = FALSE
)

# Références indépendantes -----------------------------------------------------
stat_fns <- list(
  Moyenne = mean,
  Mediane = median,
  `Ecart-type` = sd,
  `Moyenne tronquee 10%` = function(v) mean(v, trim = 0.10),
  MAD = mad,
  Skewness = function(v) e1071::skewness(v),
  Kurtosis = function(v) e1071::kurtosis(v),
  `CV (%)` = function(v) sd(v) / mean(v) * 100,
  Q1 = function(v) quantile(v, 0.25),
  Q3 = function(v) quantile(v, 0.75)
)
boot_ref <- function(x, stat_fn, B = 500, conf = 0.95) {
  set.seed(4827)
  vals <- replicate(B, stat_fn(sample(x, length(x), replace = TRUE)))
  vals <- unname(vals[is.finite(vals)])
  alpha <- (1 - conf) / 2
  c(estimate = unname(stat_fn(x)),
    lower = unname(quantile(vals, alpha)),
    upper = unname(quantile(vals, 1 - alpha)),
    se = unname(sd(vals)))
}
boot_attendu <- lapply(stat_fns, function(fn) boot_ref(d$WHZ, fn))
robust_ref <- local({
  x <- d$WHZ
  lim <- quantile(x, c(0.05, 0.95))
  wins <- x
  wins[wins < lim[1]] <- lim[1]
  wins[wins > lim[2]] <- lim[2]
  huber <- MASS::huber(x)
  c(
    mean(x), median(x), mean(quantile(x, c(0.25, 0.75))),
    mean(x, trim = 0.05), mean(x, trim = 0.10), mean(x, trim = 0.20),
    mean(wins), huber$mu, huber$s, sd(x), mad(x), IQR(x),
    sd(x) / mean(x) * 100, mad(x) / median(x) * 100,
    abs(mean(x) - median(x)) / sd(x)
  )
})
outlier_ref <- local({
  x <- d$WHZ
  q1 <- quantile(x, 0.25); q3 <- quantile(x, 0.75); iqr <- q3 - q1
  z <- (x - mean(x)) / sd(x)
  ms <- abs(x - median(x)) / mad(x, constant = 1.4826)
  p01 <- quantile(x, 0.01); p05 <- quantile(x, 0.05)
  p95 <- quantile(x, 0.95); p99 <- quantile(x, 0.99)
  grubbs_p <- outliers::grubbs.test(x)$p.value
  moderes <- c(
    sum(x < q1 - 1.5 * iqr | x > q3 + 1.5 * iqr),
    sum(abs(z) > 2),
    sum(ms > 3),
    as.integer(grubbs_p < 0.05),
    sum(x < p05 | x > p95)
  )
  extremes <- c(
    sum(x < q1 - 3 * iqr | x > q3 + 3 * iqr),
    sum(abs(z) > 3),
    sum(ms > 4),
    as.integer(grubbs_p < 0.01),
    sum(x < p01 | x > p99)
  )
  data.frame(
    methode = c("IQR (Tukey)", "Z-score", "MAD (robuste)",
                "Grubbs (max outlier)", "Percentiles extrêmes"),
    moderes = moderes,
    extremes = extremes,
    pct = c(
      round(moderes[1] / n * 100, 1),
      round(moderes[2] / n * 100, 1),
      round(moderes[3] / n * 100, 1),
      round(if (grubbs_p < 0.05) 1 / n * 100 else 0, 2),
      round(extremes[5] / n * 100, 1)
    )
  )
})
cor_ref <- local({
  df <- d[, c("WHZ", "HAZ", "age_mois")]
  vars <- names(df)
  p <- length(vars)
  cor_mat <- matrix(0, p, p, dimnames = list(vars, vars))
  diag(cor_mat) <- 1
  pval_mat <- matrix(0, p, p, dimnames = list(vars, vars))
  raw <- numeric(0)
  for (i in 1:(p - 1)) {
    for (j in (i + 1):p) {
      test <- suppressWarnings(cor.test(df[[i]], df[[j]], method = "spearman"))
      cor_mat[i, j] <- cor_mat[j, i] <- test$estimate
      pval_mat[i, j] <- pval_mat[j, i] <- test$p.value
      raw <- c(raw, test$p.value)
    }
  }
  adj <- p.adjust(raw, method = "BH")
  list(cor = round(cor_mat, 4), pval = pval_mat, raw = raw, adj = adj,
       n_sig_raw = sum(raw < 0.05), n_sig_adj = sum(adj < 0.05))
})

ok <- tryCatch({
  rv <- shiny::reactiveVal(d)
  shiny::testServer(
    mod_descoms_server,
    args = list(
      df_f = rv,
      vars_cat = shiny::reactive(c("sexe", "region")),
      vars_num = shiny::reactive(c("WHZ", "HAZ", "WAZ", "age_mois")),
      map_cols = shiny::reactive(list(whz = "WHZ", haz = "HAZ", waz = "WAZ")),
      gpal = function(n, type = "cat") grDevices::rainbow(n)
    ),
    {
      expect_out <- function(name, classes = NULL) {
        val <- output[[name]]
        if (is.null(val)) stop("Sortie vide : ", name)
        if (!is.null(classes) && !inherits(val, classes)) {
          stop("Classe inattendue pour ", name, " : ",
               paste(class(val), collapse = "/"))
        }
        invisible(val)
      }
      vider_log <- function() session$userData$nutri_error_log <- list()
      verifier_log <- function(etape) {
        errs <- session$userData$nutri_error_log
        if (length(errs) > 0) {
          stop(etape, " : ",
               paste(vapply(errs, `[[`, "", "message"), collapse = " | "))
        }
      }

      # ── Scénario A : tableau OMS, corrélation, scores Z, bootstrap ───────
      vider_log()
      session$setInputs(
        desc_by = "none",
        desc_vars = c("WHZ", "HAZ", "age_mois", "sexe"),
        desc_add_p = FALSE,
        desc_grp = "sexe",
        desc_corr_vars = c("WHZ", "HAZ", "age_mois"),
        desc_boot_var = "WHZ",
        desc_boot_B = 500,
        desc_boot_conf = 0.95,
        run_desc_boot = 1
      )
      session$flushReact()

      gt_txt <- plain_text(expect_out("desc_gt_out"))
      for (motif in c(
        "Tableau descriptif — Style OMS/UNICEF",
        "Characteristic",
        paste0("WHZ ", format_num(mean(d$WHZ)), " ± ", format_num(sd(d$WHZ)),
               " [", format_num(min(d$WHZ)), "-", format_num(max(d$WHZ)), "]"),
        paste0("HAZ ", format_num(mean(d$HAZ)), " ± ", format_num(sd(d$HAZ))),
        paste0("age_mois ", format_num(mean(d$age_mois)), " ± ",
               format_num(sd(d$age_mois))),
        "F 25 (50%)", "M 25 (50%)",
        "Mean ± SD [Min-Max]; n (%)"
      )) {
        if (!grepl(motif, gt_txt, fixed = TRUE))
          stop("Tableau descriptif incomplet : ", motif)
      }
      if (grepl("p-value", gt_txt, fixed = TRUE))
        stop("p-value affichée alors que desc_add_p = FALSE")

      # Stratification par sexe, sans puis avec p-values
      session$setInputs(desc_by = "sexe", desc_add_p = FALSE)
      session$flushReact()
      gt_strat <- plain_text(expect_out("desc_gt_out"))
      for (motif in c("F N = 25", "M N = 25",
                      paste0("WHZ ", format_num(mean(d$WHZ[d$sexe == "F"])), " ± ",
                             format_num(sd(d$WHZ[d$sexe == "F"]))),
                      paste0(format_num(mean(d$WHZ[d$sexe == "M"])), " ± ",
                             format_num(sd(d$WHZ[d$sexe == "M"]))))) {
        if (!grepl(motif, gt_strat, fixed = TRUE))
          stop("Tableau stratifié incomplet : ", motif)
      }
      if (grepl("p-value", gt_strat, fixed = TRUE))
        stop("p-value affichée alors que desc_add_p = FALSE (stratifié)")
      session$setInputs(desc_add_p = TRUE)
      session$flushReact()
      gt_p <- plain_text(expect_out("desc_gt_out"))
      if (!grepl("p-value", gt_p, fixed = TRUE))
        stop("p-value absente alors que desc_add_p = TRUE")

      expect_out("desc_corr_plot")
      z <- plotly_json(expect_out("desc_zscore_plot", "json"))
      box_names <- vapply(z$x$data, function(t) {
        if (identical(t$type, "box")) as.character(t$name) else NA_character_
      }, "")
      box_names <- box_names[!is.na(box_names)]
      if (length(box_names) != 6 || any(!box_names %in% c("M", "F")) ||
          sum(box_names == "M") != 3 || sum(box_names == "F") != 3)
        stop("Traces boxplot des scores Z incohérentes")
      lignes <- vapply(z$x$data, function(t) {
        if (identical(t$type, "scatter")) paste(unlist(t$y), collapse = ",") else NA_character_
      }, "")
      lignes <- lignes[!is.na(lignes)]
      if (length(lignes) != 9 ||
          sum(lignes == "-2,-2") != 3 || sum(lignes == "-3,-3") != 3 ||
          sum(lignes == "0,0") != 3)
        stop("Seuils OMS des scores Z incohérents")
      annotations <- vapply(z$x$layout$annotations, function(a) as.character(a$text), "")
      if (!all(c("Score Z", "HAZ", "WAZ", "WHZ") %in% annotations))
        stop("Facettes des scores Z incomplètes")

      # Export Word réel
      docx <- expect_out("dl_gt", "character")
      if (!file.exists(docx) || file.info(docx)$size < 1000)
        stop("Export Word absent ou vide")
      entries <- utils::unzip(docx, list = TRUE)$Name
      if (!any(grepl("word/document.xml$", entries)))
        stop("Export Word sans document.xml")

      # Bootstrap : comparaison à une réimplémentation indépendante
      boot <- desc_boot_res()
      if (is.null(boot) || nrow(boot) != 10)
        stop("Bootstrap : ", if (is.null(boot)) "vide" else nrow(boot), " ligne(s)")
      if (!identical(as.character(boot$Statistique), names(stat_fns)))
        stop("Ordre des statistiques bootstrap incohérent")
      for (i in seq_along(stat_fns)) {
        ref <- boot_attendu[[i]]
        if (!same_num(boot$Estimation[i], round(ref["estimate"], 4)) ||
            !same_num(boot$`IC inf`[i], round(ref["lower"], 4)) ||
            !same_num(boot$`IC sup`[i], round(ref["upper"], 4)) ||
            !same_num(boot$`Err. std. bootstrap`[i], round(ref["se"], 4)))
          stop("Bootstrap incohérent pour ", names(stat_fns)[i])
      }
      comp <- plain_text(expect_out("desc_boot_comparison"))
      for (motif in c(
        format_num(boot_attendu$Moyenne[["estimate"]], 4),
        format_num(boot_attendu$Mediane[["estimate"]], 4),
        format_num(boot_attendu$`Moyenne tronquee 10%`[["estimate"]], 4)
      )) {
        if (!grepl(motif, comp, fixed = TRUE))
          stop("Comparaison bootstrap incomplète : ", motif)
      }
      verifier_log("scénario A")

      # ── Scénario B : statistiques robustes ───────────────────────────────
      vider_log()
      session$setInputs(desc_robust_var = "WHZ", run_desc_robust = 1)
      session$flushReact()
      robust <- desc_robust_res()
      if (is.null(robust) || nrow(robust) != 15 ||
          !identical(robust$Type, c(
            "Classique", "Classique", "Robuste", "Robuste", "Robuste",
            "Robuste", "Robuste", "Robuste", "Robuste", "Classique",
            "Robuste", "Robuste", "Classique", "Robuste", "Diagnostic")))
        stop("Statistiques robustes : structure incohérente")
      if (!same_num(robust$Valeur, round(robust_ref, 4)))
        stop("Statistiques robustes : valeurs incohérentes")
      expect_out("desc_robust_table")
      verifier_log("scénario B")

      # ── Scénario C : batterie de normalité ───────────────────────────────
      vider_log()
      session$setInputs(
        desc_norm_var = "WHZ", desc_norm_alpha = 0.05, run_desc_norm = 1
      )
      session$flushReact()
      norm <- desc_norm_res()
      if (is.null(norm) || nrow(norm) != 6 || attr(norm, "n_obs") != n)
        stop("Batterie de normalité : structure incohérente")
      if (!identical(attr(norm, "verdict"), "NORMALE (6/6 tests concordants)"))
        stop("Verdict de normalité inattendu : ", attr(norm, "verdict"))
      sw <- shapiro.test(d$WHZ)
      if (!same_num(norm$Statistique[norm$Test == "Shapiro-Wilk"],
                    round(unname(sw$statistic), 5)) ||
          !same_num(norm$`p-valeur`[norm$Test == "Shapiro-Wilk"],
                    signif(sw$p.value, 4)))
        stop("Test de Shapiro-Wilk incohérent")
      ad <- nortest::ad.test(d$WHZ)
      if (!same_num(norm$Statistique[norm$Test == "Anderson-Darling"],
                    round(unname(ad$statistic), 5)))
        stop("Test d'Anderson-Darling incohérent")
      verdict_txt <- plain_text(expect_out("desc_norm_verdict"))
      for (motif in c("NORMALE (6/6 tests concordants)", "N = 50 observations"))
        if (!grepl(motif, verdict_txt, fixed = TRUE))
          stop("Verdict de normalité incomplet : ", motif)
      expect_out("desc_norm_table")
      expect_out("desc_norm_qqplot")

      # Le seuil alpha pilote réellement les décisions
      session$setInputs(desc_norm_alpha = 0.9, run_desc_norm = 2)
      session$flushReact()
      norm90 <- desc_norm_res()
      if (!identical(attr(norm90, "verdict"), "NON NORMALE (6/6 tests concordants)"))
        stop("Seuil alpha ignoré : ", attr(norm90, "verdict"))
      if (!all(norm90$Decision == "Rejet H0"))
        stop("Décisions de normalité non alignées sur alpha")
      session$setInputs(desc_norm_alpha = 0.05, run_desc_norm = 3)
      session$flushReact()
      verifier_log("scénario C")

      # ── Scénario D : détection d'outliers ────────────────────────────────
      vider_log()
      session$setInputs(desc_outlier_var = "WHZ", run_desc_outlier = 1)
      session$flushReact()
      outl <- desc_outlier_res()
      if (is.null(outl) || nrow(outl) != 5 ||
          !identical(outl$Methode, outlier_ref$methode))
        stop("Détection d'outliers : structure incohérente")
      if (!same_num(outl$`N outliers modérés`, outlier_ref$moderes) ||
          !same_num(outl$`N outliers extrêmes`, outlier_ref$extremes))
        stop("Détection d'outliers : comptages incohérents")
      if (!same_num(outl$`% outliers`, outlier_ref$pct))
        stop("Détection d'outliers : pourcentages incohérents")
      expect_out("desc_outlier_table")
      expect_out("desc_outlier_plot")
      verifier_log("scénario D")

      # ── Scénario E : ajustement de distributions ─────────────────────────
      vider_log()
      session$setInputs(desc_distfit_var = "WHZ", run_desc_distfit = 1)
      session$flushReact()
      fit_neg <- desc_distfit_res()
      if (is.null(fit_neg) || nrow(fit_neg) != 1 ||
          fit_neg$Distribution != "Normale" ||
          !identical(attr(fit_neg, "best"), "Normale"))
        stop("Distribution d'une variable négative : normale seule attendue")
      best_neg <- plain_text(expect_out("desc_distfit_best"))
      if (!grepl("Normale", best_neg, fixed = TRUE))
        stop("Meilleur ajustement (négatif) absent")

      x_pos <- d$age_mois
      fit_pos <- local({
        nn <- length(x_pos)
        fits <- list(
          Normale = MASS::fitdistr(x_pos, "normal"),
          `Log-Normale` = MASS::fitdistr(x_pos, "lognormal"),
          Gamma = MASS::fitdistr(x_pos, "gamma"),
          Weibull = MASS::fitdistr(x_pos, "weibull"),
          Exponentielle = MASS::fitdistr(x_pos, "exponential")
        )
        ks <- list(
          Normale = suppressWarnings(ks.test(
            x_pos, "pnorm", mean = fits$Normale$estimate["mean"],
            sd = fits$Normale$estimate["sd"])),
          `Log-Normale` = suppressWarnings(ks.test(
            x_pos, "plnorm", meanlog = fits$`Log-Normale`$estimate["meanlog"],
            sdlog = fits$`Log-Normale`$estimate["sdlog"])),
          Gamma = suppressWarnings(ks.test(
            x_pos, "pgamma", shape = fits$Gamma$estimate["shape"],
            rate = fits$Gamma$estimate["rate"])),
          Weibull = suppressWarnings(ks.test(
            x_pos, "pweibull", shape = fits$Weibull$estimate["shape"],
            scale = fits$Weibull$estimate["scale"])),
          Exponentielle = suppressWarnings(ks.test(
            x_pos, "pexp", rate = fits$Exponentielle$estimate["rate"]))
        )
        k <- c(Normale = 2, `Log-Normale` = 2, Gamma = 2, Weibull = 2,
               Exponentielle = 1)
        data.frame(
          Distribution = names(fits),
          AIC = vapply(names(fits), function(nm)
            round(-2 * fits[[nm]]$loglik + 2 * k[nm], 2), 0),
          BIC = vapply(names(fits), function(nm)
            round(-2 * fits[[nm]]$loglik + log(nn) * k[nm], 2), 0),
          LogLik = vapply(names(fits), function(nm)
            round(fits[[nm]]$loglik, 2), 0),
          KS_stat = vapply(names(ks), function(nm)
            round(unname(ks[[nm]]$statistic), 4), 0),
          KS_pval = vapply(names(ks), function(nm)
            signif(ks[[nm]]$p.value, 3), 0),
          stringsAsFactors = FALSE
        )
      })

      session$setInputs(desc_distfit_var = "age_mois", run_desc_distfit = 2)
      session$flushReact()
      fit <- desc_distfit_res()
      if (is.null(fit) || nrow(fit) != 5 || !all(diff(fit$AIC) >= 0))
        stop("Ajustement de distributions : tri par AIC incohérent")
      if (!identical(fit$Distribution, fit_pos$Distribution[order(fit_pos$AIC)]))
        stop("Ajustement de distributions : ordre inattendu")
      ord <- match(fit$Distribution, fit_pos$Distribution)
      if (!same_num(fit$AIC, fit_pos$AIC[ord]) ||
          !same_num(fit$BIC, fit_pos$BIC[ord]) ||
          !same_num(fit$LogLik, fit_pos$LogLik[ord]) ||
          !same_num(fit$KS_stat, fit_pos$KS_stat[ord]) ||
          !same_num(fit$KS_pval, fit_pos$KS_pval[ord]))
        stop("Ajustement de distributions : métriques incohérentes")
      if (!identical(attr(fit, "best"), fit$Distribution[1]))
        stop("Meilleur ajustement incohérent avec le tri AIC")
      best_pos <- plain_text(expect_out("desc_distfit_best"))
      if (!grepl(fit$Distribution[1], best_pos, fixed = TRUE))
        stop("Meilleur ajustement (positif) absent")
      expect_out("desc_distfit_table")
      expect_out("desc_distfit_plot")
      verifier_log("scénario E")

      # ── Scénario F : profil par groupe ───────────────────────────────────
      vider_log()
      session$setInputs(
        desc_profile_vars = c("WHZ", "HAZ", "age_mois"),
        desc_profile_grp = "sexe",
        run_desc_profile = 1
      )
      session$flushReact()
      prof <- desc_profile_res()
      if (is.null(prof) || nrow(prof) != 6)
        stop("Profil par groupe : ", if (is.null(prof)) "vide" else nrow(prof),
             " ligne(s)")
      ref_ligne <- local({
        v <- d$WHZ[d$sexe == "M"]
        data.frame(
          N = sum(!is.na(v)), Moyenne = round(mean(v, na.rm = TRUE), 2),
          Mediane = round(median(v, na.rm = TRUE), 2),
          Ec_type = round(sd(v, na.rm = TRUE), 2),
          CV = round(sd(v, na.rm = TRUE) / mean(v, na.rm = TRUE) * 100, 1),
          Min = round(min(v, na.rm = TRUE), 2),
          Q1 = round(quantile(v, 0.25, na.rm = TRUE), 2),
          Q3 = round(quantile(v, 0.75, na.rm = TRUE), 2),
          Max = round(max(v, na.rm = TRUE), 2),
          Skew = round(e1071::skewness(v, na.rm = TRUE), 3),
          Kurt = round(e1071::kurtosis(v, na.rm = TRUE), 3),
          NA_pct = round(sum(is.na(v)) / length(v) * 100, 1)
        )
      })
      ligne <- prof[prof$sexe == "M" & prof$Variable == "WHZ", ]
      if (nrow(ligne) != 1 ||
          !same_num(ligne$N, ref_ligne$N) ||
          !same_num(ligne$Moyenne, ref_ligne$Moyenne) ||
          !same_num(ligne$Mediane, ref_ligne$Mediane) ||
          !same_num(ligne$`Ec-type`, ref_ligne$Ec_type) ||
          !same_num(ligne$`CV (%)`, ref_ligne$CV) ||
          !same_num(ligne$Min, ref_ligne$Min) ||
          !same_num(unname(ligne$Q1), ref_ligne$Q1) ||
          !same_num(unname(ligne$Q3), ref_ligne$Q3) ||
          !same_num(ligne$Max, ref_ligne$Max) ||
          !same_num(ligne$Skew, ref_ligne$Skew) ||
          !same_num(ligne$Kurt, ref_ligne$Kurt) ||
          !same_num(ligne$`NA (%)`, ref_ligne$NA_pct))
        stop("Profil par groupe : statistiques de M/WHZ incohérentes")
      expect_out("desc_profile_table")
      heat <- plotly_json(expect_out("desc_profile_heatmap", "json"))
      types_heat <- vapply(heat$x$data, function(t) as.character(t$type), "")
      if (length(types_heat) != 3 || types_heat[1] != "heatmap" ||
          sum(types_heat == "scatter") != 2)
        stop("Heatmap de profil : traces incohérentes")
      textes <- paste(unlist(lapply(heat$x$data[types_heat == "scatter"],
                                    function(t) t$text)), collapse = " ")
      for (m in prof$Moyenne) {
        if (!grepl(as.character(m), textes, fixed = TRUE))
          stop("Heatmap de profil : moyenne absente ", m)
      }
      verifier_log("scénario F")

      # ── Scénario G : corrélations avancées ───────────────────────────────
      vider_log()
      session$setInputs(
        desc_cor_adv_vars = c("WHZ", "HAZ", "age_mois"),
        desc_cor_method = "spearman",
        desc_cor_padj = "BH",
        run_desc_cor_adv = 1
      )
      session$flushReact()
      cor_res <- desc_cor_adv_res()
      if (is.null(cor_res) || cor_res$n != n || cor_res$n_tests != 3 ||
          cor_res$p_adjust != "BH" || cor_res$method != "spearman")
        stop("Corrélations avancées : métadonnées incohérentes")
      if (!same_num(cor_res$cor, cor_ref$cor) ||
          !same_num(cor_res$pval[lower.tri(cor_res$pval)],
                    cor_ref$pval[lower.tri(cor_ref$pval)]) ||
          !same_num(cor_res$pval_adj[lower.tri(cor_res$pval_adj)],
                    p.adjust(cor_ref$raw, method = "BH")))
        stop("Corrélations avancées : matrices incohérentes")
      if (cor_res$n_sig_raw != cor_ref$n_sig_raw ||
          cor_res$n_sig_adj != cor_ref$n_sig_adj)
        stop("Corrélations avancées : comptages de significativité incohérents")
      resume <- plain_text(expect_out("desc_cor_adv_summary"))
      for (motif in c(
        "N = 50 observations", "3 paires testées",
        paste0(cor_ref$n_sig_raw, " significatives (brut)"),
        paste0(cor_ref$n_sig_adj, " significatives (après BH)")
      )) {
        if (!grepl(motif, resume, fixed = TRUE))
          stop("Résumé des corrélations incomplet : ", motif)
      }
      expect_out("desc_cor_adv_table")
      expect_out("desc_cor_adv_plot")

      # Sans ajustement, les comptages brut et ajusté coïncident
      session$setInputs(desc_cor_padj = "none", run_desc_cor_adv = 2)
      session$flushReact()
      cor_none <- desc_cor_adv_res()
      if (is.null(cor_none) || cor_none$p_adjust != "none" ||
          cor_none$n_sig_adj != cor_none$n_sig_raw ||
          !same_num(cor_none$pval_adj[lower.tri(cor_none$pval_adj)],
                    cor_none$pval[lower.tri(cor_none$pval)]))
        stop("Ajustement 'none' mal appliqué")
      resume_none <- plain_text(expect_out("desc_cor_adv_summary"))
      if (!grepl("(après none)", resume_none, fixed = TRUE))
        stop("Résumé sans ajustement incomplet")
      session$setInputs(desc_cor_padj = "BH", run_desc_cor_adv = 3)
      session$flushReact()
      verifier_log("scénario G")

      # ── Scénario H : garde-fous sur données courtes ──────────────────────
      vider_log()
      rv(d[1:4, ])
      session$setInputs(
        desc_boot_var = "WHZ", run_desc_boot = 2,
        desc_norm_var = "WHZ", run_desc_norm = 4,
        desc_outlier_var = "WHZ", run_desc_outlier = 2,
        desc_distfit_var = "WHZ", run_desc_distfit = 3,
        desc_cor_adv_vars = c("WHZ", "HAZ"), run_desc_cor_adv = 4
      )
      session$flushReact()
      if (!is.null(desc_boot_res())) stop("Bootstrap accepté sous 5 observations")
      if (!is.null(desc_norm_res())) stop("Normalité acceptée sous 8 observations")
      if (!is.null(desc_outlier_res())) stop("Outliers acceptés sous 10 observations")
      if (!is.null(desc_distfit_res())) stop("Distributions acceptées sous 20 observations")
      if (!is.null(desc_cor_adv_res())) stop("Corrélations acceptées sous 5 observations")
      for (sortie in c("desc_boot_table", "desc_norm_table", "desc_norm_verdict",
                       "desc_outlier_table", "desc_distfit_table",
                       "desc_distfit_best", "desc_cor_adv_table",
                       "desc_cor_adv_summary")) {
        expect_neutral(output[[sortie]], paste("Garde-fou", sortie))
      }

      # Groupe absent : le profil reste vide
      session$setInputs(desc_profile_grp = "absent", run_desc_profile = 2)
      session$flushReact()
      if (!is.null(desc_profile_res())) stop("Profil accepté avec un groupe absent")
      expect_neutral(output$desc_profile_table, "Garde-fou profil absent")

      # NA déclarés : pourcentage et effectif par groupe
      d_na <- d[1:20, ]
      d_na$WHZ[c(1, 3)] <- NA
      rv(d_na)
      session$setInputs(
        desc_profile_vars = c("WHZ", "HAZ"),
        desc_profile_grp = "sexe",
        run_desc_profile = 3
      )
      session$flushReact()
      prof_na <- desc_profile_res()
      ligne_na <- prof_na[prof_na$sexe == "M" & prof_na$Variable == "WHZ", ]
      if (nrow(ligne_na) != 1 || ligne_na$N != 8 ||
          !same_num(ligne_na$`NA (%)`, 20) ||
          !same_num(ligne_na$Moyenne,
                    round(mean(d_na$WHZ[d_na$sexe == "M"], na.rm = TRUE), 2)))
        stop("Profil avec NA : effectif ou pourcentage incohérent")
      rv(d)
      session$setInputs(desc_profile_grp = "sexe", run_desc_profile = 4)
      session$flushReact()
      verifier_log("scénario H")

      cat("scénario A        : tableau OMS, stratification, scores Z, bootstrap et Word\n")
      cat("scénario B        : 15 statistiques robustes recalculées\n")
      cat("scénario C        : 6 tests de normalité, verdict et sensibilité à alpha\n")
      cat("scénario D        : 5 méthodes d'outliers recalculées\n")
      cat("scénario E        : normale seule si négatif, 5 lois triées par AIC si positif\n")
      cat("scénario F        : profil 3 variables × 2 groupes et heatmap\n")
      cat("scénario G        : corrélations Spearman, BH et sans ajustement\n")
      cat("scénario H        : seuils minimaux, groupe absent et pourcentage de NA\n")
      cat("export            : Word réel avec word/document.xml\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_DESCOMS_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_DESCOMS_OK | 29 IDs UI, 20 sorties, 8 scénarios\n") else quit(status = 1)
