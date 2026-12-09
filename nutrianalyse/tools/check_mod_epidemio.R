#!/usr/bin/env Rscript
# Vérifie le module Épidémiologie en isolation et recalcule ses moteurs :
# tableau 2×2 strict, multi-exposition, Cochran-Armitage, Mantel-Haenszel,
# screening et logistique multivariée, Poisson, dose-réponse, interaction,
# hétérogénéité I², PAF ajusté, exports réels et garde-fous.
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

plotly_traces <- function(json) plotly_payload(json)$data

trace_values <- function(tr, field) as.numeric(unlist(tr[[field]]))

dt_columns <- function(json) {
  pj <- jsonlite::fromJSON(json, simplifyVector = FALSE)
  cd <- pj$x$options$columnDefs
  if (is.null(cd)) return(character(0))
  unique(unlist(lapply(cd, function(z) {
    nm <- z$name
    if (is.null(nm)) NULL else as.character(nm)
  })))
}

expect_neutral <- function(expr, msg) {
  val <- tryCatch(expr, error = function(e) e)
  if (is.null(val) || inherits(val, "shiny.silent.error")) return(invisible(NULL))
  fail(msg, " (sortie inattendue : ", paste(class(val), collapse = "/"), ")")
}

# ── Références indépendantes ─────────────────────────────────────────────────
ref_2x2 <- function(exposed, outcome, conf_level = 0.95) {
  tbl <- table(exposed, outcome)
  if (nrow(tbl) != 2 || ncol(tbl) != 2) return(NULL)
  a <- tbl[2, 2]; b <- tbl[2, 1]; c <- tbl[1, 2]; d <- tbl[1, 1]
  n <- a + b + c + d
  rr <- (a / (a + b)) / (c / (c + d))
  se_rr <- sqrt(1 / a - 1 / (a + b) + 1 / c - 1 / (c + d))
  or <- (a * d) / (b * c)
  se_or <- sqrt(1 / a + 1 / b + 1 / c + 1 / d)
  z <- qnorm(1 - (1 - conf_level) / 2)
  p_exp <- (a + b) / n
  paf <- p_exp * (rr - 1) / rr
  rar <- a / (a + b) - c / (c + d)
  list(
    a = a, b = b, c = c, d = d, n = n,
    rr = rr, rr_lo = exp(log(rr) - z * se_rr), rr_hi = exp(log(rr) + z * se_rr),
    or = or, or_lo = exp(log(or) - z * se_or), or_hi = exp(log(or) + z * se_or),
    paf = paf,
    paf_lo = p_exp * (exp(log(rr) - z * se_rr) - 1) / exp(log(rr) - z * se_rr),
    paf_hi = p_exp * (exp(log(rr) + z * se_rr) - 1) / exp(log(rr) + z * se_rr),
    fae = (rr - 1) / rr,
    rar = rar,
    nnt = if (rar != 0) round(1 / abs(rar), 1) else Inf,
    chi2_p = chisq.test(tbl, correct = FALSE)$p.value,
    fish_p = fisher.test(tbl)$p.value
  )
}

ref_hl <- function(mod) {
  pred <- fitted(mod)
  obs <- mod$y
  grps <- cut(pred, breaks = quantile(pred, probs = seq(0, 1, 0.1)),
              include.lowest = TRUE)
  tab <- data.frame(obs = obs, pred = pred, grp = grps) |>
    dplyr::group_by(grp) |>
    dplyr::summarise(n = dplyr::n(), obs_pos = sum(obs),
                     exp_pos = sum(pred), .groups = "drop")
  chi2 <- sum((tab$obs_pos - tab$exp_pos)^2 /
                (tab$exp_pos * (1 - tab$exp_pos / tab$n)), na.rm = TRUE)
  list(chi2 = chi2, df = nrow(tab) - 2,
       p = 1 - pchisq(chi2, df = nrow(tab) - 2))
}

ref_meta <- function(or, lo, hi) {
  z <- qnorm(0.975)
  logor <- log(or)
  se <- (log(hi) - log(lo)) / (2 * z)
  w <- 1 / (se^2)
  fixed <- sum(w * logor) / sum(w)
  se_f <- 1 / sqrt(sum(w))
  Q <- sum(w * (logor - fixed)^2)
  df <- length(or) - 1
  I2 <- max(0, (Q - df) / Q * 100)
  C <- sum(w) - sum(w^2) / sum(w)
  tau2 <- max(0, (Q - df) / C)
  if (tau2 > 0) {
    w_re <- 1 / (se^2 + tau2)
    re <- sum(w_re * logor) / sum(w_re)
    se_r <- 1 / sqrt(sum(w_re))
  } else {
    re <- fixed
    se_r <- se_f
  }
  list(
    fe_or = exp(fixed), fe_lo = exp(fixed - z * se_f),
    fe_hi = exp(fixed + z * se_f),
    re_or = exp(re), re_lo = exp(re - z * se_r), re_hi = exp(re + z * se_r),
    Q = Q, Q_df = df, Q_p = 1 - pchisq(Q, df), I2 = I2, tau2 = tau2
  )
}

ref_mh <- function(d, expo, out, strat) {
  t3 <- table(d[[expo]], d[[out]], d[[strat]])
  a <- t3[2, 2, ]; b <- t3[2, 1, ]; c <- t3[1, 2, ]; d3 <- t3[1, 1, ]
  n <- a + b + c + d3
  est <- sum(a * d3 / n) / sum(b * c / n)
  ea <- (a + b) * (a + c) / n
  va <- (a + b) * (c + d3) * (a + c) * (b + d3) / (n^2 * (n - 1))
  stat <- (abs(sum(a - ea)) - 0.5)^2 / sum(va)
  list(estimate = est, statistic = stat,
       p.value = pchisq(stat, df = 1, lower.tail = FALSE))
}

ref_paf_boot <- function(df_mod, outcome, exposure, formula_adj,
                         seed = 7193, B = 1000, conf_level = 0.95) {
  set.seed(seed)
  boot <- replicate(B, {
    idx <- sample(nrow(df_mod), nrow(df_mod), replace = TRUE)
    d_b <- df_mod[idx, ]
    tryCatch({
      mod_b <- glm(as.formula(formula_adj), data = d_b, family = binomial)
      or_b <- exp(coef(mod_b)[2])
      cases_b <- d_b[d_b[[outcome]] == 1, ]
      p_b <- mean(as.numeric(cases_b[[exposure]]) > 0, na.rm = TRUE)
      p_b * (1 - 1 / or_b)
    }, error = function(e) NA)
  })
  boot <- boot[is.finite(boot)]
  alpha <- (1 - conf_level) / 2
  c(lo = unname(quantile(boot, alpha, na.rm = TRUE)),
    hi = unname(quantile(boot, 1 - alpha, na.rm = TRUE)))
}

ref_screen <- function(v, d) {
  dfm <- d[complete.cases(d$GAM, d[[v]]), ]
  mod <- glm(as.formula(paste0("GAM ~ `", v, "`")), data = dfm,
             family = binomial)
  ci <- suppressMessages(exp(confint(mod)))
  sm <- summary(mod)$coefficients
  lrt <- anova(glm(GAM ~ 1, data = dfm, family = binomial), mod,
               test = "Chisq")
  terms <- rownames(sm)[-1]
  data.frame(
    Variable = v,
    Terme = terms,
    OR = round(exp(sm[-1, 1]), 3),
    IC_inf = round(ci[-1, 1], 3),
    IC_sup = round(ci[-1, 2], 3),
    Beta = round(sm[-1, 1], 4),
    SE = round(sm[-1, 2], 4),
    z = round(sm[-1, 3], 3),
    p = signif(sm[-1, 4], 4),
    AIC = round(AIC(mod), 1),
    McF = round(1 - deviance(mod) / mod$null.deviance, 4),
    LRT = signif(lrt$`Pr(>Chi)`[2], 4),
    N = nrow(dfm),
    stringsAsFactors = FALSE
  )
}

sig_ref <- function(p) {
  ifelse(p < 0.001, "***",
         ifelse(p < 0.01, "**",
                ifelse(p < 0.05, "*",
                       ifelse(p < 0.10, ".", "NS"))))
}

# ── UI namespacée ────────────────────────────────────────────────────────────
html <- as.character(epidemioUI("epi"))
ids <- c(
  # Onglet 2×2
  "sel_exposition", "sel_outcome", "res_2x2_html", "res_2x2_table",
  "plot_mesures_2x2", "interpretation_2x2",
  # Multi-exposition
  "sel_expositions_multi", "sel_outcome_multi", "forest_or", "table_multi",
  "multi_summary",
  # Cochran-Armitage
  "sel_var_ord", "sel_outcome_ca", "ca_result_html", "ca_trend_plot",
  "ca_table",
  # Mantel-Haenszel
  "sel_expo_mh", "sel_out_mh", "sel_strata_mh", "mh_result_html",
  "mh_forest", "mh_strata_table",
  # Exports
  "dl_csv", "dl_multi_csv", "dl_forest_png", "dl_excel",
  # Screening logistique
  "epid_screen_outcome_ui", "epid_screen_vars_ui", "epid_screen_table",
  "epid_screen_forest",
  # Logistique multivariée
  "epid_multi_outcome_ui", "epid_multi_pred_ui", "epid_multi_summary",
  "epid_multi_coef_table", "epid_multi_forest", "epid_multi_diag_table",
  "epid_multi_diag_interp", "epid_multi_roc", "epid_multi_vif_table",
  # Poisson / binomiale négative
  "epid_pois_outcome_ui", "epid_pois_pred_ui", "epid_pois_offset_ui",
  "epid_pois_coef_table", "epid_pois_diag",
  # Dose-réponse
  "epid_dr_dose_ui", "epid_dr_outcome_ui", "epid_dr_plot", "epid_dr_table",
  "epid_dr_summary",
  # Interaction
  "epid_inter_outcome_ui", "epid_inter_expo1_ui", "epid_inter_expo2_ui",
  "epid_inter_result", "epid_inter_plot", "epid_inter_coef_table",
  # Hétérogénéité
  "epid_het_expo_ui", "epid_het_outcome_ui", "epid_het_strata_ui",
  "epid_het_summary", "epid_het_forest", "epid_het_table",
  # PAF ajusté
  "epid_paf_expo_ui", "epid_paf_outcome_ui", "epid_paf_conf_ui",
  "epid_paf_result", "epid_paf_details"
)
for (id in ids) {
  if (!grepl(paste0('id="epi-', id, '"'), html, fixed = TRUE)) {
    cat("MOD_EPIDEMIO_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_EPIDEMIO_UI_OK |", length(ids), "IDs namespacés\n")

# ── Données : 150 observations, exposition binaire, 3 zones, comptage ────────
set.seed(83)
n <- 150
exposition <- rbinom(n, 1, 0.42)
region <- sample(c("Nord", "Sud", "Est"), n, replace = TRUE)
sexe <- sample(c("M", "F"), n, replace = TRUE)
p <- plogis(-2.1 + 0.9 * exposition + ifelse(region == "Nord", 0.4, 0))
d <- data.frame(
  exposition = exposition,
  GAM = rbinom(n, 1, p),
  sexe = sexe,
  region = region,
  niveau = sample(1:4, n, replace = TRUE),
  nb_consult = rpois(n, 2),
  poids = round(rnorm(n, 12, 2), 1),
  stringsAsFactors = FALSE
)

checked <- new.env(parent = emptyenv())
checked$n <- 0L

ok <- tryCatch({
  shiny::testServer(
    epidemioServer,
    args = list(
      df_f = shiny::reactive(d),
      map_cols = shiny::reactive(list()),
      lang = shiny::reactive("fr")
    ),
    {
      expect_out <- function(name, classes = NULL) {
        val <- tryCatch(output[[name]], error = function(e) e)
        if (is.null(val) || inherits(val, "shiny.silent.error")) {
          stop("Sortie vide : ", name)
        }
        if (!is.null(classes) && !inherits(val, classes)) {
          stop("Classe inattendue pour ", name, " : ",
               paste(class(val), collapse = "/"))
        }
        checked$n <- checked$n + 1L
        invisible(val)
      }
      expect_columns <- function(name, cols) {
        got <- dt_columns(expect_out(name, "json"))
        missing <- setdiff(cols, got)
        if (length(missing) > 0) {
          stop("Colonnes manquantes pour ", name, " : ",
               paste(missing, collapse = ", "))
        }
      }

      # ════════════════════════════════════════════════════════════════════
      # SCÉNARIO A : données complètes et huit analyses
      # ════════════════════════════════════════════════════════════════════
      session$setInputs(
        var_expo = "exposition", var_out = "GAM", conf_level = 0.95, run_2x2 = 1,
        vars_multi = c("exposition", "sexe", "region"), var_out_multi = "GAM",
        conf_multi = 0.95, multi_show_sig = FALSE, multi_sort_or = TRUE,
        run_multi = 1,
        var_ord = "niveau", var_out_ca = "GAM", run_ca = 1,
        expo_mh = "exposition", out_mh = "GAM", strata_mh = "region",
        run_mh = 1
      )
      session$flushReact()

      # ── 1. Tableau 2×2 ─────────────────────────────────────────────────
      ref <- ref_2x2(d$exposition, d$GAM)
      r <- res_2x2()
      ok_true(!is.null(r), "Tableau 2×2 vide")
      almost(c(r$a, r$b, r$c, r$d, r$n),
             c(ref$a, ref$b, ref$c, ref$d, ref$n), 1e-12,
             "2×2 : effectifs incorrects")
      almost(c(r$rr, r$rr_lo, r$rr_hi),
             c(ref$rr, ref$rr_lo, ref$rr_hi), 1e-12,
             "2×2 : RR ou IC incorrects")
      almost(c(r$or, r$or_lo, r$or_hi),
             c(ref$or, ref$or_lo, ref$or_hi), 1e-12,
             "2×2 : OR ou IC incorrects")
      almost(c(r$paf, r$paf_lo, r$paf_hi, r$fae, r$rar),
             c(ref$paf, ref$paf_lo, ref$paf_hi, ref$fae, ref$rar), 1e-12,
             "2×2 : PAF, FAE ou RAR incorrects")
      almost(r$nnt, ref$nnt, 1e-12, "2×2 : NNT incorrect")
      almost(c(r$chi2_p, r$fish_p), c(ref$chi2_p, ref$fish_p), 1e-12,
             "2×2 : p-values chi²/Fisher incorrectes")

      expect_columns("res_2x2_table", c("Mesure", "Valeur", "IC bas", "IC haut"))
      txt_2x2 <- plain_text(expect_out("res_2x2_html"))
      expect_contains(txt_2x2, "Risque Relatif (RR)", "HTML 2×2 : RR absent")
      expect_contains(txt_2x2, "Odds Ratio (OR)", "HTML 2×2 : OR absent")
      expect_contains(txt_2x2, "Fract. Attrib. Pop. (PAF)",
                      "HTML 2×2 : PAF absent")
      expect_contains(txt_2x2, as.character(round(ref$rr, 2)),
                      "HTML 2×2 : RR non affiché")
      expect_contains(txt_2x2, as.character(round(ref$paf * 100, 1)),
                      "HTML 2×2 : PAF non affichée")
      expect_out("plot_mesures_2x2", "json")
      expect_out("interpretation_2x2")

      # Export CSV : les valeurs exportées sont les valeurs brutes.
      p_csv <- output$dl_csv
      ok_true(is.character(p_csv) && file.exists(p_csv),
              "Export CSV 2×2 absent")
      csv <- utils::read.csv(p_csv, check.names = FALSE)
      ok_true(nrow(csv) == 7, paste("CSV 2×2 :", nrow(csv), "lignes"))
      almost(csv$Valeur,
             c(ref$rr, ref$or, ref$paf, ref$fae, ref$nnt,
               ref$chi2_p, ref$fish_p), 1e-10,
             "CSV 2×2 : valeurs incorrectes")
      almost(csv$IC_lo[1:3], c(ref$rr_lo, ref$or_lo, ref$paf_lo), 1e-10,
             "CSV 2×2 : bornes basses incorrectes")
      almost(csv$IC_hi[1:3], c(ref$rr_hi, ref$or_hi, ref$paf_hi), 1e-10,
             "CSV 2×2 : bornes hautes incorrectes")
      ok_true(all(is.na(csv$IC_lo[4:7])) && all(is.na(csv$IC_hi[4:7])),
              "CSV 2×2 : IC inattendus sur FAE/NNT/chi²/Fisher")

      # ── 2. Multi-exposition ────────────────────────────────────────────
      m <- res_multi()
      ok_true(is.data.frame(m), "Table multi-exposition absente")
      ok_true(nrow(m) == 2,
              paste("Multi-exposition :", nrow(m), "lignes (attendu 2)"))
      ok_true(!any(m$Exposition == "region"),
              "Une exposition à trois niveaux ne doit pas être analysée en 2×2")
      for (v in c("exposition", "sexe")) {
        rv <- ref_2x2(d[[v]], d$GAM)
        row <- m[m$Exposition == v, ]
        ok_true(nrow(row) == 1, paste("Multi-exposition : ligne absente pour", v))
        almost(c(row$N, row$`% exposés`, row$`% non exp.`),
               c(rv$n, round(rv$a / (rv$a + rv$b) * 100, 1),
                 round(rv$c / (rv$c + rv$d) * 100, 1)), 1e-12,
               paste("Multi-exposition : effectifs incorrects pour", v))
        almost(c(row$RR, row$OR, row$`PAF (%)`, row$`p Chi²`),
               c(round(rv$rr, 3), round(rv$or, 3), round(rv$paf * 100, 1),
                 round(rv$chi2_p, 4)), 1e-12,
               paste("Multi-exposition : mesures incorrectes pour", v))
        almost(row$`IC95 RR`,
               paste0("[", round(rv$rr_lo, 3), "–", round(rv$rr_hi, 3), "]"),
               1e-12, paste("Multi-exposition : IC RR incorrect pour", v))
        almost(row$`IC95 OR`,
               paste0("[", round(rv$or_lo, 3), "–", round(rv$or_hi, 3), "]"),
               1e-12, paste("Multi-exposition : IC OR incorrect pour", v))
        ok_true(identical(row$Sig, sig_ref(rv$chi2_p)),
                paste("Multi-exposition : seuil de significativité incorrect pour", v))
      }
      expect_columns("table_multi",
                     c("Exposition", "N", "RR", "IC95 RR", "OR", "IC95 OR",
                       "PAF (%)", "p Chi²", "Sig"))
      txt_multi <- plain_text(expect_out("multi_summary"))
      expect_contains(txt_multi, "expositions significatives",
                      "Résumé multi-exposition incomplet")
      expect_out("forest_or", "json")

      # ── 3. Cochran-Armitage ────────────────────────────────────────────
      ca <- ca_res()
      ok_true(!is.null(ca), "Cochran-Armitage vide")
      tb <- table(d$niveau, d$GAM)
      scores <- seq_len(nrow(tb))
      n_row <- rowSums(tb)
      p_row <- tb[, 2] / n_row
      N <- sum(tb)
      p_bar <- sum(tb[, 2]) / N
      S <- sum(scores * n_row * p_row)
      E_S <- p_bar * sum(scores * n_row)
      V_S <- p_bar * (1 - p_bar) *
        (sum(scores^2 * n_row) - sum(scores * n_row)^2 / N)
      Z <- (S - E_S) / sqrt(V_S)
      p_ca <- 2 * pnorm(-abs(Z))
      almost(c(ca$Z, ca$p), c(round(Z, 4), round(p_ca, 4)), 1e-12,
             "Cochran-Armitage : Z ou p incorrect")
      expect_columns("ca_table", c("Niveau", "Cas", "Total", "Proportion (%)"))
      txt_ca <- plain_text(expect_out("ca_result_html"))
      expect_contains(txt_ca, paste0("Z = ", ca$Z, ", p = ", ca$p),
                      "HTML Cochran-Armitage : statistiques absentes")
      tr_ca <- plotly_traces(expect_out("ca_trend_plot", "json"))
      tr_bar <- Filter(function(t) identical(as.character(t$type), "bar"), tr_ca)
      ok_true(length(tr_bar) == 1, "Cochran-Armitage : barres absentes")
      almost(trace_values(tr_bar[[1]], "y"), as.numeric(tb[, 2] / rowSums(tb)),
             1e-8, "Cochran-Armitage : proportions du graphique incorrectes")
      ok_true(length(trace_values(tr_bar[[1]], "y")) == nrow(tb),
              "Cochran-Armitage : nombre de niveaux incorrect")

      # ── 4. Mantel-Haenszel ─────────────────────────────────────────────
      mh <- mh_res()
      ok_true(!is.null(mh) && !is.null(mh$mh_test), "Mantel-Haenszel vide")
      strata_vals <- unique(na.omit(d$region))
      ok_true(nrow(mh$strata) == length(strata_vals),
              "Mantel-Haenszel : nombre de strates incorrect")
      for (sv in strata_vals) {
        rv <- ref_2x2(d$exposition[d$region == sv], d$GAM[d$region == sv])
        row <- mh$strata[mh$strata$Strate == sv, ]
        ok_true(nrow(row) == 1, paste("MH : strate absente", sv))
        almost(c(row$N, row$OR, row$OR_lo, row$OR_hi, row$RR, row$p_chi2),
               c(rv$n, round(rv$or, 3), round(rv$or_lo, 3),
                 round(rv$or_hi, 3), round(rv$rr, 3), round(rv$chi2_p, 4)),
               1e-12, paste("MH : mesures incorrectes pour la strate", sv))
      }
      refmh <- ref_mh(d, "exposition", "GAM", "region")
      almost(as.numeric(mh$mh_test$estimate), refmh$estimate, 1e-10,
             "MH : OR commun incorrect")
      almost(as.numeric(mh$mh_test$statistic), refmh$statistic, 1e-10,
             "MH : chi² incorrect")
      almost(mh$mh_test$p.value, refmh$p.value, 1e-12,
             "MH : p-value incorrecte")
      expect_columns("mh_strata_table",
                     c("Strate", "N", "OR", "OR_lo", "OR_hi", "RR", "p_chi2"))
      txt_mh <- plain_text(expect_out("mh_result_html"))
      expect_contains(txt_mh, "OR Mantel-Haenszel commun",
                      "HTML MH : OR commun absent")
      tr_mh <- plotly_traces(expect_out("mh_forest", "json"))
      tr_strates <- Filter(function(t) {
        grepl("markers", as.character(t$mode), fixed = TRUE)
      }, tr_mh)
      ok_true(length(tr_strates) >= 1, "MH : forest plot vide")
      almost(sort(10^trace_values(tr_strates[[length(tr_strates)]], "x")),
             sort(mh$strata$OR), 1e-8,
             "MH : OR du forest plot incorrects")

      # ── 5. Screening logistique univarié ───────────────────────────────
      session$setInputs(
        epid_screen_outcome = "GAM",
        epid_screen_vars = c("exposition", "sexe", "region", "niveau"),
        epid_screen_conf = 0.95, run_screen = 1
      )
      session$flushReact()
      scr <- epid_screen_res()
      ok_true(is.data.frame(scr) && nrow(scr) == 5,
              "Screening : 5 termes attendus")
      for (v in c("exposition", "sexe", "region", "niveau")) {
        rs <- ref_screen(v, d)
        rows <- scr[scr$Variable == v, ]
        ok_true(nrow(rows) == nrow(rs),
                paste("Screening : nombre de termes incorrect pour", v))
        almost(rows$OR, rs$OR, 1e-10, paste("Screening : OR incorrect pour", v))
        almost(rows$`IC inf`, rs$IC_inf, 1e-10,
               paste("Screening : IC bas incorrect pour", v))
        almost(rows$`IC sup`, rs$IC_sup, 1e-10,
               paste("Screening : IC haut incorrect pour", v))
        almost(rows$Beta, rs$Beta, 1e-10, paste("Screening : beta incorrect pour", v))
        almost(rows$SE, rs$SE, 1e-10, paste("Screening : SE incorrecte pour", v))
        almost(rows$z, rs$z, 1e-10, paste("Screening : z incorrect pour", v))
        almost(rows$`p-valeur`, rs$p, 1e-10,
               paste("Screening : p incorrecte pour", v))
        almost(rows$AIC, rs$AIC, 1e-10, paste("Screening : AIC incorrect pour", v))
        almost(rows$`R² McF`, rs$McF, 1e-10,
               paste("Screening : McFadden incorrect pour", v))
        almost(rows$`LRT p`, rs$LRT, 1e-10,
               paste("Screening : LRT incorrect pour", v))
        almost(rows$N, rs$N, 1e-12, paste("Screening : N incorrect pour", v))
        ok_true(identical(rows$Sig, sig_ref(rs$p)),
                paste("Screening : seuil incorrect pour", v))
      }
      expect_columns("epid_screen_table",
                     c("Variable", "Terme", "OR", "IC inf", "IC sup", "Beta",
                       "SE", "z", "p-valeur", "Sig", "AIC", "R² McF",
                       "LRT p", "N"))
      tr_scr <- plotly_traces(expect_out("epid_screen_forest", "json"))
      tr_scr_pts <- Filter(function(t) {
        grepl("markers", as.character(t$mode), fixed = TRUE)
      }, tr_scr)
      ok_true(length(tr_scr_pts) >= 1, "Screening : forest plot vide")
      almost(sort(10^trace_values(tr_scr_pts[[length(tr_scr_pts)]], "x")),
             sort(scr$OR), 1e-8, "Screening : OR du forest plot incorrects")

      # ── 6. Logistique multivariée ──────────────────────────────────────
      session$setInputs(
        epid_multi_outcome = "GAM",
        epid_multi_pred = c("exposition", "sexe", "region", "niveau"),
        epid_multi_conf = 0.95, epid_multi_stepwise = FALSE,
        run_multi_logistic = 1
      )
      session$flushReact()
      ml <- epid_multi_res()
      ok_true(!is.null(ml), "Logistique multivariée vide")
      ref_mv <- glm(GAM ~ exposition + sexe + region + niveau,
                    data = d, family = binomial)
      ci_mv <- suppressMessages(exp(confint(ref_mv)))
      cf_mv <- summary(ref_mv)$coefficients
      almost(ml$coefficients$estimate, exp(cf_mv[, 1]), 1e-10,
             "Multivarié : OR incorrects")
      almost(ml$coefficients$conf.low, ci_mv[, 1], 1e-10,
             "Multivarié : IC bas incorrects")
      almost(ml$coefficients$conf.high, ci_mv[, 2], 1e-10,
             "Multivarié : IC hauts incorrects")
      almost(ml$coefficients$p.value, cf_mv[, 4], 1e-10,
             "Multivarié : p-values incorrectes")
      diag <- ml$diagnostics
      almost(c(diag$N, diag$n_predictors), c(nrow(d), 5), 1e-12,
             "Multivarié : N ou nombre de prédicteurs incorrect")
      almost(c(diag$AIC, diag$BIC, diag$null_deviance, diag$residual_deviance),
             c(round(AIC(ref_mv), 1), round(BIC(ref_mv), 1),
               round(ref_mv$null.deviance, 1), round(deviance(ref_mv), 1)),
             1e-10, "Multivarié : AIC/BIC/déviances incorrects")
      mcf <- 1 - deviance(ref_mv) / ref_mv$null.deviance
      nag <- (1 - exp((deviance(ref_mv) - ref_mv$null.deviance) / nrow(d))) /
        (1 - exp(-ref_mv$null.deviance / nrow(d)))
      almost(c(diag$McFadden_R2, diag$Nagelkerke_R2), c(round(mcf, 4), round(nag, 4)),
             1e-10, "Multivarié : R² incorrects")
      auc <- as.numeric(pROC::auc(pROC::roc(d$GAM, fitted(ref_mv), quiet = TRUE)))
      almost(diag$AUC, round(auc, 4), 1e-10, "Multivarié : AUC incorrect")
      hl <- ref_hl(ref_mv)
      almost(c(diag$HL_chi2, diag$HL_df, diag$HL_p),
             c(round(hl$chi2, 3), hl$df, signif(hl$p, 3)), 1e-10,
             "Multivarié : Hosmer-Lemeshow incorrect")
      ok_true(identical(diag$formula_final, deparse(formula(ref_mv))),
              "Multivarié : formule finale incorrecte")
      ok_true(!is.null(ml$vif) && isTRUE(all.equal(ml$vif, car::vif(ref_mv),
                                                   tolerance = 1e-8,
                                                   check.attributes = FALSE)),
              "Multivarié : VIF incorrects")
      expect_columns("epid_multi_coef_table",
                     c("term", "estimate", "std.error", "statistic",
                       "p.value", "conf.low", "conf.high"))
      expect_columns("epid_multi_diag_table", c("Diagnostic", "Valeur"))
      expect_columns("epid_multi_vif_table",
                     c("Variable", "GVIF", "Df", "GVIF ajusté", "Diagnostic"))
      txt_mv <- plain_text(expect_out("epid_multi_summary"))
      expect_contains(txt_mv, "AUC", "Résumé multivarié : AUC absente")
      txt_diag <- plain_text(expect_out("epid_multi_diag_interp"))
      expect_contains(txt_diag, "Hosmer-Lemeshow",
                      "Diagnostic multivarié : calibration absente")
      expect_contains(txt_diag, "Discrimination",
                      "Diagnostic multivarié : discrimination absente")
      tr_mv <- plotly_traces(expect_out("epid_multi_forest", "json"))
      tr_mv_pts <- Filter(function(t) {
        grepl("markers", as.character(t$mode), fixed = TRUE)
      }, tr_mv)
      ok_true(length(tr_mv_pts) >= 1, "Multivarié : forest plot vide")
      almost(sort(10^trace_values(tr_mv_pts[[length(tr_mv_pts)]], "x")),
             sort(ml$coefficients$estimate[-1]), 1e-8,
             "Multivarié : OR du forest plot incorrects")
      expect_out("epid_multi_roc", "json")

      # ── 7. Poisson ─────────────────────────────────────────────────────
      session$setInputs(
        epid_pois_outcome = "nb_consult",
        epid_pois_pred = c("exposition", "sexe", "region"),
        epid_pois_offset = "", epid_pois_type = "poisson", run_poisson = 1
      )
      session$flushReact()
      po <- epid_pois_res()
      ok_true(!is.null(po), "Poisson vide")
      ref_po <- glm(nb_consult ~ exposition + sexe + region,
                    data = d, family = poisson)
      ci_po <- suppressMessages(exp(confint(ref_po)))
      cf_po <- summary(ref_po)$coefficients
      almost(po$coefficients$estimate, exp(cf_po[, 1]), 1e-10,
             "Poisson : IRR incorrects")
      almost(po$coefficients$conf.low, ci_po[, 1], 1e-10,
             "Poisson : IC bas incorrects")
      almost(po$coefficients$conf.high, ci_po[, 2], 1e-10,
             "Poisson : IC hauts incorrects")
      almost(po$coefficients$p.value, cf_po[, 4], 1e-10,
             "Poisson : p-values incorrectes")
      dpo <- po$diagnostics
      ratio <- deviance(ref_po) / ref_po$df.residual
      almost(c(dpo$N, dpo$AIC, dpo$deviance, dpo$df_residual),
             c(nrow(d), round(AIC(ref_po), 1), round(deviance(ref_po), 1),
               ref_po$df.residual), 1e-10,
             "Poisson : diagnostics incorrects")
      almost(c(dpo$overdispersion$ratio, dpo$overdispersion$p),
             c(round(ratio, 3),
               signif(pchisq(deviance(ref_po), ref_po$df.residual,
                             lower.tail = FALSE), 3)), 1e-10,
             "Poisson : surdispersion incorrecte")
      ok_true(identical(dpo$overdispersion$overdispersed, ratio > 1.5),
              "Poisson : drapeau de surdispersion incorrect")
      expect_columns("epid_pois_coef_table",
                     c("term", "IRR", "std.error", "statistic", "p.value",
                       "conf.low", "conf.high"))
      txt_po <- plain_text(expect_out("epid_pois_diag"))
      expect_contains(txt_po,
                      if (isTRUE(dpo$overdispersion$overdispersed))
                        "Surdispersion" else "Dispersion OK",
                      "Diagnostic Poisson : mention de dispersion absente")

      # ── 8. Dose-réponse (poids continu) ────────────────────────────────
      session$setInputs(
        epid_dr_dose = "poids", epid_dr_outcome = "GAM",
        epid_dr_ndoses = 4, run_dose_response = 1
      )
      session$flushReact()
      dr <- epid_dr_res()
      ok_true(!is.null(dr), "Dose-réponse vide")
      brks <- unique(quantile(d$poids, probs = seq(0, 1, length.out = 5),
                              na.rm = TRUE))
      dd <- d
      dd$dose_cat <- cut(dd$poids, breaks = brks, include.lowest = TRUE,
                         labels = paste0("Q", seq_len(length(brks) - 1)))
      dd$dose_cat <- relevel(dd$dose_cat, ref = "Q1")
      prev <- dd |>
        dplyr::group_by(dose_cat) |>
        dplyr::summarise(
          N = dplyr::n(), Cas = sum(GAM),
          Prevalence = round(mean(GAM) * 100, 1),
          Dose_med = round(median(poids), 2), .groups = "drop"
        )
      almost(as.character(dr$prevalence$dose_cat), as.character(prev$dose_cat),
             1e-12, "Dose-réponse : quintiles incorrects")
      almost(c(dr$prevalence$N, dr$prevalence$Cas),
             c(prev$N, prev$Cas), 1e-12,
             "Dose-réponse : effectifs par quintile incorrects")
      almost(c(dr$prevalence$Prevalence, dr$prevalence$Dose_med),
             c(prev$Prevalence, prev$Dose_med), 1e-12,
             "Dose-réponse : prévalences ou doses médianes incorrectes")
      ref_cat <- glm(GAM ~ dose_cat, data = dd, family = binomial)
      ci_cat <- suppressMessages(exp(confint(ref_cat)))
      cf_cat <- summary(ref_cat)$coefficients
      almost(dr$coefs_cat$estimate[-1], exp(cf_cat[-1, 1]), 1e-10,
             "Dose-réponse : OR par catégorie incorrects")
      almost(dr$coefs_cat$conf.low[-1], ci_cat[-1, 1], 1e-10,
             "Dose-réponse : IC bas incorrects")
      almost(dr$coefs_cat$conf.high[-1], ci_cat[-1, 2], 1e-10,
             "Dose-réponse : IC hauts incorrects")
      ref_lin <- glm(GAM ~ poids, data = d, family = binomial)
      lrt_dr <- anova(glm(GAM ~ 1, data = d, family = binomial), ref_lin,
                      test = "Chisq")
      almost(dr$trend_p, signif(lrt_dr$`Pr(>Chi)`[2], 4), 1e-10,
             "Dose-réponse : p de tendance incorrect")
      almost(c(dr$aic_cat, dr$aic_lin),
             c(round(AIC(ref_cat), 1), round(AIC(ref_lin), 1)), 1e-10,
             "Dose-réponse : AIC incorrects")
      expect_columns("epid_dr_table",
                     c("term", "OR", "std.error", "statistic", "p.value",
                       "conf.low", "conf.high"))
      txt_dr <- plain_text(expect_out("epid_dr_summary"))
      expect_contains(txt_dr, paste0("p=", dr$trend_p),
                      "Résumé dose-réponse : p absent")
      tr_dr <- plotly_traces(expect_out("epid_dr_plot", "json"))
      tr_dr_bar <- Filter(function(t) identical(as.character(t$type), "bar"), tr_dr)
      ok_true(length(tr_dr_bar) == 1, "Dose-réponse : barres absentes")
      almost(trace_values(tr_dr_bar[[1]], "y"), as.numeric(prev$Prevalence),
             1e-8, "Dose-réponse : prévalences du graphique incorrectes")

      # ── 9. Interaction ─────────────────────────────────────────────────
      session$setInputs(
        epid_inter_outcome = "GAM", epid_inter_expo1 = "exposition",
        epid_inter_expo2 = "sexe", run_interaction = 1
      )
      session$flushReact()
      it <- epid_inter_res()
      ok_true(!is.null(it), "Interaction vide")
      ref_m1 <- glm(GAM ~ exposition + sexe, data = d, family = binomial)
      ref_m2 <- glm(GAM ~ exposition * sexe, data = d, family = binomial)
      lrt_it <- anova(ref_m1, ref_m2, test = "Chisq")
      p_it <- lrt_it$`Pr(>Chi)`[2]
      almost(it$lrt_p, signif(p_it, 4), 1e-10,
             "Interaction : LRT incorrect")
      ok_true(identical(it$interaction_sig, p_it < 0.05),
              "Interaction : conclusion du LRT incorrecte")
      ci_it <- suppressMessages(exp(confint(ref_m2)))
      cf_it <- summary(ref_m2)$coefficients
      almost(it$coefficients$estimate, exp(cf_it[, 1]), 1e-10,
             "Interaction : OR incorrects")
      almost(it$coefficients$conf.low, ci_it[, 1], 1e-10,
             "Interaction : IC bas incorrects")
      almost(it$coefficients$conf.high, ci_it[, 2], 1e-10,
             "Interaction : IC hauts incorrects")
      cf_raw <- coef(ref_m2)
      reri <- exp(sum(cf_raw[c("exposition", "sexeM", "exposition:sexeM")])) -
        exp(cf_raw["exposition"]) - exp(cf_raw["sexeM"]) + 1
      almost(it$reri$RERI, round(reri, 3), 1e-10,
             "Interaction : RERI incorrect")
      almost(c(it$aic_main, it$aic_inter),
             c(round(AIC(ref_m1), 1), round(AIC(ref_m2), 1)), 1e-10,
             "Interaction : AIC incorrects")
      expect_contains(it$conclusion,
                      if (p_it < 0.05) "Interaction SIGNIFICATIVE" else "Pas d'interaction",
                      "Interaction : conclusion textuelle incorrecte")
      expect_columns("epid_inter_coef_table",
                     c("term", "estimate", "std.error", "statistic",
                       "p.value", "conf.low", "conf.high"))
      txt_it <- plain_text(expect_out("epid_inter_result"))
      expect_contains(txt_it, paste0("LRT p=", it$lrt_p),
                      "Résultat interaction : LRT absent")
      expect_contains(txt_it, as.character(it$reri$RERI),
                      "Résultat interaction : RERI absent")
      expect_out("epid_inter_plot", "json")

      # ── 10. Hétérogénéité I² ───────────────────────────────────────────
      session$setInputs(
        epid_het_outcome = "GAM", epid_het_expo = "exposition",
        epid_het_strata = "region", run_heterogeneity = 1
      )
      session$flushReact()
      ht <- epid_het_res()
      ok_true(!is.null(ht), "Hétérogénéité vide")
      strata_het <- unique(na.omit(d$region))
      het_refs <- lapply(strata_het, function(sv) {
        ref_2x2(d$exposition[d$region == sv], d$GAM[d$region == sv])
      })
      or_ref <- vapply(het_refs, `[[`, numeric(1), "or")
      lo_ref <- vapply(het_refs, `[[`, numeric(1), "or_lo")
      hi_ref <- vapply(het_refs, `[[`, numeric(1), "or_hi")
      almost(ht$or_values, or_ref, 1e-12,
             "Hétérogénéité : OR par strate incorrects")
      almost(ht$or_lo, lo_ref, 1e-12,
             "Hétérogénéité : IC bas par strate incorrects")
      almost(ht$or_hi, hi_ref, 1e-12,
             "Hétérogénéité : IC hauts par strate incorrects")
      meta <- ref_meta(or_ref, lo_ref, hi_ref)
      almost(ht$fe_or, round(meta$fe_or, 3), 1e-10,
             "Hétérogénéité : OR fixe incorrect")
      almost(c(ht$fe_lo, ht$fe_hi),
             c(round(meta$fe_lo, 3), round(meta$fe_hi, 3)), 1e-10,
             "Hétérogénéité : IC fixe incorrect")
      almost(ht$re_or, round(meta$re_or, 3), 1e-10,
             "Hétérogénéité : OR aléatoire incorrect")
      almost(c(ht$re_lo, ht$re_hi),
             c(round(meta$re_lo, 3), round(meta$re_hi, 3)), 1e-10,
             "Hétérogénéité : IC aléatoire incorrect")
      almost(c(ht$Q, ht$Q_df, ht$Q_p), c(round(meta$Q, 3), meta$Q_df,
                                         signif(meta$Q_p, 4)), 1e-10,
             "Hétérogénéité : Q incorrect")
      almost(c(ht$I2, ht$tau2), c(round(meta$I2, 1), round(meta$tau2, 4)),
             1e-10, "Hétérogénéité : I² ou tau² incorrect")
      expect_columns("epid_het_table", c("Strate", "OR", "IC inf", "IC sup"))
      txt_het <- plain_text(expect_out("epid_het_summary"))
      expect_contains(txt_het, paste0(ht$I2, "%"),
                      "Résumé hétérogénéité : I² absent")
      tr_het <- plotly_traces(expect_out("epid_het_forest", "json"))
      ok_true(length(tr_het) >= 3, "Hétérogénéité : forest plot incomplet")

      # ── 11. PAF ajusté ─────────────────────────────────────────────────
      session$setInputs(
        epid_paf_outcome = "GAM", epid_paf_expo = "exposition",
        epid_paf_conf = c("sexe", "region"), run_paf_adj = 1
      )
      session$flushReact()
      pf <- epid_paf_res()
      ok_true(!is.null(pf), "PAF ajusté vide")
      vars_paf <- c("GAM", "exposition", "sexe", "region")
      df_paf <- d[complete.cases(d[, vars_paf, drop = FALSE]), ]
      ref_paf <- glm(`GAM` ~ `exposition` + `sexe` + `region`,
                     data = df_paf, family = binomial)
      cf_paf <- summary(ref_paf)$coefficients
      ci_paf <- suppressMessages(exp(confint(ref_paf)))
      or_adj <- exp(cf_paf["exposition", 1])
      cases <- df_paf[df_paf$GAM == 1, ]
      pe <- mean(as.numeric(cases$exposition) > 0)
      paf_ref <- pe * (1 - 1 / or_adj)
      almost(pf$paf_brut, round(paf_ref, 4), 1e-10,
             "PAF : fraction brute incorrecte")
      almost(pf$paf_pct, round(paf_ref * 100, 1), 1e-10,
             "PAF : pourcentage incorrect")
      almost(pf$or_adj, round(or_adj, 3), 1e-10,
             "PAF : OR ajusté incorrect")
      almost(c(pf$or_lo, pf$or_hi),
             c(round(ci_paf["exposition", 1], 3),
               round(ci_paf["exposition", 2], 3)), 1e-10,
             "PAF : IC de l'OR ajusté incorrect")
      almost(c(pf$p_expo_cases, pf$n_cases, pf$n_total),
             c(round(pe, 3), nrow(cases), nrow(df_paf)), 1e-12,
             "PAF : prévalence chez les cas ou effectifs incorrects")
      boot <- ref_paf_boot(
        df_paf, "GAM", "exposition",
        "`GAM` ~ `exposition` + `sexe` + `region`",
        seed = 7193, B = 1000, conf_level = 0.95
      )
      almost(c(pf$paf_lo, pf$paf_hi),
             c(round(boot["lo"], 4), round(boot["hi"], 4)), 1e-10,
             "PAF : IC bootstrap incorrect")
      ok_true(pf$paf_lo < pf$paf_brut && pf$paf_brut < pf$paf_hi,
              "PAF : l'IC bootstrap n'encadre pas l'estimation")
      txt_paf <- plain_text(expect_out("epid_paf_result"))
      expect_contains(txt_paf, paste0(pf$paf_pct, "%"),
                      "Résultat PAF : pourcentage absent")
      expect_contains(txt_paf, as.character(pf$or_adj),
                      "Résultat PAF : OR ajusté absent")
      txt_paf_det <- plain_text(expect_out("epid_paf_details"))
      expect_contains(txt_paf_det, "Bruzzi",
                      "Détails PAF : méthode absente")

      # ── 12. Exports réels ──────────────────────────────────────────────
      p_multi <- output$dl_multi_csv
      ok_true(is.character(p_multi) && file.exists(p_multi),
              "Export CSV multi-exposition absent")
      multi_csv <- utils::read.csv(p_multi, check.names = FALSE)
      ok_true(nrow(multi_csv) == 2,
              paste("CSV multi-exposition :", nrow(multi_csv), "lignes"))
      almost(multi_csv$OR, m$OR, 1e-10,
             "CSV multi-exposition : OR incorrects")

      p_png <- output$dl_forest_png
      ok_true(is.character(p_png) && file.exists(p_png) &&
                file.info(p_png)$size > 0,
              "Export PNG forest plot absent ou vide")

      p_xlsx <- output$dl_excel
      ok_true(is.character(p_xlsx) && file.exists(p_xlsx),
              "Export Excel absent")
      sheets <- openxlsx::getSheetNames(p_xlsx)
      ok_true(all(c("Tableau 2x2", "Multi-exposition", "Cochran-Armitage",
                    "Mantel-Haenszel") %in% sheets),
              paste("Feuilles Excel manquantes :", paste(sheets, collapse = ", ")))
      xl_2x2 <- openxlsx::read.xlsx(p_xlsx, sheet = "Tableau 2x2")
      almost(xl_2x2$Valeur,
             c(ref$rr, ref$or, ref$paf, ref$fae, ref$nnt,
               ref$chi2_p, ref$fish_p), 1e-10,
             "Excel 2×2 : valeurs incorrectes")
      xl_multi <- openxlsx::read.xlsx(p_xlsx, sheet = "Multi-exposition")
      ok_true(nrow(xl_multi) == 2, "Excel multi-exposition : lignes incorrectes")
      xl_ca <- openxlsx::read.xlsx(p_xlsx, sheet = "Cochran-Armitage")
      almost(c(xl_ca$Z, xl_ca$p), c(ca$Z, ca$p), 1e-10,
             "Excel Cochran-Armitage : Z ou p incorrect")
      xl_mh <- openxlsx::read.xlsx(p_xlsx, sheet = "Mantel-Haenszel")
      ok_true(nrow(xl_mh) == length(strata_vals),
              "Excel Mantel-Haenszel : strates incorrectes")
      almost(xl_mh$OR, mh$strata$OR, 1e-10,
             "Excel Mantel-Haenszel : OR incorrects")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_EPIDEMIO_FAIL [A]:", conditionMessage(e), "\n")
  if (!is.null(conditionCall(e))) print(conditionCall(e))
  FALSE
})

# ── SCÉNARIO B : effectifs insuffisants, sorties neutres ─────────────────────
if (ok) {
  d_small <- data.frame(
    exposition = rep(c(0, 1), each = 6),
    GAM = c(0, 0, 0, 0, 0, 1, 1, 1, 1, 1, 1, 0),
    sexe = rep(c("M", "F"), 6),
    region = rep("Nord", 12),
    niveau = rep(1:3, 4),
    nb_consult = c(1, 2, 1, 3, 2, 1, 2, 1, 3, 2, 1, 2),
    poids = c(9.1, 10.2, 11.4, 12.1, 13.3, 14.0,
              9.8, 10.9, 11.8, 12.9, 13.8, 14.7),
    stringsAsFactors = FALSE
  )

  ok <- tryCatch({
    shiny::testServer(
      epidemioServer,
      args = list(
        df_f = shiny::reactive(d_small),
        map_cols = shiny::reactive(list()),
        lang = shiny::reactive("fr")
      ),
      {
        session$setInputs(
          var_expo = "exposition", var_out = "GAM", conf_level = 0.95,
          run_2x2 = 1,
          epid_screen_outcome = "GAM",
          epid_screen_vars = c("exposition", "sexe", "region", "niveau"),
          epid_screen_conf = 0.95, run_screen = 1,
          epid_multi_outcome = "GAM",
          epid_multi_pred = c("exposition", "sexe", "region", "niveau"),
          epid_multi_conf = 0.95, epid_multi_stepwise = FALSE,
          run_multi_logistic = 1,
          epid_pois_outcome = "nb_consult",
          epid_pois_pred = c("exposition", "sexe", "region"),
          epid_pois_offset = "", epid_pois_type = "poisson", run_poisson = 1,
          epid_dr_dose = "poids", epid_dr_outcome = "GAM",
          epid_dr_ndoses = 4, run_dose_response = 1,
          epid_inter_outcome = "GAM", epid_inter_expo1 = "exposition",
          epid_inter_expo2 = "sexe", run_interaction = 1,
          epid_het_outcome = "GAM", epid_het_expo = "exposition",
          epid_het_strata = "region", run_heterogeneity = 1,
          epid_paf_outcome = "GAM", epid_paf_expo = "exposition",
          epid_paf_conf = c("sexe", "region"), run_paf_adj = 1
        )
        session$flushReact()

        # Le 2×2 reste calculable sur 12 lignes.
        ok_true(!is.null(res_2x2()), "Scénario B : 2×2 devrait rester calculable")
        tbl_small <- tryCatch(output$res_2x2_table, error = function(e) e)
        ok_true(inherits(tbl_small, "json"),
                "Scénario B : le tableau 2×2 devrait rester rendu")
        neutral <- function(name, msg) expect_neutral(output[[name]], msg)
        ok_true(is.null(epid_screen_res()) ||
                  nrow(epid_screen_res()) == 0,
                "Scénario B : screening sous 20 lignes doit être vide")
        neutral("epid_screen_table", "Scénario B : screening inattendu")
        ok_true(is.null(epid_multi_res()),
                "Scénario B : logistique multivariée inattendue")
        neutral("epid_multi_forest", "Scénario B : forest multivarié inattendu")
        ok_true(is.null(epid_pois_res()),
                "Scénario B : Poisson inattendu")
        neutral("epid_pois_coef_table", "Scénario B : Poisson inattendu")
        ok_true(is.null(epid_dr_res()),
                "Scénario B : dose-réponse inattendue")
        neutral("epid_dr_plot", "Scénario B : dose-réponse inattendue")
        ok_true(is.null(epid_inter_res()),
                "Scénario B : interaction inattendue")
        neutral("epid_inter_result", "Scénario B : interaction inattendue")
        ok_true(is.null(epid_het_res()),
                "Scénario B : hétérogénéité inattendue")
        neutral("epid_het_summary", "Scénario B : hétérogénéité inattendue")
        ok_true(is.null(epid_paf_res()),
                "Scénario B : PAF inattendu")
        neutral("epid_paf_result", "Scénario B : PAF inattendu")
      }
    )
    TRUE
  }, error = function(e) {
    cat("MOD_EPIDEMIO_FAIL [B]:", conditionMessage(e), "\n")
    if (!is.null(conditionCall(e))) print(conditionCall(e))
    FALSE
  })
}

# ── SCÉNARIO C : garde-fous des moteurs purs ─────────────────────────────────
if (ok) {
  ok <- tryCatch({
    ok_true(is.null(analyse_2x2(d$region, d$GAM)),
            "Moteur : une exposition à trois niveaux doit être refusée")
    ok_true(is.null(analyse_2x2(d$exposition, cut(d$poids, 3))),
            "Moteur : un outcome à trois classes doit être refusé")
    mix <- multi_exposition(d, c("region", "sexe"), "GAM")
    ok_true(nrow(mix) == 1 && identical(mix$Exposition, "sexe"),
            "Moteur : multi_exposition doit ignorer les variables non binaires")
    ok_true(is.null(calc_heterogeneity(1.2, 0.9, 1.6)),
            "Moteur : hétérogénéité sous deux strates doit être refusée")
    ok_true(is.null(calc_paf_adjusted(d[1:20, ], "GAM", "exposition")),
            "Moteur : PAF sous 30 lignes doit être refusé")
    ok_true(is.null(run_dose_response(d[1:20, ], "poids", "GAM")),
            "Moteur : dose-réponse sous 30 lignes doit être refusée")
    ok_true(is.null(run_interaction_test(d[1:20, ], "GAM", "exposition", "sexe")),
            "Moteur : interaction sous 30 lignes doit être refusée")
    ok_true(nrow(run_logistic_univariate(d[1:15, ], "GAM", "exposition")) == 0,
            "Moteur : screening sous 20 lignes doit être vide")
    TRUE
  }, error = function(e) {
    cat("MOD_EPIDEMIO_FAIL [C]:", conditionMessage(e), "\n")
    if (!is.null(conditionCall(e))) print(conditionCall(e))
    FALSE
  })
}

if (ok) {
  cat("CHECK_MOD_EPIDEMIO_OK |", length(ids), "IDs UI,", checked$n,
      "sorties, 3 scénarios\n")
} else {
  quit(status = 1)
}
