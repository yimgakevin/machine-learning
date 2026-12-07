# Vérifie le module Analyse de survie en isolation : sélecteurs, Kaplan-Meier
# groupé et global, log-rank, médianes et IC, Cox, hypothèse PH, diagnostics et
# exports réels. Les valeurs sont recalculées avec survival sur les mêmes données.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(survieUI("surv"))
ids <- c(
  "surv-sel_time", "surv-sel_event", "surv-sel_group", "surv-sel_covariates",
  "surv-run_km", "surv-run_cox", "surv-km_plot", "surv-km_summary",
  "surv-km_interpretation", "surv-life_table", "surv-median_survival_cards",
  "surv-cox_table", "surv-cox_forest", "surv-cox_model_summary",
  "surv-ph_plot", "surv-ph_summary", "surv-schoenfeld_residuals",
  "surv-martingale_plot", "surv-deviance_plot", "surv-diagnostics_summary",
  "surv-dl_km_csv", "surv-dl_cox_csv", "surv-dl_km_png", "surv-dl_excel"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_SURVIE_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_SURVIE_UI_OK |", length(ids), "IDs namespacés\n")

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

set.seed(79)
n <- 140
region <- sample(c("Nord", "Sud", "Est"), n, replace = TRUE)
age <- round(runif(n, 6, 59), 1)
sexe <- sample(c("M", "F"), n, replace = TRUE)
lp <- -1.2 + 0.02 * age + ifelse(region == "Nord", 0.7, 0) + ifelse(sexe == "M", 0.3, 0)
duree <- round(pmin(60, rexp(n, rate = exp(lp) / 25)), 1)
duree[duree <= 0] <- 0.5
deces <- rbinom(n, 1, plogis(-0.4 + 0.02 * age + ifelse(region == "Nord", 0.6, 0)))
d <- data.frame(
  duree = duree,
  deces = deces,
  region = region,
  age = age,
  sexe = sexe,
  stringsAsFactors = FALSE
)

# Valeurs de référence, indépendantes du module
fit_grp <- survival::survfit(survival::Surv(duree, deces) ~ region,
                             data = d, conf.int = 0.95)
lr_grp <- survival::survdiff(survival::Surv(duree, deces) ~ region, data = d)
p_lr <- stats::pchisq(lr_grp$chisq, df = length(lr_grp$obs) - 1,
                      lower.tail = FALSE)
cox_grp <- survival::coxph(survival::Surv(duree, deces) ~ age + sexe, data = d)
sum_grp <- summary(cox_grp)
tidy_grp <- broom::tidy(cox_grp, exponentiate = TRUE, conf.int = TRUE)
ph_grp <- survival::cox.zph(cox_grp)
resid_dev <- stats::residuals(cox_grp, type = "deviance")

fit_glob <- survival::survfit(survival::Surv(duree, deces) ~ 1,
                              data = d, conf.int = 0.95)
cox_glob <- survival::coxph(survival::Surv(duree, deces) ~ age, data = d)
sum_glob <- summary(cox_glob)
tidy_glob <- broom::tidy(cox_glob, exponentiate = TRUE, conf.int = TRUE)
ph_glob <- survival::cox.zph(cox_glob)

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

same_num <- function(a, b, tol = 1e-8) {
  a <- as.numeric(a); b <- as.numeric(b)
  (is.na(a) && is.na(b)) ||
    (!is.na(a) && !is.na(b) && abs(a - b) <= tol)
}

expect_tidy <- function(got, want, label) {
  if (!identical(names(got), names(want)))
    stop(label, " : colonnes inattendues (",
         paste(names(got), collapse = "/"), ")")
  if ("term" %in% names(want) && !identical(got$term, want$term))
    stop(label, " : termes inattendus")
  num <- names(want)[vapply(want, is.numeric, logical(1))]
  for (col in num) {
    if (any(abs(got[[col]] - want[[col]]) > 1e-8, na.rm = TRUE))
      stop(label, " : ", col, " incohérent")
  }
}

ok <- tryCatch({
  # ── Scénario A : Kaplan-Meier groupé et Cox à deux covariables ────────
  shiny::testServer(
    survieServer,
    args = list(
      df_f = shiny::reactive(d),
      map_cols = shiny::reactive(list()),
      lang = shiny::reactive("fr")
    ),
    {
      session$setInputs(
        time_var = "duree",
        event_var = "deces",
        group_var = "region",
        cox_covars = c("age", "sexe"),
        run_km = 1,
        run_cox = 1
      )
      session$flushReact()

      # ── Sélecteurs dynamiques ──────────────────────────────────────────
      time_ui <- ui_text(expect_out(output, "sel_time"))
      for (motif in c('id="proxy1-time_var"', 'value="duree" selected',
                      'value="age"')) {
        if (!grepl(motif, time_ui, fixed = TRUE))
          stop("Sélecteur de temps incomplet : ", motif)
      }
      event_ui <- ui_text(expect_out(output, "sel_event"))
      for (motif in c('id="proxy1-event_var"', 'value="deces" selected',
                      'value="region"', 'value="sexe"')) {
        if (!grepl(motif, event_ui, fixed = TRUE))
          stop("Sélecteur d'événement incomplet : ", motif)
      }
      group_ui <- ui_text(expect_out(output, "sel_group"))
      for (motif in c('id="proxy1-group_var"', 'value=""', "(aucun)",
                      'value="region"')) {
        if (!grepl(motif, group_ui, fixed = TRUE))
          stop("Sélecteur de groupe incomplet : ", motif)
      }
      cov_ui <- ui_text(expect_out(output, "sel_covariates"))
      for (motif in c('id="proxy1-cox_covars"', 'value="age"',
                      'value="region"', 'value="sexe"')) {
        if (!grepl(motif, cov_ui, fixed = TRUE))
          stop("Sélecteur de covariables incomplet : ", motif)
      }

      # ── Kaplan-Meier : valeurs recalculées ─────────────────────────────
      km <- km_res()
      if (is.null(km)) stop("Résultats Kaplan-Meier vides")
      if (km$n != 140 || km$n_events != 79)
        stop("Effectifs KM inattendus : ", km$n, " / ", km$n_events)
      if (abs(km$lr_chi2 - round(lr_grp$chisq, 3)) > 1e-9)
        stop("Chi² du log-rank incohérent : ", km$lr_chi2)
      if (abs(km$lr_p - p_lr) > 1e-12)
        stop("p-valeur du log-rank incohérente : ", km$lr_p)
      sm_exp <- summary(fit_grp)$table
      if (!is.matrix(km$summary) || nrow(km$summary) != 3)
        stop("Résumé KM groupé attendu sur trois strates")
      for (g in seq_len(3)) {
        for (col in c("records", "events", "median", "0.95LCL", "0.95UCL")) {
          if (!same_num(km$summary[g, col], sm_exp[g, col]))
            stop("Résumé KM incohérent : ", rownames(sm_exp)[g], " / ", col)
        }
      }

      km_sum <- plain_text(expect_out(output, "km_summary"))
      for (motif in c("N = 140", "Événements = 79",
                      "Taux événement = 56.4 %", "Test Log-rank",
                      "Chi² = 5.856", "p = 0.0535",
                      "Pas de différence significative entre groupes")) {
        if (!grepl(motif, km_sum, fixed = TRUE))
          stop("Résumé KM incomplet : ", motif)
      }
      km_interp <- plain_text(expect_out(output, "km_interpretation"))
      for (motif in c("Le taux de censure est de 43.6%.",
                      "Le taux de censure est raisonnable",
                      "ne diffèrent pas significativement")) {
        if (!grepl(motif, km_interp, fixed = TRUE))
          stop("Interprétation KM incomplète : ", motif)
      }

      km_plot <- as.character(expect_out(output, "km_plot", "json"))
      for (motif in c("Courbe de Kaplan-Meier", "Probabilité de survie S(t)",
                      "Temps (duree)", "Est", "Nord", "Sud")) {
        if (!grepl(motif, km_plot, fixed = TRUE))
          stop("Graphique KM incomplet : ", motif)
      }

      med <- plain_text(expect_out(output, "median_survival_cards"))
      for (motif in c("Est", "43.8", "IC95 [28.5 – NR]",
                      "Nord", "21.8", "IC95 [7.5 – 53.2]",
                      "Sud", "45", "IC95 [25.3 – 60]")) {
        if (!grepl(motif, med, fixed = TRUE))
          stop("Cartes de médiane incomplètes : ", motif)
      }

      life_tbl <- as.character(expect_out(output, "life_table", "json"))
      for (col in c("Strate", "Temps", "N à risque", "Événements",
                    "Censurés", "S(t)", "IC bas", "IC haut", "H(t)")) {
        if (!grepl(col, life_tbl, fixed = TRUE))
          stop("Table de vie incomplète : ", col)
      }
      if (!grepl('"serverSide":true', life_tbl, fixed = TRUE))
        stop("Table de vie attendue en pagination serveur")

      # ── Cox : coefficients, performance et PH ─────────────────────────
      cox <- cox_res()
      if (is.null(cox)) stop("Résultats Cox vides")
      expect_tidy(cox$tidy, tidy_grp, "Cox groupé")
      if (!identical(cox$tidy$term, c("age", "sexeM")))
        stop("Termes du modèle Cox inattendus : ",
             paste(cox$tidy$term, collapse = "/"))
      if (abs(cox$concordance - round(sum_grp$concordance["C"], 4)) > 1e-9 ||
          abs(cox$r2_n - round(sum_grp$rsq["rsq"], 4)) > 1e-9)
        stop("Performance Cox incohérente")
      if (abs(cox$logtest - round(sum_grp$logtest["pvalue"], 4)) > 1e-12 ||
          abs(cox$waldtest - round(sum_grp$waldtest["pvalue"], 4)) > 1e-12 ||
          abs(cox$sctest - round(sum_grp$sctest["pvalue"], 4)) > 1e-12)
        stop("Tests globaux du Cox incohérents")

      cox_tbl <- as.character(expect_out(output, "cox_table", "json"))
      for (col in c("term", "estimate", "std.error", "statistic", "p.value",
                    "conf.low", "conf.high", "Sig")) {
        if (!grepl(col, cox_tbl, fixed = TRUE))
          stop("Table Cox incomplète : ", col)
      }
      cox_forest <- as.character(expect_out(output, "cox_forest", "json"))
      for (motif in c("Forest plot — Modèle de Cox",
                      "Hazard Ratio (HR) — Échelle logarithmique",
                      "age", "sexeM")) {
        if (!grepl(motif, cox_forest, fixed = TRUE))
          stop("Forest plot incomplet : ", motif)
      }

      model_sum <- plain_text(expect_out(output, "cox_model_summary"))
      for (motif in c("C-index (concordance)", "0.6313",
                      "Discrimination modeste", "Nagelkerke R²", "0.0987",
                      "Variables significatives", "2/2",
                      "LRT p = 7e-04", "Wald p = 8e-04",
                      "Score p = 6e-04")) {
        if (!grepl(motif, model_sum, fixed = TRUE))
          stop("Synthèse du modèle incomplète : ", motif)
      }

      if (!isTRUE(all.equal(cox$ph_test$table, ph_grp$table,
                            tolerance = 1e-10)))
        stop("Table de Schoenfeld incohérente")
      ph_sum <- plain_text(expect_out(output, "ph_summary"))
      for (motif in c("Test de Schoenfeld", "age", "sexe", "GLOBAL",
                      "0.84", "Hypothèse PH respectée (p ≥ 0.05)",
                      "Le modèle de Cox est valide.")) {
        if (!grepl(motif, ph_sum, fixed = TRUE))
          stop("Synthèse PH incomplète : ", motif)
      }
      ph_plot <- as.character(expect_out(output, "ph_plot", "json"))
      for (motif in c("Test de Schoenfeld — Hypothèse des risques proportionnels",
                      "Seuil p=0.05", "-log10(p-valeur)")) {
        if (!grepl(motif, ph_plot, fixed = TRUE))
          stop("Graphique PH incomplet : ", motif)
      }

      # ── Diagnostics ─────────────────────────────────────────────────────
      expect_out(output, "schoenfeld_residuals")
      mart <- as.character(expect_out(output, "martingale_plot", "json"))
      if (!grepl("Résidus de Martingale vs Prédicteur linéaire", mart,
                 fixed = TRUE))
        stop("Graphique des résidus de Martingale incomplet")
      dev <- as.character(expect_out(output, "deviance_plot", "json"))
      for (motif in c("Résidus de Déviance (outliers: |r| > 2)",
                      "Observation")) {
        if (!grepl(motif, dev, fixed = TRUE))
          stop("Graphique des résidus de déviance incomplet : ", motif)
      }
      n_out <- sum(abs(resid_dev) > 2)
      diag_sum <- plain_text(expect_out(output, "diagnostics_summary"))
      for (motif in c(paste0(n_out, " observations (",
                             round(n_out / length(resid_dev) * 100, 1),
                             "%) avec résidu de déviance > 2."),
                      "Peu d'outliers")) {
        if (!grepl(motif, diag_sum, fixed = TRUE))
          stop("Synthèse diagnostique incomplète : ", motif, " | ", diag_sum)
      }
      if (n_out != 6) stop("Six outliers attendus, obtenu ", n_out)

      # ── Exports réels ───────────────────────────────────────────────────
      km_csv <- utils::read.csv(
        expect_out(output, "dl_km_csv", "character"),
        check.names = FALSE
      )
      expect_tidy(km_csv, broom::tidy(fit_grp), "Export CSV KM")
      if (nrow(km_csv) != nrow(broom::tidy(fit_grp)))
        stop("Nombre de lignes du CSV KM incohérent")
      if (!identical(km_csv$strata, broom::tidy(fit_grp)$strata))
        stop("Strates du CSV KM incohérentes")

      cox_csv <- utils::read.csv(
        expect_out(output, "dl_cox_csv", "character"),
        check.names = FALSE
      )
      expect_tidy(cox_csv, tidy_grp, "Export CSV Cox")

      p_png <- expect_out(output, "dl_km_png", "character")
      if (!file.exists(p_png) || file.size(p_png) < 1000)
        stop("Export PNG KM absent ou trop petit")
      unlink(p_png)

      p_xlsx <- expect_out(output, "dl_excel", "character")
      sheets <- openxlsx::getSheetNames(p_xlsx)
      if (!identical(sheets, c("Table de vie", "Resume KM", "Cox HR",
                               "Cox Perf", "Test PH")))
        stop("Feuilles Excel inattendues : ", paste(sheets, collapse = ", "))
      resume <- readxl::read_xlsx(p_xlsx, sheet = "Resume KM")
      if (resume$N != 140 || resume$Evenements != 79 ||
          abs(resume$Logrank_p - p_lr) > 1e-12)
        stop("Feuille Resume KM incohérente")
      perf <- readxl::read_xlsx(p_xlsx, sheet = "Cox Perf")
      if (abs(perf$Concordance - round(sum_grp$concordance["C"], 4)) > 1e-9 ||
          abs(perf$R2 - round(sum_grp$rsq["rsq"], 4)) > 1e-9 ||
          abs(perf$LRT_p - round(sum_grp$logtest["pvalue"], 4)) > 1e-12)
        stop("Feuille Cox Perf incohérente")
      test_ph <- readxl::read_xlsx(p_xlsx, sheet = "Test PH")
      if (!identical(test_ph$Variable, c("age", "sexe", "GLOBAL")))
        stop("Feuille Test PH incohérente")

      cat("KM groupé         : 140 sujets | 79 événements | 43.6 % censure\n")
      cat("log-rank          : chi² 5.856 | p 0.0535 | non significatif\n")
      cat("Cox               : C-index 0.6313 | R² 0.0987 | PH p 0.84\n")
      cat("exports           : CSV KM 111 lignes | CSV Cox 2 lignes | 5 feuilles\n")
    }
  )

  # ── Scénario B : KM global sans groupe, Cox à une covariable ──────────
  shiny::testServer(
    survieServer,
    args = list(
      df_f = shiny::reactive(d),
      map_cols = shiny::reactive(list()),
      lang = shiny::reactive("fr")
    ),
    {
      session$setInputs(
        time_var = "duree",
        event_var = "deces",
        group_var = "",
        cox_covars = "age",
        run_km = 1,
        run_cox = 1
      )
      session$flushReact()

      km <- km_res()
      if (is.null(km)) stop("Résultats KM globaux vides")
      if (!is.null(km$lr_p) || !is.null(km$lr_chi2))
        stop("Log-rank inattendu sans variable de groupe (p=",
             paste(km$lr_p, collapse = "/"), ", chi2=",
             paste(km$lr_chi2, collapse = "/"), ")")
      if (is.matrix(km$summary))
        stop("Résumé KM global attendu sous forme de vecteur")
      sm_exp <- summary(fit_glob)$table
      for (col in c("records", "events", "median", "0.95LCL", "0.95UCL")) {
        if (!same_num(km$summary[col], sm_exp[col]))
          stop("Résumé KM global incohérent : ", col)
      }

      km_sum <- plain_text(expect_out(output, "km_summary"))
      for (motif in c("N = 140", "Événements = 79",
                      "Taux événement = 56.4 %")) {
        if (!grepl(motif, km_sum, fixed = TRUE))
          stop("Résumé KM global incomplet : ", motif)
      }
      if (grepl("Test Log-rank", km_sum, fixed = TRUE))
        stop("Log-rank affiché sans variable de groupe")
      km_interp <- plain_text(expect_out(output, "km_interpretation"))
      if (!grepl("Le taux de censure est de 43.6%.", km_interp, fixed = TRUE) ||
          grepl("diffèrent", km_interp, fixed = TRUE))
        stop("Interprétation KM globale incohérente")

      med <- plain_text(expect_out(output, "median_survival_cards"))
      for (motif in c("Survie médiane", "36.1", "IC95 [25.3 – 53.2]")) {
        if (!grepl(motif, med, fixed = TRUE))
          stop("Carte de médiane globale incomplète : ", motif)
      }

      cox <- cox_res()
      if (is.null(cox)) stop("Résultats Cox globaux vides")
      expect_tidy(cox$tidy, tidy_glob, "Cox global")
      if (!identical(cox$tidy$term, "age"))
        stop("Terme du Cox global inattendu")
      if (abs(cox$concordance - round(sum_glob$concordance["C"], 4)) > 1e-9 ||
          abs(cox$r2_n - round(sum_glob$rsq["rsq"], 4)) > 1e-9 ||
          abs(cox$logtest - round(sum_glob$logtest["pvalue"], 4)) > 1e-12)
        stop("Performance du Cox global incohérente")
      if (!isTRUE(all.equal(cox$ph_test$table, ph_glob$table,
                            tolerance = 1e-10)))
        stop("Table PH globale incohérente")

      model_sum <- plain_text(expect_out(output, "cox_model_summary"))
      for (motif in c("C-index (concordance)", "0.6128",
                      "Nagelkerke R²", "0.0651", "1/1",
                      "LRT p = 0.0021")) {
        if (!grepl(motif, model_sum, fixed = TRUE))
          stop("Synthèse du Cox global incomplète : ", motif)
      }
      ph_sum <- plain_text(expect_out(output, "ph_summary"))
      for (motif in c("GLOBAL", "0.537", "Hypothèse PH respectée (p ≥ 0.05)")) {
        if (!grepl(motif, ph_sum, fixed = TRUE))
          stop("Synthèse PH globale incomplète : ", motif)
      }

      km_csv <- utils::read.csv(
        expect_out(output, "dl_km_csv", "character"),
        check.names = FALSE
      )
      expect_tidy(km_csv, broom::tidy(fit_glob), "Export CSV KM global")
      cox_csv <- utils::read.csv(
        expect_out(output, "dl_cox_csv", "character"),
        check.names = FALSE
      )
      expect_tidy(cox_csv, tidy_glob, "Export CSV Cox global")

      p_xlsx <- expect_out(output, "dl_excel", "character")
      sheets <- openxlsx::getSheetNames(p_xlsx)
      if (!identical(sheets, c("Table de vie", "Resume KM", "Cox HR",
                               "Cox Perf", "Test PH")))
        stop("Feuilles Excel globales inattendues : ",
             paste(sheets, collapse = ", "))
      cox_hr <- readxl::read_xlsx(p_xlsx, sheet = "Cox HR")
      if (nrow(cox_hr) != 1 || cox_hr$term != "age")
        stop("Feuille Cox HR globale incohérente")
      test_ph <- readxl::read_xlsx(p_xlsx, sheet = "Test PH")
      if (!identical(test_ph$Variable, c("age", "GLOBAL")))
        stop("Feuille Test PH globale incohérente")

      cat("KM global         : médiane 36.1 | IC95 [25.3 – 53.2] | sans log-rank\n")
      cat("Cox global        : age seul | C-index 0.6128 | PH p 0.537\n")
      cat("exports globaux   : CSV | Excel | 5 feuilles\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_SURVIE_FAIL:", conditionMessage(e), "\n")
  if (!is.null(conditionCall(e))) print(conditionCall(e))
  FALSE
})

if (ok) {
  cat("CHECK_MOD_SURVIE_OK | 24 IDs UI, 19 sorties, 2 scénarios\n")
} else {
  quit(status = 1)
}
