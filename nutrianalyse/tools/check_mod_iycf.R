#!/usr/bin/env Rscript
# Vérifie le module IYCF en isolation et recalcule ses moteurs :
# indicateurs par tranche d'âge, IC de Wilson, écarts aux cibles, verdict
# (score + IC simulé), stratification, équité, rounds, qualité, profil d'âge,
# table enfants, masquage des petits effectifs et exports réels.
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

plain_text <- function(x) {
  if (is.null(x)) return("")
  txt <- paste(as.character(x), collapse = "")
  txt <- gsub("<[^>]+>", " ", txt)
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
# Métadonnées du référentiel IYCF (âges, cibles, types, domaines) recopiées
# depuis les définitions OMS/UNICEF pour ne pas dépendre du module testé.
IYCF_REF <- list(
  ebf = list(short = "EBF", age = c(0, 5), target = 50, type = "protective",
             domain = "Allaitement"),
  cbf = list(short = "CBF", age = c(12, 23), target = 80, type = "protective",
             domain = "Allaitement"),
  eibf = list(short = "EIBF", age = c(0, 23), target = 70, type = "protective",
              domain = "Allaitement"),
  isf = list(short = "ISF", age = c(6, 8), target = 80, type = "protective",
             domain = "Alimentation"),
  mdd = list(short = "MDD", age = c(6, 23), target = 50, type = "protective",
             domain = "Alimentation"),
  mmf = list(short = "MMF", age = c(6, 23), target = 70, type = "protective",
             domain = "Alimentation"),
  mad = list(short = "MAD", age = c(6, 23), target = 30, type = "protective",
             domain = "Alimentation"),
  iron = list(short = "Fer", age = c(6, 23), target = 50, type = "protective",
              domain = "Alimentation"),
  vita = list(short = "Vit A", age = c(6, 59), target = 80, type = "protective",
              domain = "Contexte"),
  anc4 = list(short = "ANC4+", age = c(0, 59), target = 80, type = "protective",
              domain = "Contexte"),
  bottle = list(short = "Biberon", age = c(0, 23), target = NA_real_,
                type = "risk", domain = "Risques"),
  sweet = list(short = "Sucrées", age = c(6, 23), target = NA_real_,
               type = "risk", domain = "Risques"),
  upt = list(short = "Ultra-transformés", age = c(6, 23), target = NA_real_,
             type = "risk", domain = "Risques"),
  zvf = list(short = "Zéro LF", age = c(6, 23), target = NA_real_,
             type = "risk", domain = "Risques")
)

IYCF_COLS <- c(
  ebf = "ebf", cbf = "cbf", eibf = "eibf", isf = "isf", mdd = "mdd",
  mmf = "mmf", mad = "mad", iron = "fer", vita = "vit_a", anc4 = "cpn4",
  bottle = "biberon", sweet = "boisson_sucree", upt = "ultra_transforme",
  zvf = "zero_legume_fruit"
)

ref_bin <- function(x) {
  xs <- tolower(trimws(as.character(x)))
  miss <- is.na(x) |
    xs %in% c("", "na", "n/a", "nr", "inconnu", "manquant", "999", "99")
  pos_set <- c("oui", "yes", "1", "true", "vrai", "y", "positif", "positive",
               "atteint", "present")
  neg_set <- c("non", "no", "0", "false", "faux", "n", "negatif", "negative",
               "absent", "aucun", "none")
  known <- !miss & (xs %in% pos_set | xs %in% neg_set)
  list(pos = known & xs %in% pos_set, known = known)
}

ref_wilson_pct <- function(k, n, conf = 0.95) {
  if (is.na(n) || n <= 0) return(c(NA_real_, NA_real_))
  z <- stats::qnorm(1 - (1 - conf) / 2)
  p <- k / n
  denom <- 1 + z^2 / n
  centre <- (p + z^2 / (2 * n)) / denom
  marge <- z * sqrt((p * (1 - p) + z^2 / (4 * n)) / n) / denom
  c(max(0, centre - marge) * 100, min(1, centre + marge) * 100)
}

ref_indicator <- function(d, age, key) {
  meta <- IYCF_REF[[key]]
  eligible <- !is.na(age) & age >= meta$age[1] & age <= meta$age[2]
  bin <- ref_bin(d[[IYCF_COLS[[key]]]])
  valid <- bin$known & eligible
  n <- sum(valid)
  k <- sum(valid & bin$pos)
  n_elig <- sum(eligible)
  pct <- if (n > 0) round(k / n * 100, 2) else NA_real_
  ci <- ref_wilson_pct(k, n)
  se <- if (n > 0) round(sqrt((k / n) * (1 - k / n) / n) * 100, 2) else NA_real_
  list(
    key = key, n = n, k = k, n_elig = n_elig, pct = pct,
    ci_lo = round(ci[1], 1), ci_hi = round(ci[2], 1), se = se,
    manquants = n_elig - n,
    completude = if (n_elig > 0) round(n / n_elig * 100, 1) else NA_real_,
    valid = valid, pos = valid & bin$pos, eligible = eligible,
    target = meta$target, type = meta$type, domain = meta$domain,
    short = meta$short
  )
}

ref_summary <- function(d, age) {
  lapply(names(IYCF_REF), function(k) ref_indicator(d, age, k))
}

ref_gap <- function(rs) {
  out <- do.call(rbind, lapply(rs, function(r) {
    gap <- if (is.na(r$target) || is.na(r$pct)) NA_real_ else round(r$pct - r$target, 1)
    statut <- if (r$type == "risk") "À surveiller" else if (is.na(gap)) "Non évalué" else if (gap >= 0) "Atteint" else "Non atteint"
    taux <- if (r$type == "protective" && !is.na(r$target) && !is.na(r$pct) &&
                r$target > 0) round(pmin(100, r$pct / r$target * 100), 1) else NA_real_
    priorite <- if (r$type == "risk") "Surveillance" else if (is.na(gap)) "Non évaluée" else if (gap >= 0) "Atteint" else if (gap <= -20) "Haute" else if (gap <= -10) "Moyenne" else "Modérée"
    data.frame(key = r$key, target = r$target, gap = gap, statut = statut,
               taux = taux, priorite = priorite, stringsAsFactors = FALSE)
  }))
  out[match(names(IYCF_REF), out$key), , drop = FALSE]
}

ref_group <- function(pos, valid, group) {
  group <- as.character(group)
  vals <- sort(unique(group[!is.na(group)]))
  out <- lapply(vals, function(g) {
    v <- valid & !is.na(group) & group == g
    if (!any(v)) return(NULL)
    n <- sum(v)
    k <- sum(v & pos)
    ci <- ref_wilson_pct(k, n)
    data.frame(
      group = g, n = n, k = k, pct = round(k / n * 100, 2),
      ci_lo = round(ci[1], 1), ci_hi = round(ci[2], 1),
      stringsAsFactors = FALSE
    )
  })
  out <- Filter(Negate(is.null), out)
  if (length(out) == 0) return(data.frame())
  do.call(rbind, out)
}

ref_assoc <- function(pos, valid, group) {
  group <- as.character(group)
  cls <- ifelse(valid & !is.na(group), ifelse(pos, "Atteint", "Non atteint"),
                NA_character_)
  ok <- !is.na(cls) & !is.na(group)
  tab <- table(group[ok], cls[ok])
  if (nrow(tab) < 2 || ncol(tab) < 2) {
    return(list(p = NA_real_, V = NA_real_, n = sum(ok)))
  }
  p <- suppressWarnings(stats::chisq.test(tab)$p.value)
  chi <- suppressWarnings(as.numeric(stats::chisq.test(tab, correct = FALSE)$statistic))
  V <- sqrt(chi / (sum(tab) * (min(dim(tab)) - 1)))
  list(p = p, V = V, n = sum(ok))
}

# ── Données : 240 enfants, 3 régions, 3 rounds, plan de sondage ──────────────
set.seed(20261209)
n <- 240
age0 <- rep(0:59, length.out = n)
region0 <- rep(c("Nord", "Centre", "Sud"), length.out = n)
round0 <- rep(c("R1", "R2", "R3"), length.out = n)
cluster0 <- rep(1:24, each = 10)
ord <- sample(n)
age <- age0[ord]
region <- region0[ord]
survey_round <- round0[ord]
cluster <- cluster0[ord]
age[c(11, 57)] <- NA
age[123] <- 61

mk <- function(p) ifelse(stats::runif(n) < p, "oui", "non")
base_prev <- function(nord, centre, sud) {
  ifelse(region == "Nord", nord, ifelse(region == "Centre", centre, sud))
}
round_shift <- ifelse(survey_round == "R1", -0.05,
                      ifelse(survey_round == "R2", 0, 0.05))

d <- data.frame(
  child_id = sprintf("C%03d", seq_len(n)),
  age_mois = age,
  region = region,
  child_sex = rep(c("M", "F"), length.out = n),
  survey_round = survey_round,
  cluster = cluster,
  poids_echantillon = round(stats::runif(n, 0.6, 1.8), 2),
  stringsAsFactors = FALSE
)
d$ebf <- mk(0.55)
d$cbf <- mk(0.75)
d$eibf <- mk(pmin(0.95, pmax(0.05,
  base_prev(0.42, 0.55, 0.68) + round_shift)))
d$isf <- mk(0.72)
d$mdd <- mk(pmin(0.95, pmax(0.05,
  base_prev(0.38, 0.50, 0.62) + round_shift)))
d$mmf <- mk(0.66)
d$mad <- ifelse(stats::runif(n) < 0.85,
                ifelse(d$mdd == "oui" & d$mmf == "oui", "oui", "non"),
                mk(0.5))
d$fer <- mk(0.52)
d$vit_a <- mk(0.78)
d$cpn4 <- mk(0.72)
d$biberon <- mk(0.28)
d$boisson_sucree <- mk(0.33)
d$ultra_transforme <- mk(0.36)
d$zero_legume_fruit <- mk(0.41)

# Quelques valeurs manquantes par indicateur pour éprouver la complétude.
for (col in unname(IYCF_COLS)) {
  d[[col]][sample(n, 6)] <- NA
}

mapping_inputs <- list(
  iycf_age = "age_mois", iycf_ebf = "ebf", iycf_cbf = "cbf",
  iycf_eibf = "eibf", iycf_isf = "isf", iycf_mdd = "mdd", iycf_mmf = "mmf",
  iycf_mad = "mad", iycf_iron = "fer", iycf_vita = "vit_a", iycf_anc = "cpn4",
  iycf_bottle = "biberon", iycf_sweet = "boisson_sucree",
  iycf_upt = "ultra_transforme", iycf_zvf = "zero_legume_fruit",
  iycf_cluster = "cluster", iycf_strata = "region",
  iycf_weights = "poids_echantillon"
)

html <- as.character(mod_iycf_ui("iycf"))
ids <- c(
  "iycf_age_ui", "iycf_bfstatus_ui", "iycf_use_design", "iycf_ebf_ui",
  "iycf_cbf_ui", "iycf_eibf_ui", "iycf_isf_ui", "iycf_mdd_ui",
  "iycf_mmf_ui", "iycf_mad_ui", "iycf_iron_ui", "iycf_bottle_ui",
  "iycf_sweet_ui", "iycf_upt_ui", "iycf_zvf_ui", "iycf_vita_ui",
  "iycf_anc_ui", "iycf_cluster_ui", "iycf_strata_ui", "iycf_weights_ui",
  "iycf_stratvar_ui", "iycf_equity_var_ui", "iycf_focus_ui",
  "run_iycf", "iycf_tabs", "iycf_verdict", "iycf_kpi", "iycf_gauge",
  "iycf_summary_table", "iycf_quality_summary", "iycf_child_table",
  "iycf_dl_xlsx", "iycf_export_info", "iycf_dashboard_plot",
  "iycf_bf_cascade_plot", "iycf_diet_plot", "iycf_risk_plot",
  "iycf_gap_plot", "iycf_strat_plot", "iycf_rounds_plot",
  "iycf_equity_plot", "iycf_age_plot", "iycf_mapping_table",
  "iycf_dl_csv_summary", "iycf_dl_csv_child"
)
for (id in ids) {
  if (!grepl(paste0('id="iycf-', id, '"'), html, fixed = TRUE)) {
    cat("MOD_IYCF_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_IYCF_UI_OK |", length(ids), "IDs namespacés\n")

checked <- new.env(parent = emptyenv())
checked$n <- 0L

# ── SCÉNARIO A : toutes les analyses, sans design ───────────────────────────
ok <- tryCatch({
  shiny::testServer(
    mod_iycf_server,
    args = list(df_f = shiny::reactive(d)),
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

      do.call(session$setInputs, c(mapping_inputs, list(
        iycf_use_design = FALSE,
        iycf_stratvar = "region",
        iycf_equity_var = "region",
        run_iycf = 1
      )))
      session$setInputs(iycf_focus = "mdd")
      session$flushReact()

      r <- iycf_res()
      ok_true(!is.null(r), "Résultats IYCF vides")
      ok_true(is.null(r$error), paste("Erreur IYCF :", r$error %||% ""))
      ok_true(r$n_indicators == length(IYCF_REF),
              paste("Indicateurs calculés :", r$n_indicators))
      ok_true(identical(r$age_col, "age_mois"), "Colonne d'âge incorrecte")
      ok_true(!isTRUE(r$design_info$enabled),
              "Le design ne doit pas être activé dans le scénario A")
      n_children <- sum(!is.na(d$age_mois) & d$age_mois >= 0 & d$age_mois <= 59)
      ok_true(identical(as.integer(r$n_children), as.integer(n_children)),
              "Nombre d'enfants 0–59 mois incorrect")

      # ── 1. Indicateurs et IC de Wilson ───────────────────────────────────
      refs <- ref_summary(d, d$age_mois)
      ref_df <- do.call(rbind, lapply(refs, function(x) {
        data.frame(key = x$key, stringsAsFactors = FALSE)
      }))
      sm <- r$summary
      ok_true(nrow(sm) == length(refs),
              paste("Lignes de synthèse :", nrow(sm)))
      ok_true(identical(sm$key, ref_df$key),
              "Ordre des indicateurs de synthèse incorrect")
      for (rk in refs) {
        row <- sm[sm$key == rk$key, ]
        ok_true(nrow(row) == 1, paste("Ligne absente :", rk$key))
        almost(c(row$N, row$Positifs, row$N_eligible, row$Manquants),
               c(rk$n, rk$k, rk$n_elig, rk$manquants), 1e-12,
               paste("Effectifs incorrects :", rk$key))
        almost(c(row$Prevalence, row$IC_inf, row$IC_sup, row$SE),
               c(rk$pct, rk$ci_lo, rk$ci_hi, rk$se), 1e-12,
               paste("Prévalence ou IC incorrects :", rk$key))
        almost(row$Taux_completude, rk$completude, 1e-12,
               paste("Complétude incorrecte :", rk$key))
        ok_true(identical(row$Sigle, rk$short),
                paste("Sigle incorrect :", rk$key))
        ok_true(identical(row$Type, rk$type),
                paste("Type incorrect :", rk$key))
        ok_true(identical(row$Methode, "Proportion simple"),
                paste("Méthode incorrecte :", rk$key))
        ok_true(identical(row$IC_methode, "Wilson"),
                paste("Méthode d'IC incorrecte :", rk$key))
      }

      # ── 2. Écarts aux cibles ────────────────────────────────────────────
      g <- iycf_gap_r()
      refg <- ref_gap(refs)
      ok_true(nrow(g) == nrow(refg), "Nombre de lignes d'écarts incorrect")
      almost(g$Gap, refg$gap, 1e-12, "Écarts aux cibles incorrects")
      ok_true(identical(g$Statut, refg$statut), "Statuts d'écart incorrects")
      almost(g$`Taux d'atteinte`, refg$taux, 1e-12,
             "Taux d'atteinte incorrects")
      ok_true(identical(g$Priorite, refg$priorite), "Priorités incorrectes")
      almost(g$Cible_OMS, refg$target, 1e-12, "Cibles incorrectes")

      # ── 3. Verdict et IC simulé ─────────────────────────────────────────
      v <- iycf_verdict_r()
      comp <- Filter(function(x) x$type == "protective" &&
                       !is.na(x$target) && !is.na(x$pct) && x$key != "anc4",
                     refs)
      comp_prevs <- vapply(comp, `[[`, numeric(1), "pct")
      comp_se <- vapply(comp, `[[`, numeric(1), "se")
      comp_targets <- vapply(comp, `[[`, numeric(1), "target")
      score <- round(mean(pmin(1, comp_prevs / comp_targets)) * 100, 1)
      set.seed(20261120)
      sims <- replicate(2000, {
        p <- comp_prevs / 100
        se <- comp_se / 100
        draw <- pmin(1, pmax(0, stats::rnorm(length(p), p, se)))
        mean(pmin(1, draw / (comp_targets / 100))) * 100
      })
      ci <- stats::quantile(sims, c(0.05, 0.95), na.rm = TRUE)
      below <- sum(comp_prevs < comp_targets)
      risks <- Filter(function(x) x$type == "risk" && !is.na(x$pct), refs)
      risk_burden <- if (length(risks) > 0)
        round(mean(vapply(risks, `[[`, numeric(1), "pct")), 1) else NA_real_

      almost(v$score, score, 1e-12, "Score du verdict incorrect")
      almost(c(v$ci_low, v$ci_high),
             c(round(ci[1], 1), round(ci[2], 1)), 1e-12,
             "IC simulé du verdict incorrect")
      ok_true(identical(v$below, as.integer(below)),
              "Nombre d'indicateurs sous la cible incorrect")
      ok_true(identical(v$n_prot, length(comp)),
              "Nombre d'indicateurs protecteurs incorrect")
      almost(v$risk_burden, risk_burden, 1e-12,
             "Charge des risques incorrecte")
      ok_true(identical(v$class,
                        if (score >= 85) "Sur la bonne voie" else if (score >= 70) "Proche des cibles" else if (score >= 55) "Sous les cibles" else "Écart critique"),
              "Classe du verdict incorrecte")
      ok_true(identical(v$badge, toupper(v$class)),
              "Badge du verdict incorrect")
      dom_ref <- do.call(rbind, lapply(sort(unique(vapply(comp, `[[`, character(1), "domain"))), function(dm) {
        z <- Filter(function(x) x$domain == dm, comp)
        prev <- vapply(z, `[[`, numeric(1), "pct")
        tgt <- vapply(z, `[[`, numeric(1), "target")
        data.frame(Domaine = dm, N = length(z),
                   Score = round(mean(pmin(1, prev / tgt)) * 100, 1),
                   Sous_cible = sum(prev < tgt), stringsAsFactors = FALSE)
      }))
      almost(v$domains$Score, dom_ref$Score, 1e-12,
             "Scores par domaine incorrects")
      ok_true(identical(v$domains$Sous_cible, as.integer(dom_ref$Sous_cible)),
              "Sous-cibles par domaine incorrectes")
      expect_contains(v$headline, sprintf("%.1f/100", score),
                      "Verdict : score absent du titre")
      expect_contains(v$headline, as.character(v$n_children),
                      "Verdict : nombre d'enfants absent")

      # ── 4. Stratification (MDD × région) ────────────────────────────────
      mdd_ref <- refs[[which(vapply(refs, `[[`, character(1), "key") == "mdd")]]
      s <- iycf_strat_r()
      ok_true(!is.null(s), "Stratification vide")
      ok_true(identical(s$key, "mdd") && identical(s$var, "region"),
              "Stratification : indicateur ou variable incorrects")
      f <- s$freq
      ref_f <- ref_group(mdd_ref$pos, mdd_ref$valid, d$region)
      ok_true(nrow(f) == nrow(ref_f), "Stratification : nombre de strates incorrect")
      almost(f$n, ref_f$n, 1e-12, "Stratification : effectifs incorrects")
      almost(f$k, ref_f$k, 1e-12, "Stratification : cas incorrects")
      almost(f$pct, ref_f$pct, 1e-12, "Stratification : prévalences incorrectes")
      almost(f$ci_lo, ref_f$ci_lo, 1e-12, "Stratification : IC bas incorrects")
      almost(f$ci_hi, ref_f$ci_hi, 1e-12, "Stratification : IC hauts incorrects")
      ta <- ref_assoc(mdd_ref$pos, mdd_ref$valid, d$region)
      tab <- table(d$region[mdd_ref$valid],
                   ifelse(mdd_ref$pos[mdd_ref$valid], "Atteint", "Non atteint"))
      ok_true(all(suppressWarnings(stats::chisq.test(tab)$expected) >= 5),
              "Stratification : effectifs attendus < 5, test non déterministe")
      almost(s$test$p, ta$p, 1e-12, "Stratification : p incorrecte")
      almost(s$test$V, ta$V, 1e-12, "Stratification : V de Cramér incorrect")
      ok_true(identical(s$test$n, as.integer(ta$n)),
              "Stratification : n du test incorrect")
      expect_contains(s$test$note, "indépendance",
                      "Stratification : méthode absente")

      # ── 5. Équité (13 indicateurs × région) ─────────────────────────────
      eq <- iycf_equity_r()
      ok_true(is.data.frame(eq) && nrow(eq) > 0, "Équité vide")
      eq_keys <- setdiff(names(IYCF_REF), c("anc4"))
      n_expected <- 0L
      for (rk in refs) {
        if (!rk$key %in% eq_keys) next
        rg <- ref_group(rk$pos, rk$valid, d$region)
        if (nrow(rg) == 0) next
        n_expected <- n_expected + nrow(rg)
        ta <- ref_assoc(rk$pos, rk$valid, d$region)
        for (i in seq_len(nrow(rg))) {
          row <- eq[eq$key == rk$key & eq$group == rg$group[i], ]
          ok_true(nrow(row) == 1,
                  paste("Équité : ligne absente", rk$key, rg$group[i]))
          almost(c(row$n, row$k, row$pct, row$ci_lo, row$ci_hi),
                 c(rg$n[i], rg$k[i], rg$pct[i], rg$ci_lo[i], rg$ci_hi[i]),
                 1e-12, paste("Équité : estimation incorrecte", rk$key, rg$group[i]))
          almost(row$Prevalence_globale, rk$pct, 1e-12,
                 paste("Équité : prévalence globale incorrecte", rk$key))
          almost(row$Ecart_pts,
                 round(rg$pct[i] - rk$pct, 1), 1e-12,
                 paste("Équité : écart incorrect", rk$key, rg$group[i]))
          # Le module bascule sur un chi² Monte-Carlo quand les effectifs
          # attendus sont < 5 : la p-value n'est alors pas déterministe.
          cls <- ifelse(rk$valid & !is.na(d$region),
                        ifelse(rk$pos, "Atteint", "Non atteint"), NA_character_)
          tab <- table(d$region[!is.na(cls)], cls[!is.na(cls)])
          expected <- suppressWarnings(stats::chisq.test(tab)$expected)
          if (all(expected >= 5)) {
            almost(row$p_value, ta$p, 1e-12,
                   paste("Équité : p incorrecte", rk$key))
          } else {
            ok_true(is.finite(row$p_value) && row$p_value >= 0 && row$p_value <= 1,
                    paste("Équité : p invalide", rk$key))
          }
        }
      }
      ok_true(nrow(eq) == n_expected,
              paste("Équité :", nrow(eq), "lignes (attendu", n_expected, ")"))

      # ── 6. Rounds (MDD × 3 vagues) ──────────────────────────────────────
      rt <- iycf_rounds_r()
      ok_true(!is.null(rt), "Rounds vides")
      ref_r <- ref_group(mdd_ref$pos, mdd_ref$valid, d$survey_round)
      ok_true(nrow(rt$summary) == nrow(ref_r),
              "Rounds : nombre de vagues incorrect")
      almost(rt$summary$n, ref_r$n, 1e-12, "Rounds : effectifs incorrects")
      almost(rt$summary$k, ref_r$k, 1e-12, "Rounds : cas incorrects")
      almost(rt$summary$pct, ref_r$pct, 1e-12,
             "Rounds : prévalences incorrectes")
      diff_ref <- round(ref_r$pct[nrow(ref_r)] - ref_r$pct[1], 1)
      p_first <- stats::prop.test(c(ref_r$k[1], ref_r$k[nrow(ref_r)]),
                                  c(ref_r$n[1], ref_r$n[nrow(ref_r)]),
                                  correct = FALSE)$p.value
      p_trend <- stats::prop.trend.test(ref_r$k, ref_r$n,
                                        score = seq_len(nrow(ref_r)))$p.value
      almost(rt$diff, diff_ref, 1e-12, "Rounds : écart incorrect")
      almost(rt$p_first_last, p_first, 1e-12,
             "Rounds : test premier/dernier incorrect")
      almost(rt$p_trend, p_trend, 1e-12, "Rounds : tendance incorrecte")
      ok_true(identical(rt$trend_method, "Cochran–Armitage (non pondéré)"),
              "Rounds : méthode de tendance incorrecte")

      # ── 7. Qualité des données ──────────────────────────────────────────
      q <- r$quality
      ok_true(!is.null(q) && !is.null(q$child) && !is.null(q$indicators),
              "Qualité vide")
      n_age_na <- sum(is.na(d$age_mois))
      n_age_out <- sum(!is.na(d$age_mois) &
                         (d$age_mois < 0 | d$age_mois > 59))
      n_small <- sum(vapply(refs, function(x) x$n > 0 && x$n < 30, logical(1)))
      score_q <- 100 - min(15, 3 * n_age_na) - min(10, 2 * n_age_out) -
        min(15, 2 * n_small)
      score_q <- max(0, round(score_q, 1))
      almost(q$score, score_q, 1e-12, "Score qualité incorrect")
      ok_true(identical(q$label,
                        if (score_q >= 85) "Qualité élevée" else if (score_q >= 70) "Qualité acceptable" else "Qualité à renforcer"),
              "Libellé qualité incorrect")
      ctrl <- q$child
      ok_true(any(ctrl$Contrôle == "Âge renseigné"), "Contrôle âge absent")
      almost(as.numeric(ctrl$Valeur[ctrl$Contrôle == "Âge renseigné"]),
             n - n_age_na, 1e-12, "Contrôle âge incorrect")
      ok_true(any(ctrl$Contrôle == "Âge dans 0–59 mois"),
              "Contrôle âge hors plage absent")
      almost(as.numeric(ctrl$Valeur[ctrl$Contrôle == "Âge dans 0–59 mois"]),
             sum(!is.na(d$age_mois) & d$age_mois >= 0 & d$age_mois <= 59),
             1e-12, "Contrôle âge 0–59 incorrect")
      ok_true(any(ctrl$Contrôle == "Design de sondage" &
                    ctrl$Valeur == "Non utilisé"),
              "Contrôle design absent")
      ok_true(any(ctrl$Contrôle == "Indicateurs détectés"),
              "Contrôle des indicateurs absent")
      almost(as.numeric(ctrl$Valeur[ctrl$Contrôle == "Indicateurs détectés"]),
             length(IYCF_REF), 1e-12, "Nombre d'indicateurs détectés incorrect")
      qi <- q$indicators
      ok_true(nrow(qi) == length(refs), "Qualité indicateurs : lignes incorrectes")
      small_ref <- vapply(refs, function(x) x$n > 0 && x$n < 30, logical(1))
      presque <- ifelse(small_ref, "Petit effectif",
                        ifelse(!is.na(vapply(refs, `[[`, numeric(1), "completude")) &
                                 vapply(refs, `[[`, numeric(1), "completude") < 70,
                               "Complétude faible",
                               ifelse(is.na(vapply(refs, `[[`, numeric(1), "pct")),
                                      "Non évaluable", "Acceptable")))
      ok_true(identical(qi$Statut, presque),
              "Statuts de qualité des indicateurs incorrects")

      # ── 8. Profil par âge (MDD) ─────────────────────────────────────────
      ap <- r$age_profile
      ok_true(is.data.frame(ap) && nrow(ap) > 0, "Profil par âge vide")
      ap_mdd <- ap[ap$key == "mdd", ]
      grp <- cut(d$age_mois, breaks = c(-Inf, 5, 8, 11, 17, 23, 59),
                 labels = c("0–5", "6–8", "9–11", "12–17", "18–23", "24–59"),
                 right = TRUE, include.lowest = TRUE)
      bands <- levels(grp)
      n_band <- 0L
      for (b in bands) {
        valid <- mdd_ref$valid & !is.na(grp) & grp == b
        if (!any(valid)) next
        n_band <- n_band + 1L
        nb <- sum(valid)
        kb <- sum(valid & mdd_ref$pos)
        ci_b <- ref_wilson_pct(kb, nb)
        row <- ap_mdd[as.character(ap_mdd$Groupe_age) == b, ]
        ok_true(nrow(row) == 1, paste("Profil âge : bande absente", b))
        almost(c(row$N, row$Positifs, row$Prevalence, row$IC_inf, row$IC_sup),
               c(nb, kb, round(kb / nb * 100, 2), round(ci_b[1], 1),
                 round(ci_b[2], 1)), 1e-12,
               paste("Profil âge : estimations incorrectes", b))
      }
      ok_true(nrow(ap_mdd) == n_band,
              paste("Profil âge :", nrow(ap_mdd), "bandes (attendu", n_band, ")"))

      # ── 9. Table enfants ────────────────────────────────────────────────
      child <- iycf_child_r()
      ok_true(!is.null(child) && nrow(child) == n,
              paste("Table enfants :", nrow(child), "lignes"))
      ok_true(all(c("Age_mois", "Groupe_age") %in% names(child)),
              "Table enfants : colonnes d'âge absentes")
      almost(child$Age_mois, d$age_mois, 1e-12,
             "Table enfants : âges incorrects")
      ok_true(identical(as.character(child$Groupe_age),
                        as.character(cut(d$age_mois,
                                         breaks = c(-Inf, 5, 8, 11, 17, 23, 59),
                                         labels = c("0–5", "6–8", "9–11",
                                                    "12–17", "18–23", "24–59"),
                                         right = TRUE, include.lowest = TRUE))),
              "Table enfants : groupes d'âge incorrects")
      for (rk in refs) {
        col <- IYCF_REF[[rk$key]]$short
        ok_true(col %in% names(child),
                paste("Table enfants : colonne absente", col))
        expected <- rep(NA_character_, n)
        expected[rk$valid] <- ifelse(rk$pos[rk$valid], "Oui", "Non")
        ok_true(identical(unname(child[[col]]), expected),
                paste("Table enfants : valeurs incorrectes", col))
      }

      # ── 10. Sorties UI ─────────────────────────────────────────────────
      out_ids <- c(
        "iycf_kpi", "iycf_verdict", "iycf_gauge", "iycf_summary_table",
        "iycf_reading_synth", "iycf_dashboard_plot", "iycf_reading_dash",
        "iycf_bf_cascade_plot", "iycf_reading_bf", "iycf_diet_plot",
        "iycf_reading_diet", "iycf_risk_plot", "iycf_reading_risks",
        "iycf_gap_plot", "iycf_gap_table", "iycf_reading_gaps",
        "iycf_strat_plot", "iycf_strat_table", "iycf_strat_test_out",
        "iycf_reading_strat", "iycf_rounds_plot", "iycf_rounds_table",
        "iycf_reading_rounds", "iycf_quality_summary", "iycf_quality_controls",
        "iycf_quality_indicators", "iycf_mapping_table", "iycf_reading_quality",
        "iycf_age_plot", "iycf_age_table", "iycf_reading_age",
        "iycf_equity_plot", "iycf_equity_table", "iycf_reading_equity",
        "iycf_child_table", "iycf_export_info", "iycf_focus_ui"
      )
      for (nm in out_ids) expect_out(nm)

      # Colonnes DT vérifiées par schéma, jamais par valeur de cellule.
      expect_columns <- function(name, cols) {
        got <- dt_columns(expect_out(name, "json"))
        missing <- setdiff(cols, got)
        if (length(missing) > 0) {
          stop("Colonnes manquantes pour ", name, " : ",
               paste(missing, collapse = ", "))
        }
      }
      expect_columns("iycf_summary_table",
                     c("Indicateur", "N", "Positifs", "Prévalence (%)",
                       "IC 95% inf", "IC 95% sup", "Cible OMS (%)",
                       "Écart (pts)", "Statut"))
      expect_columns("iycf_gap_table",
                     c("Indicateur", "Prévalence (%)", "IC inf", "IC sup",
                       "Cible (%)", "Écart (pts)", "Statut"))
      expect_columns("iycf_strat_table",
                     c("Strate", "N", "Atteints", "Prévalence (%)"))
      expect_columns("iycf_rounds_table",
                     c("Round", "N", "Atteints", "Prévalence (%)",
                       "IC inf", "IC sup"))
      expect_columns("iycf_quality_controls",
                     c("Contrôle", "Valeur", "Statut", "Commentaire"))
      expect_columns("iycf_quality_indicators",
                     c("Indicateur", "Sigle", "N_eligible", "N", "Manquants",
                       "Completude", "Statut"))
      expect_columns("iycf_mapping_table",
                     c("key", "Sigle", "Indicateur", "Statut", "Colonne",
                       "N_connu", "N_eligible", "Evaluable"))
      expect_columns("iycf_age_table",
                     c("Indicateur", "Groupe_age", "N", "Positifs",
                       "Prevalence", "IC_inf", "IC_sup"))
      expect_columns("iycf_equity_table",
                     c("Indicateur", "group", "n", "k", "pct", "ci_lo",
                       "ci_hi", "Prevalence_globale", "Ecart_pts", "p_value"))
      expect_columns("iycf_child_table",
                     c("child_id", "age_mois", "Age_mois", "Groupe_age",
                       unname(vapply(IYCF_REF, `[[`, character(1), "short"))))

      txt_strat <- plain_text(expect_out("iycf_strat_test_out"))
      expect_contains(txt_strat, "V de Cramér",
                      "Test de strate : V absent")
      expect_contains(txt_strat, " n = ",
                      "Test de strate : effectif absent")
      expect_contains(txt_strat, "association",
                      "Test de strate : intitulé absent")
      txt_quality <- plain_text(expect_out("iycf_quality_summary"))
      expect_contains(txt_quality, "Qualité des données",
                      "Résumé qualité incomplet")
      expect_contains(txt_quality, as.character(q$score),
                      "Résumé qualité : score absent")
      txt_kpi <- plain_text(expect_out("iycf_kpi"))
      expect_contains(txt_kpi, "Diversité alimentaire minimale",
                      "KPI : indicateur de suivi absent")
      tr <- plotly_traces(expect_out("iycf_gauge", "json"))
      ok_true(length(tr) >= 1, "Jauge : aucune trace")

      # ── 11. Frames et exports réels ─────────────────────────────────────
      frames <- iycf_frames_r()
      sheet_ref <- c("Synthese", "Allaitement", "Alimentation", "Risques",
                     "Contexte maternel", "Ecarts cibles", "Par strate",
                     "Evolution", "Enfants", "Verdict", "Mapping",
                     "Qualite_controles", "Qualite_indicateurs", "Profil_age",
                     "Equite", "Definitions", "Methodologie")
      ok_true(all(sheet_ref %in% names(frames)),
              paste("Feuilles manquantes :",
                    paste(setdiff(sheet_ref, names(frames)), collapse = ", ")))
      syn <- frames$Synthese
      ok_true(nrow(syn) == length(refs), "Frame Synthèse : lignes incorrectes")
      almost(syn$`Prévalence (%)`,
             vapply(refs, `[[`, numeric(1), "pct"), 1e-12,
             "Frame Synthèse : prévalences incorrectes")
      almost(syn$`Écart (pts)`, refg$gap, 1e-12,
             "Frame Synthèse : écarts incorrects")
      enfants <- frames$Enfants
      ok_true(!is.null(enfants) && nrow(enfants) == n,
              "Frame Enfants : lignes incorrectes")
      verdict_frame <- frames$Verdict
      expect_contains(paste(verdict_frame$Contenu, collapse = " "),
                      sprintf("%.1f/100", score),
                      "Frame Verdict : score absent")

      p_xlsx <- expect_out("iycf_dl_xlsx", "character")
      ok_true(file.exists(p_xlsx), "Export Excel absent")
      sh <- openxlsx::getSheetNames(p_xlsx)
      ok_true(setequal(sh, names(frames)),
              paste("Feuilles Excel différentes :", paste(sh, collapse = ", ")))
      xl_syn <- openxlsx::read.xlsx(p_xlsx, sheet = "Synthese",
                                    check.names = FALSE)
      ok_true(nrow(xl_syn) == length(refs),
              "Excel Synthèse : lignes incorrectes")
      small_key <- vapply(refs, function(x) x$n > 0 && x$n < 30, logical(1))
      prev_col <- grep("Prévalence", names(xl_syn), value = TRUE)
      ok_true(length(prev_col) == 1,
              paste("Excel Synthèse : colonne de prévalence absente (",
                    paste(names(xl_syn), collapse = ", "), ")"))
      if (any(small_key)) {
        ok_true(any(grepl("n < 30", xl_syn$Diffusion)),
                "Excel : masquage n < 30 absent")
        almost(xl_syn[[prev_col]][small_key],
               rep(NA_real_, sum(small_key)), 1e-12,
               "Excel : prévalences des petits effectifs non masquées")
      }
      xl_children <- openxlsx::read.xlsx(p_xlsx, sheet = "Enfants",
                                         check.names = FALSE)
      ok_true(nrow(xl_children) == n, "Excel Enfants : lignes incorrectes")

      p_child <- expect_out("iycf_dl_csv_child", "character")
      ok_true(file.exists(p_child), "Export CSV enfants absent")
      child_csv <- utils::read.csv2(p_child, fileEncoding = "UTF-8",
                                    check.names = FALSE)
      ok_true(nrow(child_csv) == n,
              paste("CSV enfants :", nrow(child_csv), "lignes"))
      ok_true(all(unname(vapply(IYCF_REF, `[[`, character(1), "short")) %in%
                    names(child_csv)),
              "CSV enfants : colonnes d'indicateurs manquantes")

      p_sum <- expect_out("iycf_dl_csv_summary", "character")
      ok_true(file.exists(p_sum), "Export CSV synthèse absent")
      sum_csv <- utils::read.csv2(p_sum, fileEncoding = "UTF-8",
                                  check.names = FALSE)
      ok_true("Section" %in% names(sum_csv),
              "CSV synthèse : colonne Section absente")
      ok_true(all(c("Synthese", "Verdict", "Par strate", "Definitions") %in%
                    unique(sum_csv$Section)),
              "CSV synthèse : sections manquantes")
      syn_csv <- sum_csv[sum_csv$Section == "Synthese", ]
      ok_true(nrow(syn_csv) == length(refs),
              "CSV synthèse : lignes de la section Synthèse incorrectes")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_IYCF_FAIL [A]:", conditionMessage(e), "\n")
  if (!is.null(conditionCall(e))) print(conditionCall(e))
  FALSE
})

# ── SCÉNARIO B : plan de sondage (grappes, strates, poids) ───────────────────
if (ok) {
  ok <- tryCatch({
    shiny::testServer(
      mod_iycf_server,
      args = list(df_f = shiny::reactive(d)),
      {
        do.call(session$setInputs, c(mapping_inputs, list(
          iycf_use_design = TRUE,
          iycf_stratvar = "region",
          iycf_equity_var = "region",
          run_iycf = 1
        )))
        session$setInputs(iycf_focus = "mdd")
        session$flushReact()

        r <- iycf_res()
        ok_true(!is.null(r), "Scénario B : résultats vides")
        ok_true(isTRUE(r$design_info$enabled),
                "Scénario B : design non activé")
        ok_true(identical(r$design_info$method,
                          "Design-based (cluster/strates/poids)"),
                "Scénario B : méthode de design incorrecte")
        ok_true(identical(as.integer(r$design_info$n_design), as.integer(n)),
                "Scénario B : couverture du design incorrecte")
        ok_true(all(r$summary$Methode == "Design-based"),
                "Scénario B : méthodes d'estimation incorrectes")
        ok_true(identical(r$summary$IC_methode,
                          rep("svyciprop logit", nrow(r$summary))),
                "Scénario B : méthodes d'IC incorrectes")

        # Référence survey construite indépendamment.
        w_raw <- as.numeric(d$poids_echantillon)
        mean_w <- mean(w_raw)
        dd <- d
        dd$.cluster <- factor(as.character(dd$cluster))
        dd$.strata <- factor(as.character(dd$region))
        dd$.w <- w_raw / mean_w
        des <- survey::svydesign(ids = ~.cluster, strata = ~.strata,
                                 weights = ~.w, data = dd, nest = TRUE)
        options(survey.lonely.psu = "adjust")

        for (key in c("ebf", "mdd", "vita", "cbf")) {
          rk <- ref_indicator(d, d$age_mois, key)
          dd$.pos <- as.integer(rk$pos)
          dd$.valid <- as.integer(rk$valid)
          des_k <- survey::svydesign(ids = ~.cluster, strata = ~.strata,
                                     weights = ~.w, data = dd, nest = TRUE)
          sub <- subset(des_k, .valid == 1)
          m <- survey::svymean(~.pos, sub, na.rm = TRUE)
          p <- as.numeric(stats::coef(m))[1]
          se <- as.numeric(survey::SE(m))[1]
          ci <- as.numeric(stats::confint(
            survey::svyciprop(~.pos, sub, method = "logit")
          ))
          ref_deff <- if (is.finite(se) && se > 0 && p > 0 && p < 1)
            round((se^2) / (p * (1 - p) / nrow(sub$variables)), 2) else NA_real_
          row <- r$summary[r$summary$key == key, ]
          almost(c(row$Prevalence, row$IC_inf, row$IC_sup, row$SE),
                 c(round(p * 100, 2), round(max(0, ci[1]) * 100, 1),
                   round(min(1, ci[2]) * 100, 1), round(se * 100, 2)),
                 1e-10, paste("Scénario B : estimation design incorrecte", key))
          almost(c(row$N, row$Positifs, row$DEFF),
                 c(nrow(sub$variables),
                   sum(sub$variables$.pos, na.rm = TRUE), ref_deff),
                 1e-10, paste("Scénario B : effectifs/DEFF incorrects", key))
        }

        # Test d'association ajusté au design.
        mdd_ref <- ref_indicator(d, d$age_mois, "mdd")
        s <- iycf_strat_r()
        ok_true(!is.null(s), "Scénario B : stratification vide")
        ok_true(identical(s$test$method, "Design-based"),
                "Scénario B : test de strate non design-based")
        dd$.pos <- as.integer(mdd_ref$pos)
        dd$.valid <- as.integer(mdd_ref$valid & !is.na(d$region))
        dd$.grp <- factor(as.character(d$region))
        des_k <- survey::svydesign(ids = ~.cluster, strata = ~.strata,
                                   weights = ~.w, data = dd, nest = TRUE)
        sub <- subset(des_k, .valid == 1)
        ref_test <- survey::svychisq(~.pos + .grp, sub, statistic = "adjWald")
        almost(s$test$p, as.numeric(ref_test$p.value)[1], 1e-10,
               "Scénario B : p du test design incorrecte")
        ok_true(identical(as.integer(s$test$n),
                          as.integer(sum(dd$.valid))),
                "Scénario B : n du test design incorrect")

        # Tendance inter-rounds ajustée au design.
        rt <- iycf_rounds_r()
        ok_true(!is.null(rt), "Scénario B : rounds vides")
        ok_true(identical(rt$trend_method,
                          "svyglm quasi-binomial (design-based)"),
                paste("Scénario B : méthode de tendance incorrecte —",
                      rt$trend_method))
        ok_true(is.finite(rt$p_trend) && rt$p_trend >= 0 && rt$p_trend <= 1,
                "Scénario B : p de tendance invalide")
        ref_r <- ref_group(mdd_ref$pos, mdd_ref$valid, d$survey_round)
        almost(rt$summary$n, ref_r$n, 1e-12,
               "Scénario B : effectifs des rounds incorrects")
        almost(rt$summary$k, ref_r$k, 1e-12,
               "Scénario B : cas des rounds incorrects")

        expect_out <- function(name, classes = NULL) {
          val <- tryCatch(output[[name]], error = function(e) e)
          if (is.null(val) || inherits(val, "shiny.silent.error")) {
            stop("Scénario B : sortie vide ", name)
          }
          if (!is.null(classes) && !inherits(val, classes)) {
            stop("Scénario B : classe inattendue pour ", name)
          }
          checked$n <- checked$n + 1L
          invisible(val)
        }
        for (nm in c("iycf_kpi", "iycf_gauge", "iycf_quality_summary",
                     "iycf_quality_controls", "iycf_strat_table",
                     "iycf_rounds_table", "iycf_equity_table",
                     "iycf_export_info", "iycf_summary_table")) {
          expect_out(nm)
        }
        q <- r$quality
        ok_true(any(q$child$Contrôle == "Couverture du design de sondage"),
                "Scénario B : contrôle de couverture absent")
        almost(as.numeric(q$child$Valeur[q$child$Contrôle == "Couverture du design de sondage"]),
               n, 1e-12, "Scénario B : couverture incorrecte")
      }
    )
    TRUE
  }, error = function(e) {
    cat("MOD_IYCF_FAIL [B]:", conditionMessage(e), "\n")
    if (!is.null(conditionCall(e))) print(conditionCall(e))
    FALSE
  })
}

# ── SCÉNARIO C : garde-fous des moteurs purs ─────────────────────────────────
if (ok) {
  ok <- tryCatch({
    # Normalisation binaire.
    b <- iycf_binary(c("Oui", "NON", "", NA, "yes"))
    ok_true(identical(b$known, c(TRUE, TRUE, FALSE, FALSE, TRUE)),
            "iycf_binary : valeurs connues incorrectes")
    ok_true(identical(unname(b$pos), c(TRUE, FALSE, FALSE, FALSE, TRUE)),
            "iycf_binary : positifs incorrects")

    # Bornes d'âge.
    ages <- c(5, 6, 8, 23, 24, 59, 60)
    ok_true(identical(unname(iycf_eligible(ages, "ebf")),
                      c(TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE)),
            "iycf_eligible : EBF incorrect")
    ok_true(identical(unname(iycf_eligible(ages, "cbf")),
                      c(FALSE, FALSE, FALSE, TRUE, FALSE, FALSE, FALSE)),
            "iycf_eligible : CBF incorrect")
    ok_true(identical(unname(iycf_eligible(ages, "isf")),
                      c(FALSE, TRUE, TRUE, FALSE, FALSE, FALSE, FALSE)),
            "iycf_eligible : ISF incorrect")

    # Un seul indicateur détecté.
    d1 <- data.frame(age_mois = rep(0:59, 2),
                     ebf = rep(c("oui", "non"), 60),
                     stringsAsFactors = FALSE)
    r1 <- calc_iycf_indicators(d1, "age_mois", col_ebf = "ebf",
                               use_design = FALSE)
    ok_true(is.null(r1$error), "Moteur : erreur sur un cas simple")
    ok_true(r1$n_indicators == 1,
            paste("Moteur :", r1$n_indicators, "indicateur(s) détecté(s)"))
    ok_true(nrow(r1$summary) == 1 && r1$summary$key == "ebf",
            "Moteur : synthèse incorrecte sur un cas simple")
    tok <- ref_indicator(d1, d1$age_mois, "ebf")
    almost(c(r1$summary$N, r1$summary$Positifs, r1$summary$Prevalence),
           c(tok$n, tok$k, tok$pct), 1e-12,
           "Moteur : prévalence simple incorrecte")

    # Âge absent → erreur explicite, pas de résultat silencieux.
    d_noage <- d1
    names(d_noage)[names(d_noage) == "age_mois"] <- "valeur"
    r_noage <- calc_iycf_indicators(d_noage, col_age = "absente",
                                    col_ebf = "ebf", use_design = FALSE)
    ok_true(!is.null(r_noage$error), "Moteur : âge absent doit échouer")
    ok_true(r_noage$n_indicators == 0, "Moteur : âge absent doit être vide")

    # Aucun enfant dans la tranche cible → prévalence non évaluable.
    d2 <- data.frame(age_mois = rep(60, 30),
                     ebf = rep(c("oui", "non"), 15),
                     stringsAsFactors = FALSE)
    r2 <- calc_iycf_indicators(d2, "age_mois", col_ebf = "ebf",
                               use_design = FALSE)
    ok_true(r2$n_indicators == 1,
            "Moteur : l'indicateur reste détecté même sans enfant éligible")
    ok_true(r2$summary$N == 0 && is.na(r2$summary$Prevalence),
            "Moteur : prévalence non évaluable attendue")
    v2 <- calc_iycf_verdict(r2)
    ok_true(identical(v2$class, "Non évaluable"),
            "Moteur : verdict non évaluable attendu")
    ok_true(grepl("Aucun indicateur", v2$headline),
            "Moteur : message du verdict vide incorrect")

    # Écarts et moteurs auxiliaires sur entrées invalides.
    ok_true(nrow(calc_iycf_gap(NULL)) == 0,
            "Moteur : calc_iycf_gap(NULL) doit être vide")
    ok_true(is.null(calc_iycf_strat(r1, "inexistant", "region", d1)),
            "Moteur : indicateur inconnu doit renvoyer NULL")
    ok_true(is.null(calc_iycf_strat(r1, "ebf", "inexistant", d1)),
            "Moteur : variable de strate inconnue doit renvoyer NULL")
    ok_true(is.null(calc_iycf_rounds(r1, "ebf", "inexistant", d1)),
            "Moteur : variable de round inconnue doit renvoyer NULL")
    ok_true(nrow(calc_iycf_equity(r1, d1, "inexistant")) == 0,
            "Moteur : équité sans variable doit être vide")
    ok_true(is.null(build_iycf_child_table(d1, NULL)),
            "Moteur : table enfants vide sans résultat")

    # Un seul round → pas de test de tendance.
    d3 <- d1
    d3$round <- "R1"
    rr <- calc_iycf_rounds(r1, "ebf", "round", d3)
    ok_true(!is.null(rr) && is.na(rr$p_trend),
            "Moteur : un seul round ne doit pas produire de tendance")
    ok_true(identical(rr$trend_method, "Non calculable"),
            "Moteur : méthode de tendance à un round incorrecte")

    # Hétérogénéité : aucune colonne détectée hors âge.
    d4 <- data.frame(age_mois = rep(0:59, 2), stringsAsFactors = FALSE)
    r4 <- calc_iycf_indicators(d4, "age_mois", use_design = FALSE)
    ok_true(r4$n_indicators == 0,
            "Moteur : aucune colonne indicateur doit rester vide")
    ok_true(nrow(iycf_mapping_table(r4)) > 0,
            "Moteur : la table de mapping doit rester disponible")

    # Exports vides.
    ok_true(length(iycf_export_frames(NULL)) == 0,
            "Moteur : aucun frame d'export attendu")
    TRUE
  }, error = function(e) {
    cat("MOD_IYCF_FAIL [C]:", conditionMessage(e), "\n")
    if (!is.null(conditionCall(e))) print(conditionCall(e))
    FALSE
  })
}

if (ok) {
  cat("CHECK_MOD_IYCF_OK |", length(ids), "IDs UI,", checked$n,
      "sorties, 3 scénarios\n")
} else {
  quit(status = 1)
}
