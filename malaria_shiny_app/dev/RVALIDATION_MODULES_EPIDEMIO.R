# =============================================================================
# dev/RVALIDATION_MODULES_EPIDEMIO.R
# Validation des modules études épidémiologiques
# =============================================================================

cat("🔍 VALIDATION MODULES ÉPIDÉMIOLOGIQUES\n")
cat("=====================================\n\n")

# 1. Vérifier fonctions épidémio
cat("1. FONCTIONS ÉPIDÉMIOLOGIQUES\n")
.fonctions_requises <- c(
  "ic_wilson", "calculate_prevalence", "calculate_odds_ratio",
  "calculate_or_multivariate", "calculate_mcnemar", "compute_roc_auc",
  "fisher_exact", "calculate_evalue", "calculate_par", "calculate_nnt",
  "simulate_cas_temoin", "simulate_transversale", "simulate_longitudinale",
  "calculate_incidence_rate_poisson", "calculate_biomarker_trajectory",
  "fit_mixed_model", "cochran_armitage_test", "fit_negative_binomial",
  "standardize_prevalence", "mantel_haenszel"
)

for (fn in .fonctions_requises) {
  exists_fn <- exists(fn, mode = "function")
  status <- if (exists_fn) "✓" else "✗"
  cat(sprintf("  %s %s\n", status, fn))
}

# 2. Vérifier modules
cat("\n2. MODULES SHINY\n")
.modules <- c("mod_cas_temoin", "mod_longitudinales", "mod_transversales")
for (mod in .modules) {
  ui_exists <- exists(paste0(mod, "_ui"), mode = "function")
  server_exists <- exists(paste0(mod, "_server"), mode = "function")
  status <- if (ui_exists && server_exists) "✓" else "✗"
  cat(sprintf("  %s %s (UI: %s, Server: %s)\n", 
              status, mod, ui_exists, server_exists))
}

# 3. Packages requis
cat("\n3. PACKAGES REQUIS\n")
.pkgs <- c("pROC", "lme4", "MASS", "DescTools")
for (p in .pkgs) {
  installed <- requireNamespace(p, quietly = TRUE)
  status <- if (installed) "✓" else "✗"
  cat(sprintf("  %s %s\n", status, p))
}

# 4. Résumé
cat("\n=====================================\n")
.all_ok <- all(sapply(.fonctions_requises, exists, mode = "function"))
if (.all_ok) {
  cat("✅ VALIDATION RÉUSSIE\n")
} else {
  cat("❌ VALIDATION ÉCHOUÉE\n")
  cat("   Solution: Sourcez fonctions_epidemio.R\n")
  cat("   source('R/fonctions_epidemio.R')\n")
}
cat("=====================================\n")