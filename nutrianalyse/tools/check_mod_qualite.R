# Vérifie le module qualité SMART en isolation.
# Couvre les 20 sorties : sélecteurs dynamiques, flags SMART, score de
# plausibilité, digit preference, age heaping, SD par équipe et complétude.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(mod_qualite_ui("qualite"))
ids <- c(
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

set.seed(7)
n <- 120
d <- data.frame(
  WHZ = rnorm(n, -0.4, 1.1),
  HAZ = rnorm(n, -0.7, 1.2),
  WAZ = rnorm(n, -0.5, 1.0),
  MUAC = round(rnorm(n, 135, 12)),
  sexe = rep(c("M", "F"), n / 2),
  age_mois = sample(6:59, n, replace = TRUE),
  poids = round(rnorm(n, 12, 3), 1),
  taille = round(rnorm(n, 85, 10), 1),
  equipe = rep(c("E1", "E2", "E3", "E4"), length.out = n),
  stringsAsFactors = FALSE
)
# Valeurs extrêmes pour exercer les flags SMART.
d$WHZ[1:2] <- c(-7, 8)
d$HAZ[3] <- 9
d$MUAC[4] <- 80

expect_out <- function(output, name, classes = NULL) {
  val <- output[[name]]
  if (is.null(val)) stop("Sortie vide : ", name)
  if (!is.null(classes) && !inherits(val, classes)) {
    stop("Classe inattendue pour ", name, " : ",
         paste(class(val), collapse = "/"))
  }
  invisible(val)
}

ok <- tryCatch({
  shiny::testServer(
    mod_qualite_server,
    args = list(
      df_f = shiny::reactive(d),
      vars_cat = shiny::reactive(c("sexe", "equipe")),
      vars_num = shiny::reactive(c("WHZ", "HAZ", "WAZ", "MUAC", "age_mois", "poids", "taille"))
    ),
    {
      session$setInputs(
        sq_col_whz = "WHZ", sq_col_haz = "HAZ", sq_col_waz = "WAZ",
        sq_col_muac = "MUAC", sq_col_sex = "sexe", sq_col_age = "age_mois",
        sq_col_weight = "poids", sq_col_height = "taille", sq_col_team = "equipe",
        sq_dp_var = "MUAC", run_qualite = 1
      )
      session$flushReact()

      # Sélecteurs dynamiques (10)
      for (nm in c(
        "sq_col_whz_ui", "sq_col_haz_ui", "sq_col_waz_ui", "sq_col_muac_ui",
        "sq_col_sex_ui", "sq_col_age_ui", "sq_col_weight_ui",
        "sq_col_height_ui", "sq_col_team_ui", "sq_dp_var_ui"
      )) expect_out(output, nm)

      # Résultats calculés
      if (is.null(sq_results$flags)) stop("Flags SMART absents")
      if (is.null(sq_results$flags_summary)) stop("Synthèse des flags absente")
      if (is.null(sq_results$plaus)) stop("Score de plausibilité absent")
      if (is.null(sq_results$age_heap)) stop("Age heaping absent")
      if (is.null(sq_results$sd_team)) stop("SD par équipe absentes")
      if (is.null(sq_results$completude)) stop("Complétude absente")
      if (nrow(sq_results$flags_summary) == 0) stop("Synthèse des flags vide")

      score <- sq_results$plaus$score_global
      if (!is.numeric(score) || score < 0 || score > 100)
        stop("Score de plausibilité hors bornes : ", score)
      if (nrow(sq_results$completude) == 0) stop("Table de complétude vide")

      # Rendu : plausibilité · flags · digit preference
      expect_out(output, "sq_plausibility_html")
      expect_out(output, "sq_flags_table", "json")
      expect_out(output, "sq_flags_plot", "json")
      expect_out(output, "sq_dp_table", "json")
      expect_out(output, "sq_dp_plot", "json")

      # Age heaping · équipes · complétude
      expect_out(output, "sq_age_summary")
      expect_out(output, "sq_age_plot", "json")
      expect_out(output, "sq_team_table", "json")
      expect_out(output, "sq_team_plot", "json")
      expect_out(output, "sq_completude_table", "json")

      cat("score plausibilité:", round(score, 1), "/100 —", sq_results$plaus$classification %||% "", "\n")
      cat("flags SMART       :", nrow(sq_results$flags_summary), "indicateurs |",
          sq_results$plaus$n_criteres, "critères de plausibilité\n")
      cat("complétude        :", nrow(sq_results$completude), "variables clés\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_QUALITE_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) {
  cat("CHECK_MOD_QUALITE_OK | 20 sorties\n")
} else {
  quit(status = 1)
}
