#!/usr/bin/env Rscript
# Régénère les tables LMS OMS 2006 intégrées dans module_zscore_oms.R
# à partir des tables officielles du package anthro (OMS).
#
# Usage : Rscript tools/generate_who_lms.R
#
# Les tables sont échantillonnées à 0,5 cm (poids-pour-taille) et au mois
# entier (taille-pour-âge, poids-pour-âge), puis insérées entre les marqueurs
# « DEBUT TABLES LMS » et « FIN TABLES LMS » de module_zscore_oms.R.

args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) {
  dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1]))))
} else {
  getwd()
}
setwd(root)

if (!requireNamespace("anthro", quietly = TRUE)) {
  stop("Le package anthro est requis : renv::install('anthro').")
}

ns <- asNamespace("anthro")
days_per_month <- get("ANTHRO_DAYS_OF_MONTH", envir = ns)
round_up <- get("round_up", envir = ns)

extraire_lenhei <- function(nom, sexe, de, a, pas = 0.5, cle = "length") {
  x <- get(nom, envir = ns)
  x <- x[x$sex == sexe, ]
  cles <- seq(de, a, by = pas)
  idx <- match(cles, x[[cle]])
  if (anyNA(idx)) {
    stop("Clé absente de ", nom, " : ", paste(cles[is.na(idx)], collapse = ", "))
  }
  data.frame(cle = cles, L = x$l[idx], M = x$m[idx], S = x$s[idx])
}

extraire_age <- function(nom, sexe) {
  x <- get(nom, envir = ns)
  x <- x[x$sex == sexe, ]
  ages <- 0:60
  jours <- round_up(ages * days_per_month)
  idx <- match(jours, x$age)
  if (anyNA(idx)) stop("Âge absent de ", nom)
  data.frame(cle = ages, L = x$l[idx], M = x$m[idx], S = x$s[idx])
}

tribble <- function(df, nom, cle) {
  lignes <- sprintf("  %.1f, %.4f, %.4f, %.5f,", df$cle, df$L, df$M, df$S)
  lignes[length(lignes)] <- sub(",$", "", lignes[length(lignes)])
  c(
    paste0(nom, " <- tibble::tribble("),
    paste0("  ~", cle, ", ~L, ~M, ~S,"),
    lignes,
    ")",
    ""
  )
}

tables <- c(
  "# Tables LMS OMS 2006 générées depuis le package anthro 1.1.0 (WHO).",
  "# Ne pas éditer à la main : voir tools/generate_who_lms.R.",
  "",
  tribble(extraire_lenhei("growthstandards_wflanthro", 1, 45, 110),
          "WFL_BOYS", "length"),
  tribble(extraire_lenhei("growthstandards_wflanthro", 2, 45, 110),
          "WFL_GIRLS", "length"),
  tribble(extraire_lenhei("growthstandards_wfhanthro", 1, 65, 120, cle = "height"),
          "WFH_BOYS", "height"),
  tribble(extraire_lenhei("growthstandards_wfhanthro", 2, 65, 120, cle = "height"),
          "WFH_GIRLS", "height"),
  tribble(extraire_age("growthstandards_lenanthro", 1), "HFA_BOYS", "age"),
  tribble(extraire_age("growthstandards_lenanthro", 2), "HFA_GIRLS", "age"),
  tribble(extraire_age("growthstandards_weianthro", 1), "WFA_BOYS", "age"),
  tribble(extraire_age("growthstandards_weianthro", 2), "WFA_GIRLS", "age")
)

cible <- "module_zscore_oms.R"
lignes <- readLines(cible, encoding = "UTF-8", warn = FALSE)
debut <- grep("^# ── DEBUT TABLES LMS", lignes)
fin <- grep("^# ── FIN TABLES LMS", lignes)

if (length(debut) != 1L || length(fin) != 1L || fin <= debut) {
  stop("Marqueurs DEBUT/FIN TABLES LMS introuvables ou invalides dans ", cible)
}

nouvelles <- c(
  lignes[seq_len(debut)],
  tables,
  lignes[fin:length(lignes)]
)

writeLines(nouvelles, cible, useBytes = TRUE)
cat("Tables LMS régénérées dans", cible, "\n")
cat("Lignes écrites :", length(nouvelles), "\n")
