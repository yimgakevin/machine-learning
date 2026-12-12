# =============================================================================
# app_v2.R
# Point d'entrée de la présentation v2 de Malaria AI Decision System (pilote).
#
# Lancement, depuis la racine du projet :   source("app_v2.R")
# Interface :                               http://127.0.0.1:3840
#
# Ce pilote est indépendant de l'application actuelle (app.R) :
#   - il ne modifie aucun fichier existant ; son code est dans R/v2/ ;
#   - il travaille sur sa propre copie de la base (data/malaria_v2.duckdb),
#     jamais sur la base de l'application ;
#   - il écoute sur le port 3840 (l'application actuelle : 3839).
# =============================================================================

description <- read.dcf("DESCRIPTION")
required_packages <- trimws(unlist(strsplit(description[1, "Imports"], ",")))
required_packages <- sub("\\s*\\(.*$", "", required_packages)

missing_packages <- required_packages[!vapply(
  required_packages,
  requireNamespace,
  logical(1),
  quietly = TRUE
)]

if (length(missing_packages) > 0L) {
  stop(
    "Packages R manquants : ", paste(missing_packages, collapse = ", "),
    ". Executez renv::restore() depuis la racine du projet, puis relancez.",
    call. = FALSE
  )
}

source_file <- function(name) {
  source(file.path("R", name), local = FALSE)
}

# ── Même chargement que app.R ───────────────────────────────────────────────
source_file("utils.R")
source_file("app_config.R")

all_r_files <- list.files("R", pattern = "\\.R$", full.names = FALSE)
skip_files <- c(
  "00_startup.R", "utils.R", "app_config.R", "app_server.R", "app_ui.R",
  "run_app.R", "config_logging.R", "diagnostic_app.R", "fix_rapide.R",
  "RVALIDATION_MODULES_EPIDEMIO.R",
  "auth_server.R", "app_main_ui.R", "app_modules.R"
)

for (file_name in sort(setdiff(all_r_files, skip_files))) {
  source_file(file_name)
}

# ── Présentation v2 ─────────────────────────────────────────────────────────
for (file_name in c("bridge.R", "ui_source.R", "modules.R", "shell.R",
                    "auth.R", "app.R")) {
  source(file.path("R", "v2", file_name), local = FALSE)
}

run_app_v2()
