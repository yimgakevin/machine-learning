# Standard Shiny entry point for local use, Shiny Server and Posit Connect.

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
    ". Executez renv::restore() depuis la racine du projet, puis relancez l'application.",
    call. = FALSE
  )
}

source_file <- function(name) {
  source(file.path("R", name), local = FALSE)
}

# Utilities and configuration must be available before modules are sourced.
source_file("utils.R")
source_file("app_config.R")

all_r_files <- list.files("R", pattern = "\\.R$", full.names = FALSE)
skip_files <- c(
  "00_startup.R", "utils.R", "app_config.R", "app_server.R", "app_ui.R",
  "run_app.R", "config_logging.R", "diagnostic_app.R", "fix_rapide.R",
  "RVALIDATION_MODULES_EPIDEMIO.R",
  # Sous-fichiers sourcés avec local=TRUE DANS mod_authentification_server
  "auth_server.R", "app_main_ui.R", "app_modules.R"
)

for (file_name in sort(setdiff(all_r_files, skip_files))) {
  source_file(file_name)
}

source_file("app_ui.R")
source_file("app_server.R")
source_file("run_app.R")

run_app()
