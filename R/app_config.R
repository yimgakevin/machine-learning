# Fichier de configuration de l'application
# Fonctions de configuration de l'application (Golem)

#' Récupère une valeur de configuration
#'
#' @param value Nom de la clé de configuration
#' @param config Environnement de configuration (default/production)
#' @param use_parent Utiliser la config parente
#' @return Valeur de configuration
#' @export
get_config <- function(
  value,
  config = Sys.getenv("GOLEM_CONFIG_ACTIVE", "default"),
  use_parent = TRUE
) {
  tryCatch(
    config::get(
      value,
      config     = config,
      use_parent = use_parent,
      file       = app_sys("golem-config.yml")
    ),
    error = function(e) NULL
  )
}

#' Retourne le chemin vers le fichier DuckDB
#'
#' Priorité : variable d'environnement > config > chemin par défaut.
#'
#' @return Chemin absolu vers malaria.duckdb
#' @export
get_db_path <- function() {
  env_path <- Sys.getenv("MALARIA_DB_PATH", "")
  if (nzchar(env_path)) return(env_path)

  cfg_path <- get_config("db_path")
  if (!is.null(cfg_path) && nzchar(cfg_path)) return(cfg_path)

  # Tentative de localisation dans le package (si installé)
  pkg_path <- system.file("data/malaria.duckdb", package = "malariaAISystem")
  if (nzchar(pkg_path)) return(pkg_path)

  # Fallback sur le répertoire courant (développement)
  file.path(getwd(), "data", "malaria.duckdb")
}

#' Indique si l'application tourne en production
#'
#' @return Logique
#' @export
is_prod <- function() {
  isTRUE(get_config("app_prod"))
}
