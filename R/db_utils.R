# =============================================================================
# R/db_utils.R
# Fonctions de connexion et gestion DuckDB
# Malaria AI Decision System
# =============================================================================

#' Ouvre une connexion DuckDB
#'
#' @param read_only Mode lecture seule (défaut: FALSE)
#' @param path Chemin vers le fichier .duckdb (défaut: depuis config)
#' @return Objet connexion DBI
#' @export
open_db <- function(read_only = FALSE, path = NULL) {
  if (is.null(path)) {
    path <- get_db_path()
  }
  
  # Créer le dossier si nécessaire
  dir.create(dirname(path), showWarnings = FALSE, recursive = TRUE)
  
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = path, read_only = read_only)

  # Désactiver la barre de progression via SET (évite le spam console)
  tryCatch(
    DBI::dbExecute(con, "SET enable_progress_bar = false"),
    error = function(e) NULL
  )

  logger::log_debug("Connexion DuckDB ouverte : {path} (read_only={read_only})")
  con
}


#' Ferme une connexion DuckDB proprement
#'
#' @param con Connexion DBI
#' @export
close_db <- function(con) {
  if (!is.null(con) && DBI::dbIsValid(con)) {
    DBI::dbDisconnect(con, shutdown = TRUE)
    logger::log_debug("Connexion DuckDB fermée")
  }
}


#' Initialise le schéma de la base de données
#'
#' Crée les tables nécessaires si elles n'existent pas.
#'
#' @param con Connexion DBI
#' @export
initialize_schema <- function(con) {
  if (is.null(con) || !DBI::dbIsValid(con)) {
    logger::log_error("Connexion invalide pour initialisation schéma")
    return(invisible(NULL))
  }
  tryCatch(
    .init_schema_impl(con),
    error = function(e) logger::log_error("initialize_schema: {e$message}")
  )
}

.init_schema_impl <- function(con) {
  
  # Table des cas de paludisme
  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS cas_paludisme (
      id VARCHAR PRIMARY KEY,
      date DATE NOT NULL,
      district_id VARCHAR NOT NULL,
      district_nom VARCHAR,
      region_nom VARCHAR,
      latitude DOUBLE,
      longitude DOUBLE,
      population_totale INTEGER,
      
      -- Données épidémiologiques
      cas_confirmes INTEGER DEFAULT 0,
      cas_testes INTEGER DEFAULT 0,
      cas_hospitalises INTEGER DEFAULT 0,
      deces INTEGER DEFAULT 0,
      guerisons INTEGER DEFAULT 0,
      tpr DOUBLE,
      incidence_pour_1000 DOUBLE,
      
      -- Démographie
      sexe VARCHAR(1),
      age_groupe VARCHAR(10),
      
      -- Plasmodium
      espece_plasmodium VARCHAR,
      
      -- Métadonnées
      date_import TIMESTAMP DEFAULT CURRENT_TIMESTAMP,
      source VARCHAR,
      valide BOOLEAN DEFAULT TRUE
    )
  ")
  
  # Table de référence des districts
  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS ref_districts (
      district_id VARCHAR PRIMARY KEY,
      district_nom VARCHAR NOT NULL,
      region_nom VARCHAR,
      latitude DOUBLE,
      longitude DOUBLE,
      population_totale INTEGER,
      superficie_km2 DOUBLE,
      date_maj TIMESTAMP DEFAULT CURRENT_TIMESTAMP
    )
  ")
  
  # Table des données climatiques
  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS donnees_climat (
      id VARCHAR PRIMARY KEY,
      date DATE NOT NULL,
      district_id VARCHAR NOT NULL,
      precipitations_mm DOUBLE,
      temperature_moy_c DOUBLE,
      temperature_min_c DOUBLE,
      temperature_max_c DOUBLE,
      humidite_pct DOUBLE,
      ndvi DOUBLE,
      date_import TIMESTAMP DEFAULT CURRENT_TIMESTAMP
    )
  ")
  
  # Table des interventions
  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS interventions (
      id VARCHAR PRIMARY KEY,
      date_debut DATE NOT NULL,
      date_fin DATE,
      district_id VARCHAR NOT NULL,
      type_intervention VARCHAR NOT NULL,
      description TEXT,
      couverture_pct DOUBLE,
      date_import TIMESTAMP DEFAULT CURRENT_TIMESTAMP
    )
  ")
  
  # Séquence pour les IDs auto-incrémentés de l'audit
  DBI::dbExecute(con, "CREATE SEQUENCE IF NOT EXISTS audit_log_id_seq START 1")

  # Table d'audit
  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS audit_log (
      id BIGINT DEFAULT nextval('audit_log_id_seq') PRIMARY KEY,
      timestamp TIMESTAMP DEFAULT CURRENT_TIMESTAMP,
      utilisateur VARCHAR,
      action VARCHAR NOT NULL,
      table_concernee VARCHAR,
      details TEXT,
      ip_address VARCHAR
    )
  ")
  
  # Table des alertes
  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS alertes (
      id VARCHAR PRIMARY KEY,
      date_detection DATE NOT NULL,
      district_id VARCHAR NOT NULL,
      niveau VARCHAR NOT NULL, -- 'modéré', 'élevé', 'critique'
      tpr DOUBLE,
      cas_semaine INTEGER,
      deces INTEGER,
      statut VARCHAR DEFAULT 'active', -- 'active', 'résolue', 'ignorée'
      date_resolution DATE,
      commentaire TEXT,
      date_import TIMESTAMP DEFAULT CURRENT_TIMESTAMP
    )
  ")
  
  # Index pour les performances
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_cas_date ON cas_paludisme(date)")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_cas_district ON cas_paludisme(district_id)")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_cas_date_district ON cas_paludisme(date, district_id)")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_climat_date ON donnees_climat(date)")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_alertes_date ON alertes(date_detection)")
  
  logger::log_info("Schéma DuckDB initialisé")
  invisible(NULL)
}  # fin .init_schema_impl


#' Requête les cas de paludisme avec filtres
#'
#' @param con Connexion DBI
#' @param date_debut Date de début
#' @param date_fin Date de fin
#' @param districts Vecteur d'IDs de districts (NULL = tous)
#' @param age_groupes Vecteur de groupes d'âge (NULL = tous)
#' @param sexe Vecteur de sexes (NULL = tous)
#' @return Tibble des cas filtrés
#' @export
requeter_cas <- function(
    con,
    date_debut = Sys.Date() - 365,
    date_fin = Sys.Date(),
    districts = NULL,
    age_groupes = NULL,
    sexe = NULL
) {
  shiny::req(!is.null(con), DBI::dbIsValid(con))
  
  # Construction de la requête de base
  # On sélectionne explicitement pour éviter les colonnes dupliquées
  # lors de la jointure avec ref_districts
  query <- "
    SELECT
      c.id, c.date, c.district_id, c.district_nom,
      COALESCE(c.region_nom,        r.region_nom)        AS region_nom,
      COALESCE(c.latitude,          r.latitude)          AS latitude,
      COALESCE(c.longitude,         r.longitude)         AS longitude,
      COALESCE(c.population_totale, r.population_totale) AS population_totale,
      c.cas_confirmes, c.cas_testes, c.cas_hospitalises,
      c.deces, c.guerisons, c.tpr, c.incidence_pour_1000,
      c.sexe, c.age_groupe, c.espece_plasmodium,
      c.source, c.valide, c.date_import
    FROM cas_paludisme c
    LEFT JOIN ref_districts r ON c.district_id = r.district_id
    WHERE c.date BETWEEN ? AND ?
      AND c.valide = TRUE
  "
  
  params <- list(as.character(date_debut), as.character(date_fin))
  
  # Ajouter les filtres optionnels
  if (!is.null(districts) && length(districts) > 0) {
    placeholders <- paste(rep("?", length(districts)), collapse = ", ")
    query <- paste(query, sprintf("AND c.district_id IN (%s)", placeholders))
    params <- c(params, as.list(districts))
  }
  
  if (!is.null(age_groupes) && length(age_groupes) > 0) {
    placeholders <- paste(rep("?", length(age_groupes)), collapse = ", ")
    query <- paste(query, sprintf("AND c.age_groupe IN (%s)", placeholders))
    params <- c(params, as.list(age_groupes))
  }
  
  if (!is.null(sexe) && length(sexe) > 0) {
    placeholders <- paste(rep("?", length(sexe)), collapse = ", ")
    query <- paste(query, sprintf("AND c.sexe IN (%s)", placeholders))
    params <- c(params, as.list(sexe))
  }
  
  query <- paste(query, "ORDER BY c.date, c.district_id")
  
  # Exécution
  result <- DBI::dbGetQuery(con, query, params = params)
  
  if (nrow(result) == 0) {
    return(tibble::tibble())
  }
  
  # Conversion des types
  result$date <- as.Date(result$date)
  result$date_import <- as.POSIXct(result$date_import)
  
  tibble::as_tibble(result)
}


#' Insère des cas de paludisme en batch
#'
#' @param con Connexion DBI
#' @param df Dataframe de cas à insérer
#' @param source Source des données
#' @return Nombre de lignes insérées
#' @export
inserer_cas <- function(con, df, source = "import") {
  shiny::req(!is.null(con), DBI::dbIsValid(con))
  
  if (nrow(df) == 0) {
    return(0L)
  }
  
  # Générer les IDs si manquants
  if (!"id" %in% names(df) || any(is.na(df$id))) {
    df$id <- paste0(
      "CAS_",
      format(Sys.time(), "%Y%m%d%H%M%S"),
      "_",
      seq_len(nrow(df))
    )
  }
  
  # Ajouter la source
  df$source <- source
  df$date_import <- Sys.time()
  
  # S'assurer que toutes les colonnes existent
  cols_requises <- c(
    "id", "date", "district_id", "district_nom", "region_nom",
    "cas_confirmes", "cas_testes", "deces", "guerisons"
  )
  
  for (col in cols_requises) {
    if (!col %in% names(df)) {
      df[[col]] <- NA
    }
  }
  
  # Calculer TPR si manquant
  if ("cas_confirmes" %in% names(df) && "cas_testes" %in% names(df)) {
    df$tpr <- ifelse(
      df$cas_testes > 0,
      df$cas_confirmes / df$cas_testes,
      0
    )
  }
  
  DBI::dbWriteTable(con, "cas_paludisme", df, append = TRUE, row.names = FALSE)
  
  logger::log_info("{nrow(df)} cas insérés dans la base")
  nrow(df)
}


#' Récupère les données climatiques
#'
#' @param con Connexion DBI
#' @param date_debut Date de début
#' @param date_fin Date de fin
#' @param districts Vecteur d'IDs de districts
#' @return Tibble des données climatiques
#' @export
requeter_climat <- function(
    con,
    date_debut = Sys.Date() - 365,
    date_fin = Sys.Date(),
    districts = NULL
) {
  shiny::req(!is.null(con), DBI::dbIsValid(con))
  
  query <- "
    SELECT *
    FROM donnees_climat
    WHERE date BETWEEN ? AND ?
  "
  
  params <- list(as.character(date_debut), as.character(date_fin))
  
  if (!is.null(districts) && length(districts) > 0) {
    placeholders <- paste(rep("?", length(districts)), collapse = ", ")
    query <- paste(query, sprintf("AND district_id IN (%s)", placeholders))
    params <- c(params, as.list(districts))
  }
  
  query <- paste(query, "ORDER BY date, district_id")
  
  result <- DBI::dbGetQuery(con, query, params = params)
  
  if (nrow(result) == 0) {
    return(tibble::tibble())
  }
  
  result$date <- as.Date(result$date)
  tibble::as_tibble(result)
}


#' Enregistre une action dans l'audit log
#'
#' @param con Connexion DBI
#' @param action Type d'action
#' @param table_concernee Table concernée
#' @param details Détails de l'action
#' @param utilisateur Nom de l'utilisateur
#' @export
log_audit <- function(
    con,
    action,
    table_concernee = NULL,
    details = NULL,
    utilisateur = NULL
) {
  if (is.null(con) || !DBI::dbIsValid(con)) {
    return(invisible(NULL))
  }
  
  if (is.null(utilisateur)) {
    utilisateur <- Sys.getenv("APP_USER", Sys.info()["user"])
  }
  
  df <- data.frame(
    timestamp = Sys.time(),
    utilisateur = utilisateur,
    action = action,
    table_concernee = table_concernee %||% NA,
    details = details %||% NA,
    ip_address = NA,
    stringsAsFactors = FALSE
  )
  
  DBI::dbWriteTable(con, "audit_log", df, append = TRUE, row.names = FALSE)
  invisible(NULL)
}


#' Récupère l'historique des alertes
#'
#' @param con Connexion DBI
#' @param date_debut Date de début
#' @param date_fin Date de fin
#' @param statut Statut des alertes (active, résolue, ignorée, ou NULL pour tous)
#' @return Tibble des alertes
#' @export
requeter_alertes <- function(
    con,
    date_debut = Sys.Date() - 90,
    date_fin = Sys.Date(),
    statut = NULL
) {
  shiny::req(!is.null(con), DBI::dbIsValid(con))
  
  query <- "
    SELECT a.*, r.district_nom, r.region_nom
    FROM alertes a
    LEFT JOIN ref_districts r ON a.district_id = r.district_id
    WHERE a.date_detection BETWEEN ? AND ?
  "
  
  params <- list(as.character(date_debut), as.character(date_fin))
  
  if (!is.null(statut)) {
    query <- paste(query, "AND a.statut = ?")
    params <- c(params, statut)
  }
  
  query <- paste(query, "ORDER BY a.date_detection DESC, a.niveau DESC")
  
  result <- DBI::dbGetQuery(con, query, params = params)
  
  if (nrow(result) == 0) {
    return(tibble::tibble())
  }
  
  result$date_detection <- as.Date(result$date_detection)
  result$date_resolution <- as.Date(result$date_resolution)
  tibble::as_tibble(result)
}
