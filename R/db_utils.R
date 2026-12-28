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

  # ── PRAGMAs de performance ─────────────────────────────────────────────────
  # Un réglage inconnu de la version de DuckDB installée est ignoré (tryCatch) :
  # ne pas en garder d'inutile, chaque SET invalide avale une erreur à l'ouverture.
  pragmas <- list(
    "SET enable_progress_bar = false",
    # Parallélisme : auto-détecte les cœurs disponibles (max 4 pour Shiny)
    "SET threads = 4",
    # Limite mémoire : évite les swap sous Shiny (ajuster selon serveur)
    "SET memory_limit = '512MB'",
    # Cache des objets (plans de requête, statistiques) entre appels
    "SET enable_object_cache = true"
  )
  for (sql in pragmas) {
    tryCatch(DBI::dbExecute(con, sql), error = function(e) NULL)
  }

  logger::log_debug("Connexion DuckDB ouverte : {path} (read_only={read_only})")
  con
}


#' Ferme une connexion DuckDB proprement
#'
#' Sur une base fichier, force la libération de l'instance DuckDB : après
#' `dbDisconnect(shutdown = TRUE)`, une base ayant reçu du DDL reste ouverte
#' (fichier verrouillé, WAL non rejoué) jusqu'au prochain ramasse-miettes
#' (duckdb 1.5.1, constaté le 2026-12-19 : 0 réouverture sur 12 sans `gc()`,
#' 12 sur 12 avec ; un délai ne suffit pas).
#'
#' @param con Connexion DBI
#' @export
close_db <- function(con) {
  if (!is.null(con) && DBI::dbIsValid(con)) {
    en_memoire <- tryCatch(
      identical(DBI::dbGetInfo(con)$dbname, ":memory:"), error = function(e) FALSE
    )
    DBI::dbDisconnect(con, shutdown = TRUE)
    if (!en_memoire) gc()
    logger::log_debug("Connexion DuckDB fermée")
  }
}


#' Optimise la base DuckDB après un import massif
#'
#' Lance ANALYZE (mise à jour des statistiques), CHECKPOINT (flush WAL),
#' et vide le cache de performance applicatif.
#'
#' @param con Connexion DBI
#' @return Invisible NULL
#' @export
optimize_db <- function(con) {
  if (is.null(con) || !DBI::dbIsValid(con)) return(invisible(NULL))
  t0 <- proc.time()

  tryCatch({
    # Met à jour les statistiques pour l'optimiseur de requêtes
    DBI::dbExecute(con, "ANALYZE")
    # Flush le WAL (Write-Ahead Log) vers le fichier principal
    DBI::dbExecute(con, "CHECKPOINT")
    dt <- round((proc.time() - t0)[["elapsed"]], 2)
    logger::log_info("DuckDB optimisé (ANALYZE + CHECKPOINT) en {dt}s")
  }, error = function(e) {
    logger::log_warn("optimize_db: {e$message}")
  })

  # Vide le cache applicatif (les KPIs/agrégats sont périmés après import)
  if (exists("vider_cache", mode = "function")) vider_cache()

  invisible(NULL)
}


#' Affiche le plan d'exécution d'une requête (debug perf)
#'
#' @param con   Connexion DBI
#' @param query Requête SQL (character)
#' @return Data frame du plan (invisible)
#' @export
explain_query <- function(con, query) {
  if (is.null(con) || !DBI::dbIsValid(con)) return(invisible(NULL))
  plan <- tryCatch(
    DBI::dbGetQuery(con, paste("EXPLAIN ANALYZE", query)),
    error = function(e) { logger::log_warn(e$message); NULL }
  )
  if (!is.null(plan)) {
    cat(paste(plan[[1]], collapse = "\n"), "\n")
  }
  invisible(plan)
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
  # Comptes de démonstration (idempotent : ne touche pas aux comptes existants)
  tryCatch(
    seed_comptes_demo(con),
    error = function(e) logger::log_warn("seed_comptes_demo: {e$message}")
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
  
  # Table des comptes créés via la page d'inscription
  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS utilisateurs (
      identifiant VARCHAR PRIMARY KEY,
      email VARCHAR,
      mot_de_passe_hash VARCHAR NOT NULL,
      salt VARCHAR NOT NULL,
      nom_complet VARCHAR,
      organisation VARCHAR,
      region VARCHAR DEFAULT 'Toutes',
      role VARCHAR DEFAULT 'viewer',
      statut VARCHAR DEFAULT 'actif',
      date_inscription TIMESTAMP DEFAULT CURRENT_TIMESTAMP
    )
  ")

  # Migration : colonne salt (hachage salé) sur les bases créées avant.
  # Testée avant d'être jouée, plutôt qu'en avalant « colonne déjà présente »
  # à chaque démarrage.
  colonne_salt <- tryCatch(
    as.integer(DBI::dbGetQuery(con, paste(
      "SELECT count(*) AS n FROM information_schema.columns",
      "WHERE table_name = 'utilisateurs' AND column_name = 'salt'"))$n),
    error = function(e) 1L)
  if (identical(colonne_salt, 0L)) {
    DBI::dbExecute(con, "ALTER TABLE utilisateurs ADD COLUMN salt VARCHAR")
  }

  # Jetons « Se souvenir de moi » (hash stocké, cookie côté client)
  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS sessions_tokens (
      token_hash VARCHAR PRIMARY KEY,
      identifiant VARCHAR NOT NULL,
      cree_le TIMESTAMP DEFAULT CURRENT_TIMESTAMP,
      expire_le TIMESTAMP NOT NULL
    )
  ")

  # Échecs de connexion par compte : le verrouillage après plusieurs mots de
  # passe erronés est porté par la base — commun à toutes les sessions, il
  # survit au rechargement de la page et au redémarrage de l'application
  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS verrouillages_connexion (
      identifiant       VARCHAR PRIMARY KEY,
      n_echecs          INTEGER DEFAULT 0,
      dernier_echec     TIMESTAMP,
      verrouille_jusqu  TIMESTAMP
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
  
  # ── Table des données individuelles (essais cliniques / enquêtes) ──────────
  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS cas_individuels (
      id VARCHAR PRIMARY KEY,
      subject_id VARCHAR,
      date DATE,
      date_inclusion DATE,
      date_visite_1 DATE,
      date_visite_2 DATE,
      district_id VARCHAR,
      district_nom VARCHAR,
      region_nom VARCHAR,
      latitude DOUBLE,
      longitude DOUBLE,

      -- Démographie
      age INTEGER,
      age_groupe VARCHAR(10),
      sexe VARCHAR(10),
      grossesse VARCHAR(10),

      -- Diagnostic
      test_TDR VARCHAR(20),
      goutte_epaisse VARCHAR(20),
      espece_plasmodium VARCHAR(50),
      densite_parasitaire_ul DOUBLE,
      classification_oms VARCHAR(50),

      -- Clinique
      temperature_axillaire_c DOUBLE,
      hemoglobine_g_dl DOUBLE,
      poids_kg DOUBLE,
      taille_cm DOUBLE,
      evolution_clinique VARCHAR(30),
      hospitalisation_paludisme VARCHAR(5),
      hospitalisation_duree_jours INTEGER,

      -- Traitement
      traitement_recu VARCHAR(50),
      voie_administration VARCHAR(20),
      duree_traitement_jours INTEGER,
      guerison_parasitologique_j28 VARCHAR(20),

      -- Suivi
      bras_etude VARCHAR(50),
      statut_suivi VARCHAR(30),
      delai_suivi_jours INTEGER,

      -- Prévention
      utilisation_MII VARCHAR(20),
      nombre_moustiquaires INTEGER,
      pulverisation_IRS VARCHAR(5),

      -- Indicateurs dérivés
      cas_positif INTEGER,
      deces_bin INTEGER,
      guerison_bin INTEGER,
      hospitalisation_bin INTEGER,

      -- Métadonnées
      date_import TIMESTAMP DEFAULT CURRENT_TIMESTAMP,
      source VARCHAR,
      valide BOOLEAN DEFAULT TRUE
    )
  ")

  # ── Index pour les performances ─────────────────────────────────────────────
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_indiv_date    ON cas_individuels(date)")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_indiv_district ON cas_individuels(district_id)")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_indiv_subject  ON cas_individuels(subject_id)")

  # Index simples
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_cas_date       ON cas_paludisme(date)")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_cas_district   ON cas_paludisme(district_id)")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_climat_date    ON donnees_climat(date)")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_alertes_date   ON alertes(date_detection)")
  DBI::dbExecute(con, "CREATE INDEX IF NOT EXISTS idx_alertes_statut ON alertes(statut)")

  # Index composites — couvrent le filtre WHERE valide=TRUE AND date BETWEEN
  # et la jointure avec ref_districts (patron le plus fréquent de requeter_cas)
  DBI::dbExecute(con, "
    CREATE INDEX IF NOT EXISTS idx_cas_valide_date_district
    ON cas_paludisme(valide, date, district_id)
  ")
  # Pas d'index partiel sur valide = TRUE : DuckDB ne les crée pas (« partial
  # indexes are not supported ») ; l'index composite couvre le même filtre.

  # Statistiques de l'optimiseur (à jour après chaque import massif)
  tryCatch(DBI::dbExecute(con, "ANALYZE cas_paludisme"), error = function(e) NULL)

  # ── Tables TES (Études d'Efficacité Thérapeutique — Protocole OMS) ──────────
  .init_tes_tables(con)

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
#' Détecte automatiquement si les données sont individuelles ou agrégées.
#' Si individuelles : harmonise, stocke dans cas_individuels, agrège et
#' insère l'agrégat dans cas_paludisme.
#' Si agrégées : insère directement dans cas_paludisme.
#'
#' @param con Connexion DBI
#' @param df Dataframe de cas à insérer
#' @param source Source des données
#' @param freq Fréquence d'agrégation pour données individuelles ("day", "week", "month")
#' @return Nombre de lignes insérées dans cas_paludisme
#' @export
inserer_cas <- function(con, df, source = "import", freq = "month") {
  if (is.null(con) || !DBI::dbIsValid(con)) {
    logger::log_error("Connexion DB invalide pour inserer_cas")
    return(0L)
  }

  if (is.null(df) || nrow(df) == 0) {
    return(0L)
  }

  # Timestamp unique pour cette session d'import
  ts <- format(Sys.time(), "%Y%m%d%H%M%S")

  type_data <- detecter_niveau_donnees(df)

  if (type_data == "individuel") {
    # ── Données individuelles : adapter puis insérer ──────────────────────
    result <- tryCatch(
      adapter_donnees(df, freq = freq),
      error = function(e) {
        logger::log_warn("adapter_donnees échoué : {e$message} — tentative harmonisation simple")
        list(type = "inconnu", individuel = harmoniser_colonnes(df), agrege = tibble::tibble())
      }
    )

    # 1. Insérer les données individuelles harmonisées
    df_indiv <- result$individuel
    if (!is.null(df_indiv) && nrow(df_indiv) > 0) {
      df_indiv$source <- source
      df_indiv$date_import <- Sys.time()
      df_indiv$id <- paste0("IND_", ts, "_", seq_len(nrow(df_indiv)))

      # Colonnes acceptées par la table cas_individuels
      cols_indiv <- c(
        "id", "subject_id", "date", "date_inclusion", "date_visite_1", "date_visite_2",
        "district_id", "district_nom", "region_nom", "latitude", "longitude",
        "age", "age_groupe", "sexe", "grossesse",
        "test_TDR", "goutte_epaisse", "espece_plasmodium", "densite_parasitaire_ul",
        "classification_oms", "temperature_axillaire_c", "hemoglobine_g_dl",
        "poids_kg", "taille_cm", "evolution_clinique", "hospitalisation_paludisme",
        "hospitalisation_duree_jours", "traitement_recu", "voie_administration",
        "duree_traitement_jours", "guerison_parasitologique_j28",
        "bras_etude", "statut_suivi", "delai_suivi_jours",
        "utilisation_MII", "nombre_moustiquaires", "pulverisation_IRS",
        "cas_positif", "deces_bin", "guerison_bin", "hospitalisation_bin",
        "date_import", "source", "valide"
      )
      cols_present <- intersect(cols_indiv, names(df_indiv))
      df_indiv_insert <- df_indiv[, cols_present, drop = FALSE]

      tryCatch({
        DBI::dbWriteTable(con, "cas_individuels", df_indiv_insert,
                          append = TRUE, row.names = FALSE)
        logger::log_info("{nrow(df_indiv_insert)} cas individuels insérés")
      }, error = function(e) {
        logger::log_warn("Insertion cas_individuels échouée : {e$message}")
      })
    }

    # 2. Insérer les districts de référence (ignorer doublons silencieusement)
    tryCatch({
      ref_dist <- extraire_ref_districts(df_indiv)
      if (nrow(ref_dist) > 0) {
        # Supprimer les districts déjà existants avant d'insérer
        existing <- tryCatch(
          DBI::dbGetQuery(con, "SELECT district_id FROM ref_districts")$district_id,
          error = function(e) character(0)
        )
        ref_dist <- ref_dist[!ref_dist$district_id %in% existing, , drop = FALSE]
        if (nrow(ref_dist) > 0) {
          DBI::dbWriteTable(con, "ref_districts", ref_dist,
                            append = TRUE, row.names = FALSE)
        }
      }
    }, error = function(e) {
      logger::log_warn("Insertion ref_districts échouée : {e$message}")
    })

    # 3. Préparer les données agrégées
    df_agg <- result$agrege
    if (!is.null(df_agg) && nrow(df_agg) > 0) {
      df_agg$source <- source
      df_agg$date_import <- Sys.time()
      df <- df_agg
    } else {
      logger::log_info("Pas de données agrégées — insertion individuelle uniquement")
      return(nrow(df_indiv))
    }

  } else {
    # ── Données déjà agrégées : harmoniser les noms ────────────────────────
    df <- harmoniser_colonnes(df)
  }

  # ── Insertion dans cas_paludisme ─────────────────────────────────────────
  # Toujours regénérer des IDs uniques (timestamp + séquence)
  df$id <- paste0("CAS_", ts, "_", seq_len(nrow(df)))
  df$source <- source
  df$date_import <- Sys.time()

  # S'assurer que toutes les colonnes requises existent (NA si absentes).
  # Toutes les colonnes numériques du schéma ayant un DEFAULT 0 doivent être
  # listées ici : sinon DuckDB applique le DEFAULT 0 et invente un zéro.
  cols_requises <- c(
    "id", "date", "district_id", "district_nom", "region_nom",
    "cas_confirmes", "cas_testes", "cas_hospitalises", "deces", "guerisons"
  )
  for (col in cols_requises) {
    if (!col %in% names(df)) {
      df[[col]] <- NA
    }
  }

  # Calculer TPR si possible
  if ("cas_confirmes" %in% names(df) && "cas_testes" %in% names(df)) {
    df$tpr <- ifelse(
      !is.na(df$cas_testes) & df$cas_testes > 0,
      df$cas_confirmes / df$cas_testes,
      NA_real_
    )
  }

  # Sélectionner uniquement les colonnes du schéma cas_paludisme
  cols_cas <- c(
    "id", "date", "district_id", "district_nom", "region_nom",
    "latitude", "longitude", "population_totale",
    "cas_confirmes", "cas_testes", "cas_hospitalises", "deces", "guerisons",
    "tpr", "incidence_pour_1000",
    "sexe", "age_groupe", "espece_plasmodium",
    "date_import", "source", "valide"
  )
  cols_present <- intersect(cols_cas, names(df))
  df_insert <- df[, cols_present, drop = FALSE]

  tryCatch({
    DBI::dbWriteTable(con, "cas_paludisme", df_insert,
                      append = TRUE, row.names = FALSE)
    logger::log_info("{nrow(df_insert)} cas agrégés insérés dans la base")
  }, error = function(e) {
    # Si l'erreur est une violation de clé primaire, tenter sans la colonne id
    # en regénérant des IDs totalement aléatoires
    if (grepl("PRIMARY KEY|UNIQUE|duplicate", e$message, ignore.case = TRUE)) {
      logger::log_warn("Conflit de clé — regénération d'IDs aléatoires")
      df_insert$id <- paste0("CAS_", ts, "_R",
                              sample(100000:999999, nrow(df_insert), replace = FALSE))
      DBI::dbWriteTable(con, "cas_paludisme", df_insert,
                        append = TRUE, row.names = FALSE)
      logger::log_info("{nrow(df_insert)} cas insérés (IDs regénérés)")
    } else {
      stop(e)
    }
  })

  # Mise à jour des statistiques de l'optimiseur après un import significatif
  if (nrow(df_insert) >= 100L) {
    tryCatch(DBI::dbExecute(con, "ANALYZE cas_paludisme"), error = function(e) NULL)
  }

  nrow(df_insert)
}


#' Requête les données individuelles
#'
#' @param con Connexion DBI
#' @param date_debut Date de début
#' @param date_fin Date de fin
#' @param districts Vecteur d'IDs de districts (NULL = tous)
#' @return Tibble des cas individuels
#' @export
requeter_cas_individuels <- function(
    con,
    date_debut = as.Date("2000-01-01"),
    date_fin   = Sys.Date(),
    districts  = NULL,
    limite     = NULL
) {
  if (is.null(con) || !DBI::dbIsValid(con)) return(tibble::tibble())

  # Vérifier que la table existe
  tables <- DBI::dbListTables(con)
  if (!"cas_individuels" %in% tables) return(tibble::tibble())

  query <- "SELECT * FROM cas_individuels WHERE date BETWEEN ? AND ?"
  params <- list(as.character(date_debut), as.character(date_fin))

  if (!is.null(districts) && length(districts) > 0) {
    placeholders <- paste(rep("?", length(districts)), collapse = ", ")
    query <- paste(query, sprintf("AND district_id IN (%s)", placeholders))
    params <- c(params, as.list(districts))
  }

  # Limite optionnelle : garde-fou pour l'interactif sur de très gros volumes.
  # On renvoie les observations les plus récentes (ORDER BY date DESC).
  if (!is.null(limite) && limite > 0) {
    query <- paste0(query, " ORDER BY date DESC LIMIT ", as.integer(limite))
  }

  result <- DBI::dbGetQuery(con, query, params = params)
  if (nrow(result) == 0) return(tibble::tibble())
  result$date <- as.Date(result$date)
  tibble::as_tibble(result)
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

  # Aucun historique persistant en base : journal serveur uniquement.
  logger::log_info("[AUDIT] {utilisateur} : {action} sur {table_concernee %||% '-'} ({details %||% ''})")
  invisible(NULL)
}


# =============================================================================
# TES — Études d'Efficacité Thérapeutique (Protocole OMS WHO/HTM/GMP/2009.3)
# =============================================================================

# Initialisation des tables TES (appelée depuis .init_schema_impl)
.init_tes_tables <- function(con) {
  # Données baseline par patient
  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS patients_tes (
      id                VARCHAR PRIMARY KEY,
      date_inclusion    DATE NOT NULL,
      site_id           VARCHAR,
      district_id       VARCHAR,
      protocole         VARCHAR,
      bras_traitement   VARCHAR NOT NULL,
      age_mois          INTEGER,
      sexe              VARCHAR(1),
      poids_kg          DOUBLE,
      temperature_j0    DOUBLE,
      parasitemie_j0    DOUBLE,
      hemoglobine_j0    DOUBLE,
      espece            VARCHAR DEFAULT 'P.falciparum',
      signes_danger_j0  BOOLEAN DEFAULT FALSE,
      statut            VARCHAR DEFAULT 'actif',
      saisi_par         VARCHAR,
      date_import       TIMESTAMP DEFAULT CURRENT_TIMESTAMP
    )
  ")

  # Une ligne par patient par jour d'étude (J0-J42)
  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS visites_tes (
      id              VARCHAR PRIMARY KEY,
      patient_id      VARCHAR NOT NULL,
      jour_etude      INTEGER NOT NULL,
      date_visite     DATE NOT NULL,
      present         BOOLEAN DEFAULT TRUE,
      temperature     DOUBLE,
      parasitemie     DOUBLE,
      tdr_positif     BOOLEAN,
      hemoglobine     DOUBLE,
      fievre          BOOLEAN,
      signes_danger   BOOLEAN DEFAULT FALSE,
      observations    TEXT,
      saisi_par       VARCHAR,
      date_saisie     TIMESTAMP DEFAULT CURRENT_TIMESTAMP
    )
  ")

  # Classification OMS finale (1 ligne par patient)
  DBI::dbExecute(con, "
    CREATE TABLE IF NOT EXISTS outcomes_tes (
      patient_id           VARCHAR PRIMARY KEY,
      classification       VARCHAR,
      jour_classification  INTEGER,
      motif                TEXT,
      pcr_corrige          BOOLEAN DEFAULT FALSE,
      classification_pcr   VARCHAR,
      date_classification  DATE,
      saisi_par            VARCHAR,
      date_saisie          TIMESTAMP DEFAULT CURRENT_TIMESTAMP
    )
  ")

  # Index TES
  DBI::dbExecute(con, "
    CREATE INDEX IF NOT EXISTS idx_tes_patient_jour
    ON visites_tes(patient_id, jour_etude)
  ")
  DBI::dbExecute(con, "
    CREATE INDEX IF NOT EXISTS idx_tes_inclusion
    ON patients_tes(date_inclusion, bras_traitement)
  ")
}


#' Insère un patient dans une étude TES
#'
#' @param con   Connexion DBI
#' @param df    Data frame avec les colonnes attendues (voir patients_tes)
#' @return Nombre de lignes insérées
#' @export
inserer_patient_tes <- function(con, df) {
  if (is.null(con) || !DBI::dbIsValid(con) || nrow(df) == 0L) return(0L)
  if (!"id" %in% names(df) || any(is.na(df$id))) {
    df$id <- paste0("PAT_", format(Sys.time(), "%Y%m%d%H%M%S"), "_",
                    seq_len(nrow(df)))
  }
  DBI::dbWriteTable(con, "patients_tes", df, append = TRUE, row.names = FALSE)
  logger::log_info("{nrow(df)} patient(s) TES enregistré(s)")
  nrow(df)
}


#' Insère une visite TES
#'
#' @param con Connexion DBI
#' @param df  Data frame avec les colonnes attendues (voir visites_tes)
#' @return Nombre de lignes insérées
#' @export
inserer_visite_tes <- function(con, df) {
  if (is.null(con) || !DBI::dbIsValid(con) || nrow(df) == 0L) return(0L)
  if (!"id" %in% names(df) || any(is.na(df$id))) {
    df$id <- paste0("VIS_", format(Sys.time(), "%Y%m%d%H%M%S"), "_",
                    seq_len(nrow(df)))
  }
  DBI::dbWriteTable(con, "visites_tes", df, append = TRUE, row.names = FALSE)
  logger::log_info("Visite TES J{df$jour_etude[1]} enregistrée — patient {df$patient_id[1]}")
  nrow(df)
}


#' Requête les patients TES avec filtres
#'
#' @param con            Connexion DBI
#' @param date_debut     Début de fenêtre d'inclusion
#' @param date_fin       Fin de fenêtre d'inclusion
#' @param bras           Vecteur de bras de traitement (NULL = tous)
#' @param statut         Vecteur de statuts (NULL = tous)
#' @return Tibble des patients
#' @export
requeter_patients_tes <- function(
    con,
    date_debut = Sys.Date() - 365,
    date_fin   = Sys.Date(),
    bras       = NULL,
    statut     = NULL
) {
  if (is.null(con) || !DBI::dbIsValid(con)) return(tibble::tibble())
  if (!DBI::dbExistsTable(con, "patients_tes"))   return(tibble::tibble())

  query  <- "SELECT p.*, o.classification, o.jour_classification, o.motif
             FROM patients_tes p
             LEFT JOIN outcomes_tes o ON p.id = o.patient_id
             WHERE p.date_inclusion BETWEEN ? AND ?"
  params <- list(as.character(date_debut), as.character(date_fin))

  if (!is.null(bras) && length(bras) > 0) {
    ph <- paste(rep("?", length(bras)), collapse = ", ")
    query  <- paste(query, sprintf("AND p.bras_traitement IN (%s)", ph))
    params <- c(params, as.list(bras))
  }
  if (!is.null(statut) && length(statut) > 0) {
    ph <- paste(rep("?", length(statut)), collapse = ", ")
    query  <- paste(query, sprintf("AND p.statut IN (%s)", ph))
    params <- c(params, as.list(statut))
  }
  query <- paste(query, "ORDER BY p.date_inclusion DESC")

  result <- tryCatch(
    DBI::dbGetQuery(con, query, params = params),
    error = function(e) { logger::log_warn(e$message); data.frame() }
  )
  if (nrow(result) == 0) return(tibble::tibble())
  result$date_inclusion <- as.Date(result$date_inclusion)
  tibble::as_tibble(result)
}


#' Requête les visites TES d'un ou plusieurs patients
#'
#' @param con        Connexion DBI
#' @param patient_ids Vecteur d'IDs patients (NULL = tous)
#' @return Tibble des visites
#' @export
requeter_visites_tes <- function(con, patient_ids = NULL) {
  if (is.null(con) || !DBI::dbIsValid(con)) return(tibble::tibble())
  if (!DBI::dbExistsTable(con, "visites_tes")) return(tibble::tibble())

  query  <- "SELECT v.*, p.bras_traitement, p.parasitemie_j0, p.temperature_j0
             FROM visites_tes v
             LEFT JOIN patients_tes p ON v.patient_id = p.id
             WHERE 1=1"
  params <- list()

  if (!is.null(patient_ids) && length(patient_ids) > 0) {
    ph <- paste(rep("?", length(patient_ids)), collapse = ", ")
    query  <- paste(query, sprintf("AND v.patient_id IN (%s)", ph))
    params <- as.list(patient_ids)
  }
  query <- paste(query, "ORDER BY v.patient_id, v.jour_etude")

  result <- tryCatch(
    DBI::dbGetQuery(con, query, params = params),
    error = function(e) { logger::log_warn(e$message); data.frame() }
  )
  if (nrow(result) == 0) return(tibble::tibble())
  result$date_visite <- as.Date(result$date_visite)
  tibble::as_tibble(result)
}


#' Compte les visites TES déjà saisies pour un patient et un jour d'étude
#'
#' Sert à refuser une double saisie : l'algorithme de classification lit la
#' première visite trouvée pour un jour d'étude donné.
#'
#' @param con Connexion DBI
#' @param patient_id Identifiant du patient
#' @param jour_etude Jour d'étude
#' @param presentes TRUE : ne compter que les visites présentes
#' @return Nombre de visites (0 si la base est indisponible)
#' @export
compter_visites_tes <- function(con, patient_id, jour_etude,
                                presentes = TRUE) {
  if (is.null(con) || !DBI::dbIsValid(con) || length(patient_id) != 1L) {
    return(0L)
  }
  if (!DBI::dbExistsTable(con, "visites_tes")) return(0L)
  query  <- "SELECT COUNT(*) AS n FROM visites_tes
             WHERE patient_id = ? AND jour_etude = ?"
  params <- list(patient_id, as.integer(jour_etude))
  if (presentes) query <- paste(query, "AND present = TRUE")
  tryCatch(
    as.integer(DBI::dbGetQuery(con, query, params = params)$n),
    error = function(e) {
      logger::log_warn("compter_visites_tes : {e$message}")
      0L
    }
  )
}


#' Algorithme de classification OMS pour UN patient
#'
#' Implémente le protocole WHO/HTM/GMP/2009.3 (Day 28 endpoint).
#' Fonction pure — aucune dépendance Shiny, compatible workers.
#'
#' @param visites_df Data frame des visites d'UN patient (colonnes :
#'   jour_etude, present, fievre, signes_danger, parasitemie, parasitemie_j0)
#' @param jour_final Jour d'endpoint (28 ou 42 selon protocole)
#' @return Liste : classification, jour_classification, motif
#' @export
classifier_outcome_oms <- function(visites_df, jour_final = 28L) {
  if (is.null(visites_df) || nrow(visites_df) == 0L) {
    return(list(classification = "Indéterminé", jour_classification = NA_integer_,
                motif = "Aucune donnée de visite"))
  }

  # État de présence vectorisé (isTRUE(vector) vaut toujours FALSE)
  present <- if ("present" %in% names(visites_df)) {
    vp <- suppressWarnings(as.logical(visites_df$present))
    !is.na(vp) & vp
  } else rep(FALSE, nrow(visites_df))

  # Extraire J0 (baseline)
  j0 <- visites_df[visites_df$jour_etude == 0L & present, , drop = FALSE]
  para_j0 <- if (nrow(j0) > 0 && !is.na(j0$parasitemie[1])) j0$parasitemie[1] else
             if ("parasitemie_j0" %in% names(visites_df)) visites_df$parasitemie_j0[1] else NA_real_

  # ── ETF : J1, J2, J3 ───────────────────────────────────────────────────────
  for (j in c(1L, 2L, 3L)) {
    v <- visites_df[visites_df$jour_etude == j & present, , drop = FALSE]
    if (nrow(v) == 0L) next

    # Parasitémie manquante : NA (jamais assimilée à 0 / négative)
    para_j <- suppressWarnings(as.numeric(v$parasitemie[1]))
    fievre  <- isTRUE(v$fievre[1])
    danger  <- isTRUE(v$signes_danger[1])

    # Critère 1 : signes de danger + parasitémie à J1/J2/J3
    if (danger && !is.na(para_j) && para_j > 0) {
      return(list(
        classification     = "ETF",
        jour_classification = j,
        motif = glue::glue("Signes de danger avec parasitémie à J{j}")
      ))
    }

    # Critère 2 : J2 — parasitémie > J0 avec fièvre
    if (j == 2L && !is.na(para_j0) && para_j0 > 0 && fievre &&
        !is.na(para_j) && para_j > para_j0) {
      return(list(
        classification     = "ETF",
        jour_classification = 2L,
        motif = glue::glue(
          "Parasitémie J2 ({round(para_j)} p/µL) > J0 ({round(para_j0)} p/µL) avec fièvre"
        )
      ))
    }

    # Critère 3 : J3 — parasitémie > 25% de J0 (avec ou sans fièvre)
    if (j == 3L && !is.na(para_j0) && para_j0 > 0 && !is.na(para_j) &&
        para_j > 0.25 * para_j0) {
      ratio <- round(para_j / para_j0 * 100)
      return(list(
        classification     = "ETF",
        jour_classification = 3L,
        motif = glue::glue(
          "Parasitémie J3 représente {ratio}% de J0 (seuil OMS : 25%)"
        )
      ))
    }

    # Critère 4 : TDR+ à J3 avec fièvre (critère clinique simplifié)
    if (j == 3L && isTRUE(v$tdr_positif[1]) && fievre) {
      return(list(
        classification     = "ETF",
        jour_classification = 3L,
        motif = "TDR positif à J3 avec fièvre"
      ))
    }
  }

  # ── LCF / LPF : J4 à J28 (ou J42) ─────────────────────────────────────────
  jours_suivi <- c(4L, 5L, 6L, 7L, 14L, 21L, 28L, 35L, 42L)
  jours_suivi <- jours_suivi[jours_suivi <= jour_final]

  for (j in jours_suivi) {
    v <- visites_df[visites_df$jour_etude == j & present, , drop = FALSE]
    if (nrow(v) == 0L) next

    para_j  <- suppressWarnings(as.numeric(v$parasitemie[1]))
    tdr_pos <- isTRUE(v$tdr_positif[1])
    fievre  <- isTRUE(v$fievre[1])
    danger  <- isTRUE(v$signes_danger[1])

    para_positive <- (!is.na(para_j) && para_j > 0) || tdr_pos

    if (para_positive) {
      # LCF : parasitémie + fièvre OU signes de danger (J4-J_final)
      if (fievre || danger) {
        return(list(
          classification     = "LCF",
          jour_classification = j,
          motif = glue::glue(
            "{if(danger) 'Signes de danger' else 'Fièvre'} avec parasitémie à J{j}"
          )
        ))
      }
      # LPF : parasitémie sans fièvre (uniquement à partir de J7)
      if (j >= 7L) {
        return(list(
          classification     = "LPF",
          jour_classification = j,
          motif = glue::glue("Parasitémie sans fièvre à J{j}")
        ))
      }
    }
  }

  # ── LTFU : visite J_final absente ──────────────────────────────────────────
  vf <- visites_df[visites_df$jour_etude == jour_final, , drop = FALSE]
  vf_present <- nrow(vf) > 0L && isTRUE(suppressWarnings(as.logical(vf$present[1])))
  if (nrow(vf) == 0L || !vf_present) {
    # Vérifier s'il y a une visite récente (retrait volontaire vs LTFU)
    jours_visites <- visites_df$jour_etude[present]
    max_j <- if (length(jours_visites) > 0)
      max(jours_visites, na.rm = TRUE) else NA_integer_
    if (is.na(max_j)) {
      return(list(
        classification     = "Indéterminé",
        jour_classification = NA_integer_,
        motif = "Aucune visite réalisée enregistrée"
      ))
    }
    return(list(
      classification     = "LTFU",
      jour_classification = max_j,
      motif = glue::glue("Perdu de vue — dernière visite connue : J{max_j}")
    ))
  }

  # ── ACPR : J_final présent, aucun critère d'échec atteint ──────────────────
  # La parasitémie à J_final doit être renseignée : sans elle, l'absence
  # d'échec parasitologique n'est pas démontrée (classification indéterminée).
  para_final <- suppressWarnings(as.numeric(vf$parasitemie[1]))
  if (is.na(para_final)) {
    return(list(
      classification     = "Indéterminé",
      jour_classification = jour_final,
      motif = glue::glue("Parasitémie non renseignée à J{jour_final} — réponse non évaluable")
    ))
  }
  list(
    classification     = "ACPR",
    jour_classification = jour_final,
    motif = glue::glue("Réponse clinique et parasitologique adéquate à J{jour_final}")
  )
}


#' Classifie tous les patients d'une cohorte TES
#'
#' Applique \code{classifier_outcome_oms()} à chaque patient et
#' écrit/met à jour la table \code{outcomes_tes}.
#'
#' @param con        Connexion DBI
#' @param patient_ids Vecteur d'IDs (NULL = tous les patients actifs)
#' @param jour_final  Endpoint (28 ou 42)
#' @return Data frame des outcomes mis à jour
#' @export
classifier_tous_patients <- function(con,
                                     patient_ids = NULL,
                                     jour_final  = 28L) {
  if (is.null(con) || !DBI::dbIsValid(con)) return(invisible(NULL))

  visites_all <- requeter_visites_tes(con, patient_ids)
  if (nrow(visites_all) == 0L) return(invisible(NULL))

  ids <- unique(visites_all$patient_id)
  outcomes <- purrr::map_dfr(ids, function(pid) {
    v   <- visites_all[visites_all$patient_id == pid, ]
    res <- classifier_outcome_oms(v, jour_final)
    tibble::tibble(
      patient_id          = pid,
      classification      = res$classification,
      jour_classification = as.integer(res$jour_classification),
      motif               = res$motif,
      date_classification = Sys.Date(),
      saisi_par           = "système"
    )
  })

  # Upsert dans outcomes_tes
  tryCatch({
    # Supprimer les anciennes classifications pour ces patients
    if (!is.null(patient_ids)) {
      ph <- paste(rep("?", length(ids)), collapse = ", ")
      DBI::dbExecute(con,
        sprintf("DELETE FROM outcomes_tes WHERE patient_id IN (%s)", ph),
        params = as.list(ids)
      )
    } else {
      DBI::dbExecute(con, "DELETE FROM outcomes_tes")
    }
    DBI::dbWriteTable(con, "outcomes_tes", as.data.frame(outcomes),
                      append = TRUE, row.names = FALSE)
    logger::log_info("{nrow(outcomes)} outcomes TES mis à jour")
  }, error = function(e) logger::log_warn(e$message))

  outcomes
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


#' La base contient-elle des données à analyser ?
#'
#' Une session n'a pas besoin d'un import pour lire la base : les données déjà
#' en base (importées par cette session ou par une autre) doivent être
#' disponibles à l'ouverture. Une ligne dans l'une des deux tables de cas
#' suffit ; les lignes invalidées sont écartées ensuite par les requêtes.
#'
#' @param con Connexion DBI
#' @return TRUE si `cas_individuels` ou `cas_paludisme` contient une ligne
#' @export
base_contient_donnees <- function(con) {
  if (is.null(con) || !DBI::dbIsValid(con)) return(FALSE)
  for (table in c("cas_individuels", "cas_paludisme")) {
    n <- tryCatch(
      DBI::dbGetQuery(con, sprintf("SELECT COUNT(*) AS n FROM %s", table))$n,
      error = function(e) 0L)
    if (length(n) == 1L && !is.na(n) && n > 0) return(TRUE)
  }
  FALSE
}


# =============================================================================
# PRÉCHARGEMENT DES DONNÉES DE DÉMONSTRATION
# =============================================================================

#' Précharge le CSV de démonstration si la base est vide
#'
#' Lit \code{data/base_paludisme_rang_mondial.csv} et l'insère via
#' \code{inserer_cas()} uniquement si \code{cas_individuels} est encore vide.
#' Sans effet si la base est déjà peuplée (idempotent).
#'
#' @param con Connexion DBI (DuckDB)
#' @return Invisible NULL
#' @export
precharger_donnees_csv <- function(con) {
  if (is.null(con) || !DBI::dbIsValid(con)) return(invisible(NULL))

  # ── Vérifier si la base est déjà peuplée ────────────────────────────────
  n_existants <- tryCatch(
    DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM cas_individuels")$n,
    error = function(e) 0L
  )
  if (!is.na(n_existants) && n_existants > 0L) {
    logger::log_info("Base déjà peuplée ({n_existants} enreg.) — préchargement ignoré")
    return(invisible(NULL))
  }

  # ── Localiser le CSV ─────────────────────────────────────────────────────
  csv_candidates <- c(
    # Chemin relatif lors du développement (run_app() depuis la racine du projet)
    file.path("data", "base_paludisme_rang_mondial.csv"),
    # Chemin absolu via system.file() (package installé)
    system.file("extdata", "base_paludisme_rang_mondial.csv",
                package = "malariaAISystem"),
    # Chemin relatif depuis inst/app/ si déployé sur Shiny Server
    file.path("..", "data", "base_paludisme_rang_mondial.csv")
  )
  csv_path <- Filter(nchar, csv_candidates)           # retirer les "" de system.file()
  csv_path <- csv_path[vapply(csv_path, file.exists, logical(1))][1]

  if (is.na(csv_path) || !nzchar(csv_path)) {
    logger::log_warn("CSV démo introuvable — les modules resteront vides jusqu'au premier import")
    return(invisible(NULL))
  }

  logger::log_info("Préchargement CSV démo : {csv_path}")

  # ── Lire le CSV ──────────────────────────────────────────────────────────
  df_csv <- tryCatch(
    readr::read_csv(csv_path,
                    show_col_types = FALSE,
                    guess_max      = 5000,
                    name_repair    = "minimal"),
    error = function(e) {
      logger::log_error("Lecture CSV échouée : {e$message}")
      NULL
    }
  )

  if (is.null(df_csv) || nrow(df_csv) == 0L) {
    logger::log_warn("CSV démo vide ou illisible")
    return(invisible(NULL))
  }

  logger::log_info("{nrow(df_csv)} lignes lues — insertion en cours…")

  # ── Insérer via le pipeline standard (adapter + agrégation) ─────────────
  n_inseres <- tryCatch(
    inserer_cas(con, df_csv, source = "demo_csv", freq = "month"),
    error = function(e) {
      logger::log_error("Préchargement DB échoué : {e$message}")
      0L
    }
  )

  if (n_inseres > 0L) {
    optimize_db(con)
    logger::log_info("Préchargement terminé : {n_inseres} agrégat(s) inséré(s)")
  } else {
    logger::log_warn("Préchargement : aucun agrégat inséré (vérifier la structure du CSV)")
  }

  invisible(NULL)
}


# =============================================================================
# VERROUILLAGE DES COMPTES APRÈS ÉCHECS DE CONNEXION
# =============================================================================

# Règle : compte verrouillé 15 minutes à partir de 5 mots de passe erronés ;
# deux échecs séparés de plus de 15 minutes ne se cumulent pas.
.verrou_connexion <- list(seuil = 5L, duree_min = 15L)

#' Clé de verrouillage d'un identifiant
#'
#' Les comptes sont recherchés sans tenir compte de la casse : le compteur
#' d'échecs doit l'être aussi, sinon « Admin » contournerait le verrouillage
#' de « admin ».
#'
#' @param identifiant Identifiant saisi
#' @return Identifiant normalisé (minuscules, sans espace autour)
verrou_cle_identifiant <- function(identifiant) {
  tolower(trimws(as.character(identifiant %||% "")))
}

#' État de verrouillage d'un compte
#'
#' @param con Connexion DBI
#' @param identifiant Identifiant saisi
#' @return Liste : n_echecs (échecs comptés), dernier_echec (instant du
#'   dernier échec), verrouille_jusqu (instant de fin de verrouillage, NA si
#'   le compte n'est pas — plus — verrouillé)
#' @export
etat_verrouillage <- function(con, identifiant) {
  vide <- list(n_echecs = 0L, dernier_echec = as.POSIXct(NA),
               verrouille_jusqu = as.POSIXct(NA))
  if (is.null(con) || !DBI::dbIsValid(con)) return(vide)
  ligne <- tryCatch(
    DBI::dbGetQuery(
      con,
      "SELECT n_echecs, dernier_echec, verrouille_jusqu
       FROM verrouillages_connexion WHERE identifiant = ?",
      params = list(verrou_cle_identifiant(identifiant))
    ),
    error = function(e) {
      logger::log_warn("etat_verrouillage : {e$message}")
      NULL
    }
  )
  if (is.null(ligne) || nrow(ligne) == 0L) return(vide)
  liste <- list(
    n_echecs         = as.integer(ligne$n_echecs[1]),
    dernier_echec    = if (is.na(ligne$dernier_echec[1])) as.POSIXct(NA)
                       else as.POSIXct(ligne$dernier_echec[1]),
    verrouille_jusqu = if (is.na(ligne$verrouille_jusqu[1])) as.POSIXct(NA)
                       else as.POSIXct(ligne$verrouille_jusqu[1])
  )
  # Un verrouillage expiré n'est plus un verrouillage
  if (!is.na(liste$verrouille_jusqu) && liste$verrouille_jusqu <= Sys.time()) {
    liste$verrouille_jusqu <- as.POSIXct(NA)
  }
  liste
}

#' Minutes de verrouillage restantes pour un compte
#'
#' @param con Connexion DBI
#' @param identifiant Identifiant saisi
#' @return Durée en minutes, arrondie au-dessus (0 si le compte n'est pas
#'   verrouillé)
#' @export
duree_verrouillage_restante <- function(con, identifiant) {
  jusqu <- etat_verrouillage(con, identifiant)$verrouille_jusqu
  if (is.na(jusqu)) {
    0
  } else {
    ceiling(as.numeric(difftime(jusqu, Sys.time(), units = "mins")))
  }
}

#' Compte un échec de connexion et verrouille le compte au seuil atteint
#'
#' Un compte déjà verrouillé conserve son verrouillage tel quel : les
#' tentatives faites pendant le verrouillage ne le prolongent pas.
#'
#' @param con Connexion DBI
#' @param identifiant Identifiant saisi
#' @return Liste : n_echecs (échecs comptés), verrouille_jusqu (instant de fin
#'   de verrouillage, NA si le compte n'est pas verrouillé), enregistre
#'   (FAUX si le compteur n'a pas pu être écrit en base)
#' @export
enregistrer_echec_connexion <- function(con, identifiant) {
  if (is.null(con) || !DBI::dbIsValid(con)) {
    return(list(n_echecs = 1L, verrouille_jusqu = as.POSIXct(NA),
                enregistre = FALSE))
  }
  cle    <- verrou_cle_identifiant(identifiant)
  ancien <- etat_verrouillage(con, cle)
  if (!is.na(ancien$verrouille_jusqu)) return(ancien)
  n <- if (!is.na(ancien$dernier_echec) &&
           as.numeric(difftime(Sys.time(), ancien$dernier_echec,
                               units = "mins")) <= .verrou_connexion$duree_min) {
    ancien$n_echecs + 1L
  } else {
    1L
  }
  jusqu <- if (n >= .verrou_connexion$seuil) {
    Sys.time() + .verrou_connexion$duree_min * 60
  } else {
    as.POSIXct(NA)
  }
  enregistre <- tryCatch({
    DBI::dbExecute(
      con,
      "INSERT INTO verrouillages_connexion
         (identifiant, n_echecs, dernier_echec, verrouille_jusqu)
       VALUES (?, ?, ?, ?)
       ON CONFLICT (identifiant) DO UPDATE SET
         n_echecs         = excluded.n_echecs,
         dernier_echec    = excluded.dernier_echec,
         verrouille_jusqu = excluded.verrouille_jusqu",
      params = list(cle, as.integer(n), Sys.time(), jusqu)
    )
    TRUE
  }, error = function(e) {
    logger::log_warn("enregistrer_echec_connexion : {e$message}")
    FALSE
  })
  list(n_echecs = n, verrouille_jusqu = jusqu, enregistre = enregistre)
}

#' Efface les échecs de connexion d'un compte (après une connexion réussie)
#'
#' @param con Connexion DBI
#' @param identifiant Identifiant saisi
#' @return TRUE si l'effacement a pu être fait
#' @export
reinitialiser_echecs_connexion <- function(con, identifiant) {
  if (is.null(con) || !DBI::dbIsValid(con)) return(FALSE)
  tryCatch({
    DBI::dbExecute(
      con, "DELETE FROM verrouillages_connexion WHERE identifiant = ?",
      params = list(verrou_cle_identifiant(identifiant))
    )
    TRUE
  }, error = function(e) {
    logger::log_warn("reinitialiser_echecs_connexion : {e$message}")
    FALSE
  })
}

# =============================================================================
# GESTION DES COMPTES (page d'inscription)
# =============================================================================

#' Hash legacy SHA-256 retained only to migrate pre-existing accounts.
hasher_mdp_legacy <- function(salt, mot_de_passe) {
  digest::digest(paste0("malaria$", salt, "$", mot_de_passe), algo = "sha256")
}

#' Hash a password with libsodium's memory-hard password algorithm.
#' @export
hasher_mdp <- function(mot_de_passe) {
  sodium::password_store(mot_de_passe)
}

#' Crée un compte utilisateur via la page d'inscription
#'
#' @return list(ok = TRUE/FALSE, message)
#' @export
creer_utilisateur <- function(con, identifiant, email, mot_de_passe,
                              nom_complet, organisation = "",
                              reglementaire_ok = TRUE, role = "standard") {
  if (is.null(con) || !DBI::dbIsValid(con)) {
    return(list(ok = FALSE, message = "Base de données indisponible."))
  }
  identifiant <- trimws(identifiant)
  if (nchar(identifiant) < 3) {
    return(list(ok = FALSE, message = "L'identifiant doit contenir au moins 3 caractères."))
  }
  if (!grepl("^[A-Za-z0-9_.-]+$", identifiant)) {
    return(list(ok = FALSE, message = "L'identifiant ne peut contenir que lettres, chiffres, point, tiret et underscore."))
  }
  if (!grepl("^[^@[:space:]]+@[^@[:space:]]+[.][a-zA-Z]{2,}$", email)) {
    return(list(ok = FALSE, message = "Adresse e-mail invalide."))
  }
  # Politique de mot de passe renforcée : 8+ caractères, lettres ET chiffres
  if (nchar(mot_de_passe) < 8 ||
      !grepl("[A-Za-z]", mot_de_passe) || !grepl("[0-9]", mot_de_passe)) {
    return(list(ok = FALSE, message = paste(
      "Mot de passe trop faible : 8 caractères minimum,",
      "avec au moins une lettre et un chiffre.")))
  }
  if (!isTRUE(reglementaire_ok)) {
    return(list(ok = FALSE, message = "Vous devez accepter la journalisation des accès."))
  }
  roles_autorises <- c("standard", "viewer", "analyste", "supervisor", "admin")
  if (!role %in% roles_autorises) {
    return(list(ok = FALSE, message = paste("Rôle invalide :", role)))
  }

  existe <- tryCatch(
    DBI::dbGetQuery(con, "SELECT COUNT(*) n FROM utilisateurs WHERE lower(identifiant) = lower(?)",
                    params = list(identifiant))$n,
    error = function(e) 0L)
  if (existe > 0) {
    return(list(ok = FALSE, message = "Cet identifiant est déjà utilisé."))
  }

  hash <- hasher_mdp(mot_de_passe)
  tryCatch({
    DBI::dbExecute(con,
      "INSERT INTO utilisateurs (identifiant, email, mot_de_passe_hash, salt, nom_complet, organisation, region, role, statut)
       VALUES (?, ?, ?, 'sodium', ?, ?, 'Toutes', ?, 'actif')",
      params = list(identifiant, email, hash, nom_complet, organisation, role))
    list(ok = TRUE, message = "Compte créé avec succès.")
  }, error = function(e) list(ok = FALSE, message = paste("Erreur :", conditionMessage(e))))
}

#' Liste les comptes utilisateurs (sans aucun secret : ni hash ni salt)
#'
#' Les libellés accentués sont posés en chaînes : un identifiant non-ASCII
#' fait échouer `R CMD INSTALL` en locale C (« unexpected invalid token »).
#' @return data.frame des comptes, vide si la table est inaccessible
#' @export
lister_utilisateurs <- function(con) {
  vide <- data.frame(
    Identifiant = character(0), Email = character(0), Nom = character(0),
    "Rôle" = character(0), Statut = character(0), "Région" = character(0),
    stringsAsFactors = FALSE, check.names = FALSE)
  if (is.null(con) || !DBI::dbIsValid(con)) return(vide)
  tryCatch({
    u <- DBI::dbGetQuery(con,
      "SELECT identifiant, email, nom_complet, role, statut, region
       FROM utilisateurs ORDER BY identifiant")
    if (nrow(u) == 0) return(vide)
    data.frame(
      Identifiant = u$identifiant,
      Email = u$email %||% "",
      Nom = u$nom_complet %||% "",
      "Rôle" = u$role %||% "",
      Statut = u$statut %||% "",
      "Région" = u$region %||% "",
      stringsAsFactors = FALSE, check.names = FALSE)
  }, error = function(e) vide)
}

#' Vérifie un identifiant + mot de passe avec migration transparente vers sodium.
#'
#' @return data.frame utilisateur (username, role, nom_complet, region) ou vide
#' @export
verifier_utilisateur_db <- function(con, identifiant, mot_de_passe) {
  vide <- data.frame(username = character(0), nom_complet = character(0))
  if (is.null(con) || !DBI::dbIsValid(con)) return(vide)
  u <- tryCatch(
    DBI::dbGetQuery(con,
      "SELECT identifiant, mot_de_passe_hash, salt, role, nom_complet, region, statut
       FROM utilisateurs WHERE lower(identifiant) = lower(?) AND statut = 'actif'",
      params = list(trimws(identifiant))),
    error = function(e) vide)
  if (nrow(u) == 0) return(vide)
  attendu <- u$mot_de_passe_hash[1]
  is_sodium <- startsWith(attendu, "$7$")
  ok <- if (is_sodium) {
    isTRUE(tryCatch(sodium::password_verify(attendu, mot_de_passe), error = function(e) FALSE))
  } else {
    fourni <- hasher_mdp_legacy(u$salt[1], mot_de_passe)
    nchar(attendu) == nchar(fourni) && sum(charToRaw(attendu) != charToRaw(fourni)) == 0
  }
  if (!ok) return(vide)
  if (!is_sodium) {
    tryCatch(DBI::dbExecute(con,
      "UPDATE utilisateurs SET mot_de_passe_hash = ?, salt = 'sodium' WHERE identifiant = ?",
      params = list(hasher_mdp(mot_de_passe), u$identifiant[1])), error = function(e) NULL)
  }
  data.frame(username = u$identifiant[1],
             role = u$role[1],
             nom_complet = u$nom_complet[1],
             region = u$region[1] %||% "Toutes",
             stringsAsFactors = FALSE)
}

#' Amorce les comptes de démonstration (hachage salé en base, une fois)
#' @export
seed_comptes_demo <- function(con) {
  # Production : aucun compte par défaut sauf opt-in explicite (dev/démo).
  if (!identical(Sys.getenv("MALARIA_ENABLE_DEMO"), "1")) return(invisible(NULL))
  comptes <- data.frame(
    identifiant = c("admin", "analyste", "viewer", "supervisor"),
    mdp         = c("admin123", "analyste123", "viewer123", "supervisor123"),
    role        = c("admin", "analyste", "viewer", "supervisor"),
    nom_complet = c("Administrateur", "Analyste Épidémiologiste",
                    "Observateur", "Superviseur Régional"),
    stringsAsFactors = FALSE)
  for (i in seq_len(nrow(comptes))) {
    row <- tryCatch(
      DBI::dbGetQuery(con, "SELECT identifiant, salt FROM utilisateurs WHERE lower(identifiant) = lower(?)",
                      params = list(comptes$identifiant[i])),
      error = function(e) NULL)
    if (!is.null(row) && nrow(row) == 1) {
      # Compte existant SANS salt (créé avant le hachage salé) : le re-saler
      # avec le mot de passe de démonstration connu.
      if (is.na(row$salt) || row$salt == "") {
        tryCatch(DBI::dbExecute(con,
          "UPDATE utilisateurs SET salt = ?, mot_de_passe_hash = ? WHERE lower(identifiant) = lower(?)",
          params = list("sodium", hasher_mdp(comptes$mdp[i]), comptes$identifiant[i])),
          error = function(e) NULL)
      }
      next
    }
    # (sinon : création complète ci-dessous)
    tryCatch(DBI::dbExecute(con,
      "INSERT INTO utilisateurs (identifiant, email, mot_de_passe_hash, salt, nom_complet, organisation, region, role, statut)
       VALUES (?, ?, ?, ?, ?, 'DSAMID', 'Toutes', ?, 'actif')",
      params = list(comptes$identifiant[i],
                    paste0(comptes$identifiant[i], "@dsamid-malaria.org"),
                    hasher_mdp(comptes$mdp[i]), "sodium",
                    comptes$nom_complet[i], comptes$role[i])),
      error = function(e) NULL)
  }
  invisible(NULL)
}

#' Crée un jeton « Se souvenir de moi » (30 jours) — le hash est stocké,
#' le jeton brut ne vit QUE dans le cookie du navigateur.
#'
#' @return Jeton brut (64 caractères hexadécimaux)
#' @export
creer_token_souvenir <- function(con, identifiant, jours = 30L) {
  if (is.null(con) || !DBI::dbIsValid(con)) return(NULL)
  brut <- paste0(sample(c(letters, LETTERS, 0:9), 64, replace = TRUE), collapse = "")
  hash <- digest::digest(brut, algo = "sha256")
  expire <- format(Sys.time() + as.numeric(jours) * 86400,
                   "%Y-%m-%d %H:%M:%S")
  tryCatch({
    DBI::dbExecute(con,
      "INSERT INTO sessions_tokens (token_hash, identifiant, expire_le)
       VALUES (?, ?, ?::TIMESTAMP)",
      params = list(hash, identifiant, expire))
    DBI::dbExecute(con, "DELETE FROM sessions_tokens WHERE expire_le < now()")
    brut
  }, error = function(e) NULL)
}

#' Valide un jeton de mémorisation
#'
#' @return Identifiant + profil si valide, sinon NULL
#' @export
valider_token_souvenir <- function(con, token) {
  if (is.null(con) || !DBI::dbIsValid(con) || is.null(token) ||
      !grepl("^[A-Za-z0-9]{64}$", token)) return(NULL)
  hash <- digest::digest(token, algo = "sha256")
  u <- tryCatch(
    DBI::dbGetQuery(con,
      "SELECT t.identifiant, u.nom_complet, u.role, u.region
       FROM sessions_tokens t
       JOIN utilisateurs u ON lower(u.identifiant) = lower(t.identifiant)
       WHERE t.token_hash = ? AND t.expire_le > now() AND u.statut = 'actif'",
      params = list(hash)),
    error = function(e) NULL)
  if (is.null(u) || nrow(u) == 0) return(NULL)
  # role est OBLIGATOIRE : l'auto-login construit permissions[[u$role]] -
  # sans cette colonne, u$role vaut NULL et permissions[[NULL]] lève
  # « tentative de sélection de moins d'un élément dans get1index », ce qui
  # cassait la session à chaque reconnexion automatique.
  data.frame(username = u$identifiant[1],
             nom_complet = u$nom_complet[1],
             role = if (!is.null(u$role) && length(u$role) > 0) u$role[1] else "standard",
             region = if (!is.null(u$region) && length(u$region) > 0) u$region[1] else "Toutes",
             stringsAsFactors = FALSE)
}

#' Révoque un jeton (déconnexion)
#' @export
revoquer_token_souvenir <- function(con, token) {
  if (is.null(con) || !DBI::dbIsValid(con) || is.null(token)) return(invisible(NULL))
  hash <- digest::digest(token, algo = "sha256")
  tryCatch(DBI::dbExecute(con, "DELETE FROM sessions_tokens WHERE token_hash = ?",
                          params = list(hash)), error = function(e) NULL)
  invisible(NULL)
}

#' Journalise un événement de sécurité (log serveur + journal mémoire Admin)
#' @export
journaliser_securite <- function(con, utilisateur, action, details = "") {
  # Journalisation serveur uniquement : aucun historique en base
  # (application multi-utilisateurs sans système d'historique persistant).
  # Copie dans le journal mémoire lu par l'onglet Admin (voir utils.R).
  journal_securite_ajouter(utilisateur, action, details)
  logger::log_info("[SÉCURITÉ] {utilisateur} : {action} ({details})")
  invisible(NULL)
}
