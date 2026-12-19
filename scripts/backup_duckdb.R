# =============================================================================
# scripts/backup_duckdb.R
# Sauvegarde, vérification, restauration et rotation de la base DuckDB
# Malaria AI Decision System
# =============================================================================
#
# Sauvegarde à froid : l'application doit être arrêtée (DuckDB refuse qu'un
# second processus ouvre une base déjà ouverte en écriture).
#
# Depuis la racine du projet :
#   Rscript scripts/backup_duckdb.R backup  [--db data/malaria.duckdb] [--out data/backups] [--keep 14]
#   Rscript scripts/backup_duckdb.R verify  --backup <dossier> [--db data/malaria.duckdb]
#   Rscript scripts/backup_duckdb.R restore --backup <dossier> --to <fichier.duckdb> [--force]
#
# Une sauvegarde n'est publiée (renommée dans son dossier définitif) qu'après
# avoir été restaurée dans un fichier temporaire et comparée à la source,
# colonne par colonne (nombre de lignes et somme des hachages).
# La rotation ne supprime que les dossiers de sauvegarde nommés par le script
# et portant un manifeste — jamais un autre dossier du répertoire de sortie.
#
# Dépend uniquement de duckdb et DBI : aucune fonction de l'application.
# =============================================================================

dkb_sql_str <- function(x) paste0("'", gsub("'", "''", x, fixed = TRUE), "'")

dkb_norm <- function(x) normalizePath(x, winslash = "/", mustWork = FALSE)

dkb_deconnect <- function(con) {
  if (!is.null(con) && DBI::dbIsValid(con)) DBI::dbDisconnect(con, shutdown = TRUE)
}

# Ouvre la base ; message explicite si elle est verrouillée par l'application
dkb_connect <- function(path, read_only = TRUE) {
  if (!file.exists(path)) stop("Base introuvable : ", path, call. = FALSE)
  tryCatch(
    DBI::dbConnect(duckdb::duckdb(), dbdir = dkb_norm(path), read_only = read_only),
    error = function(e) {
      indice <- ""
      wal <- paste0(path, ".wal")
      if (file.exists(wal) && file.size(wal) > 0) {
        indice <- paste0(
          "\nUn journal (WAL) non vide est présent à côté de la base : ouvrez ",
          "puis fermez proprement l'application une fois pour le rejouer."
        )
      }
      stop(
        "Ouverture impossible de ", path, " : ", conditionMessage(e), "\n",
        "Si l'application tourne, arrêtez-la d'abord : DuckDB n'autorise pas un ",
        "second processus à ouvrir une base déjà ouverte en écriture ",
        "(sauvegarde à froid).\n",
        "Si l'application a été arrêtée depuis une session R interactive ",
        "(RStudio), exécutez gc() dans cette session ou fermez-la : une ",
        "instance DuckDB peut y rester ouverte.", indice,
        call. = FALSE
      )
    }
  )
}

# Empreinte d'une base : une ligne par (table, colonne) — nombre de lignes et
# somme des hachages de la colonne, indépendante de l'ordre des lignes
dkb_fingerprint <- function(con) {
  cols <- DBI::dbGetQuery(con, paste(
    "SELECT table_name, column_name, data_type",
    "FROM information_schema.columns",
    "WHERE table_catalog = current_database() AND table_schema = 'main'",
    "ORDER BY table_name, ordinal_position"
  ), stringsAsFactors = FALSE)
  vide <- data.frame(table = character(0), column = character(0),
                     type = character(0), n_rows = integer(0),
                     sum_hash = character(0), stringsAsFactors = FALSE)
  if (!nrow(cols)) return(vide)

  par_table <- lapply(split(cols, cols$table_name), function(cc) {
    expr <- paste0(
      "coalesce(cast(sum(hash(", DBI::dbQuoteIdentifier(con, cc$column_name),
      ")) as varchar), '0')"
    )
    h <- DBI::dbGetQuery(con, paste0(
      "SELECT cast(count(*) as integer) AS n_rows, ", paste(expr, collapse = ", "),
      " FROM ", DBI::dbQuoteIdentifier(con, cc$table_name[1])
    ))
    data.frame(table = cc$table_name, column = cc$column_name,
               type = cc$data_type, n_rows = h$n_rows,
               sum_hash = unlist(h[setdiff(names(h), "n_rows")], use.names = FALSE),
               stringsAsFactors = FALSE)
  })
  res <- do.call(rbind, par_table)
  rownames(res) <- NULL
  res
}

# Métadonnées portées par le manifeste
dkb_meta <- function(con, db_path) {
  n <- function(sql) tryCatch(DBI::dbGetQuery(con, sql)$n, error = function(e) NA_integer_)
  c(date = format(Sys.time(), "%Y-%m-%d %H-%M-%S"),
    source = dkb_norm(db_path),
    taille_octets = as.character(file.size(db_path)),
    duckdb = DBI::dbGetQuery(con, "SELECT version() AS v")$v,
    r = paste(R.version$major, R.version$minor, sep = "."),
    index = as.character(n("SELECT count(*) AS n FROM duckdb_indexes()")),
    vues = as.character(n(paste(
      "SELECT count(*) AS n FROM information_schema.views",
      "WHERE table_catalog = current_database() AND table_schema = 'main'"))))
}

dkb_ecrire_manifeste <- function(dir, emp, meta) {
  write.csv(emp, file.path(dir, "manifest.csv"), row.names = FALSE,
            fileEncoding = "UTF-8")
  writeLines(paste(names(meta), meta, sep = ": "),
             file.path(dir, "manifest.txt"), useBytes = TRUE)
  invisible(dir)
}

dkb_lire_manifeste <- function(backup_dir) {
  f <- file.path(backup_dir, "manifest.csv")
  if (!file.exists(f)) {
    stop("Pas de manifeste dans ", backup_dir,
         " : dossier de sauvegarde inconnu.", call. = FALSE)
  }
  m <- utils::read.csv(f, fileEncoding = "UTF-8", colClasses = "character",
                       check.names = FALSE, stringsAsFactors = FALSE)
  m$n_rows <- as.integer(m$n_rows)
  m
}

dkb_ecarts <- function(a, b) {
  cle_a <- paste(a$table, a$column)
  cle_b <- paste(b$table, b$column)
  communs <- intersect(cle_a, cle_b)
  differents <- communs[vapply(communs, function(k) {
    !identical(unlist(a[cle_a == k, c("type", "n_rows", "sum_hash")]),
               unlist(b[cle_b == k, c("type", "n_rows", "sum_hash")]))
  }, logical(1))]
  c(if (length(setdiff(cle_a, cle_b))) paste0("absent de la restauration : ",
                                              setdiff(cle_a, cle_b)),
    if (length(setdiff(cle_b, cle_a))) paste0("sans source : ",
                                              setdiff(cle_b, cle_a)),
    if (length(differents)) paste0("contenu différent : ", differents))
}

dkb_identiques <- function(a, b) {
  ordre <- function(x) x[order(x$table, x$column),
                        c("table", "column", "type", "n_rows", "sum_hash")]
  identical(ordre(a), ordre(b))
}

# Export logique (schéma + données Parquet) et import dans une base neuve
dkb_export <- function(con, dir) {
  dir.create(dir, recursive = TRUE, showWarnings = FALSE)
  DBI::dbExecute(con, paste0(
    "EXPORT DATABASE ", dkb_sql_str(dkb_norm(dir)), " (FORMAT PARQUET)"
  ))
  invisible(dir)
}

dkb_import <- function(dir, path) {
  con <- DBI::dbConnect(duckdb::duckdb(), dbdir = dkb_norm(path))
  on.exit(dkb_deconnect(con), add = TRUE)
  DBI::dbExecute(con, paste0("IMPORT DATABASE ", dkb_sql_str(dkb_norm(dir))))
  DBI::dbExecute(con, "CHECKPOINT")
  dkb_fingerprint(con)
}

dkb_supprimer_base <- function(path) {
  unlink(c(path, paste0(path, ".wal")))
}

# Rotation : ne touche que les sauvegardes créées par ce script
dkb_purge <- function(out_root, keep = 14) {
  racine <- dkb_norm(out_root)
  if (!dir.exists(racine) || keep < 1) return(character(0))
  dirs <- list.dirs(racine, recursive = FALSE)
  dirs <- dirs[grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}_[0-9]{6}$", basename(dirs)) &
                 vapply(dirs, function(d) file.exists(file.path(d, "manifest.csv")),
                        logical(1))]
  if (length(dirs) <= keep) return(character(0))
  anciens <- sort(dirs)[seq_len(length(dirs) - keep)]
  unlink(anciens, recursive = TRUE)
  anciens
}

# Sauvegarde vérifiée : export -> restauration temporaire -> comparaison ->
# manifeste -> publication. Le dossier définitif n'existe que si tout passe.
dkb_backup <- function(db_path, out_root = "data/backups", keep = 14) {
  db_path <- dkb_norm(db_path)
  cible <- file.path(dkb_norm(out_root), format(Sys.time(), "%Y-%m-%d_%H%M%S"))
  if (file.exists(cible)) {
    stop("Une sauvegarde de la même seconde existe déjà : ", cible, call. = FALSE)
  }
  attente <- paste0(cible, ".partiel")
  unlink(attente, recursive = TRUE)
  on.exit(unlink(attente, recursive = TRUE), add = TRUE)

  con <- dkb_connect(db_path, read_only = TRUE)
  on.exit(dkb_deconnect(con), add = TRUE)
  source_emp <- dkb_fingerprint(con)
  meta <- dkb_meta(con, db_path)
  dkb_export(con, attente)
  dkb_deconnect(con)

  temporaire <- tempfile(fileext = ".duckdb")
  on.exit(dkb_supprimer_base(temporaire), add = TRUE)
  restauree <- dkb_import(attente, temporaire)
  if (!dkb_identiques(source_emp, restauree)) {
    stop("Sauvegarde abandonnée (rien publié), écarts : ",
         paste(dkb_ecarts(source_emp, restauree), collapse = " ; "),
         call. = FALSE)
  }
  dkb_supprimer_base(temporaire)

  dkb_ecrire_manifeste(attente, source_emp, meta)
  dir.create(dirname(cible), recursive = TRUE, showWarnings = FALSE)
  if (!file.rename(attente, cible)) {
    stop("Publication impossible vers ", cible, call. = FALSE)
  }
  purges <- dkb_purge(out_root, keep)
  invisible(list(backup = cible, fingerprint = source_emp, meta = meta,
                 purges = purges))
}

# Restauration vérifiée ; jamais par-dessus un fichier existant sans --force
dkb_restore <- function(backup_dir, to, force = FALSE) {
  backup_dir <- dkb_norm(backup_dir)
  to <- dkb_norm(to)
  manifeste <- dkb_lire_manifeste(backup_dir)
  if (file.exists(to) && !isTRUE(force)) {
    stop("Le fichier cible existe déjà : ", to,
         " — utilisez --force pour le remplacer.", call. = FALSE)
  }
  attente <- paste0(to, ".restauration")
  dkb_supprimer_base(attente)
  on.exit(dkb_supprimer_base(attente), add = TRUE)
  restauree <- dkb_import(backup_dir, attente)
  if (!dkb_identiques(manifeste, restauree)) {
    stop("Restauration abandonnée : la sauvegarde ne correspond pas à son ",
         "manifeste (", paste(dkb_ecarts(manifeste, restauree), collapse = " ; "),
         ").", call. = FALSE)
  }
  dir.create(dirname(to), recursive = TRUE, showWarnings = FALSE)
  # Un WAL résiduel de l'ancienne base serait rejoué sur la base restaurée
  dkb_supprimer_base(to)
  if (!file.rename(attente, to)) {
    stop("Restauration impossible vers ", to, call. = FALSE)
  }
  invisible(to)
}

# Vérifie qu'une sauvegarde se restaure à l'identique de son manifeste, et
# optionnellement de la base source si elle est encore disponible
dkb_verify <- function(backup_dir, db_path = NULL) {
  backup_dir <- dkb_norm(backup_dir)
  manifeste <- dkb_lire_manifeste(backup_dir)
  temporaire <- tempfile(fileext = ".duckdb")
  on.exit(dkb_supprimer_base(temporaire), add = TRUE)
  emp <- dkb_import(backup_dir, temporaire)
  ok_source <- NA
  if (!is.null(db_path)) {
    con <- dkb_connect(db_path)
    on.exit(dkb_deconnect(con), add = TRUE)
    ok_source <- dkb_identiques(dkb_fingerprint(con), emp)
  }
  par_table <- unique(emp[, c("table", "n_rows")])
  list(backup = backup_dir, manifeste = dkb_identiques(manifeste, emp),
       source = ok_source, ecarts = dkb_ecarts(manifeste, emp),
       tables = nrow(par_table), lignes = sum(par_table$n_rows))
}

dkb_oui_non <- function(x) {
  if (is.na(x)) "non comparée" else if (isTRUE(x)) "oui" else "NON"
}

dkb_base_defaut <- function() {
  env <- Sys.getenv("MALARIA_DB_PATH", "")
  if (nzchar(env)) env else "data/malaria.duckdb"
}

dkb_aide <- function() {
  cat(paste(
    "Sauvegarde / restauration de la base DuckDB (application arrêtée).",
    "",
    "  Rscript scripts/backup_duckdb.R backup  [--db <fichier.duckdb>] [--out <dossier>] [--keep 14]",
    "  Rscript scripts/backup_duckdb.R verify  --backup <dossier> [--db <fichier.duckdb>]",
    "  Rscript scripts/backup_duckdb.R restore --backup <dossier> --to <fichier.duckdb> [--force]",
    "",
    paste0("Base par défaut : ", dkb_base_defaut(), " (variable MALARIA_DB_PATH)"),
    sep = "\n"
  ), "\n")
  invisible(NULL)
}

dkb_main <- function(args) {
  if (!length(args) || args[1] %in% c("help", "--help", "-h")) return(dkb_aide())
  action <- args[1]
  if (!action %in% c("backup", "verify", "restore")) {
    stop("Action inconnue : ", action, " (backup, verify, restore)", call. = FALSE)
  }
  opts <- list(out = "data/backups", keep = "14", force = FALSE)
  args <- args[-1]
  i <- 1L
  while (i <= length(args)) {
    cle <- args[i]
    if (cle == "--force") {
      opts$force <- TRUE
      i <- i + 1L
      next
    }
    if (!cle %in% c("--db", "--out", "--keep", "--backup", "--to")) {
      stop("Option inconnue : ", cle, call. = FALSE)
    }
    if (i == length(args)) stop("Valeur manquante pour ", cle, call. = FALSE)
    opts[[sub("^--", "", cle)]] <- args[i + 1L]
    i <- i + 2L
  }

  if (action == "backup") {
    keep <- suppressWarnings(as.integer(opts$keep))
    if (is.na(keep) || keep < 0) {
      stop("--keep doit être un entier positif (0 : pas de rotation)", call. = FALSE)
    }
    base <- if (is.null(opts$db)) dkb_base_defaut() else opts$db
    res <- dkb_backup(base, out_root = opts$out, keep = keep)
    cat("Sauvegarde vérifiée et publiée : ", res$backup, "\n")
    par_table <- unique(res$fingerprint[, c("table", "n_rows")])
    cat(sprintf("  %d tables, %s lignes | DuckDB %s | %s\n", nrow(par_table),
                format(sum(par_table$n_rows), big.mark = " "),
                res$meta[["duckdb"]], res$meta[["date"]]))
    if (length(res$purges)) {
      cat("Rotation : ", length(res$purges), " sauvegarde(s) supprimée(s)\n")
    }
    return(invisible(res$backup))
  }

  if (action == "verify") {
    if (is.null(opts$backup)) stop("--backup <dossier> est requis", call. = FALSE)
    source <- opts$db
    if (is.null(source) && file.exists(dkb_base_defaut())) source <- dkb_base_defaut()
    v <- dkb_verify(opts$backup, db_path = source)
    cat("Sauvegarde ", v$backup, "\n")
    cat("  tables : ", v$tables, " | lignes : ",
        format(v$lignes, big.mark = " "), "\n", sep = "")
    cat("  conforme au manifeste : ", dkb_oui_non(v$manifeste), "\n", sep = "")
    cat("  identique à la source  : ", dkb_oui_non(v$source), "\n", sep = "")
    if (!is.null(source)) cat("  source comparée        : ", dkb_norm(source), "\n", sep = "")
    if (length(v$ecarts)) {
      cat("  écarts : ", paste(v$ecarts, collapse = " ; "), "\n", sep = "")
    }
    if (!isTRUE(v$manifeste)) stop("Sauvegarde NON CONFORME", call. = FALSE)
    return(invisible(TRUE))
  }

  # restore
  if (is.null(opts$backup) || is.null(opts$to)) {
    stop("--backup <dossier> et --to <fichier.duckdb> sont requis", call. = FALSE)
  }
  cible <- dkb_restore(opts$backup, opts$to, force = isTRUE(opts$force))
  cat("Restauration vérifiée : ", cible, "\n")
  invisible(cible)
}

# Exécuté seulement quand le script est invoqué directement
# (Rscript scripts/backup_duckdb.R …), jamais quand il est sourcé par un test.
if (sys.nframe() == 0L) {
  tryCatch(
    dkb_main(commandArgs(trailingOnly = TRUE)),
    error = function(e) {
      message("ERREUR : ", conditionMessage(e))
      quit(status = 1)
    }
  )
}
