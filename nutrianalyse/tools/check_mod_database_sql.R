# Vérifie le connecteur SQL en isolation sur une base SQLite temporaire :
# échec propre, connexion, schéma, requêtes, garde lecture seule, confirmation
# d'écriture, historique, export CSV, import et écriture de table.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)
load_lazy_module("database_sql")

html <- as.character(databaseSQLUI("sql"))
ids <- c(
  "sql-db_type", "sql-sqlite_file", "sql-btn_connect", "sql-btn_disconnect",
  "sql-conn_status_ui", "sql-db_readonly", "sql-db_write_warning",
  "sql-schema_tables_ui", "sql-schema_cols_ui",
  "sql-sql_query", "sql-btn_run_query", "sql-btn_clear_query",
  "sql-query_results_table", "sql-stat_rows", "sql-stat_cols", "sql-stat_time",
  "sql-stat_status", "sql-query_message_ui", "sql-btn_export_csv",
  "sql-btn_import_app", "sql-query_history_ui",
  "sql-btn_clear_history", "sql-write_preview_info", "sql-write_table_name",
  "sql-write_mode", "sql-write_rownames", "sql-btn_write_db",
  "sql-write_status_ui"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_DATABASE_SQL_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_DATABASE_SQL_UI_OK |", length(ids), "IDs namespacés\n")

ui_text <- function(x) {
  if (is.list(x) && !is.null(x$html)) x <- x$html
  paste(as.character(x), collapse = "")
}

db_path <- tempfile("nutri_sql_", fileext = ".sqlite")
con <- DBI::dbConnect(RSQLite::SQLite(), db_path)
DBI::dbWriteTable(con, "mesures", data.frame(
  id = 1:5,
  GAM = c(0, 1, 0, 0, 1),
  poids = c(10.2, 11.4, 9.8, 12.1, 10.9)
))
DBI::dbDisconnect(con)

source_df <- data.frame(
  id = 1:5,
  GAM = c(0, 1, 0, 0, 1),
  poids = c(10.2, 11.4, 9.8, 12.1, 10.9)
)
store <- new.env(parent = emptyenv())

ok <- tryCatch({
  # 1. Échec propre : dossier inexistant.
  shiny::testServer(
    databaseSQLServer,
    args = list(
      mapped_data = shiny::reactive(source_df),
      set_mapped_data = function(df) assign("imported", df, envir = store),
      lang = shiny::reactive("fr"),
      audit_log = NULL
    ),
    {
      session$setInputs(
        db_type = "sqlite",
        sqlite_file = list(
          datapath = file.path(tempdir(), "dossier_absent_nutri", "x.sqlite"),
          name = "x.sqlite"
        ),
        db_readonly = TRUE,
        btn_connect = 1
      )
      session$flushReact()
      if (!is.null(conn_state())) stop("Connexion SQLite invalide acceptée")
      if (!nzchar(ui_text(output$conn_status_ui)))
        stop("Statut déconnecté vide")
      cat("échec propre       : statut déconnecté OK\n")
    }
  )

  # 2. Connexion réussie et workflows complets.
  shiny::testServer(
    databaseSQLServer,
    args = list(
      mapped_data = shiny::reactive(source_df),
      set_mapped_data = function(df) assign("imported", df, envir = store),
      lang = shiny::reactive("fr"),
      audit_log = NULL
    ),
    {
      session$setInputs(
        db_type = "sqlite",
        sqlite_file = list(datapath = db_path, name = basename(db_path)),
        db_readonly = TRUE,
        btn_connect = 1
      )
      session$flushReact()
      if (is.null(conn_state())) stop("Connexion SQLite refusée")
      statut <- ui_text(output$conn_status_ui)
      if (!grepl("SQLITE", statut, fixed = TRUE))
        stop("Statut connecté sans type SQLite")
      tables <- ui_text(output$schema_tables_ui)
      if (!grepl("mesures", tables, fixed = TRUE))
        stop("Table mesures absente du schéma")

      # Colonnes du schéma
      session$setInputs(selected_table = "mesures")
      session$flushReact()
      colonnes <- ui_text(output$schema_cols_ui)
      if (!grepl("GAM", colonnes, fixed = TRUE) ||
          !grepl("poids", colonnes, fixed = TRUE))
        stop("Colonnes du schéma absentes")

      # Avertissement d'écriture selon le mode lecture seule
      if (!is.null(output$db_write_warning))
        stop("Avertissement d'écriture affiché en lecture seule")
      session$setInputs(db_readonly = FALSE)
      session$flushReact()
      if (is.null(output$db_write_warning))
        stop("Avertissement d'écriture absent en mode écriture")

      # Requête SELECT
      session$setInputs(
        db_readonly = TRUE,
        sql_query = "SELECT * FROM mesures",
        btn_run_query = 1
      )
      session$flushReact()
      if (is.null(query_result()) || nrow(query_result()) != 5)
        stop("Requête SELECT vide")
      if (!grepl("5", ui_text(output$stat_rows), fixed = TRUE))
        stop("Compteur de lignes absent")
      if (!grepl("3", ui_text(output$stat_cols), fixed = TRUE))
        stop("Compteur de colonnes absent")
      if (!grepl("ms", ui_text(output$stat_time), fixed = TRUE))
        stop("Temps d'exécution absent")
      if (!grepl("text-success", ui_text(output$stat_status), fixed = TRUE))
        stop("Statut de requête positif absent")
      message_ok <- ui_text(output$query_message_ui)
      if (!grepl("alert-success", message_ok, fixed = TRUE))
        stop("Message de succès absent")
      if (is.null(output$query_results_table)) stop("Table de résultats vide")

      # Historique et rappel d'une requête
      historique <- ui_text(output$query_history_ui)
      if (!grepl("SELECT", historique, fixed = TRUE))
        stop("Historique des requêtes vide")
      session$setInputs(hist_click = 1)
      session$flushReact()
      if (!identical(input$sql_query, "SELECT * FROM mesures"))
        stop("Rappel de l'historique incorrect")

      # Export CSV réel
      p_csv <- output$btn_export_csv
      if (!is.character(p_csv) || !file.exists(p_csv)) stop("Export CSV absent")
      csv <- utils::read.csv(p_csv, check.names = FALSE)
      if (nrow(csv) != 5 || ncol(csv) != 3) stop("Export CSV incorrect")

      # Import vers l'application
      session$setInputs(btn_import_app = 1)
      session$flushReact()
      if (is.null(store$imported) || nrow(store$imported) != 5)
        stop("Résultats SQL non transmis à l'application")
      rm("imported", envir = store)

      # Garde lecture seule : DELETE bloqué
      session$setInputs(sql_query = "DELETE FROM mesures", btn_run_query = 2)
      session$flushReact()
      if (!is.null(query_result())) stop("Résultat conservé après requête bloquée")
      message_bloque <- ui_text(output$query_message_ui)
      if (!grepl("alert-danger", message_bloque, fixed = TRUE))
        stop("Message de blocage absent")
      if (!grepl("text-danger", ui_text(output$stat_status), fixed = TRUE))
        stop("Statut d'erreur absent après blocage")

      # Confirmation d'écriture : UPDATE sans WHERE
      session$setInputs(
        db_readonly = FALSE,
        sql_query = "UPDATE mesures SET poids = poids",
        btn_run_query = 3
      )
      session$flushReact()
      if (!identical(pending_sql(), "UPDATE mesures SET poids = poids"))
        stop("Requête en attente de confirmation absente")
      session$setInputs(db_confirm_write = 1)
      session$flushReact()
      if (!is.null(pending_sql())) stop("Requête en attente non consommée")
      if (!grepl("5", ui_text(output$query_message_ui), fixed = TRUE))
        stop("Nombre de lignes affectées absent")

      # Historique effacé
      session$setInputs(btn_clear_history = 1)
      session$flushReact()
      if (length(query_hist()) != 0) stop("Historique non effacé")
      if (!nzchar(ui_text(output$query_history_ui)))
        stop("Message d'historique vide absent")

      # Aperçu et écriture d'une table depuis les données mappées
      apercu <- ui_text(output$write_preview_info)
      if (!grepl("5 lignes", apercu, fixed = TRUE))
        stop("Aperçu d'écriture incorrect")
      session$setInputs(
        write_table_name = "copie",
        write_mode = "overwrite",
        write_rownames = FALSE,
        btn_write_db = 1
      )
      session$flushReact()
      session$setInputs(confirm_write_db = 1)
      session$flushReact()
      write_msg <- ui_text(output$write_status_ui)
      if (!grepl("alert-success", write_msg, fixed = TRUE))
        stop("Statut d'écriture absent")

      # Déconnexion
      session$setInputs(btn_disconnect = 1)
      session$flushReact()
      if (!is.null(conn_state())) stop("Déconnexion SQL ineffective")
      if (grepl("SQLITE", ui_text(output$conn_status_ui), fixed = TRUE))
        stop("Statut toujours connecté après déconnexion")

      cat("schéma             : table mesures | colonnes GAM, poids\n")
      cat("requête SELECT     : 5 lignes × 3 colonnes | 5 ms et plus\n")
      cat("historique         : rappel et effacement OK\n")
      cat("export CSV         : 5 lignes × 3 colonnes | import app OK\n")
      cat("lecture seule      : DELETE bloqué | UPDATE confirmé, 5 lignes\n")
      cat("écriture de table  : copie créée depuis les données mappées\n")
    }
  )

  # Vérifications hors session : base intacte et table copiée.
  con2 <- DBI::dbConnect(RSQLite::SQLite(), db_path)
  n <- DBI::dbGetQuery(con2, "SELECT COUNT(*) AS n FROM mesures")$n
  n_copie <- DBI::dbGetQuery(con2, "SELECT COUNT(*) AS n FROM copie")$n
  DBI::dbDisconnect(con2)
  if (n != 5) stop("Ecriture non bloquee : ", n, " lignes restantes")
  if (n_copie != 5) stop("Table copie incorrecte : ", n_copie, " lignes")
  cat("garde lecture seule : DELETE bloqué,", n, "lignes intactes\n")
  cat("table copie        :", n_copie, "lignes\n")
  TRUE
}, error = function(e) {
  cat("MOD_DATABASE_SQL_FAIL:", conditionMessage(e), "\n")
  FALSE
})

unlink(db_path)
if (ok) cat("CHECK_MOD_DATABASE_SQL_OK | 2 scénarios, 14 sorties\n") else quit(status = 1)
