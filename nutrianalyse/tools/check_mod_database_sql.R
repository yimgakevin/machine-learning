# Vérifie le connecteur SQL en isolation sur une base SQLite temporaire.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)
load_lazy_module("database_sql")

html <- as.character(databaseSQLUI("sql"))
ids <- c(
  "sql-db_type", "sql-sqlite_file", "sql-btn_connect", "sql-conn_status_ui",
  "sql-schema_tables_ui", "sql-sql_query", "sql-btn_run_query",
  "sql-query_results_table", "sql-stat_rows", "sql-query_message_ui"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_DATABASE_SQL_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_DATABASE_SQL_UI_OK |", length(ids), "IDs namespacés\n")

db_path <- tempfile("nutri_sql_", fileext = ".sqlite")
con <- DBI::dbConnect(RSQLite::SQLite(), db_path)
DBI::dbWriteTable(con, "mesures", data.frame(
  id = 1:5,
  GAM = c(0, 1, 0, 0, 1),
  poids = c(10.2, 11.4, 9.8, 12.1, 10.9)
))
DBI::dbDisconnect(con)

ok <- tryCatch({
  shiny::testServer(
    databaseSQLServer,
    args = list(
      mapped_data = shiny::reactive(NULL),
      set_mapped_data = NULL,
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
      cat("conn_status_ui     :", class(output$conn_status_ui)[1], "\n")
      cat("schema_tables_ui   :", class(output$schema_tables_ui)[1], "\n")

      session$setInputs(
        selected_table = "mesures",
        sql_query = "SELECT * FROM mesures",
        btn_run_query = 1
      )
      session$flushReact()
      cat("query_results_table:", class(output$query_results_table)[1], "\n")
      cat("stat_rows          :", class(output$stat_rows)[1], "\n")

      # Une écriture doit être bloquée par le mode lecture seule.
      session$setInputs(
        sql_query = "DELETE FROM mesures",
        btn_run_query = 1
      )
      session$flushReact()
    }
  )

  con2 <- DBI::dbConnect(RSQLite::SQLite(), db_path)
  n <- DBI::dbGetQuery(con2, "SELECT COUNT(*) AS n FROM mesures")$n
  DBI::dbDisconnect(con2)
  if (n != 5) stop("Ecriture non bloquee : ", n, " lignes restantes")
  cat("garde lecture seule : DELETE bloqué,", n, "lignes intactes\n")
  TRUE
}, error = function(e) {
  cat("MOD_DATABASE_SQL_FAIL:", conditionMessage(e), "\n")
  FALSE
})

unlink(db_path)
if (ok) cat("CHECK_MOD_DATABASE_SQL_OK\n") else quit(status = 1)
