# Vérifie le Journal d'audit persistant en isolation avec un journal synthétique.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

# Journal persistant isolé : ne jamais toucher logs/audit.jsonl.
Sys.setenv(NUTRIANALYSE_AUDIT_FILE = tempfile("audit_check_", fileext = ".jsonl"))

source("app_v2_final.R", local = FALSE)

html <- as.character(auditTrailUI("audit"))
ids <- c(
  "audit-audit_counter", "audit-audit_export_csv", "audit-audit_export_json",
  "audit-audit_clear", "audit-stat_total", "audit-stat_imports",
  "audit-stat_analyses", "audit-stat_duration", "audit-filter_module",
  "audit-filter_action", "audit-audit_table", "audit-audit_store_status",
  "audit-audit_store_table", "audit-audit_timeline",
  "audit-data_integrity_panel", "audit-data_hash_history",
  "audit-audit_by_module", "audit-audit_timeline_chart"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_AUDIT_TRAIL_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_AUDIT_TRAIL_UI_OK |", length(ids), "IDs namespacés\n")

set.seed(53)
d <- data.frame(
  region = rep(c("Nord", "Sud"), each = 10),
  GAM = round(runif(20, 0.03, 0.15), 3),
  stringsAsFactors = FALSE
)

log_rv <- shiny::reactiveVal(list(
  list(timestamp = Sys.time(), module = "Import", action = "import",
       details = "Import CSV synthétique"),
  list(timestamp = Sys.time(), module = "Qualité", action = "quality_audit",
       details = "Contrôle de plausibilité"),
  list(timestamp = Sys.time(), module = "Prévisions", action = "model",
       details = "Ajustement ETS")
))

ok <- tryCatch({
  shiny::testServer(
    auditTrailServer,
    args = list(
      df_f = shiny::reactive(d),
      mapped_data = shiny::reactive(d),
      audit_log_rv = log_rv,
      lang = shiny::reactive("fr")
    ),
    {
      session$setInputs(filter_module = "all", filter_action = "all")
      session$flushReact()
      cat("audit_counter      :", class(output$audit_counter)[1], "\n")
      cat("audit_table        :", class(output$audit_table)[1], "\n")
      cat("stat_total         :", class(output$stat_total)[1], "\n")
      cat("audit_store_status :", class(output$audit_store_status)[1], "\n")
      cat("audit_store_table  :", class(output$audit_store_table)[1], "\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_AUDIT_TRAIL_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_AUDIT_TRAIL_OK\n") else quit(status = 1)
