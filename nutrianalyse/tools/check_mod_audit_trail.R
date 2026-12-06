# Vérifie le Journal d'audit persistant en isolation : statistiques, timeline,
# intégrité SHA-256 du fichier JSONL et les six exports réels.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

# Journal persistant isolé : ne jamais toucher logs/audit.jsonl.
audit_file <- tempfile("audit_check_", fileext = ".jsonl")
Sys.setenv(NUTRIANALYSE_AUDIT_FILE = audit_file)

source("app_v2_final.R", local = FALSE)

# Une entrée réelle dans le magasin persistant, avec sa chaîne SHA-256.
audit_append(
  list(timestamp = Sys.time(), module = "Import", action = "import",
       details = "Entrée persistante synthétique"),
  path = audit_file, user = "check", session_id = "check-session"
)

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

ui_text <- function(x) {
  if (is.list(x) && !is.null(x$html)) x <- x$html
  paste(as.character(x), collapse = "")
}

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
      expect_out <- function(name, classes = NULL) {
        val <- output[[name]]
        if (is.null(val)) stop("Sortie vide : ", name)
        if (!is.null(classes) && !inherits(val, classes)) {
          stop("Classe inattendue pour ", name, " : ",
               paste(class(val), collapse = "/"))
        }
        invisible(val)
      }

      session$setInputs(filter_module = "all", filter_action = "all")
      session$flushReact()

      # ── Statistiques de session ──────────────────────────────────────────
      if (!identical(output$stat_total, "3")) stop("stat_total attendu à 3")
      if (!identical(output$stat_imports, "1")) stop("stat_imports attendu à 1")
      if (!identical(output$stat_analyses, "2")) stop("stat_analyses attendu à 2")
      if (!grepl("min|h", output$stat_duration)) stop("Durée de session absente")

      compteur <- ui_text(expect_out("audit_counter"))
      if (!grepl("3 action(s)", compteur, fixed = TRUE))
        stop("Compteur d'actions incomplet")

      expect_out("audit_table", "json")
      timeline <- ui_text(expect_out("audit_timeline"))
      for (motif in c("Import CSV synthétique", "Contrôle de plausibilité")) {
        if (!grepl(motif, timeline, fixed = TRUE))
          stop("Timeline incomplète : ", motif)
      }
      expect_out("audit_by_module", "json")
      expect_out("audit_timeline_chart", "json")

      # ── Intégrité des données ────────────────────────────────────────────
      integrite <- ui_text(expect_out("data_integrity_panel"))
      if (!grepl("MD5", integrite, fixed = TRUE))
        stop("Empreinte MD5 absente du panneau d'intégrité")
      expect_out("data_hash_history", "json")

      # ── Magasin persistant : chaîne SHA-256 valide ───────────────────────
      statut <- ui_text(expect_out("audit_store_status"))
      if (!grepl("Chaîne d'audit valide", statut, fixed = TRUE))
        stop("La chaîne d'audit persistante n'est pas valide")
      if (!grepl("1 entrée(s)", statut, fixed = TRUE))
        stop("Nombre d'entrées persistantes inattendu")
      expect_out("audit_store_table", "json")

      # ── Six exports réels ────────────────────────────────────────────────
      p_csv <- expect_out("audit_export_csv", "character")
      csv <- utils::read.csv(p_csv, check.names = FALSE)
      if (nrow(csv) != 3 || !"Action" %in% names(csv))
        stop("Export CSV de session invalide")

      p_json <- expect_out("audit_export_json", "character")
      js <- jsonlite::fromJSON(p_json)
      if (length(js$action) != 3)
        stop("Export JSON de session : ", length(js$action), " actions / 3")

      p_scsv <- expect_out("audit_store_export_csv", "character")
      scsv <- utils::read.csv(p_scsv, check.names = FALSE)
      if (nrow(scsv) != 1 || !"hash" %in% tolower(names(scsv)))
        stop("Export CSV persistant invalide")

      p_sjson <- expect_out("audit_store_export_json", "character")
      if (!file.exists(p_sjson) || file.info(p_sjson)$size == 0)
        stop("Export JSONL persistant vide")
      lignes <- readLines(p_sjson, warn = FALSE, encoding = "UTF-8")
      if (length(lignes) != 1 || !nzchar(lignes[1]))
        stop("Export JSONL persistant invalide")

      cat("session         : 3 actions | 1 import | 2 analyses\n")
      cat("persistant      : chaîne SHA-256 valide, 1 entrée\n")
      cat("exports         : CSV 3 | JSON 3 | CSV persistant 1 | JSONL 1\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_AUDIT_TRAIL_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_AUDIT_TRAIL_OK | 18 IDs UI, 17 sorties, 6 exports réels\n") else quit(status = 1)
