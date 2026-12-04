# Vérifie le connecteur REDCap en isolation : UI, état initial et échec propre.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)
load_lazy_module("redcap")

html <- as.character(redcapUI("rc"))
ids <- c(
  "rc-rc_url", "rc-rc_token", "rc-btn_rc_connect", "rc-rc_status_ui",
  "rc-rc_project_info_ui", "rc-rc_instruments_ui", "rc-rc_data_table",
  "rc-rc_dl_csv"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_REDCAP_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_REDCAP_UI_OK |", length(ids), "IDs namespacés\n")

ok <- tryCatch({
  shiny::testServer(
    redcapServer,
    args = list(
      mapped_data = shiny::reactive(NULL),
      set_mapped_data = NULL,
      lang = shiny::reactive("fr"),
      audit_log = NULL
    ),
    {
      session$setInputs(
        rc_url = "http://127.0.0.1:9",
        rc_token = "demo",
        btn_rc_connect = 1
      )
      session$flushReact()
      cat("rc_status_ui       :", class(output$rc_status_ui)[1], "\n")
      cat("rc_project_info_ui :", class(output$rc_project_info_ui)[1], "\n")
      cat("rc_instruments_ui  :", class(output$rc_instruments_ui)[1], "\n")
      if (!is.null(rc_creds())) stop("Connexion REDCap invalide acceptée")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_REDCAP_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_REDCAP_OK\n") else quit(status = 1)
