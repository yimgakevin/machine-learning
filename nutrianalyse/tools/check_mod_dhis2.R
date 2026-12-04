# Vérifie le connecteur DHIS2 en isolation : UI, état initial et échec propre.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)
load_lazy_module("dhis2")

html <- as.character(dhis2UI("dhis2"))
ids <- c(
  "dhis2-dhis2_url", "dhis2-dhis2_user", "dhis2-dhis2_pass",
  "dhis2-btn_dhis2_connect", "dhis2-dhis2_status_ui",
  "dhis2-dhis2_server_info_ui", "dhis2-btn_load_ou", "dhis2-ou_list_ui",
  "dhis2-analytics_table"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_DHIS2_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_DHIS2_UI_OK |", length(ids), "IDs namespacés\n")

ok <- tryCatch({
  shiny::testServer(
    dhis2Server,
    args = list(
      mapped_data = shiny::reactive(NULL),
      set_mapped_data = NULL,
      lang = shiny::reactive("fr"),
      audit_log = NULL
    ),
    {
      session$setInputs(
        dhis2_url = "http://127.0.0.1:9",
        dhis2_user = "demo",
        dhis2_pass = "demo",
        btn_dhis2_connect = 1
      )
      session$flushReact()
      cat("dhis2_status_ui       :", class(output$dhis2_status_ui)[1], "\n")
      cat("dhis2_server_info_ui  :", class(output$dhis2_server_info_ui)[1], "\n")
      cat("ou_list_ui            :", class(output$ou_list_ui)[1], "\n")
      if (!is.null(dhis2_creds())) stop("Connexion invalide acceptée")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_DHIS2_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_DHIS2_OK\n") else quit(status = 1)
