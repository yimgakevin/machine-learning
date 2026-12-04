# Vérifie le connecteur ODK/Kobo en isolation : UI, état initial et échec propre.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)
load_lazy_module("odk_central")

html <- as.character(odkCentralUI("odk"))
ids <- c(
  "odk-odk_url", "odk-odk_email", "odk-odk_pass", "odk-btn_odk_connect",
  "odk-odk_status_ui", "odk-odk_projects_ui",
  "odk-kobo_server", "odk-kobo_token", "odk-btn_kobo_connect",
  "odk-kobo_status_ui", "odk-kobo_assets_ui"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_ODK_CENTRAL_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_ODK_CENTRAL_UI_OK |", length(ids), "IDs namespacés\n")

ok <- tryCatch({
  shiny::testServer(
    odkCentralServer,
    args = list(
      mapped_data = shiny::reactive(NULL),
      set_mapped_data = NULL,
      lang = shiny::reactive("fr"),
      audit_log = NULL
    ),
    {
      session$setInputs(
        odk_url = "http://127.0.0.1:9",
        odk_email = "demo@example.org",
        odk_pass = "demo",
        btn_odk_connect = 1
      )
      session$flushReact()
      cat("odk_status_ui   :", class(output$odk_status_ui)[1], "\n")
      cat("odk_projects_ui :", class(output$odk_projects_ui)[1], "\n")
      if (!is.null(odk_token())) stop("Connexion ODK invalide acceptée")

      session$setInputs(
        kobo_server = "http://127.0.0.1:9",
        kobo_token = "demo",
        btn_kobo_connect = 1
      )
      session$flushReact()
      cat("kobo_status_ui  :", class(output$kobo_status_ui)[1], "\n")
      cat("kobo_assets_ui  :", class(output$kobo_assets_ui)[1], "\n")
      if (!is.null(kobo_creds())) stop("Connexion Kobo invalide acceptée")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_ODK_CENTRAL_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_ODK_CENTRAL_OK\n") else quit(status = 1)
