# Vérifie ODK/Kobo en isolation : UI, échec propre et connexions mockées.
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
  "odk-odk_forms_ui", "odk-odk_form_detail_ui",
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

json_response <- function(body, status = 200) {
  httr2::response(
    status,
    body = charToRaw(body),
    headers = list(`Content-Type` = "application/json")
  )
}

args_server <- list(
  mapped_data = shiny::reactive(NULL),
  set_mapped_data = NULL,
  lang = shiny::reactive("fr"),
  audit_log = NULL
)

ok <- tryCatch({
  # 1. Échec propre : aucun serveur sur le port 9.
  shiny::testServer(odkCentralServer, args = args_server, {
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
  })

  # 2. Connexions réussies : toutes les réponses HTTP sont mockées.
  httr2::with_mocked_responses(function(req) {
    if (grepl("/v1/sessions$", req$url)) {
      return(json_response('{"token":"tok123","expiresAt":"2026-12-31"}'))
    }
    if (grepl("/v1/projects$", req$url)) {
      return(json_response('[{"id":1,"name":"Projet Demo"},{"id":2,"name":"Projet Secondaire"}]'))
    }
    if (grepl("/forms$", req$url)) {
      return(json_response(paste0(
        '[{"xmlFormId":"form1","name":"Formulaire Demo","version":"1",',
        '"state":"open","submissions":12}]'
      )))
    }
    if (grepl("/forms/[^/]+$", req$url)) {
      return(json_response(paste0(
        '{"xmlFormId":"form1","name":"Formulaire Demo","version":"1",',
        '"state":"open","submissions":12,"createdAt":"2026-01-01T00:00:00Z",',
        '"updatedAt":"2026-01-02T00:00:00Z","publishedAt":"2026-01-03T00:00:00Z"}'
      )))
    }
    if (grepl("/api/v2/me/?$", req$url)) {
      return(json_response('{"username":"demo","displayName":"Demo Kobo"}'))
    }
    if (grepl("/api/v2/assets/\\?", req$url)) {
      return(json_response(paste0(
        '{"results":[{"uid":"abc123","name":"Enquete SMART",',
        '"has_deployment":true,"deployment__active":true,',
        '"deployment__submission_count":12,"asset_type":"survey",',
        '"date_modified":"2026-01-01T10:00:00Z"}]}'
      )))
    }
    json_response('{"message":"endpoint inattendu"}', status = 404)
  }, {
    shiny::testServer(odkCentralServer, args = args_server, {
      session$setInputs(
        odk_url = "https://odk.example.org",
        odk_email = "demo@example.org",
        odk_pass = "secret",
        btn_odk_connect = 1
      )
      session$flushReact()
      if (is.null(odk_token())) stop("Connexion ODK mockée refusée")
      projets <- paste(as.character(output$odk_projects_ui), collapse = "")
      if (!grepl("Projet Demo", projets, fixed = TRUE))
        stop("Projets ODK absents")

      session$setInputs(odk_project_id = 1, btn_load_forms = 1)
      session$flushReact()
      formulaires <- paste(as.character(output$odk_forms_ui), collapse = "")
      if (!grepl("Formulaire Demo", formulaires, fixed = TRUE))
        stop("Formulaires ODK absents")

      session$setInputs(odk_form_click = "form1")
      session$flushReact()
      detail <- paste(as.character(output$odk_form_detail_ui), collapse = "")
      if (!grepl("Formulaire Demo", detail, fixed = TRUE))
        stop("Détail du formulaire ODK absent")

      session$setInputs(
        kobo_server = "https://kf.kobotoolbox.org",
        kobo_token = "tok-kobo",
        btn_kobo_connect = 1
      )
      session$flushReact()
      if (is.null(kobo_creds())) stop("Connexion Kobo mockée refusée")
      assets <- paste(as.character(output$kobo_assets_ui), collapse = "")
      if (!grepl("Enquete SMART", assets, fixed = TRUE))
        stop("Assets Kobo absents")
      cat("connexions mockées : projets, formulaires ODK et assets Kobo OK\n")
    })
  })
  TRUE
}, error = function(e) {
  cat("MOD_ODK_CENTRAL_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_ODK_CENTRAL_OK\n") else quit(status = 1)
