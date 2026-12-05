# Vérifie le connecteur DHIS2 en isolation : UI, échec propre et connexion mockée.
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
  shiny::testServer(dhis2Server, args = args_server, {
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
  })

  # 2. Connexion réussie : toutes les réponses HTTP sont mockées.
  httr2::with_mocked_responses(function(req) {
    if (grepl("/system/info$", req$url)) {
      return(json_response(paste0(
        '{"instanceName":"Demo DHIS2","version":"2.40.1",',
        '"buildTime":"2026-01-01","revision":"abc123",',
        '"databaseInfo":{"name":"dhis2"},"javaVersion":"17"}'
      )))
    }
    if (grepl("/dataSets", req$url, fixed = TRUE)) {
      return(json_response('{"dataSets":[{"id":"ds1","displayName":"Enquete SMART"}]}'))
    }
    if (grepl("/programs", req$url, fixed = TRUE)) {
      return(json_response('{"programs":[{"id":"pr1","displayName":"Programme","programType":"WITH_REGISTRATION"}]}'))
    }
    if (grepl("/organisationUnits", req$url, fixed = TRUE)) {
      return(json_response(paste0(
        '{"organisationUnits":[',
        '{"id":"ou1","displayName":"Nord","path":"/root/ou1","level":2},',
        '{"id":"ou2","displayName":"Sud","path":"/root/ou2","level":2}]}'
      )))
    }
    json_response('{"message":"endpoint inattendu"}', status = 404)
  }, {
    shiny::testServer(dhis2Server, args = args_server, {
      session$setInputs(
        dhis2_url = "https://dhis.example.org",
        dhis2_user = "demo",
        dhis2_pass = "secret",
        btn_dhis2_connect = 1
      )
      session$flushReact()
      if (is.null(dhis2_creds())) stop("Connexion DHIS2 mockée refusée")
      statut <- paste(as.character(output$dhis2_status_ui), collapse = "")
      if (!grepl("https://dhis.example.org/api", statut, fixed = TRUE))
        stop("Statut connecté absent")
      infos <- paste(as.character(output$dhis2_server_info_ui), collapse = "")
      if (!grepl("Demo DHIS2", infos, fixed = TRUE))
        stop("Informations serveur absentes")
      if (!grepl("2.40.1", infos, fixed = TRUE))
        stop("Version serveur absente")

      session$setInputs(ou_level = "2", btn_load_ou = 1)
      session$flushReact()
      ous <- paste(as.character(output$ou_list_ui), collapse = "")
      if (!grepl("Nord", ous, fixed = TRUE) || !grepl("Sud", ous, fixed = TRUE))
        stop("Organisation units absentes")
      cat("connexion mockée      : statut, infos et org units OK\n")
    })
  })
  TRUE
}, error = function(e) {
  cat("MOD_DHIS2_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_DHIS2_OK\n") else quit(status = 1)
