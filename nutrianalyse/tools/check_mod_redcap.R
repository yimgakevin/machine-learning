# Vérifie REDCap en isolation : UI, échec propre et connexion mockée.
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
  "rc-btn_rc_export", "rc-rc_n_records", "rc-rc_dl_csv"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_REDCAP_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_REDCAP_UI_OK |", length(ids), "IDs namespacés\n")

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
  shiny::testServer(redcapServer, args = args_server, {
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
  })

  # 2. Connexion réussie : toutes les réponses HTTP sont mockées.
  requete_records <- NULL
  httr2::with_mocked_responses(function(req) {
    contenu <- tryCatch(as.character(req$body$data$content), error = function(e) "")
    if (identical(contenu, "project")) {
      return(json_response(paste0(
        '{"project_title":"Demo REDCap","project_id":42,',
        '"is_longitudinal":1,"surveys_enabled":1,',
        '"purpose":0,"creation_time":"2026-01-01"}'
      )))
    }
    if (identical(contenu, "instrument")) {
      return(json_response('[{"instrument_name":"form1","instrument_label":"Formulaire 1"}]'))
    }
    if (identical(contenu, "event")) {
      return(json_response('[{"event_name":"Baseline","unique_event_name":"baseline_arm_1"}]'))
    }
    if (identical(contenu, "record")) {
      requete_records <<- req
      return(json_response(paste0(
        '[{"record_id":"1","age":24,"form1_complete":"2"},',
        '{"record_id":"2","age":31,"form1_complete":"2"}]'
      )))
    }
    json_response('{"error":"contenu inattendu"}', status = 400)
  }, {
    shiny::testServer(redcapServer, args = args_server, {
      session$setInputs(
        rc_url = "https://redcap.example.org",
        rc_token = "tok123",
        btn_rc_connect = 1
      )
      session$flushReact()
      if (is.null(rc_creds())) stop("Connexion REDCap mockée refusée")
      infos <- paste(as.character(output$rc_project_info_ui), collapse = "")
      if (!grepl("Demo REDCap", infos, fixed = TRUE))
        stop("Informations projet absentes")
      if (!grepl("42", infos, fixed = TRUE))
        stop("Identifiant projet absent")
      instruments <- paste(as.character(output$rc_instruments_ui), collapse = "")
      if (!grepl("Formulaire 1", instruments, fixed = TRUE))
        stop("Instruments absents")
      evenements <- paste(as.character(output$rc_events_ui), collapse = "")
      if (!grepl("Baseline", evenements, fixed = TRUE))
        stop("Événements absents")

      session$setInputs(rc_export_forms = "form1", btn_rc_export = 1)
      session$flushReact()
      if (is.null(rc_data()) || nrow(rc_data()) != 2)
        stop("Export REDCap vide")
      if (is.null(requete_records))
        stop("Requête record non reçue")
      forms_envoyes <- tryCatch(
        as.character(requete_records$body$data$forms),
        error = function(e) ""
      )
      if (!identical(forms_envoyes, "form1"))
        stop("Instrument non transmis à l'export")
      nb <- paste(as.character(output$rc_n_records), collapse = "")
      if (!grepl("2", nb, fixed = TRUE))
        stop("Compteur de lignes absent")
      tableau <- output$rc_data_table
      if (is.null(tableau)) stop("Table REDCap vide")
      cat("connexion mockée   : projet, instruments, événements et export OK\n")
    })
  })
  TRUE
}, error = function(e) {
  cat("MOD_REDCAP_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_REDCAP_OK\n") else quit(status = 1)
