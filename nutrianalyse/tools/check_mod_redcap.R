# Vérifie REDCap en isolation : UI, échec propre, connexion mockée, export,
# dictionnaire, import, logs et téléchargements réels.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)
load_lazy_module("redcap")

html <- as.character(redcapUI("rc"))
ids <- c(
  "rc-rc_url", "rc-rc_token", "rc-btn_rc_connect", "rc-btn_rc_disc",
  "rc-rc_status_ui", "rc-rc_project_info_ui", "rc-rc_instruments_ui",
  "rc-rc_events_ui", "rc-rc_instr_select_ui", "rc-rc_event_select_ui",
  "rc-rc_fields_type", "rc-rc_fields_select_ui", "rc-rc_record_ids",
  "rc-rc_date_begin", "rc-rc_date_end", "rc-btn_rc_export",
  "rc-rc_n_records", "rc-rc_n_fields", "rc-rc_n_complete", "rc-rc_n_missing",
  "rc-rc_export_msg_ui", "rc-rc_dl_csv", "rc-rc_dl_excel",
  "rc-btn_rc_import", "rc-rc_data_table", "rc-btn_rc_load_dict",
  "rc-dict_filter", "rc-dict_type_filter", "rc-rc_dl_dict",
  "rc-rc_dict_summary_ui", "rc-rc_dict_table", "rc-rc_import_preview_ui",
  "rc-btn_rc_write", "rc-rc_import_status_ui", "rc-rc_import_preview_table",
  "rc-log_user", "rc-log_date_begin", "rc-log_date_end", "rc-log_limit",
  "rc-btn_rc_load_logs", "rc-rc_dl_logs", "rc-rc_logs_table"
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

ui_text <- function(x) {
  if (is.list(x) && !is.null(x$html)) x <- x$html
  paste(as.character(x), collapse = "")
}

imported <- NULL
args_server <- list(
  mapped_data = shiny::reactive(data.frame(
    record_id = c("1", "2"), age = c(24, 31), sexe = c("M", "F"),
    stringsAsFactors = FALSE
  )),
  set_mapped_data = function(df) imported <<- df,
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
    if (!is.null(rc_creds())) stop("Connexion REDCap invalide acceptée")
    statut <- ui_text(output$rc_status_ui)
    if (!nzchar(statut)) stop("Statut déconnecté vide")
    infos <- ui_text(output$rc_project_info_ui)
    if (!nzchar(infos)) stop("Message projet absent après échec")
    instr <- ui_text(output$rc_instruments_ui)
    if (!nzchar(instr)) stop("Message instruments absent après échec")
    cat("échec propre       : statut, projet et instruments OK\n")
  })

  # 2. Connexion réussie : toutes les réponses HTTP sont mockées.
  requete_records <- NULL
  requete_import  <- NULL
  httr2::with_mocked_responses(function(req) {
    contenu <- tryCatch(as.character(req$body$data$content), error = function(e) "")
    action  <- tryCatch(as.character(req$body$data$action), error = function(e) "")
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
    if (identical(contenu, "metadata")) {
      return(json_response(paste0(
        '[{"field_name":"record_id","field_label":"Identifiant","field_type":"text",',
        '"form_name":"form1","field_note":"","select_choices_or_calculations":"","required_field":"y"},',
        '{"field_name":"age","field_label":"Age","field_type":"number",',
        '"form_name":"form1","field_note":"","select_choices_or_calculations":"","required_field":"y"},',
        '{"field_name":"sexe","field_label":"Sexe","field_type":"dropdown",',
        '"form_name":"form1","field_note":"","select_choices_or_calculations":"1,M;2,F","required_field":"n"}]'
      )))
    }
    if (identical(contenu, "log")) {
      return(json_response(paste0(
        '[{"log_id":1,"timestamp":"2026-01-01 10:00","username":"alice",',
        '"action":"Update","record":"1"},',
        '{"log_id":2,"timestamp":"2026-01-02 11:00","username":"bob",',
        '"action":"Create","record":"2"}]'
      )))
    }
    if (identical(contenu, "record") && identical(action, "import")) {
      requete_import <<- req
      return(json_response('{"count":2}'))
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

      statut <- ui_text(output$rc_status_ui)
      if (!grepl("redcap.example.org/api", statut, fixed = TRUE))
        stop("Statut connecté absent")
      infos <- ui_text(output$rc_project_info_ui)
      if (!grepl("Demo REDCap", infos, fixed = TRUE))
        stop("Informations projet absentes")
      if (!grepl("42", infos, fixed = TRUE))
        stop("Identifiant projet absent")

      # Listes et sélecteurs d'instruments / événements
      instruments <- ui_text(output$rc_instruments_ui)
      if (!grepl("Formulaire 1", instruments, fixed = TRUE))
        stop("Instruments absents")
      evenements <- ui_text(output$rc_events_ui)
      if (!grepl("Baseline", evenements, fixed = TRUE))
        stop("Événements absents")
      instr_sel <- ui_text(output$rc_instr_select_ui)
      if (!grepl("form1", instr_sel, fixed = TRUE))
        stop("Sélecteur d'instruments vide")
      evt_sel <- ui_text(output$rc_event_select_ui)
      if (!grepl("baseline_arm_1", evt_sel, fixed = TRUE))
        stop("Sélecteur d'événements vide")

      # Export des enregistrements avec tous les paramètres
      session$setInputs(
        rc_fields_type = "select",
        rc_selected_fields = c("record_id", "age"),
        rc_record_ids = "1,2",
        rc_date_begin = "2025-01-01",
        rc_date_end = "2026-01-01",
        rc_export_forms = "form1",
        rc_export_events = "baseline_arm_1",
        btn_rc_export = 1
      )
      session$flushReact()
      if (is.null(rc_data()) || nrow(rc_data()) != 2)
        stop("Export REDCap vide")
      if (is.null(requete_records))
        stop("Requête record non reçue")
      params <- requete_records$body$data
      attendus <- c(
        forms = "form1",
        events = "baseline_arm_1",
        fields = "record_id,age",
        records = "1,2",
        dateRangeBegin = "2025-01-01",
        dateRangeEnd = "2026-01-01"
      )
      for (nm in names(attendus)) {
        recu <- tryCatch(utils::URLdecode(as.character(params[[nm]])), error = function(e) "")
        if (!identical(recu, unname(attendus[nm])))
          stop("Paramètre d'export ", nm, " incorrect : ", recu)
      }

      # Compteurs et message d'export
      if (!grepl("2", ui_text(output$rc_n_records), fixed = TRUE))
        stop("Compteur de lignes absent")
      if (!grepl("3", ui_text(output$rc_n_fields), fixed = TRUE))
        stop("Compteur de colonnes absent")
      if (!grepl("2", ui_text(output$rc_n_complete), fixed = TRUE))
        stop("Compteur de formulaires complets absent")
      if (!grepl("0", ui_text(output$rc_n_missing), fixed = TRUE))
        stop("Compteur de valeurs manquantes absent")
      msg <- ui_text(output$rc_export_msg_ui)
      if (!grepl("2", msg, fixed = TRUE)) stop("Message d'export vide")
      tableau <- output$rc_data_table
      if (is.null(tableau)) stop("Table REDCap vide")

      # Téléchargements réels
      p_csv <- output$rc_dl_csv
      if (!is.character(p_csv) || !file.exists(p_csv)) stop("Export CSV absent")
      csv <- utils::read.csv(p_csv, check.names = FALSE)
      if (nrow(csv) != 2 || ncol(csv) != 3) stop("Export CSV incorrect")
      p_xlsx <- output$rc_dl_excel
      if (!is.character(p_xlsx) || !file.exists(p_xlsx)) stop("Export Excel absent")
      if (file.info(p_xlsx)$size <= 0) stop("Export Excel vide")

      # Transmission à l'application
      session$setInputs(btn_rc_import = 1)
      session$flushReact()
      if (is.null(imported) || nrow(imported) != 2)
        stop("Données non transmises à l'application")

      # Dictionnaire des données
      session$setInputs(btn_rc_load_dict = 1)
      session$flushReact()
      if (is.null(rc_fields()) || nrow(rc_fields()) != 3)
        stop("Dictionnaire non chargé")
      resume <- ui_text(output$rc_dict_summary_ui)
      if (!grepl("dropdown", resume, fixed = TRUE))
        stop("Résumé du dictionnaire vide")
      dict <- output$rc_dict_table
      if (is.null(dict)) stop("Table du dictionnaire vide")

      session$setInputs(dict_filter = "sexe", dict_type_filter = "")
      session$flushReact()
      dict_filtre <- dict_filtered()
      if (is.null(dict_filtre) || nrow(dict_filtre) != 1)
        stop("Filtre texte du dictionnaire incorrect")

      session$setInputs(dict_filter = "", dict_type_filter = "number")
      session$flushReact()
      if (nrow(dict_filtered()) != 1) stop("Filtre type du dictionnaire incorrect")

      session$setInputs(dict_filter = "", dict_type_filter = "")
      session$flushReact()
      p_dict <- output$rc_dl_dict
      if (!is.character(p_dict) || !file.exists(p_dict)) stop("Export dictionnaire absent")
      dict_csv <- utils::read.csv(p_dict, check.names = FALSE)
      if (nrow(dict_csv) != 3) stop("Export dictionnaire incomplet")

      # Sélecteur de champs
      session$setInputs(rc_fields_type = "select")
      session$flushReact()
      champs <- ui_text(output$rc_fields_select_ui)
      if (!grepl("sexe", champs, fixed = TRUE)) stop("Sélecteur de champs vide")

      # Aperçu et import vers REDCap
      preview <- ui_text(output$rc_import_preview_ui)
      if (!grepl("2", preview, fixed = TRUE)) stop("Aperçu d'import vide")
      if (is.null(output$rc_import_preview_table)) stop("Table d'aperçu vide")
      session$setInputs(btn_rc_write = 1, rc_import_overwrite = TRUE)
      session$flushReact()
      if (is.null(requete_import)) stop("Requête d'import non reçue")
      if (!identical(as.character(requete_import$body$data$overwriteBehavior), "overwrite"))
        stop("Comportement d'écrasement non transmis")
      import_msg <- ui_text(output$rc_import_status_ui)
      if (!grepl("2", import_msg, fixed = TRUE)) stop("Statut d'import vide")

      # Logs et export CSV
      session$setInputs(
        log_user = "alice",
        log_date_begin = "2025-12-01",
        log_date_end = "2026-01-01",
        log_limit = 1000,
        btn_rc_load_logs = 1
      )
      session$flushReact()
      if (is.null(rc_logs_data()) || nrow(rc_logs_data()) != 2)
        stop("Logs non chargés")
      if (is.null(output$rc_logs_table)) stop("Table des logs vide")
      p_logs <- output$rc_dl_logs
      if (!is.character(p_logs) || !file.exists(p_logs)) stop("Export des logs absent")
      logs_csv <- utils::read.csv(p_logs, check.names = FALSE)
      if (nrow(logs_csv) != 2) stop("Export des logs incomplet")

      # Déconnexion
      session$setInputs(btn_rc_disc = 1)
      session$flushReact()
      if (!is.null(rc_creds())) stop("Déconnexion REDCap ineffective")

      cat("connexion mockée   : projet, instruments, événements et sélecteurs OK\n")
      cat("export             : 2 lignes × 3 colonnes | 6 paramètres vérifiés\n")
      cat("dictionnaire       : 3 champs | filtres texte/type | export CSV réel\n")
      cat("import             : 2 enregistrements | overwrite transmis\n")
      cat("logs               : 2 entrées | export CSV réel | déconnexion OK\n")
    })
  })
  TRUE
}, error = function(e) {
  cat("MOD_REDCAP_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_REDCAP_OK | 2 scénarios, 23 sorties\n") else quit(status = 1)
