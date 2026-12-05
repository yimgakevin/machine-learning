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
  "dhis2-btn_search_de", "dhis2-de_list_ui", "dhis2-btn_run_analytics",
  "dhis2-an_stat_rows", "dhis2-analytics_table", "dhis2-analytics_plot"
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

ui_text <- function(x) {
  if (is.list(x) && !is.null(x$html)) x <- x$html
  paste(as.character(x), collapse = "")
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
    if (grepl("/dataElements", req$url, fixed = TRUE)) {
      return(json_response('{"dataElements":[{"id":"de1","displayName":"GAM","shortName":"GAM","code":"GAM"}]}'))
    }
    if (grepl("/dataValueSets", req$url, fixed = TRUE)) {
      return(json_response(paste0(
        '{"dataValues":[',
        '{"dataElement":"de1","period":"2024","orgUnit":"ou1",',
        '"value":"12.5","dataSet":"ds1"}]}'
      )))
    }
    if (grepl("/events", req$url, fixed = TRUE)) {
      return(json_response(paste0(
        '{"events":[{"event":"ev1","status":"COMPLETED","program":"pr1",',
        '"orgUnit":"ou1","eventDate":"2024-03-01",',
        '"dataValues":[{"dataElement":"de1","value":"12.5"}]}]}'
      )))
    }
    if (grepl("/analytics", req$url, fixed = TRUE)) {
      return(json_response(paste0(
        '{"headers":[',
        '{"name":"dx","column":"Data","type":"java.lang.String"},',
        '{"name":"pe","column":"Period","type":"java.lang.String"},',
        '{"name":"ou","column":"Organisation unit","type":"java.lang.String"},',
        '{"name":"value","column":"Value","type":"java.lang.Double"}],',
        '"rows":[["de1","2024","ou1","12.5"],["de1","2024","ou2","8.0"]],',
        '"metaData":{"items":{',
        '"de1":{"name":"GAM"},"ou1":{"name":"Nord"},"ou2":{"name":"Sud"}}}}'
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
      statut <- ui_text(output$dhis2_status_ui)
      if (!grepl("https://dhis.example.org/api", statut, fixed = TRUE))
        stop("Statut connecté absent")
      infos <- ui_text(output$dhis2_server_info_ui)
      if (!grepl("Demo DHIS2", infos, fixed = TRUE))
        stop("Informations serveur absentes")
      if (!grepl("2.40.1", infos, fixed = TRUE))
        stop("Version serveur absente")

      session$setInputs(ou_level = "2", btn_load_ou = 1)
      session$flushReact()
      ous <- ui_text(output$ou_list_ui)
      if (!grepl("Nord", ous, fixed = TRUE) || !grepl("Sud", ous, fixed = TRUE))
        stop("Organisation units absentes")

      session$setInputs(ou_click = "ou1")
      session$flushReact()

      dvs_ou <- ui_text(output$dvs_ou_selector_ui)
      if (!grepl("Nord", dvs_ou, fixed = TRUE)) stop("Sélecteur DVS org unit vide")
      tr_ou <- ui_text(output$tr_ou_selector_ui)
      if (!grepl("Nord", tr_ou, fixed = TRUE)) stop("Sélecteur tracker org unit vide")

      session$setInputs(de_search = "", data_type = "dataElements", btn_search_de = 1)
      session$flushReact()
      des <- ui_text(output$de_list_ui)
      if (!grepl("GAM", des, fixed = TRUE))
        stop("Data elements absents")

      session$setInputs(
        de_click = "de1",
        period_type = "YEARLY",
        period_year_start = 2024,
        period_year_end = 2024,
        btn_run_analytics = 1
      )
      session$flushReact()
      lignes <- ui_text(output$an_stat_rows)
      if (!grepl("2", lignes, fixed = TRUE))
        stop("Analytics non chargées")
      tableau <- output$analytics_table
      if (is.null(tableau)) stop("Table analytics vide")

      # Statistiques et graphique analytics
      for (nm in c("an_stat_cols", "an_stat_periods", "an_stat_ous",
                   "analytics_msg_ui", "analytics_plot")) {
        if (is.null(output[[nm]])) stop("Sortie analytics vide : ", nm)
      }
      cols <- ui_text(output$an_stat_cols)
      n_cols <- suppressWarnings(as.integer(trimws(cols)))
      if (is.na(n_cols) || n_cols < 4) stop("Nombre de colonnes analytics incorrect : ", cols)
      periods <- ui_text(output$an_stat_periods)
      if (!grepl("1", periods, fixed = TRUE)) stop("Périodes analytics incorrectes")
      ous_stat <- ui_text(output$an_stat_ous)
      if (!grepl("2", ous_stat, fixed = TRUE)) stop("Org units analytics incorrectes")

      # Téléchargements analytics réels
      p_csv <- output$dl_analytics_csv
      if (!is.character(p_csv) || !file.exists(p_csv)) stop("Export CSV analytics absent")
      ana_csv <- utils::read.csv(p_csv, check.names = FALSE)
      if (nrow(ana_csv) != 2) stop("Export CSV analytics : ", nrow(ana_csv), " lignes")
      p_xlsx <- output$dl_analytics_excel
      if (!is.character(p_xlsx) || !file.exists(p_xlsx)) stop("Export Excel analytics absent")

      # Sélecteurs data sets / programmes / org units
      ds_ui <- ui_text(output$dataset_selector_ui)
      if (!grepl("Enquete SMART", ds_ui, fixed = TRUE)) stop("Data set selector vide")
      pr_ui <- ui_text(output$program_selector_ui)
      if (!grepl("Programme", pr_ui, fixed = TRUE)) stop("Program selector vide")
      selected <- ui_text(output$selected_ous_ui)
      if (!grepl("Nord", selected, fixed = TRUE)) stop("Org unit sélectionnée absente")

      # Aides DVS / tracker avant chargement
      if (is.null(output$dvs_msg_ui)) stop("Message DVS vide")
      if (is.null(output$tracker_msg_ui)) stop("Message tracker vide")

      # Data Value Sets
      session$setInputs(
        dvs_dataset_id = "ds1", dvs_period = "2024",
        dvs_ou_id = "ou1", dvs_children = FALSE, btn_load_dvs = 1
      )
      session$flushReact()
      dvs <- dvs_result()
      if (is.null(dvs) || nrow(dvs) != 1) stop("Data values sets non chargés")
      if (is.null(output$dvs_table)) stop("Table DVS vide")

      # Tracker / événements
      session$setInputs(
        tr_program_id = "pr1", tr_ou_id = "ou1",
        tr_start_date = "2024-01-01", tr_end_date = "2024-12-31",
        tr_page_size = 10, btn_load_tracker = 1
      )
      session$flushReact()
      trk <- tracker_res()
      if (is.null(trk) || nrow(trk) != 1) stop("Tracker non chargé")
      if (is.null(output$tracker_table)) stop("Table tracker vide")

      # Métadonnées et export CSV
      session$setInputs(meta_type = "dataElements", btn_load_meta = 1)
      session$flushReact()
      meta <- meta_filtered()
      if (is.null(meta) || nrow(meta) == 0) stop("Métadonnées non chargées")
      if (is.null(output$meta_table)) stop("Table métadonnées vide")
      p_meta <- output$dl_meta_csv
      if (!is.character(p_meta) || !file.exists(p_meta)) stop("Export CSV métadonnées absent")
      meta_csv <- utils::read.csv(p_meta, check.names = FALSE)
      if (!"GAM" %in% meta_csv$displayName) stop("Métadonnées CSV incomplètes")

      cat("connexion mockée      : statut, infos, org units et analytics OK\n")
      cat("data value sets       :", nrow(dvs), "ligne | tracker :", nrow(trk), "événement\n")
      cat("métadonnées           :", nrow(meta), "élément | exports CSV/Excel réels\n")
    })
  })
  TRUE
}, error = function(e) {
  cat("MOD_DHIS2_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_DHIS2_OK\n") else quit(status = 1)
