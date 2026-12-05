# Vérifie ODK Central et KoboToolbox en isolation : UI, échecs propres,
# connexions mockées, téléchargements JSON/CSV/ZIP, compteurs, exports réels,
# import vers l'application et déconnexions.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)
load_lazy_module("odk_central")

html <- as.character(odkCentralUI("odk"))
ids <- c(
  "odk-odk_url", "odk-odk_email", "odk-odk_pass", "odk-btn_odk_connect",
  "odk-btn_odk_disc", "odk-odk_status_ui", "odk-odk_projects_ui",
  "odk-odk_forms_ui", "odk-odk_form_detail_ui", "odk-odk_format",
  "odk-odk_max_subs", "odk-odk_filter_date_start", "odk-odk_filter_date_end",
  "odk-btn_odk_download", "odk-odk_dl_csv", "odk-btn_odk_import",
  "odk-odk_n_subs", "odk-odk_n_cols", "odk-odk_n_approved", "odk-odk_n_pending",
  "odk-odk_subs_table",
  "odk-kobo_server", "odk-kobo_token", "odk-btn_kobo_connect",
  "odk-btn_kobo_disc", "odk-kobo_status_ui", "odk-kobo_assets_ui",
  "odk-kobo_asset_filter", "odk-kobo_form_detail_ui", "odk-kobo_dl_format",
  "odk-kobo_max_count", "odk-kobo_start_date", "odk-kobo_end_date",
  "odk-kobo_flat", "odk-btn_kobo_download", "odk-kobo_n_subs",
  "odk-kobo_n_cols", "odk-kobo_n_q", "odk-kobo_deployed",
  "odk-kobo_data_table", "odk-kobo_dl_csv", "odk-btn_kobo_import"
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

text_response <- function(body, status = 200) {
  httr2::response(
    status,
    body = charToRaw(body),
    headers = list(`Content-Type` = "text/csv")
  )
}

ui_text <- function(x) {
  if (is.list(x) && !is.null(x$html)) x <- x$html
  paste(as.character(x), collapse = "")
}

store <- new.env(parent = emptyenv())
args_server <- list(
  mapped_data = shiny::reactive(NULL),
  set_mapped_data = function(df) assign("imported", df, envir = store),
  lang = shiny::reactive("fr"),
  audit_log = NULL
)

# Archive ZIP de submissions pour le test du format CSV+ZIP.
zip_dir <- tempfile("odk_zip_fixture_")
dir.create(zip_dir)
writeLines(
  c("submissionDate,__system/reviewState,age",
    "2025-06-01,approved,24",
    "2025-06-02,,31"),
  file.path(zip_dir, "submissions.csv")
)
zip_file <- tempfile(fileext = ".zip")
zip::zipr(zip_file, "submissions.csv", root = zip_dir)
zip_bytes <- readBin(zip_file, "raw", file.size(zip_file))

ok <- tryCatch({
  # 1. Échecs propres : aucun serveur sur le port 9.
  shiny::testServer(odkCentralServer, args = args_server, {
    session$setInputs(
      odk_url = "http://127.0.0.1:9",
      odk_email = "demo@example.org",
      odk_pass = "demo",
      btn_odk_connect = 1
    )
    session$flushReact()
    if (!is.null(odk_token())) stop("Connexion ODK invalide acceptée")
    if (!nzchar(ui_text(output$odk_status_ui))) stop("Statut ODK vide après échec")

    session$setInputs(
      kobo_server = "http://127.0.0.1:9",
      kobo_token = "demo",
      btn_kobo_connect = 1
    )
    session$flushReact()
    if (!is.null(kobo_creds())) stop("Connexion Kobo invalide acceptée")
    if (!nzchar(ui_text(output$kobo_status_ui))) stop("Statut Kobo vide après échec")
    cat("échecs propres     : statuts ODK et Kobo OK\n")
  })

  # 2. Connexions réussies et workflows complets, HTTP mocké.
  requete_json_subs <- NULL
  httr2::with_mocked_responses(function(req) {
    if (grepl("/v1/sessions", req$url, fixed = TRUE)) {
      return(json_response('{"token":"tok123","expiresAt":"2026-12-31"}'))
    }
    if (grepl("/v1/projects/1/forms/form1/submissions.csv.zip", req$url, fixed = TRUE)) {
      return(httr2::response(200, body = zip_bytes,
                             headers = list(`Content-Type` = "application/zip")))
    }
    if (grepl("/v1/projects/1/forms/form1/submissions.csv", req$url, fixed = TRUE)) {
      return(text_response(paste0(
        "submissionDate,__system/reviewState,age\n",
        "2025-06-01,approved,24\n",
        "2025-06-02,,31\n"
      )))
    }
    if (grepl("/v1/projects/1/forms/form1/submissions", req$url, fixed = TRUE)) {
      requete_json_subs <<- req
      return(json_response(paste0(
        '{"value":[',
        '{"__id":"a","__system":{"submissionDate":"2025-06-01","reviewState":"approved"},"age":24},',
        '{"__id":"b","__system":{"submissionDate":"2025-06-02","reviewState":null},"age":31}]}'
      )))
    }
    if (grepl("/v1/projects/1/forms/form1", req$url, fixed = TRUE)) {
      return(json_response(paste0(
        '{"xmlFormId":"form1","name":"Formulaire Demo","version":"1",',
        '"state":"open","submissions":12,"createdAt":"2026-01-01T00:00:00Z",',
        '"updatedAt":"2026-01-02T00:00:00Z","publishedAt":"2026-01-03T00:00:00Z"}'
      )))
    }
    if (grepl("/v1/projects/1/forms", req$url, fixed = TRUE)) {
      return(json_response(paste0(
        '[{"xmlFormId":"form1","name":"Formulaire Demo","version":"1",',
        '"state":"open","submissions":12}]'
      )))
    }
    if (grepl("/v1/projects", req$url, fixed = TRUE)) {
      return(json_response('[{"id":1,"name":"Projet Demo"},{"id":2,"name":"Projet Secondaire"}]'))
    }
    if (grepl("/api/v2/me/", req$url, fixed = TRUE)) {
      return(json_response('{"username":"demo","displayName":"Demo Kobo"}'))
    }
    if (grepl("/api/v2/assets/abc123/data/", req$url, fixed = TRUE)) {
      if (grepl("format=csv", req$url, fixed = TRUE)) {
        return(text_response("age,sexe\n24,M\n31,F\n"))
      }
      return(json_response('{"results":[{"_id":1,"age":24},{"_id":2,"age":31}]}'))
    }
    if (grepl("/api/v2/assets/abc123/", req$url, fixed = TRUE)) {
      return(json_response(paste0(
        '{"uid":"abc123","name":"Enquete SMART","asset_type":"survey",',
        '"has_deployment":true,"deployment__active":true,',
        '"deployment__submission_count":12,"owner__username":"demo",',
        '"date_created":"2026-01-01T10:00:00Z","date_modified":"2026-01-02T10:00:00Z",',
        '"summary":{"languages_count":2,"geo_question_name":"GPS"}}'
      )))
    }
    if (grepl("/api/v2/assets/", req$url, fixed = TRUE)) {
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
      # ── ODK Central ─────────────────────────────────────────────────────
      session$setInputs(
        odk_url = "https://odk.example.org",
        odk_email = "demo@example.org",
        odk_pass = "secret",
        btn_odk_connect = 1
      )
      session$flushReact()
      if (is.null(odk_token())) stop("Connexion ODK mockée refusée")
      if (!grepl("odk.example.org", ui_text(output$odk_status_ui), fixed = TRUE))
        stop("Statut ODK connecté absent")
      projets <- ui_text(output$odk_projects_ui)
      if (!grepl("Projet Demo", projets, fixed = TRUE))
        stop("Projets ODK absents")

      session$setInputs(odk_project_id = 1, btn_load_forms = 1)
      session$flushReact()
      formulaires <- ui_text(output$odk_forms_ui)
      if (!grepl("Formulaire Demo", formulaires, fixed = TRUE))
        stop("Formulaires ODK absents")

      session$setInputs(odk_form_click = "form1")
      session$flushReact()
      detail <- ui_text(output$odk_form_detail_ui)
      if (!grepl("Formulaire Demo", detail, fixed = TRUE))
        stop("Détail du formulaire ODK absent")

      # Téléchargement JSON : revue approved / pending et filtre de dates.
      session$setInputs(
        odk_format = "json",
        odk_max_subs = 500,
        odk_filter_date_start = "2025-01-01",
        odk_filter_date_end = "2025-12-31",
        btn_odk_download = 1
      )
      session$flushReact()
      if (is.null(requete_json_subs)) stop("Requête JSON submissions non reçue")
      if (is.null(odk_subs()) || nrow(odk_subs()) != 2)
        stop("Téléchargement JSON ODK vide")
      if (!grepl("2", ui_text(output$odk_n_subs), fixed = TRUE))
        stop("Compteur de soumissions ODK absent")
      if (!grepl("4", ui_text(output$odk_n_cols), fixed = TRUE))
        stop("Compteur de colonnes ODK absent")
      if (!grepl("1", ui_text(output$odk_n_approved), fixed = TRUE))
        stop("Compteur approuvé ODK absent")
      if (!grepl("1", ui_text(output$odk_n_pending), fixed = TRUE))
        stop("Compteur en attente ODK absent")
      if (is.null(output$odk_subs_table)) stop("Table ODK vide")
      p_odk <- output$odk_dl_csv
      if (!is.character(p_odk) || !file.exists(p_odk)) stop("Export CSV ODK absent")
      if (nrow(utils::read.csv(p_odk, check.names = FALSE)) != 2)
        stop("Export CSV ODK incorrect")

      # Téléchargement CSV avec filtre de date réduisant à une ligne.
      session$setInputs(
        odk_format = "csv",
        odk_filter_date_start = "2025-06-02",
        btn_odk_download = 1
      )
      session$flushReact()
      if (is.null(odk_subs()) || nrow(odk_subs()) != 1)
        stop("Téléchargement CSV ODK incorrect : ", nrow(odk_subs() %||% data.frame()), " lignes")
      if (!grepl("0", ui_text(output$odk_n_approved), fixed = TRUE))
        stop("Revue CSV approuvée incorrecte")

      # Téléchargement CSV+ZIP.
      session$setInputs(
        odk_format = "zip",
        odk_filter_date_start = "2025-01-01",
        btn_odk_download = 1
      )
      session$flushReact()
      if (is.null(odk_subs()) || nrow(odk_subs()) != 2)
        stop("Téléchargement ZIP ODK incorrect")

      # Import vers l'application
      session$setInputs(btn_odk_import = 1)
      session$flushReact()
      if (is.null(store$imported) || nrow(store$imported) != 2)
        stop("Données ODK non transmises à l'application")
      rm("imported", envir = store)

      # ── KoboToolbox ─────────────────────────────────────────────────────
      session$setInputs(
        kobo_server = "https://kf.kobotoolbox.org",
        kobo_token = "tok-kobo",
        btn_kobo_connect = 1
      )
      session$flushReact()
      if (is.null(kobo_creds())) stop("Connexion Kobo mockée refusée")
      if (!grepl("demo", ui_text(output$kobo_status_ui), fixed = TRUE))
        stop("Statut Kobo connecté absent")
      session$setInputs(kobo_asset_filter = "SMART")
      session$flushReact()
      assets <- ui_text(output$kobo_assets_ui)
      if (!grepl("Enquete SMART", assets, fixed = TRUE))
        stop("Assets Kobo absents")

      session$setInputs(kobo_asset_click = "abc123")
      session$flushReact()
      detail_kobo <- ui_text(output$kobo_form_detail_ui)
      if (!grepl("Enquete SMART", detail_kobo, fixed = TRUE))
        stop("Détail de l'asset Kobo absent")
      if (!grepl("2", ui_text(output$kobo_n_q), fixed = TRUE))
        stop("Nombre de langues Kobo absent")
      if (!nzchar(ui_text(output$kobo_deployed)))
        stop("Indicateur de déploiement Kobo vide")

      # Téléchargement JSON
      session$setInputs(
        kobo_dl_format = "json",
        kobo_max_count = 5000,
        kobo_start_date = "2025-01-01",
        kobo_end_date = "2025-12-31",
        kobo_flat = TRUE,
        btn_kobo_download = 1
      )
      session$flushReact()
      if (is.null(kobo_data()) || nrow(kobo_data()) != 2)
        stop("Téléchargement JSON Kobo vide")
      if (!grepl("2", ui_text(output$kobo_n_subs), fixed = TRUE))
        stop("Compteur de soumissions Kobo absent")
      if (!grepl("2", ui_text(output$kobo_n_cols), fixed = TRUE))
        stop("Compteur de colonnes Kobo absent")
      if (is.null(output$kobo_data_table)) stop("Table Kobo vide")
      p_kobo <- output$kobo_dl_csv
      if (!is.character(p_kobo) || !file.exists(p_kobo)) stop("Export CSV Kobo absent")
      if (nrow(utils::read.csv(p_kobo, check.names = FALSE)) != 2)
        stop("Export CSV Kobo incorrect")

      # Téléchargement CSV
      session$setInputs(kobo_dl_format = "csv", btn_kobo_download = 1)
      session$flushReact()
      if (is.null(kobo_data()) || nrow(kobo_data()) != 2)
        stop("Téléchargement CSV Kobo incorrect")

      # Import vers l'application
      session$setInputs(btn_kobo_import = 1)
      session$flushReact()
      if (is.null(store$imported) || nrow(store$imported) != 2)
        stop("Données Kobo non transmises à l'application")

      # Déconnexions
      session$setInputs(btn_odk_disc = 1, btn_kobo_disc = 1)
      session$flushReact()
      if (!is.null(odk_token())) stop("Déconnexion ODK ineffective")
      if (!is.null(kobo_creds())) stop("Déconnexion Kobo ineffective")

      cat("ODK Central        : projets, formulaires, détail et revue OK\n")
      cat("ODK téléchargements: JSON 2 lignes | CSV 1 ligne filtrée | ZIP 2 lignes\n")
      cat("Kobo               : assets, détail, langues et déploiement OK\n")
      cat("Kobo téléchargements: JSON et CSV 2 lignes | exports réels\n")
      cat("imports            : ODK et Kobo transmis | déconnexions OK\n")
    })
  })
  TRUE
}, error = function(e) {
  cat("MOD_ODK_CENTRAL_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_ODK_CENTRAL_OK | 2 scénarios, 19 sorties\n") else quit(status = 1)
