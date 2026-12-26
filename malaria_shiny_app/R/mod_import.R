# =============================================================================
# R/mod_import.R
# Module Import Multi-Sources — Niveau Mondial
# Formats : CSV, Excel, Stata, SPSS, SAS, Parquet, ODS, JSON, KoBoToolbox,
#            ODK Central, DHIS2, REDCap
# Malaria AI Decision System
# =============================================================================

# ---------------------------------------------------------------------------
# Helpers internes
# ---------------------------------------------------------------------------

#' Lire un fichier selon son extension
lire_fichier <- function(path, ext, has_header = TRUE,
                         sep = ",", encoding = "UTF-8", sheet = 1) {
  ext <- tolower(trimws(ext))
  tryCatch({
    switch(ext,
      # ── Texte délimité ──────────────────────────────────────────────────
      "csv"  = readr::read_delim(
                 path, delim = sep, col_names = has_header,
                 show_col_types = FALSE,
                 locale = readr::locale(encoding = encoding)
               ),
      "tsv"  = readr::read_tsv(path, col_names = has_header,
                                show_col_types = FALSE),
      "txt"  = readr::read_delim(
                 path, delim = sep, col_names = has_header,
                 show_col_types = FALSE,
                 locale = readr::locale(encoding = encoding)
               ),
      # ── Excel ────────────────────────────────────────────────────────────
      "xlsx" = ,
      "xls"  = ,
      "xlsm" = readxl::read_excel(path, col_names = has_header, sheet = sheet),
      # ── LibreOffice ──────────────────────────────────────────────────────
      "ods"  = {
        if (requireNamespace("readODS", quietly = TRUE)) {
          readODS::read_ods(path, col_names = has_header, sheet = sheet)
        } else {
          stop("Installez readODS : install.packages('readODS')")
        }
      },
      # ── Statistique ──────────────────────────────────────────────────────
      "dta"      = haven::read_dta(path)  |> haven::zap_labels(),
      "sav"      = ,
      "zsav"     = haven::read_sav(path)  |> haven::zap_labels(),
      "sas7bdat" = haven::read_sas(path)  |> haven::zap_labels(),
      "por"      = haven::read_por(path)  |> haven::zap_labels(),
      # ── Colonnes ─────────────────────────────────────────────────────────
      "parquet"  = arrow::read_parquet(path),
      "feather"  = arrow::read_feather(path),
      "orc"      = arrow::read_orc(path),
      # ── Sérialisation R : volontairement non supportée (load()/readRDS()
      # ── exécutent le contenu du fichier) — exporter en CSV/Excel.
      # ── Structuré ────────────────────────────────────────────────────────
      "json"     = {
        d <- jsonlite::fromJSON(path, flatten = TRUE)
        if (is.data.frame(d)) tibble::as_tibble(d)
        else if (is.list(d) && !is.null(d[[1]])) tibble::as_tibble(d[[1]])
        else stop("Structure JSON non tabulaire")
      },
      stop(glue::glue("Format '{ext}' non supporté"))
    ) |> tibble::as_tibble()
  }, error = function(e) stop(e$message))
}


#' Récupérer données depuis l'API KoBoToolbox
fetch_kobo <- function(server, token, asset_id, fmt = "json") {
  url <- glue::glue("{server}/api/v2/assets/{asset_id}/data.json?format={fmt}")
  resp <- httr2::request(url) |>
    httr2::req_headers(Authorization = glue::glue("Token {token}")) |>
    httr2::req_timeout(60) |>
    httr2::req_retry(max_tries = 2, delay = 1) |>
    httr2::req_perform()
  d <- httr2::resp_body_json(resp, simplifyVector = TRUE)
  results <- d$results %||% d
  tibble::as_tibble(results) |>
    dplyr::rename_with(~ gsub("^_", "", .x))  # retirer préfixe ODK _
}


#' Récupérer données depuis ODK Central
fetch_odk <- function(server, email, password, project_id, form_id) {
  # Authentification
  sess <- httr2::request(glue::glue("{server}/v1/sessions")) |>
    httr2::req_body_json(list(email = email, password = password)) |>
    httr2::req_timeout(30) |>
    httr2::req_retry(max_tries = 2, delay = 1) |>
    httr2::req_perform() |>
    httr2::resp_body_json()

  token <- sess$token
  shiny::req(!is.null(token))

  # Récupération OData
  url <- glue::glue(
    "{server}/v1/projects/{project_id}/forms/{form_id}.svc/Submissions"
  )
  resp <- httr2::request(url) |>
    httr2::req_headers(Authorization = glue::glue("Bearer {token}")) |>
    httr2::req_timeout(60) |>
    httr2::req_retry(max_tries = 2, delay = 1) |>
    httr2::req_perform()
  d <- httr2::resp_body_json(resp, simplifyVector = TRUE)
  tibble::as_tibble(d$value %||% d)
}


#' Récupérer données depuis DHIS2
fetch_dhis2 <- function(server, username, password,
                        ou, data_elements, period,
                        aggregation = "LAST_12_MONTHS") {
  base <- glue::glue("{server}/api/analytics.json")
  dx   <- paste(data_elements, collapse = ";")
  resp <- httr2::request(base) |>
    httr2::req_auth_basic(username, password) |>
    httr2::req_url_query(
      dimension  = glue::glue("dx:{dx}"),
      dimension2 = glue::glue("pe:{period}"),
      filter     = glue::glue("ou:{ou}"),
      displayProperty = "NAME",
      hideEmptyRows = "true"
    ) |>
    httr2::req_timeout(60) |>
    httr2::req_retry(max_tries = 2, delay = 1) |>
    httr2::req_perform()

  d <- httr2::resp_body_json(resp, simplifyVector = TRUE)

  # Convertir en tableau large
  headers <- d$headers$name
  rows    <- d$rows
  if (is.null(rows) || length(rows) == 0) return(tibble::tibble())
  df <- as.data.frame(do.call(rbind, rows), stringsAsFactors = FALSE)
  names(df) <- headers
  tibble::as_tibble(df)
}


#' Récupérer données depuis REDCap
fetch_redcap <- function(api_url, token, fields = NULL, events = NULL) {
  body <- list(token = token, content = "record",
               format = "json", type = "flat",
               rawOrLabel = "label")
  if (!is.null(fields))  body$fields  <- paste(fields,  collapse = ",")
  if (!is.null(events))  body$events  <- paste(events,  collapse = ",")

  resp <- httr2::request(api_url) |>
    httr2::req_method("POST") |>
    httr2::req_body_form(!!!body) |>
    httr2::req_timeout(60) |>
    httr2::req_retry(max_tries = 2, delay = 1) |>
    httr2::req_perform()

  d <- httr2::resp_body_json(resp, simplifyVector = TRUE)
  tibble::as_tibble(d)
}


# ===========================================================================
# UI
# ===========================================================================

#' UI du module Import Multi-Sources
#' @param id Namespace Shiny
#' @export
mod_import_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(

    # ── Titre principal ──────────────────────────────────────────────────────
    shiny::h3(
      shiny::icon("file-import"),
      " Import de données",
      style = "margin-bottom: 20px; color: #2c3e50;"
    ),

    # ── ZONE DRAG-AND-DROP ───────────────────────────────────────────────────
    shiny::fluidRow(
      shiny::column(12,
        shiny::div(
          style = "
            border: 3px dashed #3498db;
            border-radius: 15px;
            padding: 40px 20px;
            text-align: center;
            background: linear-gradient(135deg, #ebf5fb 0%, #d6eaf8 100%);
            margin-bottom: 25px;
            transition: all 0.3s ease;
          ",

          shiny::div(
            shiny::icon("cloud-arrow-up",
              style = "font-size: 60px; color: #3498db; margin-bottom: 15px;"),
            shiny::h4("Glissez-déposez votre fichier ici",
              style = "color: #2c3e50; margin-bottom: 10px;"),
            shiny::p("ou cliquez pour sélectionner un fichier",
              style = "color: #7f8c8d; margin-bottom: 20px;"),

            shiny::fileInput(
              ns("file_upload"),
              label = NULL,
              accept = c(".csv", ".tsv", ".txt",
                         ".xlsx", ".xls", ".xlsm", ".ods",
                         ".dta", ".sav", ".zsav", ".sas7bdat", ".por",
                         ".parquet", ".feather",
                         ".json"),
              multiple = FALSE,
              width = "400px",
              buttonLabel = shiny::tagList(
                shiny::icon("folder-open"), " Parcourir..."),
              placeholder = "Aucun fichier sélectionné"
            ),

            shiny::div(
              style = "margin-top: 15px;",
              shiny::tags$span(class = "badge badge-primary",
                style = "font-size: 11px; margin: 2px;", "CSV"),
              shiny::tags$span(class = "badge badge-primary",
                style = "font-size: 11px; margin: 2px;", "Excel"),
              shiny::tags$span(class = "badge badge-success",
                style = "font-size: 11px; margin: 2px;", "Stata"),
              shiny::tags$span(class = "badge badge-success",
                style = "font-size: 11px; margin: 2px;", "SPSS"),
              shiny::tags$span(class = "badge badge-success",
                style = "font-size: 11px; margin: 2px;", "SAS"),
              shiny::tags$span(class = "badge badge-warning",
                style = "font-size: 11px; margin: 2px;", "Parquet"),
              shiny::tags$span(class = "badge badge-warning",
                style = "font-size: 11px; margin: 2px;", "Feather"),
              shiny::tags$span(class = "badge badge-info",
                style = "font-size: 11px; margin: 2px;", "JSON"),
              shiny::tags$span(class = "badge badge-secondary",
                style = "font-size: 11px; margin: 2px;", "RDS")
            )
          )
        )
      )
    ),

    # ── Paramètres et aperçu ─────────────────────────────────────────────────
    shiny::fluidRow(
      shiny::column(4,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("sliders-h"),
            " Paramètres d'import"),
          status = "info", solidHeader = TRUE, width = 12,
          collapsible = TRUE,

          shiny::conditionalPanel(
            condition = paste0("output['", ns("is_csv"), "'] == true"),
            shiny::selectInput(
              ns("sep"), "Séparateur CSV",
              choices = c("Virgule (,)" = ",",
                          "Point-virgule (;)" = ";",
                          "Tabulation" = "\t",
                          "Pipe (|)" = "|"),
              selected = ","
            ),
            shiny::selectInput(
              ns("encoding"), "Encodage",
              choices = c("UTF-8", "UTF-8-BOM", "Latin1", "Windows-1252"),
              selected = "UTF-8"
            )
          ),

          shiny::conditionalPanel(
            condition = paste0("output['", ns("is_excel"), "'] == true"),
            shiny::numericInput(ns("excel_sheet"), "Feuille n°", 1, 1, 50)
          ),

          shiny::checkboxInput(ns("has_header"),
            "Première ligne = en-têtes", TRUE),
          shiny::checkboxInput(ns("auto_map"),
            "Reconnaissance automatique des variables", TRUE),

          shiny::hr(),
          shiny::actionButton(
            ns("btn_preview"),
            shiny::tagList(shiny::icon("eye"), " Analyser le fichier"),
            class = "btn-info btn-block"
          )
        )
      ),

      shiny::column(8,
        bs4Dash::bs4TabCard(
          id = ns("preview_tabs"),
          title = shiny::tagList(shiny::icon("table"), " Résultats"),
          status = "secondary", width = 12,

          shiny::tabPanel("Aperçu",
            DT::DTOutput(ns("preview_table"))
          ),
          shiny::tabPanel("Compatibilité",
            shiny::uiOutput(ns("compat_ui"))
          ),
          shiny::tabPanel("Reconnaissance",
            shiny::uiOutput(ns("recon_ui"))
          ),
          shiny::tabPanel("Mapping manuel",
            shiny::uiOutput(ns("manual_mapping_ui"))
          ),
          shiny::tabPanel("Validation",
            shiny::uiOutput(ns("validation_ui"))
          )
        )
      )
    ),

    # ── Bouton d'import en base ──────────────────────────────────────────────
    shiny::hr(),
    shiny::fluidRow(
      shiny::column(4,
        shiny::selectInput(
          ns("target_table"),
          "Importer dans la table :",
          choices = c(
            "Cas de paludisme"       = "cas_paludisme",
            "Données climatiques"    = "donnees_climat",
            "Districts de référence" = "ref_districts",
            "Interventions"          = "interventions",
            "Alertes"                = "alertes"
          )
        )
      ),
      shiny::column(4,
        shiny::checkboxInput(ns("replace_dupes"),
          "Remplacer les doublons (UPSERT)", FALSE),
        shiny::checkboxInput(ns("dry_run"),
          "Simulation (ne pas écrire en base)", FALSE)
      ),
      shiny::column(4,
        shiny::br(),
        # Désactivé au rendu initial : le serveur du module est enregistré
        # avant que cette UI (injectée après login) n'existe dans le DOM, donc
        # shinyjs::disable("btn_import") à l'init ne trouve pas encore le
        # bouton. Il est réactivé par shinyjs::enable() après analyse.
        shiny::tagAppendAttributes(
          shiny::actionButton(
            ns("btn_import"),
            shiny::tagList(shiny::icon("check-circle"), " Valider l'import"),
            class = "btn-success btn-lg btn-block"
          ),
          disabled = "disabled"
        )
      )
    ),

    shiny::hr(),

    # ── Onglets sources API ──────────────────────────────────────────────────
    bs4Dash::bs4TabCard(
      id = ns("tabs_source"),
      title = shiny::tagList(shiny::icon("cloud"),
        " Sources externes (API)"),
      status = "primary", solidHeader = TRUE, width = 12,
      collapsible = TRUE, collapsed = TRUE,

      # ── Onglet 2 : KoBoToolbox ────────────────────────────────────────
      shiny::tabPanel(
        title = shiny::tagList(
          shiny::icon("cloud"), " KoBoToolbox"
        ),

        shiny::fluidRow(
          shiny::column(5,
            bs4Dash::bs4Card(
              title = "Connexion KoBoToolbox", status = "warning",
              solidHeader = TRUE, width = 12,

              shiny::selectInput(
                ns("kobo_server"),
                "Serveur",
                choices = c(
                  "Humanitaire (OCHA)" = "https://kobo.humanitarianresponse.info",
                  "Global"             = "https://kf.kobotoolbox.org",
                  "Personnalisé"       = "custom"
                )
              ),
              shiny::conditionalPanel(
                condition = paste0("input['", ns("kobo_server"), "'] == 'custom'"),
                shiny::textInput(ns("kobo_server_custom"), "URL du serveur")
              ),
              shiny::passwordInput(ns("kobo_token"), "Token API",
                               placeholder = "Votre token KoBoToolbox"),
              shiny::textInput(ns("kobo_asset"),
                               "ID du formulaire (Asset ID)",
                               placeholder = "aXXXXXXXXXXXXXXXX"),
              shiny::br(),
              shiny::actionButton(
                ns("btn_kobo_fetch"),
                shiny::tagList(
                  shiny::icon("cloud-download-alt"),
                  " Télécharger les données"
                ),
                class = "btn-warning btn-block"
              )
            )
          ),
          shiny::column(7,
            bs4Dash::bs4Card(
              title = "Aperçu KoBoToolbox", status = "secondary",
              width = 12,
              shiny::uiOutput(ns("kobo_status")),
              DT::DTOutput(ns("kobo_preview"))
            )
          )
        )
      ),

      # ── Onglet 3 : ODK Central ───────────────────────────────────────
      shiny::tabPanel(
        title = shiny::tagList(shiny::icon("mobile-alt"), " ODK Central"),

        shiny::fluidRow(
          shiny::column(5,
            bs4Dash::bs4Card(
              title = "Connexion ODK Central", status = "danger",
              solidHeader = TRUE, width = 12,

              shiny::textInput(ns("odk_server"), "URL du serveur ODK Central",
                               placeholder = "https://your-odk-server.com"),
              shiny::textInput(ns("odk_email"), "Adresse e-mail"),
              shiny::passwordInput(ns("odk_password"), "Mot de passe"),
              shiny::numericInput(ns("odk_project"), "ID Projet", 1, 1),
              shiny::textInput(ns("odk_form"), "ID Formulaire",
                               placeholder = "malaria_surveillance"),
              shiny::br(),
              shiny::actionButton(
                ns("btn_odk_fetch"),
                shiny::tagList(shiny::icon("sync"), " Récupérer"),
                class = "btn-danger btn-block"
              )
            )
          ),
          shiny::column(7,
            bs4Dash::bs4Card(
              title = "Aperçu ODK", status = "secondary", width = 12,
              shiny::uiOutput(ns("odk_status")),
              DT::DTOutput(ns("odk_preview"))
            )
          )
        )
      ),

      # ── Onglet 4 : DHIS2 ─────────────────────────────────────────────
      shiny::tabPanel(
        title = shiny::tagList(shiny::icon("globe"), " DHIS2"),

        shiny::fluidRow(
          shiny::column(5,
            bs4Dash::bs4Card(
              title = "Connexion DHIS2", status = "success",
              solidHeader = TRUE, width = 12,

              shiny::textInput(ns("dhis2_server"), "URL DHIS2",
                               placeholder = "https://play.dhis2.org/dev"),
              shiny::textInput(ns("dhis2_user"), "Utilisateur"),
              shiny::passwordInput(ns("dhis2_pass"), "Mot de passe"),
              shiny::textAreaInput(
                ns("dhis2_elements"),
                "Éléments de données (UIDs, un par ligne)",
                rows = 4,
                placeholder = "fbfJHSPpUQD\ncYeuwXTCPkU\n..."
              ),
              shiny::textInput(ns("dhis2_ou"),
                               "Unité d'organisation (UID ou niveau)",
                               placeholder = "ImspTQPwCqd"),
              shiny::selectInput(
                ns("dhis2_period"),
                "Période",
                choices = c(
                  "Année en cours"         = "THIS_YEAR",
                  "12 derniers mois"       = "LAST_12_MONTHS",
                  "5 dernières années"     = "LAST_5_YEARS",
                  "Personnalisée"          = "CUSTOM"
                )
              ),
              shiny::actionButton(
                ns("btn_dhis2_fetch"),
                shiny::tagList(shiny::icon("download"), " Extraire"),
                class = "btn-success btn-block"
              )
            )
          ),
          shiny::column(7,
            bs4Dash::bs4Card(
              title = "Données DHIS2", status = "secondary", width = 12,
              shiny::uiOutput(ns("dhis2_status")),
              DT::DTOutput(ns("dhis2_preview"))
            )
          )
        )
      ),

      # ── Onglet 5 : REDCap ────────────────────────────────────────────
      shiny::tabPanel(
        title = shiny::tagList(shiny::icon("hospital"), " REDCap"),

        shiny::fluidRow(
          shiny::column(5,
            bs4Dash::bs4Card(
              title = "Connexion REDCap", status = "info",
              solidHeader = TRUE, width = 12,

              shiny::textInput(ns("redcap_url"), "URL de l'API REDCap",
                               placeholder = "https://redcap.university.edu/api/"),
              shiny::passwordInput(ns("redcap_token"), "Token API"),
              shiny::br(),
              shiny::actionButton(
                ns("btn_redcap_fetch"),
                shiny::tagList(shiny::icon("download"), " Extraire"),
                class = "btn-info btn-block"
              )
            )
          ),
          shiny::column(7,
            bs4Dash::bs4Card(
              title = "Données REDCap", status = "secondary", width = 12,
              shiny::uiOutput(ns("redcap_status")),
              DT::DTOutput(ns("redcap_preview"))
            )
          )
        )
      )
      # Pas de virgule après le dernier onglet : argument vide, refusé au
      # rendu de bs4Dash::bs4TabCard (tout l'onglet Import disparaissait).
    ),

    # ── Modèles téléchargeables ────────────────────────────────────────────
    shiny::fluidRow(
      shiny::column(12,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("download"),
            " Modèles de collecte (standards OMS/DHIS2/PNLP)"),
          status = "warning", solidHeader = FALSE, width = 12,
          collapsible = TRUE, collapsed = TRUE,

          shiny::fluidRow(
            shiny::column(2,
              shiny::downloadButton(ns("dl_tpl_cas"),   "Cas paludisme",
                                   class = "btn-outline-primary btn-block")),
            shiny::column(2,
              shiny::downloadButton(ns("dl_tpl_climat"), "Données climatiques",
                                   class = "btn-outline-info btn-block")),
            shiny::column(2,
              shiny::downloadButton(ns("dl_tpl_mii"),   "MII/MILD (DHS)",
                                   class = "btn-outline-success btn-block")),
            shiny::column(2,
              shiny::downloadButton(ns("dl_tpl_tpi"),   "TPI/IPTp",
                                   class = "btn-outline-warning btn-block")),
            shiny::column(2,
              shiny::downloadButton(ns("dl_tpl_dist"),  "Districts/Géographie",
                                   class = "btn-outline-danger btn-block")),
            shiny::column(2,
              shiny::downloadButton(ns("dl_tpl_dhis2"), "DHIS2 (agrégat)",
                                   class = "btn-outline-dark btn-block"))
          )
        )
      )
    )
  )
}


# ===========================================================================
# SERVER
# ===========================================================================

#' Serveur du module Import Multi-Sources
#' @param id Namespace
#' @param con Connexion DBI DuckDB (objet direct, non réactif)
#' @param on_import Callback après import réussi
#' @export
mod_import_server <- function(id, con, on_import = NULL, rv_global = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── État partagé ───────────────────────────────────────────────────────
    data_raw        <- shiny::reactiveVal(NULL)
    data_mapped     <- shiny::reactiveVal(NULL)
    detection_info  <- shiny::reactiveVal(NULL)
    source_label    <- shiny::reactiveVal("Fichier")
    purge_autorisee <- shiny::reactiveVal(FALSE)
    # Colonnes non reconnues en attente de mapping manuel (ordre = ids map_col_i)
    mapping_cols    <- shiny::reactiveVal(character(0))

    # btn_import désactivé tant qu'aucune donnée n'est analysée
    shinyjs::disable("btn_import")

    # ── Indicateurs pour conditionalPanel ──────────────────────────────────
    output$is_csv <- shiny::reactive({
      req_f <- input$file_upload
      if (is.null(req_f)) return(FALSE)
      tolower(tools::file_ext(req_f$name)) %in% c("csv", "tsv", "txt")
    })
    output$is_excel <- shiny::reactive({
      req_f <- input$file_upload
      if (is.null(req_f)) return(FALSE)
      tolower(tools::file_ext(req_f$name)) %in% c("xlsx", "xls", "xlsm", "ods")
    })
    shiny::outputOptions(output, "is_csv",   suspendWhenHidden = FALSE)
    shiny::outputOptions(output, "is_excel", suspendWhenHidden = FALSE)

    # ------------------------------------------------------------------
    # LECTURE FICHIER LOCAL
    # ------------------------------------------------------------------
    shiny::observeEvent(input$btn_preview, sans_erreur(function() {
      shiny::req(input$file_upload)

      ext  <- tools::file_ext(input$file_upload$name)
      path <- input$file_upload$datapath

      withProgress(message = "Lecture du fichier…", value = 0.3, {
        df <- tryCatch(
          lire_fichier(
            path, ext,
            has_header = input$has_header,
            sep        = input$sep  %||% ",",
            encoding   = input$encoding %||% "UTF-8",
            sheet      = input$excel_sheet %||% 1
          ),
          error = function(e) {
            shinyWidgets::sendSweetAlert(
              session, title = "Erreur de lecture",
              text = e$message, type = "error"
            )
            NULL
          }
        )
        setProgress(0.7)
        shiny::req(df)

        # (harmonisation centralisée dans charger_donnees)

        source_label(input$file_upload$name)
        charger_donnees(df)
        setProgress(1)
      })
    }, session, titre = "Aperçu du fichier impossible", contexte = "[IMPORT] preview"))

    # ------------------------------------------------------------------
    # KOBOOOLBOX
    # ------------------------------------------------------------------
    shiny::observeEvent(input$btn_kobo_fetch, sans_erreur(function() {
      shiny::req(input$kobo_token, input$kobo_asset)
      server <- if (input$kobo_server == "custom")
        input$kobo_server_custom else input$kobo_server
      tok_kobo <- input$kobo_token; asset_kobo <- input$kobo_asset
      shinyjs::disable("btn_kobo_fetch")
      future_promise_isole({
        tryCatch(fetch_kobo(server, tok_kobo, asset_kobo),
                 error = function(e) e)
      }, seed = TRUE) |>
        promises::then(
          onFulfilled = promises_sans_risque(function(df_res) {
            shinyjs::enable("btn_kobo_fetch")
            if (inherits(df_res, "error")) {
              shinyWidgets::sendSweetAlert(session, title = "Erreur KoBoToolbox",
                text = conditionMessage(df_res), type = "error")
              return()
            }
            shiny::req(df_res)
            source_label(glue::glue("KoBoToolbox — {asset_kobo}"))
            charger_donnees(df_res)
            output$kobo_status <- shiny::renderUI(
              shiny::div(class = "alert alert-success",
                shiny::icon("check"), " ",
                nrow(data_raw()), " réponses chargées depuis KoBoToolbox.")
            )
          }),
          onRejected = promises_sans_risque(function(e) {
            shinyjs::enable("btn_kobo_fetch")
            logger::log_error("[IMPORT] KoBo worker : {conditionMessage(e)}")
            shinyWidgets::sendSweetAlert(session, title = "Erreur KoBoToolbox",
              text = conditionMessage(e), type = "error")
          })
        )
    }, session, titre = "Extraction KoBoToolbox impossible", contexte = "[IMPORT] KoBo (async)"))

    # ------------------------------------------------------------------
    # ODK CENTRAL
    # ------------------------------------------------------------------
    shiny::observeEvent(input$btn_odk_fetch, sans_erreur(function() {
      shiny::req(input$odk_server, input$odk_email,
                 input$odk_password, input$odk_form)
      srv_odk <- input$odk_server; eml_odk <- input$odk_email
      pwd_odk <- input$odk_password; prj_odk <- input$odk_project
      frm_odk <- input$odk_form
      shinyjs::disable("btn_odk_fetch")
      future_promise_isole({
        tryCatch(fetch_odk(srv_odk, eml_odk, pwd_odk, prj_odk, frm_odk),
                 error = function(e) e)
      }, seed = TRUE) |>
        promises::then(
          onFulfilled = promises_sans_risque(function(df_res) {
            shinyjs::enable("btn_odk_fetch")
            if (inherits(df_res, "error")) {
              shinyWidgets::sendSweetAlert(session, title = "Erreur ODK",
                text = conditionMessage(df_res), type = "error")
              return()
            }
            shiny::req(df_res)
            source_label(glue::glue("ODK — {frm_odk}"))
            charger_donnees(df_res)
            output$odk_status <- shiny::renderUI(
              shiny::div(class = "alert alert-success",
                shiny::icon("check"), " ",
                nrow(data_raw()), " soumissions chargées depuis ODK Central.")
            )
          }),
          onRejected = promises_sans_risque(function(e) {
            shinyjs::enable("btn_odk_fetch")
            logger::log_error("[IMPORT] ODK worker : {conditionMessage(e)}")
            shinyWidgets::sendSweetAlert(session, title = "Erreur ODK",
              text = conditionMessage(e), type = "error")
          })
        )
    }, session, titre = "Extraction ODK impossible", contexte = "[IMPORT] ODK (async)"))

    # ------------------------------------------------------------------
    # DHIS2
    # ------------------------------------------------------------------
    shiny::observeEvent(input$btn_dhis2_fetch, sans_erreur(function() {
      shiny::req(input$dhis2_server, input$dhis2_user,
                 input$dhis2_pass, input$dhis2_elements)
      elements <- strsplit(input$dhis2_elements, "\n")[[1]]
      elements <- trimws(elements[nzchar(trimws(elements))])
      srv_d2 <- input$dhis2_server; usr_d2 <- input$dhis2_user
      pwd_d2 <- input$dhis2_pass; ou_d2 <- input$dhis2_ou
      per_d2 <- input$dhis2_period
      shinyjs::disable("btn_dhis2_fetch")
      future_promise_isole({
        tryCatch(fetch_dhis2(srv_d2, usr_d2, pwd_d2, ou_d2, elements, per_d2),
                 error = function(e) e)
      }, seed = TRUE) |>
        promises::then(
          onFulfilled = promises_sans_risque(function(df_res) {
            shinyjs::enable("btn_dhis2_fetch")
            if (inherits(df_res, "error")) {
              shinyWidgets::sendSweetAlert(session, title = "Erreur DHIS2",
                text = conditionMessage(df_res), type = "error")
              return()
            }
            shiny::req(df_res)
            source_label(glue::glue("DHIS2 — {srv_d2}"))
            charger_donnees(df_res)
            output$dhis2_status <- shiny::renderUI(
              shiny::div(class = "alert alert-success",
                shiny::icon("check"), " ",
                nrow(data_raw()), " lignes extraites de DHIS2.")
            )
          }),
          onRejected = promises_sans_risque(function(e) {
            shinyjs::enable("btn_dhis2_fetch")
            logger::log_error("[IMPORT] DHIS2 worker : {conditionMessage(e)}")
            shinyWidgets::sendSweetAlert(session, title = "Erreur DHIS2",
              text = conditionMessage(e), type = "error")
          })
        )
    }, session, titre = "Extraction DHIS2 impossible", contexte = "[IMPORT] DHIS2 (async)"))

    # ------------------------------------------------------------------
    # REDCAP
    # ------------------------------------------------------------------
    shiny::observeEvent(input$btn_redcap_fetch, sans_erreur(function() {
      shiny::req(input$redcap_url, input$redcap_token)
      url_rc <- input$redcap_url; tok_rc <- input$redcap_token
      shinyjs::disable("btn_redcap_fetch")
      future_promise_isole({
        tryCatch(fetch_redcap(url_rc, tok_rc), error = function(e) e)
      }, seed = TRUE) |>
        promises::then(
          onFulfilled = promises_sans_risque(function(df_res) {
            shinyjs::enable("btn_redcap_fetch")
            if (inherits(df_res, "error")) {
              shinyWidgets::sendSweetAlert(session, title = "Erreur REDCap",
                text = conditionMessage(df_res), type = "error")
              return()
            }
            shiny::req(df_res)
            source_label(glue::glue("REDCap — {url_rc}"))
            charger_donnees(df_res)
            output$redcap_status <- shiny::renderUI(
              shiny::div(class = "alert alert-success",
                shiny::icon("check"), " ",
                nrow(data_raw()), " enregistrements REDCap chargés.")
            )
          }),
          onRejected = promises_sans_risque(function(e) {
            shinyjs::enable("btn_redcap_fetch")
            logger::log_error("[IMPORT] REDCap worker : {conditionMessage(e)}")
            shinyWidgets::sendSweetAlert(session, title = "Erreur REDCap",
              text = conditionMessage(e), type = "error")
          })
        )
    }, session, titre = "Extraction REDCap impossible", contexte = "[IMPORT] REDCap (async)"))

    # ------------------------------------------------------------------
    # FONCTION PARTAGÉE : charger + analyser + reconnaître
    # ------------------------------------------------------------------
    charger_donnees <- function(df) {
      data_raw(df)

      # Reconnaissance automatique (data_dictionary.R)
      info <- tryCatch(detecter_type_donnees(df),
                       error = function(e) list(
                         type_detecte = "inconnu", n_colonnes = ncol(df),
                         n_reconnues = 0L, n_inconnues = ncol(df),
                         taux_reconnaissance = 0L,
                         colonnes_inconnues = names(df)
                       ))
      detection_info(info)
      mapping_cols(info$colonnes_inconnues %||% character(0))

      # Détection du niveau (individuel vs agrégé)
      niveau <- detecter_niveau_donnees(df)

      # Mapping si activé
      df_mapped <- tryCatch({
        if (isTRUE(input$auto_map)) normaliser_noms_colonnes(df) else df
      }, error = function(e) df)

      # Si données individuelles, appliquer l'harmonisation complète
      if (niveau == "individuel") {
        df_mapped <- tryCatch(harmoniser_colonnes(df_mapped),
                              error = function(e) df_mapped)
      }
      df_mapped <- tryCatch(as.data.frame(normaliser_valeurs_categorielles(df_mapped)),
                              error = function(e) df_mapped)

      data_mapped(df_mapped)

      # Activer le bouton d'import maintenant que les données sont prêtes
      shinyjs::enable("btn_import")

      # Message adapté au niveau de données
      msg_niveau <- switch(niveau,
        "individuel" = paste0(
          "\n\u2139\ufe0f Données individuelles \u2192 agrégation automatique ",
          "par district/mois lors de l'import."
        ),
        "agrege" = "\n\u2139\ufe0f Données agrégées \u2192 import direct.",
        ""
      )

      shinyWidgets::sendSweetAlert(
        session,
        title = "Fichier analysé \u2014 prêt à importer",
        text  = glue::glue(
          "{scales::comma(nrow(df))} lignes \u00d7 {ncol(df)} colonnes.\n",
          "Type : {info$type_detecte} | ",
          "{info$n_reconnues}/{info$n_colonnes} colonnes reconnues ",
          "({info$taux_reconnaissance}%).{msg_niveau}"
        ),
        type = "success"
      )
    }

    # ── Mapping manuel appliqué (renommage réel, cibles libres acceptées) ───
    # Les ids d'inputs sont indexés (map_col_1..N) : les noms de colonnes avec
    # espaces/accents/points ne cassent plus le binding. Une cible déjà présente
    # est remplacée (l'utilisateur sait ce qu'il fait), la colonne d'origine est
    # retirée (renommage, pas copie). L'attribut "mapping_applique" journalise.
    mapping_applique <- shiny::reactive({
      df <- data_mapped()
      if (is.null(df)) return(df)
      cols <- mapping_cols()
      appliques <- character(0)
      if (length(cols)) {
        for (i in seq_along(cols)) {
          col <- cols[i]
          cible <- input[[paste0("map_col_", i)]] %||% ""
          cible <- trimws(cible)
          if (nzchar(cible) && col %in% names(df) && !identical(cible, col)) {
            df[[cible]] <- df[[col]]
            df[[col]] <- NULL
            appliques <- c(appliques, paste0(col, " → ", cible))
          }
        }
      }
      attr(df, "mapping_applique") <- appliques
      df
    })

    # ------------------------------------------------------------------
    # SORTIES : aperçu, reconnaissance, mapping, validation
    # ------------------------------------------------------------------
    output$preview_table <- DT::renderDT({
      if (is.null(data_mapped())) {
        return(DT::datatable(
          data.frame(Message = paste0(
            "Aucun fichier analysé — sélectionnez un fichier puis cliquez ",
            "sur « Analyser le fichier » pour afficher l'aperçu."),
            check.names = FALSE),
          rownames = FALSE, options = list(dom = "t", ordering = FALSE)
        ))
      }
      DT::datatable(
        head(mapping_applique(), 200),
        options = list(pageLength = 10, scrollX = TRUE, scrollY = "400px"),
        class   = "cell-border stripe compact"
      )
    })

    output$kobo_preview   <- DT::renderDT({
      shiny::req(data_mapped(), grepl("KoBoToolbox", source_label(), fixed = TRUE))
      DT::datatable(head(mapping_applique(), 50),
                    options = list(pageLength = 5, scrollX = TRUE))
    })
    output$odk_preview    <- DT::renderDT({
      shiny::req(data_mapped())
      DT::datatable(head(mapping_applique(), 50),
                    options = list(pageLength = 5, scrollX = TRUE))
    })
    output$dhis2_preview  <- DT::renderDT({
      shiny::req(data_mapped())
      DT::datatable(head(mapping_applique(), 50),
                    options = list(pageLength = 5, scrollX = TRUE))
    })
    output$redcap_preview <- DT::renderDT({
      shiny::req(data_mapped())
      DT::datatable(head(mapping_applique(), 50),
                    options = list(pageLength = 5, scrollX = TRUE))
    })

    output$compat_ui <- shiny::renderUI({
      df <- data_raw()
      if (is.null(df)) {
        return(shiny::div(class = "alert alert-light border",
          shiny::icon("info-circle"),
          " Sélectionnez un fichier puis cliquez sur « Analyser le fichier » ",
          "pour afficher le rapport de compatibilité."))
      }
      ev <- tryCatch(evaluer_compatibilite(df),
                     error = function(e) NULL)
      ui_rapport_compatibilite(ev)
    })

    output$recon_ui <- shiny::renderUI({
      info <- detection_info()
      if (is.null(info)) {
        return(shiny::div(class = "alert alert-light border",
          shiny::icon("info-circle"),
          " Sélectionnez un fichier puis cliquez sur « Analyser le fichier » ",
          "pour afficher la reconnaissance des variables."))
      }
      couleur_taux <- if (info$taux_reconnaissance >= 80) "success" else
                      if (info$taux_reconnaissance >= 50) "warning" else "danger"

      shiny::tagList(
        shiny::fluidRow(
          shiny::column(3, bs4Dash::bs4ValueBox(
            info$n_colonnes, "Colonnes total",
            icon = shiny::icon("columns"), color = "info", width = 12)),
          shiny::column(3, bs4Dash::bs4ValueBox(
            info$n_reconnues, "Colonnes reconnues",
            icon = shiny::icon("check-circle"), color = "success", width = 12)),
          shiny::column(3, bs4Dash::bs4ValueBox(
            info$n_inconnues, "Colonnes inconnues",
            icon = shiny::icon("question-circle"),
            color = if (info$n_inconnues > 0) "warning" else "success",
            width = 12)),
          shiny::column(3, bs4Dash::bs4ValueBox(
            paste0(info$taux_reconnaissance, "%"), "Taux reconnaissance",
            icon = shiny::icon("percentage"),
            color = couleur_taux, width = 12))
        ),
        shiny::hr(),
        shiny::h5("Type de données détecté"),
        shiny::tags$span(
          class = glue::glue("badge badge-{couleur_taux}"),
          style = "font-size:1em;",
          toupper(info$type_detecte)
        ),
        # Niveau de données (individuel vs agrégé)
        {
          niveau <- detecter_niveau_donnees(data_raw())
          if (niveau == "individuel") {
            shiny::div(
              class = "alert alert-info", style = "margin-top: 10px;",
              shiny::icon("user-group"), " ",
              shiny::strong("Données individuelles détectées."),
              " L'import agrégera automatiquement par district/mois ",
              "pour alimenter les modules épidémiologiques. ",
              "Les données individuelles seront aussi conservées ",
              "pour les analyses cliniques (survie, Cox, etc.)."
            )
          } else if (niveau == "agrege") {
            shiny::div(
              class = "alert alert-success", style = "margin-top: 10px;",
              shiny::icon("chart-bar"), " ",
              shiny::strong("Données agrégées détectées."),
              " Import direct dans la table cas_paludisme."
            )
          }
        },
        shiny::hr(),
        if (length(info$colonnes_inconnues) > 0) {
          shiny::tagList(
            shiny::h6("Colonnes non reconnues :"),
            shiny::div(
              class = "alert alert-warning",
              lapply(info$colonnes_inconnues, function(c)
                shiny::tags$code(c, style = "margin-right:8px;"))
            )
          )
        } else {
          shiny::div(class = "alert alert-success",
            shiny::icon("check-circle"),
            " Toutes les colonnes ont été reconnues automatiquement.")
        }
      )
    })

    output$manual_mapping_ui <- shiny::renderUI({
      df   <- data_raw()
      info <- detection_info()
      if (is.null(df) || is.null(info)) {
        return(shiny::div(class = "alert alert-light border",
          shiny::icon("info-circle"),
          " Sélectionnez un fichier puis cliquez sur « Analyser le fichier » ",
          "pour afficher le mapping manuel des colonnes non reconnues."))
      }

      if (length(info$colonnes_inconnues) == 0) {
        return(shiny::div(class = "alert alert-success",
          "Aucun mapping manuel requis — toutes les colonnes sont reconnues."))
      }

      # Cibles disponibles (colonnes standardisées)
      cibles <- c(
        "(ignorer)" = "",
        # Identifiants
        "id", "sujet_id", "patient_id", "individu_id", "district_id",
        "site_id", "menage_id", "cluster_id",
        # Géographie
        "region_nom", "district_sanitaire", "aire_sante", "milieu",
        "latitude", "longitude", "altitude_m",
        "distance_csi_km",
        # Démographie
        "individu_id", "menage_id", "age", "sexe", "grossesse",
        "niveau_education", "poids_individu", "poids_menage",
        # Diagnostic
        "test_TDR", "goutte_epaisse", "espece_plasmodium",
        "densite_parasitaire_ul", "classification_oms",
        "hemoglobine_g_dl", "temperature_axillaire_c",
        # Prévention
        "utilisation_MII", "nombre_moustiquaires", "pulverisation_IRS",
        "moustiquaire_traitee_insecticide",
        # Essai clinique
        "protocol_id", "site_id", "subject_id", "bras_etude",
        "date_inclusion", "date_visite_1", "date_visite_2",
        "statut_suivi",
        # Traitement
        "traitement_recu", "voie_administration",
        "evolution_clinique", "guerison_parasitologique_j28",
        "hospitalisation_paludisme", "hospitalisation_duree_jours",
        # Environnement
        "saison_enquete", "pluviometrie_annuelle_mm",
        "indice_vegetation_ndvi",
        # Agrégés DHIS2
        "date", "cas_confirmes", "cas_testes", "deces",
        "tpr", "incidence_pour_1000", "population_totale",
        # Richesse
        "score_richesse_quintile", "revenu_mensuel_fcfa"
      )

      shiny::tagList(
        shiny::h5("Mapper manuellement les colonnes non reconnues :"),
        lapply(seq_along(info$colonnes_inconnues), function(i) {
          col <- info$colonnes_inconnues[i]
          shiny::fluidRow(
            shiny::column(4, shiny::p(shiny::code(col))),
            shiny::column(8, shiny::selectizeInput(
              ns(paste0("map_col_", i)),
              label = NULL,
              choices = cibles,
              selected = "",
              options = list(create = TRUE,
                             placeholder = "Colonne cible (liste ou nom libre)…")
            ))
          )
        })
      )
    })

    output$validation_ui <- shiny::renderUI({
      df <- data_mapped()
      if (is.null(df)) {
        return(shiny::div(class = "alert alert-light border",
          shiny::icon("info-circle"),
          " Sélectionnez un fichier puis cliquez sur « Analyser le fichier » ",
          "pour afficher la validation avant import."))
      }

      items <- list()

      # Complétude
      na_pct <- round(mean(is.na(df)) * 100, 1)
      items[[1]] <- shiny::div(
        class = glue::glue("alert alert-{if (na_pct < 10) 'success' else
                                        if (na_pct < 25) 'warning' else 'danger'}"),
        shiny::icon("percentage"),
        glue::glue(" Valeurs manquantes : {na_pct}%")
      )

      # Colonnes clés (date + district, district_id ou district_nom)
      has_date    <- "date" %in% names(df)
      col_dist    <- intersect(c("district_id", "district_nom"), names(df))
      has_dist    <- length(col_dist) > 0L
      items[[2]] <- shiny::div(
        class = glue::glue("alert alert-{if (has_date && has_dist) 'success' else 'warning'}"),
        shiny::icon(if (isTRUE(has_date && has_dist)) "check" else "exclamation-triangle"),
        glue::glue(
          " Colonne 'date' : {if (has_date) '✓' else '✗'}  |  ",
          "Colonne district ({paste(col_dist, collapse = ' / ')}) : ",
          "{if (has_dist) '✓' else '✗'}"
        )
      )

      # Doublons
      n_dupes <- sum(duplicated(df))
      items[[3]] <- shiny::div(
        class = glue::glue("alert alert-{if (n_dupes == 0) 'success' else 'warning'}"),
        shiny::icon("copy"),
        glue::glue(" Lignes dupliquées : {n_dupes}")
      )

      # Volume
      items[[4]] <- shiny::div(
        class = "alert alert-info",
        shiny::icon("table"),
        glue::glue(" {scales::comma(nrow(df))} lignes × {ncol(df)} colonnes")
      )

      # Plage de dates
      if ("date" %in% names(df)) {
        dates_valides <- .import_date(df$date)
        dates_valides <- dates_valides[!is.na(dates_valides)]
        if (length(dates_valides) > 0L) {
          d_range <- range(dates_valides)
          items[[5]] <- shiny::div(
            class = "alert alert-light border",
            shiny::icon("calendar"),
            glue::glue(" Période : {d_range[1]} → {d_range[2]}")
          )
        } else {
          items[[5]] <- shiny::div(
            class = "alert alert-warning",
            shiny::icon("calendar"),
            " Aucune date valide détectée dans la colonne 'date'."
          )
        }
      }

      do.call(shiny::tagList, items)
    })

    # ------------------------------------------------------------------
    # IMPORT EN BASE
    # ------------------------------------------------------------------
    # Confirmation explicite avant toute purge (UPSERT destructif)
    shiny::observeEvent(input$btn_confirm_purge, sans_erreur(function() {
      if (!isTRUE(input$purge_confirmed)) {
        shiny::showNotification(
          "Cochez la case de confirmation pour purger les données actuelles.",
          type = "warning")
        return()
      }
      purge_autorisee(TRUE)
      shiny::removeModal()
      shinyjs::runjs(sprintf("document.getElementById('%s').click();",
                             ns("btn_import")))
    }, contexte = "[IMPORT] confirmation purge"))

    shiny::observeEvent(input$btn_import, sans_erreur(function() {
      if (!is.null(rv_global) && !verifier_droits(rv_global, "import", "can_import")) {
        shinyWidgets::sendSweetAlert(session, title = "Accès refusé",
          text = "Votre rôle ne permet pas l'import en base.", type = "error")
        return()
      }
      df <- mapping_applique()
      appliques <- attr(df, "mapping_applique") %||% character(0)
      if (length(appliques)) {
        shiny::showNotification(
          paste0("Mapping manuel appliqué : ",
                 paste(appliques, collapse = ", ")),
          type = "message", duration = 10)
      }

      # Garde-fou : données non encore analysées
      if (is.null(df) || nrow(df) == 0) {
        shinyWidgets::sendSweetAlert(session,
          title = "Aucune donnée chargée",
          text  = "Veuillez d'abord sélectionner un fichier et cliquer sur \"Analyser le fichier\".",
          type  = "warning")
        return()
      }

      if (is.null(con) || !DBI::dbIsValid(con)) {
        shinyWidgets::sendSweetAlert(session,
          title = "Connexion base de données perdue",
          text  = "Impossible d'importer : la connexion DuckDB est invalide.",
          type  = "error")
        return()
      }

      target  <- input$target_table %||% "cas_paludisme"
      dry     <- isTRUE(input$dry_run)
      replace <- isTRUE(input$replace_dupes)

      # Cible d'écriture : whitelist serveur (ne jamais faire confiance à l'input)
      if (!target %in% c("cas_paludisme", "donnees_climat", "ref_districts",
                         "interventions", "alertes")) {
        shinyWidgets::sendSweetAlert(session, title = "Table cible invalide",
          text = paste0("Table « ", target, " » non autorisée à l'import."),
          type = "error")
        return()
      }

      # Confirmation obligatoire avant purge (UPSERT destructif)
      if (!dry && replace && target == "cas_paludisme" &&
          !isTRUE(purge_autorisee())) {
        shiny::showModal(shiny::modalDialog(
          title = "Remplacer les données existantes ?",
          shiny::p("L'import va SUPPRIMER les données actuelles des tables ",
                   "cas_paludisme et cas_individuels avant insertion. ",
                   "Cette action est irréversible."),
          shiny::checkboxInput(ns("purge_confirmed"),
            "Je confirme la suppression des données actuelles", value = FALSE),
          footer = shiny::tagList(
            shiny::modalButton("Annuler"),
            shiny::actionButton(ns("btn_confirm_purge"),
                                "Confirmer la purge", class = "btn-danger")
          )
        ))
        return()
      }
      purge_autorisee(FALSE)

      # Préparation vers le schéma de la table cible : alias de colonnes,
      # dates/nombres typés, district_id résolu, identifiants générés.
      # Une erreur ici est explicite (SweetAlert) au lieu d'un échec SQL brut.
      prep <- tryCatch(preparer_import_cible(df, target, con = con),
                       error = function(e) e)
      if (inherits(prep, "error")) {
        shinyWidgets::sendSweetAlert(session,
          title = "Colonnes requises manquantes",
          text  = paste0(conditionMessage(prep), " Import annulé."),
          type  = "error")
        return()
      }
      df_cible <- prep

      # Gate qualité : doublons signalés avant écriture
      if (!dry) {
        n_doublons <- sum(duplicated(df_cible))
        if (n_doublons > 0) {
          shiny::showNotification(
            paste0(n_doublons,
                   " lignes strictement dupliquées détectées dans le fichier importé."),
            type = "warning", duration = 10)
        }
      }

      withProgress(message = "Import en cours.", value = 0.1, {

        # Vider les tables si UPSERT demandé
        if (!dry && replace && target == "cas_paludisme") {
          setProgress(0.2, detail = "Suppression des données existantes.")
          tryCatch({
            DBI::dbExecute(con, "DELETE FROM cas_paludisme")
            DBI::dbExecute(con, "DELETE FROM cas_individuels")
          }, error = function(e) {
            logger::log_warn("Purge avant UPSERT échouée : {e$message}")
          })
        }

        setProgress(0.3, detail = "Insertion des données.")

        n <- tryCatch(DBI::dbWithTransaction(con, {
          if (dry) {
            nrow(df_cible)        # Simulation - rien n'est écrit
          } else {
            switch(target,
              "cas_paludisme" = inserer_cas(con, df_cible, "import_manuel"),
              "ref_districts" = {
                # Éviter les doublons sur district_id (base + fichier)
                existing_ids <- tryCatch(
                  DBI::dbGetQuery(con,
                    "SELECT district_id FROM ref_districts")$district_id,
                  error = function(e) character(0)
                )
                df_cible <- df_cible[!df_cible$district_id %in% existing_ids &
                                     !duplicated(df_cible$district_id), ,
                                     drop = FALSE]
                if (nrow(df_cible) > 0) {
                  DBI::dbWriteTable(con, "ref_districts", df_cible,
                                    append = TRUE, row.names = FALSE)
                }
                nrow(df_cible)
              },
              {
                DBI::dbWriteTable(con, target, df_cible,
                                  append = TRUE, row.names = FALSE)
                nrow(df_cible)
              }
            )
          }
        }), error = function(e) {
          shinyWidgets::sendSweetAlert(
            session, title = "Erreur d'import",
            text = e$message, type = "error")
          -1L
        })

        setProgress(1)
      })  # fin withProgress

      # Feedback selon résultat
      if (is.null(n) || n < 0) {
        # Erreur déjà affichée via sendSweetAlert dans le tryCatch
        return()
      }

      if (!dry && n == 0) {
        shinyWidgets::sendSweetAlert(session,
          title = "Aucune ligne insérée",
          text  = paste0(
            "L'import n'a produit aucun enregistrement. ",
            "Vérifiez que les colonnes requises (date, district) sont ",
            "présentes et correctement nommées, ou consultez l'onglet ",
            "\"Mapping manuel\"."
          ),
          type = "warning")
        return()
      }

      # Succès
      if (!dry) {
        log_audit(con, "IMPORT", target,
          glue::glue("{n} lignes depuis {source_label()}",
                     "{if (replace) ' [UPSERT]' else ''}"))
      }

      shinyWidgets::sendSweetAlert(
        session,
        title = if (dry) "Simulation terminée" else "Import réussi \u2714",
        text  = glue::glue(
          "{scales::comma(n)} ligne{if (n > 1) 's' else ''} ",
          "{if (dry) 'seraient importées' else 'importées'} ",
          "dans '{target}'.",
          "{if (replace && !dry) '\n\u26a0\ufe0f Données précédentes remplacées.' else ''}",
          "{if (dry) '\n(Simulation — aucune donnée écrite)' else ''}"
        ),
        type = if (dry) "info" else "success"
      )

      if (!dry && n < nrow(df_cible)) {
        shiny::showNotification(
          paste0(nrow(df_cible) - n, " lignes non insérées sur ", nrow(df_cible),
                 " (doublons ou erreurs de colonnes) - voir journal serveur."),
          type = "warning", duration = 10)
      }

      # Réinitialiser l'état pour éviter les doubles imports accidentels
      if (!dry) {
        data_mapped(NULL)
        data_raw(NULL)
        detection_info(NULL)
        shinyjs::disable("btn_import")
        if (!is.null(on_import)) on_import()
      }
    }, session, titre = "Import en base impossible", contexte = "[IMPORT] base"))

    # ------------------------------------------------------------------
    # TÉLÉCHARGEMENT DES MODÈLES
    # ------------------------------------------------------------------
    make_dl <- function(filename, df) {
      shiny::downloadHandler(
        filename = filename,
        content  = function(file) readr::write_csv(df, file)
      )
    }

    output$dl_tpl_cas <- make_dl(
      "modele_cas_paludisme_OMS.csv",
      tibble::tibble(
        date = "2025-01-15", district_id = "DIST_001",
        district_nom = "District Exemple", region_nom = "Région Nord",
        cas_confirmes = 45L, cas_testes = 180L,
        cas_confirmes_u5 = 22L, cas_confirmes_5plus = 23L,
        cas_hospitalises = 8L, deces = 1L, deces_u5 = 1L,
        guerisons = 44L, tpr = 0.25,
        espece_plasmodium = "P.falciparum",
        sexe = "M", age_groupe = "0-4"
      )
    )

    output$dl_tpl_climat <- make_dl(
      "modele_donnees_climatiques.csv",
      tibble::tibble(
        date = "2025-01-15", district_id = "DIST_001",
        precipitations_mm = 85.2, temperature_moy_c = 27.1,
        temperature_min_c = 21.3, temperature_max_c = 33.0,
        humidite_pct = 72.5, ndvi = 0.54
      )
    )

    output$dl_tpl_mii <- make_dl(
      "modele_mii_DHS_MILD.csv",
      tibble::tibble(
        hhid = "HH001", hmlidx = 1L, hml3 = 1L,
        hml4 = 12L, hml5 = 1L, hml6 = 2L,
        district_id = "DIST_001", poids = 1.5
      )
    )

    output$dl_tpl_tpi <- make_dl(
      "modele_TPI_IPTp.csv",
      tibble::tibble(
        hhid = "HH001", caseid = "CASE001",
        h37a = 1L, h37b = 0L, h37c = 0L,
        ml1 = 2L, district_id = "DIST_001"
      )
    )

    output$dl_tpl_dist <- make_dl(
      "modele_districts_reference.csv",
      tibble::tibble(
        district_id = "DIST_001", district_nom = "District Exemple",
        region_nom = "Région Nord",
        latitude = 5.364, longitude = 10.324,
        population_totale = 250000L, superficie_km2 = 3500.0
      )
    )

    output$dl_tpl_dhis2 <- make_dl(
      "modele_DHIS2_agregate.csv",
      tibble::tibble(
        `Data element` = "MAL - Confirmed malaria cases",
        `Period` = "202501",
        `Organisation unit` = "DIST_001",
        `Value` = "45"
      )
    )
  })
}
