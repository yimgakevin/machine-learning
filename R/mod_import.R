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
      "csv"  = readr::read_delim(path, delim = sep, col_names = has_header,
                                  show_col_types = FALSE,
                                  locale = readr::locale(encoding = encoding)),
      "tsv"  = readr::read_tsv(path, col_names = has_header,
                                show_col_types = FALSE),
      "txt"  = readr::read_delim(path, delim = sep, col_names = has_header,
                                  show_col_types = FALSE,
                                  locale = readr::locale(encoding = encoding)),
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
      # ── Sérialisation R ──────────────────────────────────────────────────
      "rds"      = readRDS(path),
      "rdata"    = ,
      "rda"      = { load(path); get(ls()[1]) },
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

    # ── Onglets sources ────────────────────────────────────────────────────
    bs4Dash::bs4TabCard(
      id = ns("tabs_source"),
      title = shiny::tagList(shiny::icon("database"), " Source de données"),
      status = "primary", solidHeader = TRUE, width = 12,

      # ── Onglet 1 : Fichier local ──────────────────────────────────────
      shiny::tabPanel(
        title = shiny::tagList(shiny::icon("file-upload"), " Fichier"),

        shiny::fluidRow(
          shiny::column(4,
            bs4Dash::bs4Card(
              title = "Paramètres d'import", status = "info",
              solidHeader = TRUE, width = 12,

              shiny::fileInput(
                ns("file_upload"),
                shiny::tagList(shiny::icon("upload"),
                  " Choisir un fichier"),
                accept = c(".csv",".tsv",".txt",".xlsx",".xls",".xlsm",
                           ".ods",".dta",".sav",".zsav",".sas7bdat",
                           ".parquet",".feather",".json",".rds"),
                multiple = FALSE
              ),

              shiny::div(
                class = "alert alert-light border",
                shiny::strong("Formats supportés :"),
                shiny::tags$ul(
                  style = "margin:0; font-size:12px;",
                  shiny::tags$li("CSV, TSV, TXT (toutes encodings)"),
                  shiny::tags$li("Excel : xlsx, xls, xlsm, ods"),
                  shiny::tags$li("Statistique : Stata (.dta), SPSS (.sav),",
                                 " SAS (.sas7bdat)"),
                  shiny::tags$li("Colonnes : Parquet, Feather"),
                  shiny::tags$li("JSON / GeoJSON")
                )
              ),

              shiny::conditionalPanel(
                condition = paste0("output['", ns("is_csv"), "'] == true"),
                shiny::selectInput(
                  ns("sep"),
                  "Séparateur CSV",
                  choices = c("Virgule (,)" = ",", "Point-virgule (;)" = ";",
                              "Tabulation" = "\t", "Pipe (|)" = "|"),
                  selected = ","
                ),
                shiny::selectInput(
                  ns("encoding"),
                  "Encodage",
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
                shiny::tagList(shiny::icon("eye"), " Analyser"),
                class = "btn-info btn-block"
              )
            )
          ),

          shiny::column(8,
            bs4Dash::bs4TabCard(
              id = ns("preview_tabs"),
              status = "secondary", width = 12,

              shiny::tabPanel("Aperçu",
                DT::DTOutput(ns("preview_table"))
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

        shiny::hr(),
        shiny::fluidRow(
          shiny::column(4,
            shiny::selectInput(
              ns("target_table"),
              "Importer dans la table :",
              choices = c(
                "Cas de paludisme"         = "cas_paludisme",
                "Données climatiques"      = "donnees_climat",
                "Districts de référence"   = "ref_districts",
                "Interventions"            = "interventions",
                "Alertes"                  = "alertes"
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
            shiny::actionButton(
              ns("btn_import"),
              shiny::tagList(shiny::icon("check-circle"), " Valider l'import"),
              class = "btn-success btn-lg btn-block"
            )
          )
        )
      ),

      # ── Onglet 2 : KoBoToolbox ────────────────────────────────────────
      shiny::tabPanel(
        title = shiny::tagList(
          shiny::tags$img(
            src = "https://kobo.humanitarianresponse.info/favicon.ico",
            height = "16px", style = "margin-right:4px;"
          ), " KoBoToolbox"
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
              shiny::textInput(ns("kobo_token"), "Token API",
                               placeholder = "Votre token KoBoToolbox"),
              shiny::textInput(ns("kobo_asset"),
                               "ID du formulaire (Asset ID)",
                               placeholder = "aXXXXXXXXXXXXXXXX"),
              shiny::br(),
              shiny::actionButton(
                ns("btn_kobo_fetch"),
                shiny::tagList(shiny::icon("cloud-download-alt"),
                               " Télécharger les données"),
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
              shiny::textInput(ns("redcap_token"), "Token API"),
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
      ),

      # ── Onglet 6 : Historique ─────────────────────────────────────────
      shiny::tabPanel(
        title = shiny::tagList(shiny::icon("history"), " Historique"),
        DT::DTOutput(ns("historique_table"))
      )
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
mod_import_server <- function(id, con, on_import = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── État partagé ───────────────────────────────────────────────────────
    data_raw        <- shiny::reactiveVal(NULL)
    data_mapped     <- shiny::reactiveVal(NULL)
    detection_info  <- shiny::reactiveVal(NULL)
    source_label    <- shiny::reactiveVal("Fichier")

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
    shiny::observeEvent(input$btn_preview, {
      shiny::req(input$file_upload)

      ext  <- tools::file_ext(input$file_upload$name)
      path <- input$file_upload$datapath

      withProgress(message = "Lecture du fichier…", value = 0.3, {
        df <- tryCatch(
          lire_fichier(path, ext,
                       has_header = input$has_header,
                       sep        = input$sep  %||% ",",
                       encoding   = input$encoding %||% "UTF-8",
                       sheet      = input$excel_sheet %||% 1),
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

        # Nettoyage noms de colonnes
        names(df) <- normaliser_noms_colonnes_simple(names(df))

        source_label("Fichier")
        charger_donnees(df)
        setProgress(1)
      })
    })

    # ------------------------------------------------------------------
    # KOBOOOLBOX
    # ------------------------------------------------------------------
    shiny::observeEvent(input$btn_kobo_fetch, {
      shiny::req(input$kobo_token, input$kobo_asset)

      server <- if (input$kobo_server == "custom")
        input$kobo_server_custom else input$kobo_server

      withProgress(message = "Connexion à KoBoToolbox…", value = 0.4, {
        df <- tryCatch(
          fetch_kobo(server, input$kobo_token, input$kobo_asset),
          error = function(e) {
            shinyWidgets::sendSweetAlert(
              session, title = "Erreur KoBoToolbox",
              text = e$message, type = "error")
            NULL
          }
        )
        shiny::req(df)
        source_label(glue::glue("KoBoToolbox — {input$kobo_asset}"))
        charger_donnees(df)
      })

      output$kobo_status <- shiny::renderUI(
        shiny::div(class = "alert alert-success",
          shiny::icon("check"), " ",
          nrow(data_raw()), " réponses chargées depuis KoBoToolbox.")
      )
    })

    # ------------------------------------------------------------------
    # ODK CENTRAL
    # ------------------------------------------------------------------
    shiny::observeEvent(input$btn_odk_fetch, {
      shiny::req(input$odk_server, input$odk_email,
                 input$odk_password, input$odk_form)

      withProgress(message = "Connexion à ODK Central…", value = 0.4, {
        df <- tryCatch(
          fetch_odk(input$odk_server, input$odk_email,
                    input$odk_password,
                    input$odk_project, input$odk_form),
          error = function(e) {
            shinyWidgets::sendSweetAlert(
              session, title = "Erreur ODK",
              text = e$message, type = "error")
            NULL
          }
        )
        shiny::req(df)
        source_label(glue::glue("ODK — {input$odk_form}"))
        charger_donnees(df)
      })

      output$odk_status <- shiny::renderUI(
        shiny::div(class = "alert alert-success",
          shiny::icon("check"), " ",
          nrow(data_raw()), " soumissions chargées depuis ODK Central.")
      )
    })

    # ------------------------------------------------------------------
    # DHIS2
    # ------------------------------------------------------------------
    shiny::observeEvent(input$btn_dhis2_fetch, {
      shiny::req(input$dhis2_server, input$dhis2_user,
                 input$dhis2_pass, input$dhis2_elements)

      elements <- strsplit(input$dhis2_elements, "\n")[[1]]
      elements <- trimws(elements[nzchar(trimws(elements))])

      withProgress(message = "Extraction DHIS2…", value = 0.4, {
        df <- tryCatch(
          fetch_dhis2(input$dhis2_server, input$dhis2_user,
                      input$dhis2_pass, input$dhis2_ou,
                      elements, input$dhis2_period),
          error = function(e) {
            shinyWidgets::sendSweetAlert(
              session, title = "Erreur DHIS2",
              text = e$message, type = "error")
            NULL
          }
        )
        shiny::req(df)
        source_label(glue::glue("DHIS2 — {input$dhis2_server}"))
        charger_donnees(df)
      })

      output$dhis2_status <- shiny::renderUI(
        shiny::div(class = "alert alert-success",
          shiny::icon("check"), " ",
          nrow(data_raw()), " lignes extraites de DHIS2.")
      )
    })

    # ------------------------------------------------------------------
    # REDCAP
    # ------------------------------------------------------------------
    shiny::observeEvent(input$btn_redcap_fetch, {
      shiny::req(input$redcap_url, input$redcap_token)

      withProgress(message = "Extraction REDCap…", value = 0.4, {
        df <- tryCatch(
          fetch_redcap(input$redcap_url, input$redcap_token),
          error = function(e) {
            shinyWidgets::sendSweetAlert(
              session, title = "Erreur REDCap",
              text = e$message, type = "error")
            NULL
          }
        )
        shiny::req(df)
        source_label(glue::glue("REDCap — {input$redcap_url}"))
        charger_donnees(df)
      })

      output$redcap_status <- shiny::renderUI(
        shiny::div(class = "alert alert-success",
          shiny::icon("check"), " ",
          nrow(data_raw()), " enregistrements REDCap chargés.")
      )
    })

    # ------------------------------------------------------------------
    # FONCTION PARTAGÉE : charger + analyser + reconnaître
    # ------------------------------------------------------------------
    charger_donnees <- function(df) {
      data_raw(df)

      # Reconnaissance automatique
      info <- detecter_type_donnees(df)
      detection_info(info)

      # Mapping si activé
      if (isTRUE(input$auto_map)) {
        df_mapped <- normaliser_noms_colonnes(df)
      } else {
        df_mapped <- df
      }
      data_mapped(df_mapped)

      shinyWidgets::sendSweetAlert(
        session,
        title = "Données chargées",
        text  = glue::glue(
          "{nrow(df)} lignes × {ncol(df)} colonnes.\n",
          "Type détecté : {info$type_detecte}.\n",
          "{info$n_reconnues}/{info$n_colonnes} colonnes reconnues ",
          "({info$taux_reconnaissance}%)."
        ),
        type = "success"
      )
    }

    # ------------------------------------------------------------------
    # SORTIES : aperçu, reconnaissance, mapping, validation
    # ------------------------------------------------------------------
    output$preview_table <- DT::renderDT({
      shiny::req(data_mapped())
      DT::datatable(
        head(data_mapped(), 200),
        options = list(pageLength = 10, scrollX = TRUE, scrollY = "400px"),
        class   = "cell-border stripe compact"
      )
    })

    output$kobo_preview   <- DT::renderDT({
      shiny::req(data_mapped(), source_label() %in%
                   c(grep("KoBoToolbox", source_label(), value = TRUE)))
      DT::datatable(head(data_mapped(), 50),
                    options = list(pageLength = 5, scrollX = TRUE))
    })
    output$odk_preview    <- DT::renderDT({
      shiny::req(data_mapped())
      DT::datatable(head(data_mapped(), 50),
                    options = list(pageLength = 5, scrollX = TRUE))
    })
    output$dhis2_preview  <- DT::renderDT({
      shiny::req(data_mapped())
      DT::datatable(head(data_mapped(), 50),
                    options = list(pageLength = 5, scrollX = TRUE))
    })
    output$redcap_preview <- DT::renderDT({
      shiny::req(data_mapped())
      DT::datatable(head(data_mapped(), 50),
                    options = list(pageLength = 5, scrollX = TRUE))
    })

    output$recon_ui <- shiny::renderUI({
      info <- detection_info()
      shiny::req(info)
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
      shiny::req(df, info)

      if (length(info$colonnes_inconnues) == 0) {
        return(shiny::div(class = "alert alert-success",
          "Aucun mapping manuel requis — toutes les colonnes sont reconnues."))
      }

      # Cibles disponibles (colonnes de la table de destination)
      cibles <- c("(ignorer)" = "",
                  "date", "district_id", "district_nom", "region_nom",
                  "cas_confirmes", "cas_testes", "deces", "guerisons",
                  "cas_hospitalises", "tpr", "incidence_pour_1000",
                  "sexe", "age_groupe", "espece_plasmodium",
                  "latitude", "longitude", "population_totale")

      shiny::tagList(
        shiny::h5("Mapper manuellement les colonnes non reconnues :"),
        lapply(info$colonnes_inconnues, function(col) {
          shiny::fluidRow(
            shiny::column(4, shiny::p(shiny::code(col))),
            shiny::column(8, shiny::selectInput(
              ns(paste0("map_", col)),
              label = NULL,
              choices = cibles,
              selected = ""
            ))
          )
        })
      )
    })

    output$validation_ui <- shiny::renderUI({
      df <- data_mapped()
      shiny::req(df)

      items <- list()

      # Complétude
      na_pct <- round(mean(is.na(df)) * 100, 1)
      items[[1]] <- shiny::div(
        class = glue::glue("alert alert-{if (na_pct < 10) 'success' else
                                        if (na_pct < 25) 'warning' else 'danger'}"),
        shiny::icon("percentage"),
        glue::glue(" Valeurs manquantes : {na_pct}%")
      )

      # Colonnes clés
      has_date    <- "date" %in% names(df)
      has_dist    <- "district_id" %in% names(df)
      items[[2]] <- shiny::div(
        class = glue::glue("alert alert-{if (has_date && has_dist) 'success' else 'warning'}"),
        shiny::icon(if (has_date && has_dist) "check" else "exclamation-triangle"),
        glue::glue(
          " Colonne 'date' : {if (has_date) '✓' else '✗'}  |  ",
          " Colonne 'district_id' : {if (has_dist) '✓' else '✗'}"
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
        d_range <- range(as.Date(df$date), na.rm = TRUE)
        items[[5]] <- shiny::div(
          class = "alert alert-light border",
          shiny::icon("calendar"),
          glue::glue(" Période : {d_range[1]} → {d_range[2]}")
        )
      }

      do.call(shiny::tagList, items)
    })

    # ------------------------------------------------------------------
    # IMPORT EN BASE
    # ------------------------------------------------------------------
    shiny::observeEvent(input$btn_import, {
      df     <- data_mapped()
      shiny::req(df)
      shiny::req(!is.null(con), DBI::dbIsValid(con))

      # Appliquer le mapping manuel si présent
      info <- detection_info()
      if (!is.null(info) && length(info$colonnes_inconnues) > 0) {
        for (col in info$colonnes_inconnues) {
          cible <- input[[paste0("map_", col)]]
          if (!is.null(cible) && nzchar(cible)) {
            if (!cible %in% names(df)) {
              df[[cible]] <- df[[col]]
            }
          }
        }
      }

      target <- input$target_table %||% "cas_paludisme"
      dry    <- isTRUE(input$dry_run)

      withProgress(message = "Import en cours…", value = 0.2, {
        n <- tryCatch({
          if (dry) {
            nrow(df)   # Simulation
          } else {
            switch(target,
              "cas_paludisme"  = inserer_cas(con, df, "import_manuel"),
              "donnees_climat" = {
                DBI::dbWriteTable(con, "donnees_climat", df,
                                  append = TRUE, row.names = FALSE)
                nrow(df)
              },
              "ref_districts"  = {
                DBI::dbWriteTable(con, "ref_districts", df,
                                  append = TRUE, row.names = FALSE)
                nrow(df)
              },
              {
                DBI::dbWriteTable(con, target, df,
                                  append = TRUE, row.names = FALSE)
                nrow(df)
              }
            )
          }
        }, error = function(e) {
          shinyWidgets::sendSweetAlert(
            session, title = "Erreur d'import",
            text = e$message, type = "error")
          -1L
        })
        setProgress(1)
      })

      if (n >= 0) {
        if (!dry) {
          log_audit(con, "IMPORT", target,
            glue::glue("{n} lignes depuis {source_label()}"))
        }

        shinyWidgets::sendSweetAlert(
          session,
          title = if (dry) "Simulation terminée" else "Import réussi",
          text  = glue::glue(
            "{scales::comma(n)} lignes {if (dry) 'seraient' else 'ont été'} ",
            "importées dans '{target}'.",
            if (dry) "\n(Mode simulation — aucune donnée écrite)" else ""
          ),
          type = if (dry) "info" else "success"
        )

        if (!dry && !is.null(on_import)) on_import()
      }
    })

    # ------------------------------------------------------------------
    # HISTORIQUE DES IMPORTS
    # ------------------------------------------------------------------
    output$historique_table <- DT::renderDT({
      shiny::req(!is.null(con), DBI::dbIsValid(con))
      hist_df <- tryCatch(
        DBI::dbGetQuery(con,
          "SELECT timestamp, utilisateur, action, table_concernee, details
           FROM audit_log
           WHERE action = 'IMPORT'
           ORDER BY timestamp DESC
           LIMIT 100"),
        error = function(e) data.frame(Message = "Aucun historique disponible")
      )
      DT::datatable(hist_df,
                    options = list(pageLength = 15, scrollX = TRUE),
                    rownames = FALSE)
    })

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


# ---------------------------------------------------------------------------
# Helper : normalisation des noms de colonnes (sans dépendance externe)
# ---------------------------------------------------------------------------
normaliser_noms_colonnes_simple <- function(noms) {
  noms <- tolower(noms)
  noms <- gsub("[^a-z0-9_]", "_", noms)
  noms <- gsub("_+", "_", noms)
  noms <- gsub("^_|_$", "", noms)
  make.unique(noms, sep = "_")
}
