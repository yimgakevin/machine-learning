# =============================================================================
# R/mod_dhis2_export.R
# Module Export & Interopérabilité — DHIS2 · ADX · FHIR · CSV OMS
# Malaria AI Decision System
# =============================================================================

# ---------------------------------------------------------------------------
# CONSTRUCTEURS DE FORMATS D'EXPORT
# ---------------------------------------------------------------------------

#' Construire le format ADX (Aggregate Data Exchange) pour DHIS2
#' @param df Tibble agrégé
#' @param data_set UID du dataset DHIS2
#' @param org_unit_map Liste nom_district → UID DHIS2
construire_adx <- function(df, data_set = "malaria_ds",
                            org_unit_map = list()) {
  # Agréger par district-mois
  df_agg <- df |>
    dplyr::mutate(period = format(date, "%Y%m")) |>
    dplyr::group_by(district_id, district_nom, period) |>
    dplyr::summarise(
      cas_confirmes    = sum(cas_confirmes,    na.rm = TRUE),
      cas_testes       = sum(cas_testes,       na.rm = TRUE),
      deces            = sum(deces,            na.rm = TRUE),
      cas_hospitalises = sum(cas_hospitalises, na.rm = TRUE),
      .groups = "drop"
    )

  # Générer XML ADX
  groups <- lapply(unique(df_agg$period), function(period) {
    rows <- df_agg |> dplyr::filter(period == .env$period)

    values <- lapply(seq_len(nrow(rows)), function(i) {
      r  <- rows[i, ]
      ou <- org_unit_map[[r$district_nom]] %||% r$district_id

      paste0(
        sprintf('    <dataValue dataElement="mal_confirmed" period="%s" orgUnit="%s" value="%s"/>\n', period, ou, r$cas_confirmes),
        sprintf('    <dataValue dataElement="mal_tested"    period="%s" orgUnit="%s" value="%s"/>\n', period, ou, r$cas_testes),
        sprintf('    <dataValue dataElement="mal_deaths"    period="%s" orgUnit="%s" value="%s"/>\n', period, ou, r$deces)
      )
    })

    glue::glue(
      '  <group orgUnit="root" period="{period}" dataSet="{data_set}">\n',
      paste(values, collapse = ""),
      '  </group>\n'
    )
  })

  paste0(
    '<?xml version="1.0" encoding="UTF-8"?>\n',
    '<adx xmlns="urn:ihe:qrph:adx:2015" ',
    'xmlns:xsi="http://www.w3.org/2001/XMLSchema-instance" ',
    'exported="', format(Sys.time(), "%Y-%m-%dT%H:%M:%S"), '">\n',
    paste(groups, collapse = ""),
    '</adx>\n'
  )
}

#' Pousser des données vers DHIS2 via l'API dataValueSets
pousser_dhis2 <- function(server, username, password,
                           adx_xml, dry_run = TRUE) {
  url <- glue::glue("{server}/api/dataValueSets?dryRun={tolower(dry_run)}&format=adx")
  resp <- httr2::request(url) |>
    httr2::req_auth_basic(username, password) |>
    httr2::req_headers(`Content-Type` = "application/adx+xml") |>
    httr2::req_body_raw(adx_xml) |>
    httr2::req_timeout(60) |>
    httr2::req_error(is_error = function(r) FALSE) |>  # gestion manuelle des erreurs HTTP
    httr2::req_perform()

  status <- httr2::resp_status(resp)
  # La réponse peut être JSON ou XML selon la version de DHIS2 — gérer les deux
  body <- tryCatch(
    httr2::resp_body_json(resp, simplifyVector = TRUE),
    error = function(e) {
      txt <- tryCatch(httr2::resp_body_string(resp), error = function(e2) "")
      list(message = substr(txt, 1, 300))
    }
  )

  list(status = status, body = body)
}

#' Construire rapport CSV format OMS WMR
construire_csv_oms <- function(df) {
  df |>
    dplyr::mutate(annee = lubridate::year(date)) |>
    dplyr::group_by(annee, district_id, district_nom, region_nom) |>
    dplyr::summarise(
      `Cas confirmés`              = sum(cas_confirmes,    na.rm = TRUE),
      `Cas testés`                 = sum(cas_testes,       na.rm = TRUE),
      `Décès`                      = sum(deces,            na.rm = TRUE),
      `Hospitalisés`               = sum(cas_hospitalises, na.rm = TRUE),
      `TPR moyen (%)`              = round(mean(tpr,   na.rm = TRUE)*100, 1),
      `Incidence (/1000)`          = round(mean(incidence_pour_1000, na.rm=TRUE), 2),
      `Population`                 = dplyr::first(population_totale),
      .groups                      = "drop"
    )
}


# ===========================================================================
# UI
# ===========================================================================

#' UI du module Export & Interopérabilité
#' @param id Namespace
#' @export
mod_dhis2_export_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    bs4Dash::bs4TabCard(
      id = ns("export_tabs"), width = 12,
      title = shiny::tagList(
        shiny::icon("exchange-alt"), " Export & Interopérabilité"),
      status = "success", solidHeader = TRUE,

      # ── Onglet 1 : DHIS2 Push ────────────────────────────────────────
      shiny::tabPanel(
        title = shiny::tagList(shiny::icon("globe"), " DHIS2 Push"),

        shiny::fluidRow(
          shiny::column(4,
            bs4Dash::bs4Card(
              title = "Connexion DHIS2", status = "success",
              solidHeader = TRUE, width = 12,
              shiny::textInput(ns("d2_server"), "URL DHIS2",
                               placeholder = "https://dhis.sante.gouv.xx"),
              shiny::textInput(ns("d2_user"),   "Utilisateur"),
              shiny::passwordInput(ns("d2_pass"), "Mot de passe"),
              shiny::textInput(ns("d2_dataset"), "UID Dataset",
                               placeholder = "malaria_aggregate"),
              shiny::hr(),
              shiny::dateRangeInput(
                ns("d2_dates"), "Période à exporter",
                start = Sys.Date() - 365, end = Sys.Date(),
                language = "fr"
              ),
              shiny::checkboxInput(ns("d2_dryrun"),
                "Mode simulation (dry run)", TRUE),
              shiny::br(),
              shiny::actionButton(
                ns("btn_push_dhis2"),
                shiny::tagList(shiny::icon("upload"),
                               " Pousser vers DHIS2"),
                class = "btn-success btn-block btn-lg"
              )
            )
          ),
          shiny::column(8,
            bs4Dash::bs4Card(
              title = "Aperçu ADX / Résultat", status = "info",
              solidHeader = TRUE, width = 12,
              shiny::uiOutput(ns("dhis2_result")),
              shiny::verbatimTextOutput(ns("adx_preview"))
            )
          )
        )
      ),

      # ── Onglet 2 : Exports standards ─────────────────────────────────
      shiny::tabPanel(
        title = shiny::tagList(shiny::icon("download"), " Exports"),

        shiny::fluidRow(
          shiny::column(6,
            bs4Dash::bs4Card(
              title = "Paramètres d'export", status = "primary",
              solidHeader = TRUE, width = 12,
              shiny::dateRangeInput(
                ns("exp_dates"), "Période",
                start = Sys.Date() - 365, end = Sys.Date(),
                language = "fr"
              ),
              shinyWidgets::pickerInput(
                ns("exp_districts"),
                "Districts",
                choices = c("Tous" = ""),
                multiple = TRUE,
                options = shinyWidgets::pickerOptions(
                  actionsBox = TRUE, noneSelectedText = "Tous")
              ),
              shiny::selectInput(
                ns("exp_format"),
                "Format",
                choices = c(
                  "CSV standard OMS" = "csv_oms",
                  "Excel multi-feuilles" = "xlsx",
                  "Parquet (big data)" = "parquet",
                  "JSON" = "json",
                  "ADX (DHIS2)" = "adx"
                )
              )
            )
          ),
          shiny::column(6,
            bs4Dash::bs4Card(
              title = "Formats disponibles", status = "warning",
              solidHeader = TRUE, width = 12,
              shiny::fluidRow(
                shiny::column(6,
                  shiny::h6("Données brutes"),
                  shiny::downloadButton(ns("dl_csv"),
                    "CSV OMS", class = "btn-outline-primary btn-block mb-2"),
                  shiny::downloadButton(ns("dl_xlsx"),
                    "Excel", class = "btn-outline-success btn-block mb-2"),
                  shiny::downloadButton(ns("dl_parquet"),
                    "Parquet", class = "btn-outline-info btn-block mb-2"),
                  shiny::downloadButton(ns("dl_json"),
                    "JSON", class = "btn-outline-secondary btn-block")
                ),
                shiny::column(6,
                  shiny::h6("Interopérabilité"),
                  shiny::downloadButton(ns("dl_adx"),
                    "ADX / DHIS2", class = "btn-outline-danger btn-block mb-2"),
                  shiny::downloadButton(ns("dl_dhis2_csv"),
                    "DHIS2 Import CSV", class = "btn-outline-warning btn-block mb-2"),
                  shiny::downloadButton(ns("dl_stata"),
                    "Stata (.dta)", class = "btn-outline-dark btn-block")
                )
              )
            )
          )
        )
      )
    )
  )
}


# ===========================================================================
# SERVER
# ===========================================================================

#' Serveur du module Export & Interopérabilité
#' @param id Namespace
#' @param df Reactive — tibble de cas
#' @export
mod_dhis2_export_server <- function(id, df) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── Mise à jour districts ─────────────────────────────────────────────
    shiny::observe(sans_erreur(function() {
      d <- df()
      shiny::req(nrow(d) > 0)
      dists <- sort(unique(d$district_nom))
      shinyWidgets::updatePickerInput(
        session, "exp_districts",
        choices = c("Tous" = "", setNames(dists, dists))
      )
    }, contexte = "[DHIS2-EXPORT] districts"))

    # ── Données filtrées pour export ──────────────────────────────────────
    df_export <- shiny::reactive({
      d <- df()
      shiny::req(nrow(d) > 0)
      d <- d |> dplyr::filter(
        date >= input$exp_dates[1],
        date <= input$exp_dates[2]
      )
      dists <- input$exp_districts[nzchar(input$exp_districts %||% "")]
      if (length(dists) > 0) d <- d |> dplyr::filter(district_nom %in% dists)
      d
    })

    # ── Push DHIS2 ────────────────────────────────────────────────────────
    shiny::observeEvent(input$btn_push_dhis2, sans_erreur(function() {
      d <- df()
      shiny::req(nrow(d) > 0)

      # ── Validation des champs avant tout appel réseau ───────────────────
      server_url <- trimws(input$d2_server %||% "")

      shiny::withProgress(message = "Construction ADX…", value = 0.3, {
        adx <- construire_adx(d, trimws(input$d2_dataset %||% "malaria_ds"))
        shiny::setProgress(0.5)

        # Aperçu ADX disponible même sans URL
        output$adx_preview <- shiny::renderText(substr(adx, 1, 3000))

        if (!nzchar(server_url)) {
          output$dhis2_result <- shiny::renderUI(
            shiny::div(class = "alert alert-warning",
              shiny::icon("exclamation-triangle"),
              " Aperçu ADX généré. Renseignez l'URL DHIS2 pour pousser les données.")
          )
          shiny::setProgress(1)
          return()
        }

        # Validation URL basique
        if (!grepl("^https?://", server_url)) {
          output$dhis2_result <- shiny::renderUI(
            shiny::div(class = "alert alert-danger",
              shiny::icon("times-circle"),
              " URL invalide — doit commencer par http:// ou https://")
          )
          shiny::setProgress(1)
          return()
        }

        shiny::setProgress(0.7, message = "Envoi vers DHIS2…")

        result <- tryCatch(
          pousser_dhis2(
            server_url,
            trimws(input$d2_user %||% ""),
            input$d2_pass %||% "",
            adx,
            isTRUE(input$d2_dryrun)
          ),
          error = function(e) list(status = 0L,
                                   body = list(message = conditionMessage(e)))
        )
        shiny::setProgress(1)

        ok <- isTRUE(result$status %in% c(200L, 201L))
        output$dhis2_result <- shiny::renderUI(
          shiny::div(
            class = if (ok) "alert alert-success" else "alert alert-danger",
            shiny::icon(if (isTRUE(ok)) "check-circle" else "times-circle"), " ",
            if (ok)
              glue::glue("Push réussi (HTTP {result$status})",
                         "{if (isTRUE(input$d2_dryrun)) ' — MODE SIMULATION' else ''}")
            else
              glue::glue("Échec (HTTP {result$status}) : {result$body$message %||% 'erreur inconnue'}")
          )
        )
      })
    }, session, titre = "Push DHIS2 impossible", contexte = "[DHIS2-EXPORT] push"))

    # ── Handlers de téléchargement ────────────────────────────────────────
    output$dl_csv <- shiny::downloadHandler(
      filename = function()
        glue::glue("malaria_OMS_{Sys.Date()}.csv"),
      content = function(file) {
        readr::write_csv(construire_csv_oms(df_export()), file)
      }
    )

    output$dl_xlsx <- shiny::downloadHandler(
      filename = function()
        glue::glue("malaria_export_{Sys.Date()}.xlsx"),
      content = function(file) {
        d <- df_export()
        if (requireNamespace("openxlsx", quietly = TRUE)) {
          wb <- openxlsx::createWorkbook()
          openxlsx::addWorksheet(wb, "Données brutes")
          openxlsx::writeData(wb, "Données brutes", d)
          openxlsx::addWorksheet(wb, "Agrégé OMS")
          openxlsx::writeData(wb, "Agrégé OMS", construire_csv_oms(d))
          openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
        } else {
          readr::write_csv(d, file)
        }
      }
    )

    output$dl_parquet <- shiny::downloadHandler(
      filename = function()
        glue::glue("malaria_{Sys.Date()}.parquet"),
      content = function(file) {
        arrow::write_parquet(df_export(), file)
      }
    )

    output$dl_json <- shiny::downloadHandler(
      filename = function()
        glue::glue("malaria_{Sys.Date()}.json"),
      content = function(file) {
        jsonlite::write_json(df_export(), file, pretty = TRUE)
      }
    )

    output$dl_adx <- shiny::downloadHandler(
      filename = function()
        glue::glue("malaria_ADX_{Sys.Date()}.xml"),
      content = function(file) {
        adx <- construire_adx(df_export(),
                              input$d2_dataset %||% "malaria_ds")
        writeLines(adx, file)
      }
    )

    output$dl_dhis2_csv <- shiny::downloadHandler(
      filename = function()
        glue::glue("malaria_DHIS2_import_{Sys.Date()}.csv"),
      content = function(file) {
        d <- df_export() |>
          dplyr::mutate(period = format(date, "%Y%m")) |>
          dplyr::group_by(district_id, period) |>
          dplyr::summarise(
            cas_confirmes = sum(cas_confirmes, na.rm = TRUE),
            cas_testes    = sum(cas_testes,    na.rm = TRUE),
            deces         = sum(deces,         na.rm = TRUE),
            .groups       = "drop"
          )
        readr::write_csv(d, file)
      }
    )

    output$dl_stata <- shiny::downloadHandler(
      filename = function()
        glue::glue("malaria_{Sys.Date()}.dta"),
      content = function(file) {
        haven::write_dta(df_export(), file)
      }
    )
  })
}
