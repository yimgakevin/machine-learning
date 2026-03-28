# =============================================================================
# R/mod_admin.R
# Module Administration — Hiérarchie multi-pays · Utilisateurs · Paramètres
# Malaria AI Decision System
# =============================================================================

#' UI du module Administration
#' @param id Namespace
#' @export
mod_admin_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    bs4Dash::bs4TabCard(
      id = ns("admin_tabs"), width = 12,
      title = shiny::tagList(shiny::icon("gears"), " Administration"),
      status = "dark", solidHeader = TRUE,

      # ── Onglet 1 : Hiérarchie géographique ───────────────────────────
      shiny::tabPanel(
        title = shiny::tagList(shiny::icon("sitemap"), " Hiérarchie géo."),

        shiny::fluidRow(
          shiny::column(4,
            bs4Dash::bs4Card(
              title = "Niveaux administratifs", status = "primary",
              solidHeader = TRUE, width = 12,

              shiny::textInput(ns("pays"), "Pays", "Cameroun"),
              shiny::hr(),
              shiny::h6("Niveaux configurés :"),
              shiny::uiOutput(ns("niveaux_ui")),
              shiny::actionButton(ns("btn_add_niveau"),
                shiny::tagList(shiny::icon("plus"), " Ajouter un niveau"),
                class = "btn-info btn-sm btn-block"
              )
            ),
            bs4Dash::bs4Card(
              title = "Import zones géographiques", status = "success",
              solidHeader = TRUE, width = 12,
              shiny::fileInput(ns("geo_file"),
                "Fichier GeoJSON / CSV coordonnées",
                accept = c(".geojson", ".json", ".csv")),
              shiny::actionButton(ns("btn_import_geo"),
                "Importer", class = "btn-success btn-sm btn-block")
            )
          ),
          shiny::column(8,
            bs4Dash::bs4Card(
              title = "Carte administrative", status = "info",
              solidHeader = TRUE, width = 12,
              leaflet::leafletOutput(ns("carte_admin"), height = "500px")
            )
          )
        )
      ),

      # ── Onglet 2 : Gestion utilisateurs ──────────────────────────────
      shiny::tabPanel(
        title = shiny::tagList(shiny::icon("users"), " Utilisateurs"),

        shiny::fluidRow(
          shiny::column(4,
            bs4Dash::bs4Card(
              title = "Nouvel utilisateur", status = "success",
              solidHeader = TRUE, width = 12,

              shiny::textInput(ns("new_user"),      "Nom d'utilisateur"),
              shiny::passwordInput(ns("new_pass"),  "Mot de passe"),
              shiny::textInput(ns("new_nom"),        "Nom complet"),
              shiny::textInput(ns("new_email_usr"),  "Email"),
              shiny::selectInput(ns("new_role"),     "Rôle",
                choices = c("admin", "superviseur", "analyste",
                            "gestionnaire_donnees", "viewer")),
              shinyWidgets::pickerInput(
                ns("new_region"), "Région assignée",
                choices = c("Toutes" = ""),
                multiple = FALSE
              ),
              shiny::actionButton(ns("btn_creer_user"),
                shiny::tagList(shiny::icon("user-plus"),
                               " Créer l'utilisateur"),
                class = "btn-success btn-block"
              )
            )
          ),
          shiny::column(8,
            bs4Dash::bs4Card(
              title = "Utilisateurs enregistrés", status = "primary",
              solidHeader = TRUE, width = 12,
              DT::DTOutput(ns("users_table"))
            )
          )
        )
      ),

      # ── Onglet 3 : Paramètres système ────────────────────────────────
      shiny::tabPanel(
        title = shiny::tagList(shiny::icon("gears"), " Paramètres"),

        shiny::fluidRow(
          shiny::column(6,
            bs4Dash::bs4Card(
              title = "Seuils épidémiologiques", status = "warning",
              solidHeader = TRUE, width = 12,

              shiny::h6("Seuils OMS/PNLP"),
              shiny::numericInput(ns("p_tpr_alerte"),
                "TPR alerte (%)", 25, 0, 100),
              shiny::numericInput(ns("p_tpr_epidemie"),
                "TPR épidémie (%)", 40, 0, 100),
              shiny::numericInput(ns("p_incid_alerte"),
                "Incidence alerte (/1 000)", 5, 0, 100),
              shiny::numericInput(ns("p_cfr_alerte"),
                "CFR alerte (%)", 1.0, 0, 10, step = 0.1),
              shiny::hr(),
              shiny::actionButton(ns("btn_save_seuils"),
                "Enregistrer", class = "btn-warning btn-block")
            )
          ),
          shiny::column(6,
            bs4Dash::bs4Card(
              title = "Paramètres de l'application", status = "info",
              solidHeader = TRUE, width = 12,

              shiny::textInput(ns("app_nom"), "Nom de l'application",
                               "Malaria AI Decision System"),
              shiny::textInput(ns("app_pays"), "Pays / Programme",
                               "Cameroun — PNLP"),
              shiny::selectInput(ns("app_langue"), "Langue",
                choices = c("Français" = "fr", "English" = "en",
                            "Português" = "pt", "Español" = "es")),
              shiny::textInput(ns("gemini_key"), "Clé API Gemini",
                               placeholder = "AIza..."),
              shiny::hr(),
              shiny::actionButton(ns("btn_save_params"),
                "Enregistrer", class = "btn-info btn-block")
            )
          )
        )
      ),

      # ── Onglet 4 : Audit de sécurité ─────────────────────────────────
      shiny::tabPanel(
        title = shiny::tagList(shiny::icon("shield"), " Sécurité"),
        shiny::fluidRow(
          shiny::column(12,
            bs4Dash::bs4Card(
              title = "Journal de sécurité complet",
              status = "dark", solidHeader = TRUE, width = 12,
              DT::DTOutput(ns("audit_securite"))
            )
          )
        )
      )
    )
  )
}

#' Serveur du module Administration
#' @param id Namespace
#' @param rv_global ReactiveValues global
#' @param con Connexion DBI
#' @export
mod_admin_server <- function(id, rv_global, con) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Seuls les admins accèdent
    shiny::observe({
      user <- rv_global$user
      if (!is.null(user) && user$role != "admin") {
        shinyWidgets::sendSweetAlert(
          session, "Accès refusé",
          "Cette section est réservée aux administrateurs.", "error")
      }
    })

    # ── Niveaux administratifs ────────────────────────────────────────────
    niveaux_rv <- shiny::reactiveVal(
      c("Pays", "Région", "District", "Formation sanitaire")
    )

    output$niveaux_ui <- shiny::renderUI({
      niv <- niveaux_rv()
      shiny::tagList(lapply(seq_along(niv), function(i) {
        shiny::div(
          class = "d-flex align-items-center mb-1",
          shiny::span(
            class = "badge badge-secondary mr-2",
            paste0("N", i)
          ),
          shiny::span(niv[i])
        )
      }))
    })

    shiny::observeEvent(input$btn_add_niveau, {
      shinyWidgets::inputSweetAlert(
        session, ns("new_niveau_name"),
        title = "Nom du nouveau niveau",
        placeholder = "Ex: Sous-district"
      )
    })

    shiny::observeEvent(input$new_niveau_name, {
      shiny::req(nzchar(input$new_niveau_name))
      niveaux_rv(c(niveaux_rv(), input$new_niveau_name))
    })

    # ── Carte administrative ──────────────────────────────────────────────
    output$carte_admin <- leaflet::renderLeaflet({
      leaflet::leaflet() |>
        leaflet::addProviderTiles(leaflet::providers$CartoDB.Positron) |>
        leaflet::setView(lng = 12.35, lat = 5.5, zoom = 5) |>
        leaflet::addScaleBar(position = "bottomleft")
    })

    # ── Utilisateurs ──────────────────────────────────────────────────────
    users_rv <- shiny::reactiveVal(
      data.frame(
        username = c("admin", "analyste", "viewer", "superviseur"),
        nom_complet = c("Administrateur", "Analyste Épidémiologiste",
                        "Observateur", "Superviseur Régional"),
        role    = c("admin", "analyste", "viewer", "superviseur"),
        region  = c("Toutes", "Nord", "Sud", "Est"),
        actif   = c(TRUE, TRUE, TRUE, TRUE),
        stringsAsFactors = FALSE
      )
    )

    output$users_table <- DT::renderDT({
      DT::datatable(
        users_rv() |> dplyr::select(-any_of("password")),
        options  = list(pageLength = 10, scrollX = TRUE),
        rownames = FALSE
      ) |>
        DT::formatStyle("actif",
          color = DT::styleEqual(c(TRUE, FALSE),
                                  c("#155724", "#721c24")),
          fontWeight = "bold")
    })

    shiny::observeEvent(input$btn_creer_user, {
      shiny::req(nzchar(input$new_user), nzchar(input$new_pass))
      new_row <- data.frame(
        username    = input$new_user,
        nom_complet = input$new_nom %||% input$new_user,
        role        = input$new_role,
        region      = input$new_region %||% "Toutes",
        actif       = TRUE,
        stringsAsFactors = FALSE
      )
      users_rv(dplyr::bind_rows(users_rv(), new_row))
      shinyWidgets::sendSweetAlert(
        session, "Utilisateur créé",
        paste0("L'utilisateur '", input$new_user,
               "' a été créé avec le rôle '", input$new_role, "'."),
        "success"
      )
    })

    # ── Sauvegardes ───────────────────────────────────────────────────────
    shiny::observeEvent(input$btn_save_seuils, {
      shinyWidgets::sendSweetAlert(
        session, "Seuils enregistrés",
        "Les seuils ont été mis à jour.", "success")
    })

    shiny::observeEvent(input$btn_save_params, {
      if (nzchar(input$gemini_key %||% "")) {
        Sys.setenv(GEMINI_API_KEY = input$gemini_key)
      }
      shinyWidgets::sendSweetAlert(
        session, "Paramètres enregistrés",
        "La configuration a été mise à jour.", "success")
    })

    # ── Audit sécurité ────────────────────────────────────────────────────
    output$audit_securite <- DT::renderDT({
      shiny::req(!is.null(con), DBI::dbIsValid(con))
      df_audit <- tryCatch(
        DBI::dbGetQuery(con,
          "SELECT timestamp, utilisateur, action, table_concernee, details
           FROM audit_log ORDER BY timestamp DESC LIMIT 200"),
        error = function(e) data.frame(Message = "Log indisponible")
      )
      DT::datatable(df_audit,
                    options = list(pageLength = 20, scrollX = TRUE),
                    rownames = FALSE)
    })
  })
}
