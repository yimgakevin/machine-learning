# =============================================================================
# R/mod_profil_regional.R
# Module « Profil de risque régional » : choroplèthe des régions (GADM Admin 1)
# + fiches régionales empilées (infographie décideur).
# Toutes les variables proposées proviennent du jeu de données importé :
# aucune variable, aucun KPI, aucune valeur 0 n'est inventé (N/D si absent).
# =============================================================================

#' UI du module Profil régional
#' @param id Namespace Shiny
#' @export
mod_profil_regional_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::fluidRow(
      shiny::column(12,
        bs4Dash::bs4Card(
          title = "Profil de risque régional — paramètres",
          status = "primary", width = 12, collapsible = TRUE,
          shiny::fluidRow(
            shiny::column(3,
              shinyWidgets::pickerInput(
                ns("pays"), "Pays (régions GADM Admin 1)",
                choices = NULL, width = "100%",
                options = list(`live-search` = TRUE, size = 10,
                               `noneSelectedText` = "Chargement…")
              )
            ),
            shiny::column(3,
              shiny::selectInput(
                ns("var_carte"), "Variable affichée sur la carte",
                choices = NULL, width = "100%"
              )
            ),
            shiny::column(4,
              shinyWidgets::pickerInput(
                ns("vars_fiches"), "Variables des fiches régionales",
                choices = NULL, multiple = TRUE, width = "100%",
                options = list(
                  `actions-box` = TRUE, `live-search` = TRUE,
                  `selected-text-format` = "count > 2",
                  `count-selected-text` = "{0} variables choisies",
                  `noneSelectedText` = "Aucune variable (carte seule)"
                )
              )
            ),
            shiny::column(2,
              shiny::selectInput(
                ns("palette"), "Palette",
                choices = c("Jaune → Rouge" = "ylorrd", "Viridis" = "viridis",
                            "Bleus" = "bleus", "Spectral" = "spectral"),
                selected = "ylorrd", width = "100%"
              )
            )
          ),
          shiny::fluidRow(
            shiny::column(3,
              shiny::selectInput(
                ns("tri"), "Ordre des fiches",
                choices = c("Nord → Sud (carte)" = "lat",
                            "Nom de région (A → Z)" = "nom",
                            "Valeur décroissante" = "valeur"),
                selected = "lat", width = "100%"
              )
            ),
            shiny::column(3,
              shiny::div(style = "margin-top: 25px;",
                shiny::checkboxInput(ns("etiquettes"),
                                     "Étiquettes des régions sur la carte", TRUE),
                shiny::checkboxInput(ns("rappels"),
                                     "Lignes de rappel carte ↔ fiches", TRUE)
              )
            ),
            shiny::column(6,
              shiny::div(style = "margin-top: 25px; text-align: right;",
                shiny::downloadButton(ns("export_png"), "PNG 300 dpi",
                                      class = "btn-secondary"),
                shiny::downloadButton(ns("export_pdf"), "PDF",
                                      class = "btn-secondary")
              )
            )
          ),
          shiny::tags$p(
            class = "text-muted",
            style = "margin: 8px 0 0 0; font-size: 12px;",
            shiny::icon("circle-info"), " ",
            "Indicateurs calculés uniquement à partir des colonnes présentes dans votre jeu de données. ",
            "Une variable ou une région sans valeur est affichée « N/D » (jamais 0)."
          )
        )
      )
    ),
    shiny::fluidRow(
      shiny::column(12,
        bs4Dash::bs4Card(
          title = "Cartographie et fiches régionales",
          status = "primary", solidHeader = TRUE, width = 12,
          shiny::uiOutput(ns("infos_qualite")),
          shiny::uiOutput(ns("figure_ui"))
        )
      )
    )
  )
}

# =============================================================================
# SERVEUR
# =============================================================================

#' Serveur du module Profil régional
#' @param id Namespace Shiny
#' @param df Reactive — jeu de données (individuel si disponible, sinon agrégé)
#' @param rv_global ReactiveValues globaux (visited_tabs, langue)
#' @export
mod_profil_regional_server <- function(id, df, rv_global = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    onglet_actif <- function() {
      is.null(rv_global) ||
        "profil_regional" %in% (rv_global$visited_tabs %||% c())
    }

    catalogue_r <- shiny::reactiveVal(NULL)
    prep <- shiny::reactiveVal(NULL)
    prep_running <- shiny::reactiveVal(FALSE)
    prep_pending <- shiny::reactiveVal(FALSE)
    prep_trigger <- shiny::reactiveVal(0L)
    prep_token <- shiny::reactiveVal(0L)

    pays_index_r <- shiny::reactive({
      tryCatch(profil_pays_index(), error = function(e) NULL)
    })

    # ── 1) Catalogue des variables + détection du pays (rapide, synchrone) ──
    shiny::observeEvent(df(), sans_erreur(function() {
      if (!onglet_actif()) return()
      d <- df()
      idx <- pays_index_r()
      code_sel <- shiny::isolate(input$pays)
      if (!is.null(idx) && nrow(idx) > 0) {
        ch_pays <- stats::setNames(idx$code, idx$libelle)
        if (is.null(code_sel) || !code_sel %in% idx$code) {
          det <- tryCatch(profil_detecter_pays(d, idx$code),
                          error = function(e) NA_character_)
          if (is.na(det) || !nzchar(det)) {
            det <- if ("CMR" %in% idx$code) "CMR" else idx$code[1]
          }
          code_sel <- det
        }
        shinyWidgets::updatePickerInput(
          session, "pays", choices = ch_pays, selected = code_sel
        )
      }

      cr <- tryCatch(profil_construire_catalogue(d), error = function(e) NULL)
      catalogue_r(cr)
      if (is.null(cr) || !is.data.frame(cr$catalogue) ||
          nrow(cr$catalogue) == 0) {
        shiny::updateSelectInput(session, "var_carte", choices = character(0))
        shinyWidgets::updatePickerInput(session, "vars_fiches",
                                        choices = character(0),
                                        selected = character(0))
        return()
      }
      cat_df <- cr$catalogue
      cats <- unique(cat_df$categorie)
      ch_group <- lapply(cats, function(cc) {
        sub <- cat_df[cat_df$categorie == cc, , drop = FALSE]
        stats::setNames(sub$id, sub$libelle)
      })
      names(ch_group) <- cats
      ids <- as.character(cat_df$id)
      shiny::updateSelectInput(session, "var_carte", choices = ch_group,
                               selected = ids[1])
      shinyWidgets::updatePickerInput(
        session, "vars_fiches", choices = ch_group,
        selected = utils::head(ids, 9)
      )
    }), ignoreInit = FALSE, ignoreNULL = FALSE)

    # ── 2) Préparation spatiale + agrégation en worker asynchrone ───────────
    shiny::observeEvent(list(df(), input$pays, prep_trigger()),
      sans_erreur(function() {
        if (!onglet_actif()) return()
        d <- df()
        code <- input$pays
        if (!is.data.frame(d) || nrow(d) == 0 ||
            is.null(code) || !nzchar(code)) {
          prep(NULL)
          return()
        }
        if (isTRUE(prep_running())) {
          prep_pending(TRUE)
          return()
        }
        token <- prep_token() + 1L
        prep_token(token)
        prep(NULL)
        prep_running(TRUE)

        future_promise_isole({
          suppressWarnings(suppressMessages(profil_preparer(d, code)))
        }, seed = TRUE) |>
          promises::then(
            onFulfilled = promises_sans_risque(function(p) {
              prep_running(FALSE)
              if (identical(prep_token(), token)) prep(p)
              if (isTRUE(prep_pending())) {
                prep_pending(FALSE)
                prep_trigger(prep_trigger() + 1L)
              }
            }),
            onRejected = promises_sans_risque(function(e) {
              prep_running(FALSE)
              prep_pending(FALSE)
              logger::log_error("[PROFIL-REGIONAL] worker : {conditionMessage(e)}")
              prep(list(ok = FALSE, raison = "erreur_worker", pays_code = code))
            })
          )
      }), ignoreInit = FALSE, ignoreNULL = FALSE)

    # ── 3) Qualité du rattachement et état du calcul ────────────────────────
    output$infos_qualite <- shiny::renderUI({
      d <- df()
      if (!is.data.frame(d) || nrow(d) == 0) {
        return(shiny::div(
          class = "alert alert-info",
          shiny::icon("circle-info"), " ",
          "Aucune donnée chargée : importez un jeu de données pour afficher le profil régional."
        ))
      }
      cr <- catalogue_r()
      p <- prep()
      badges <- list()
      if (!is.null(cr) && nrow(cr$catalogue) > 0) {
        badges[[length(badges) + 1L]] <- shiny::span(
          class = "badge badge-primary", style = "margin-right: 6px;",
          paste0(nrow(cr$catalogue), " indicateurs disponibles")
        )
        badges[[length(badges) + 1L]] <- shiny::span(
          class = "badge badge-secondary", style = "margin-right: 6px;",
          paste0("Données ", cr$type_donnees, " · ", nrow(d), " ", cr$unite_obs)
        )
      }
      if (isTRUE(prep_running())) {
        badges[[length(badges) + 1L]] <- shiny::span(
          class = "badge badge-info", style = "margin-right: 6px;",
          shiny::icon("spinner"), " Calcul en cours…"
        )
      }
      ligne2 <- NULL
      if (!is.null(p)) {
        if (isTRUE(p$ok)) {
          n_reg <- nrow(p$regions_all %||% data.frame())
          n_data <- nrow(p$regions %||% data.frame())
          ligne2 <- shiny::div(
            style = "margin-top: 6px;",
            shiny::span(
              class = "badge badge-success", style = "margin-right: 6px;",
              paste0(profil_fmt(p$n_ok, "n"), " / ", profil_fmt(p$n_total, "n"),
                     " ", p$unite_obs, " rattachées")
            ),
            shiny::span(
              class = "badge badge-info", style = "margin-right: 6px;",
              paste0(n_data, " / ", n_reg, " régions avec données")
            ),
            if (isTRUE(p$n_ko > 0)) shiny::span(
              class = "badge badge-warning", style = "margin-right: 6px;",
              paste0(profil_fmt(p$n_ko, "n"), " ligne(s) non rattachée(s)",
                     if (length(p$exemples_ko) > 0) {
                       paste0(" : ", paste(p$exemples_ko, collapse = ", "))
                     } else "")
            )
          )
        } else {
          ligne2 <- shiny::div(
            style = "margin-top: 6px;",
            shiny::span(class = "badge badge-warning",
                        profil_message_echec(p))
          )
        }
      }
      shiny::div(
        shiny::div(badges),
        ligne2
      )
    })

    # ── 4) Figure (un seul ggplot canvas 100 x H) ───────────────────────────
    fig <- shiny::reactive({
      p <- prep()
      shiny::validate(shiny::need(
        !is.null(p),
        if (isTRUE(prep_running())) "Préparation de la figure en cours…" else
          "En attente des données géographiques…"
      ))
      shiny::validate(shiny::need(isTRUE(p$ok), profil_message_echec(p)))
      cr <- catalogue_r()
      shiny::validate(shiny::need(
        !is.null(cr) && is.data.frame(cr$catalogue) && nrow(cr$catalogue) > 0,
        "Aucun indicateur exploitable dans ce jeu de données."
      ))
      vc <- input$var_carte
      shiny::validate(shiny::need(
        !is.null(vc) && length(vc) == 1 && nzchar(vc),
        "Choisissez une variable à cartographier."
      ))
      f <- tryCatch(
        profil_construire_figure(
          p, var_carte = vc,
          vars_fiches = input$vars_fiches %||% character(0),
          palette = input$palette %||% "ylorrd",
          tri = input$tri %||% "lat",
          etiquettes = isTRUE(input$etiquettes),
          rappels = isTRUE(input$rappels)
        ),
        error = function(e) {
          logger::log_error("[PROFIL-REGIONAL] figure : {conditionMessage(e)}")
          NULL
        }
      )
      shiny::validate(shiny::need(
        !is.null(f),
        "La variable sélectionnée n'est pas renseignée pour les régions disponibles."
      ))
      f
    })

    output$figure_ui <- shiny::renderUI({
      f <- fig()
      h_px <- max(520L, round(as.numeric(f$height_unit) * 10.8))
      shiny::plotOutput(ns("figure"), height = paste0(h_px, "px"))
    })

    output$figure <- shiny::renderPlot({
      f <- fig()
      f$plot
    }, res = 72)

    # ── 5) Exports PNG 300 dpi / PDF ────────────────────────────────────────
    exporter <- function(file, device) {
      f <- tryCatch(shiny::isolate(fig()), error = function(e) NULL)
      if (is.null(f)) return(invisible(FALSE))
      ggplot2::ggsave(
        filename = file, plot = f$plot, device = device,
        width = f$width_in, height = f$width_in * f$height_unit / 100,
        units = "in", dpi = 300, bg = "white", limitsize = FALSE
      )
      invisible(TRUE)
    }

    output$export_png <- shiny::downloadHandler(
      filename = function() {
        sprintf("profil_regional_%s_%s.png", input$pays %||% "CMR",
                format(Sys.Date(), "%Y%m%d"))
      },
      content = function(file) {
        dev <- if (requireNamespace("ragg", quietly = TRUE)) {
          ragg::agg_png
        } else {
          "png"
        }
        ok <- tryCatch(exporter(file, dev), error = function(e) {
          logger::log_error("[PROFIL-REGIONAL] export PNG : {conditionMessage(e)}")
          FALSE
        })
        if (!isTRUE(ok) && !file.exists(file)) writeBin(raw(0), file)
      }
    )

    output$export_pdf <- shiny::downloadHandler(
      filename = function() {
        sprintf("profil_regional_%s_%s.pdf", input$pays %||% "CMR",
                format(Sys.Date(), "%Y%m%d"))
      },
      content = function(file) {
        dev <- if (isTRUE(capabilities("cairo"))) grDevices::cairo_pdf else grDevices::pdf
        ok <- tryCatch(exporter(file, dev), error = function(e) {
          logger::log_error("[PROFIL-REGIONAL] export PDF : {conditionMessage(e)}")
          FALSE
        })
        if (!isTRUE(ok) && !file.exists(file)) writeBin(raw(0), file)
      }
    )
  })
}
