# =============================================================================
# R/dashboard_filters.R
# MODULE FILTRES GLOBAUX DU DASHBOARD (cascade géographique)
#
# Cascade : Région → District sanitaire (hiérarchie réelle des données).
# Filtres : période, tranche d'âge, sexe. Bouton réinitialiser.
# Expose une liste de reactives utilisées par les 8 sous-vues.
# =============================================================================

#' @export
dashboard_filters_ui <- function(id, dates = NULL) {
  ns <- shiny::NS(id)
  # dates : c(start, end) pré-calculées depuis les données — évite une
  # fenêtre « aujourd'hui » temporaire qui vide tous les modules.
  d_args <- if (!is.null(dates) && length(dates) == 2 && all(!is.na(dates))) {
    list(start = dates[1], end = dates[2], min = dates[1], max = dates[2])
  } else list()

  shiny::div(
    class = "dsk-filtres",
    shiny::fluidRow(
      shiny::column(3, do.call(shiny::dateRangeInput, c(list(
        inputId = ns("dates"), label = "Période d'observation",
        separator = " au "), d_args))
      ),
      shiny::column(2, shinyWidgets::pickerInput(
        ns("region"), "Région", choices = NULL, multiple = TRUE,
        options = list(`actions-box` = TRUE, `live-search` = TRUE, size = 8,
                       `selected-text-format` = "count > 2",
                       `none-selected-text` = "Toutes")
      )),
      shiny::column(2, shinyWidgets::pickerInput(
        ns("district"), "District sanitaire", choices = NULL, multiple = TRUE,
        options = list(`actions-box` = TRUE, `live-search` = TRUE, size = 8,
                       `selected-text-format` = "count > 2",
                       `none-selected-text` = "Tous")
      )),
      shiny::column(2, shinyWidgets::pickerInput(
        ns("tranche_age"), "Tranche d'âge",
        choices = c("Toutes" = "", "0–11 mois" = "0-11m", "12–23 mois" = "12-23m",
                    "24–59 mois" = "24-59m", "5–14 ans" = "5-14", "15–24 ans" = "15-24",
                    "25–49 ans" = "25-49", "50+ ans" = "50+"),
        selected = ""
      )),
      shiny::column(2, shinyWidgets::pickerInput(
        ns("sexe"), "Sexe",
        choices = c("Tous" = "", "Féminin" = "F", "Masculin" = "M"),
        selected = ""
      )),
      shiny::column(1, shiny::actionButton(ns("reset"), NULL,
        icon = shiny::icon("rotate-left"),
        class = "btn-outline-secondary",
        style = "margin-top:26px;",
        title = "Réinitialiser les filtres"
      ))
    )
  )
}

#' @export
dashboard_filters_server <- function(id, df, rv_global = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── Initialisation de la période depuis les données ─────────────────────
    # GUARD anti-boucle : cet observer met à jour input$dates, dont dépend
    # df() via rv_global → une mise à jour inconditionnelle créerait une
    # boucle d'invalidation infinie.
    memo_dates <- shiny::reactiveVal(NULL)
    shiny::observe(sans_erreur(function() {
      d <- df()
      shiny::req(is.data.frame(d), nrow(d) > 0, "date" %in% names(d))
      dt <- suppressWarnings(as.Date(d$date))
      shiny::req(!all(is.na(dt)))
      per <- c(min(dt, na.rm = TRUE), max(dt, na.rm = TRUE))
      memo <- memo_dates()
      if (!is.null(memo) && identical(as.character(memo), as.character(per))) {
        return()
      }
      memo_dates(per)
      shiny::updateDateRangeInput(session, "dates",
        start = per[1], end = per[2],
        min = per[1], max = per[2])
    }, contexte = "[FILTRES] période"))

    # ── Cascade géographique : Région → District ────────────────────────────
    memo_regions <- shiny::reactiveVal(NULL)
    shiny::observe(sans_erreur(function() {
      d <- df()
      shiny::req(is.data.frame(d), nrow(d) > 0)
      col_r <- dash_col(d, c("region_nom", "region", "province"))
      shiny::req(col_r)
      regs <- sort(unique(stats::na.omit(as.character(d[[col_r]]))))
      memo <- memo_regions()
      if (!is.null(memo) && identical(memo, regs)) return()
      memo_regions(regs)
      shinyWidgets::updatePickerInput(session, "region", choices = regs,
                                      selected = intersect(input$region %||%
                                        character(0), regs))
    }, contexte = "[FILTRES] régions"))

    # Districts disponibles : tous, ou ceux de la région sélectionnée (cascade)
    memo_dists <- shiny::reactiveVal(NULL)
    shiny::observe(sans_erreur(function() {
      d <- df()
      shiny::req(is.data.frame(d), nrow(d) > 0)
      col_d <- dash_col(d, c("district_nom", "district_sanitaire", "district"))
      shiny::req(col_d)
      sel_r <- input$region
      dd <- d
      col_r <- dash_col(d, c("region_nom", "region", "province"))
      if (length(sel_r) > 0 && !is.null(col_r)) {
        dd <- dd[as.character(dd[[col_r]]) %in% sel_r, , drop = FALSE]
      }
      dists <- sort(unique(stats::na.omit(as.character(dd[[col_d]]))))
      memo <- memo_dists()
      if (!is.null(memo) && identical(memo, dists)) return()
      memo_dists(dists)
      # conserver la sélection déjà faite si toujours valide
      sel_d <- intersect(input$district %||% character(0), dists)
      shinyWidgets::updatePickerInput(session, "district", choices = dists,
                                      selected = sel_d)
    }, contexte = "[FILTRES] districts"))

    # ── Données filtrées (réactif central partagé aux 8 sous-vues) ──────────
    data_f <- shiny::reactive({
      d <- df()
      shiny::req(is.data.frame(d), nrow(d) > 0)

      # période — uniquement si une colonne date existe avec au moins une date
      # valide ; sinon aucune ligne n'est écartée (pas de tableau vidé arbitraire)
      if ("date" %in% names(d)) {
        dt <- suppressWarnings(as.Date(d$date))
        per <- input$dates
        if (length(per) == 2 && all(!is.na(per)) && any(!is.na(dt))) {
          keep <- !is.na(dt) & dt >= per[1] & dt <= per[2]
          d <- d[keep, , drop = FALSE]
        }
      }

      # géographie en cascade
      col_r <- dash_col(d, c("region_nom", "region", "province"))
      col_d <- dash_col(d, c("district_nom", "district_sanitaire", "district"))
      sel_r <- input$region
      sel_d <- input$district
      if (length(sel_r) > 0 && !is.null(col_r)) {
        d <- d[as.character(d[[col_r]]) %in% sel_r, , drop = FALSE]
      }
      if (length(sel_d) > 0 && !is.null(col_d)) {
        d <- d[as.character(d[[col_d]]) %in% sel_d, , drop = FALSE]
      }

      # tranche d'âge (taxonomie unique : dash_classe_age de dashboard_fns)
      ta <- input$tranche_age
      if (length(ta) == 1 && nzchar(ta %||% "")) {
        age_num <- suppressWarnings(as.numeric(d$age))
        if ("age_groupe" %in% names(d) && ta %in% unique(d$age_groupe)) {
          d <- d[as.character(d$age_groupe) == ta, , drop = FALSE]
        } else if (!all(is.na(age_num))) {
          lab_cible <- TRANCHE_AGE_LABELS[[ta]] %||% ta
          classes <- as.character(dash_classe_age(age_num))
          d <- d[!is.na(classes) & classes == lab_cible, , drop = FALSE]
        }
      }

      # sexe
      sel_s <- input$sexe
      if (!is.null(sel_s) && length(sel_s) > 0 && nzchar(sel_s %||% "") &&
          "sexe" %in% names(d)) {
        d <- d[toupper(as.character(d$sexe)) %in% toupper(sel_s), , drop = FALSE]
      }

      d
    })

    # La période du dashboard est un filtre local (data_f ci-dessus). Elle
    # n'est volontairement pas recopiée dans rv_global$date_debut/date_fin :
    # rv_global pilote les requêtes SQL partagées (df, df_individuel, alertes)
    # et cette synchro provoquait un double calcul de tout le dashboard à
    # chaque changement de date (400 ms de debounce SQL + filtrage local) et
    # un rétrécissement définitif des bornes du sélecteur de dates.

    # ── Réinitialisation ─────────────────────────────────────────────────────
    shiny::observeEvent(input$reset, sans_erreur(function() {
      d <- df()
      shiny::req(is.data.frame(d), nrow(d) > 0)
      if ("date" %in% names(d)) {
        dt <- suppressWarnings(as.Date(d$date))
        if (any(!is.na(dt))) {
          shiny::updateDateRangeInput(session, "dates",
            start = min(dt, na.rm = TRUE), end = max(dt, na.rm = TRUE))
        }
      }
      shinyWidgets::updatePickerInput(session, "region", selected = character(0))
      shinyWidgets::updatePickerInput(session, "district", selected = character(0))
      shinyWidgets::updatePickerInput(session, "tranche_age", selected = "")
      if ("sexe" %in% names(d)) {
        shinyWidgets::updatePickerInput(session, "sexe", selected = character(0))
      }
    }, session, titre = "Réinitialisation impossible", contexte = "[FILTRES] reset"))

    list(
      data = data_f,
      dates = shiny::reactive(input$dates)
    )
  })
}
