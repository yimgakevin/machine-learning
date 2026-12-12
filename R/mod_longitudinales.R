# =============================================================================
# R/mod_longitudinales.R
# Module Études Longitudinales — Cohortes Paludisme
# Malaria AI Decision System — DSAMID
# =============================================================================

#' UI du module Études Longitudinales
#' @param id Namespace Shiny
#' @export
mod_longitudinales_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(

    # ── Callout pédagogique ────────────────────────────────────────────────
    shiny::div(
      class = "callout callout-info",
      shiny::h5(shiny::icon("timeline"), " Études Longitudinales — Cohortes"),
      shiny::p(
        "Les études ", shiny::strong("longitudinales"), " suivent des sujets",
        " dans le temps pour mesurer l'", shiny::strong("incidence"),
        " d'un événement (premier épisode, décès, guérison) et l'évolution",
        " de biomarqueurs. Elles permettent d'estimer le",
        shiny::strong("taux d'incidence"), " (Poisson), les",
        shiny::strong("courbes de rétention"), " et les",
        shiny::strong("trajectoires biologiques"), " (hémoglobine, parasitémie)."
      )
    ),

    # ── Source des données ─────────────────────────────────────────────────
    shiny::fluidRow(
      shiny::column(12,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("database"), " Source de données"),
          status = "primary", solidHeader = FALSE, width = 12,
          collapsible = TRUE,
          shiny::fluidRow(
            shiny::column(4,
              shinyWidgets::radioGroupButtons(
                ns("source_data"), "Source",
                choices  = c("Données simulées" = "sim",
                             "Données importées" = "import"),
                selected = "sim", status = "outline-primary", size = "sm"
              )
            ),
            shiny::column(4,
              shiny::conditionalPanel(
                condition = paste0("input['", ns("source_data"), "'] == 'sim'"),
                shiny::fluidRow(
                  shiny::column(6,
                    shiny::numericInput(ns("n_sujets"),  "Nb sujets",  200, 20, 2000)),
                  shiny::column(6,
                    shiny::numericInput(ns("n_visites"), "Nb visites", 6,   2,  24))
                )
              )
            ),
            shiny::column(4,
              shiny::actionButton(
                ns("btn_charger"),
                shiny::tagList(shiny::icon("play"), " Charger"),
                class = "btn-primary btn-block"
              )
            )
          )
        )
      )
    ),

    # ── KPIs ──────────────────────────────────────────────────────────────
    shiny::fluidRow(
      shiny::uiOutput(ns("kpi_n_sujets")),
      shiny::uiOutput(ns("kpi_n_visites")),
      shiny::uiOutput(ns("kpi_n_events")),
      shiny::uiOutput(ns("kpi_retention"))
    ),

    # ── Onglets ───────────────────────────────────────────────────────────
    bs4Dash::bs4TabCard(
      id = ns("tab_long"), width = 12,
      status = "success", solidHeader = TRUE, side = "left",

      # ── Tab 1 : Incidence ────────────────────────────────────────────────
      shiny::tabPanel(
        shiny::tagList(shiny::icon("chart-line"), " Taux d'Incidence"),
        shiny::fluidRow(
          shiny::column(3,
            bs4Dash::bs4Card(
              title = "Paramètres", status = "success",
              solidHeader = TRUE, width = 12,
              shinyWidgets::pickerInput(
                ns("var_event"), "Variable événement (1=oui)",
                choices = NULL
              ),
              shinyWidgets::pickerInput(
                ns("var_temps"), "Variable temps (jours ou mois)",
                choices = NULL
              ),
              shinyWidgets::pickerInput(
                ns("var_groupe_inc"), "Stratifier par",
                choices = NULL
              ),
              shiny::hr(),
              shiny::selectInput(
                ns("unite_temps"), "Unité du dénominateur",
                choices = c("personnes-années" = "personnes-ann\u00e9es",
                            "personnes-mois"   = "personnes-mois")
              ),
              shiny::actionButton(
                ns("btn_incidence"),
                shiny::tagList(shiny::icon("calculator"), " Calculer"),
                class = "btn-success btn-block mt-2"
              )
            )
          ),
          shiny::column(9,
            shiny::fluidRow(
              shiny::column(12,
                bs4Dash::bs4Card(
                  title = "Taux d'incidence pour 1 000 unités-temps (Poisson exact)",
                  status = "success", solidHeader = TRUE, width = 12,
                  shiny::p(class = "text-muted small",
                    shiny::icon("info-circle"),
                    " IC 95% de Garwood (Poisson exact). Chaque barre = un groupe/bras."
                  ),
                  plotly::plotlyOutput(ns("plot_incidence"), height = "380px")
                )
              )
            ),
            shiny::fluidRow(
              shiny::column(12,
                bs4Dash::bs4Card(
                  title = "Tableau des taux d'incidence",
                  status = "secondary", solidHeader = FALSE, width = 12,
                  DT::DTOutput(ns("table_incidence"))
                )
              )
            ),
            shiny::fluidRow(
              shiny::column(12,
                bs4Dash::bs4Card(
                  title = shiny::tagList(shiny::icon("balance-scale"),
                    " IRR — ratio de taux d'incidence entre groupes (person-temps)"),
                  status = "info", solidHeader = TRUE, width = 12,
                  shiny::p(class = "text-muted small",
                    "IRR = taux d'incidence du groupe 1 / groupe 0. IC 95 % exact, ",
                    "test du score de Poisson. IRR > 1 : le groupe 1 a plus d'épisodes."),
                  shiny::uiOutput(ns("irr_resultats"))
                )
              ),
              shiny::column(12,
                bs4Dash::bs4Card(
                  title = shiny::tagList(shiny::icon("battery-three-quarters"),
                    " Puissance OBSERVÉE de l'étude"),
                  status = "success", solidHeader = TRUE, width = 12,
                  shiny::uiOutput(ns("pwr_longi_resultat"))
                )
              )
            )
          )
        )
      ),

      # ── Tab 2 : Rétention de la cohorte ──────────────────────────────────
      shiny::tabPanel(
        shiny::tagList(shiny::icon("people-group"), " Rétention"),
        shiny::fluidRow(
          shiny::column(3,
            bs4Dash::bs4Card(
              title = "Paramètres", status = "warning",
              solidHeader = TRUE, width = 12,
              shinyWidgets::pickerInput(
                ns("var_groupe_ret"), "Stratifier par bras/groupe",
                choices = NULL
              ),
              shinyWidgets::pickerInput(
                ns("var_present"), "Variable présence à la visite (1=présent)",
                choices = NULL
              ),
              shiny::actionButton(
                ns("btn_retention"),
                shiny::tagList(shiny::icon("chart-area"), " Calculer"),
                class = "btn-warning btn-block mt-2"
              )
            )
          ),
          shiny::column(9,
            bs4Dash::bs4Card(
              title = "Courbe de rétention par visite",
              status = "warning", solidHeader = TRUE, width = 12,
              shiny::p(class = "text-muted small",
                shiny::icon("info-circle"),
                " Pourcentage de sujets encore présents à chaque visite de suivi."
              ),
              plotly::plotlyOutput(ns("plot_retention"), height = "400px")
            )
          )
        )
      ),

      # ── Tab 3 : Trajectoire biomarqueur ──────────────────────────────────
      shiny::tabPanel(
        shiny::tagList(shiny::icon("dna"), " Biomarqueurs"),
        shiny::fluidRow(
          shiny::column(3,
            bs4Dash::bs4Card(
              title = "Paramètres", status = "danger",
              solidHeader = TRUE, width = 12,
              shinyWidgets::pickerInput(
                ns("var_biomarker"), "Biomarqueur à suivre",
                choices = NULL
              ),
              shinyWidgets::pickerInput(
                ns("var_temps_bio"), "Variable temps / visite",
                choices = NULL
              ),
              shinyWidgets::pickerInput(
                ns("var_groupe_bio"), "Stratifier par",
                choices = NULL
              ),
              shiny::actionButton(
                ns("btn_biomarker"),
                shiny::tagList(shiny::icon("chart-area"), " Tracer"),
                class = "btn-danger btn-block mt-2"
              )
            )
          ),
          shiny::column(9,
            shiny::fluidRow(
              shiny::column(12,
                bs4Dash::bs4Card(
                  title = "Trajectoire longitudinale du biomarqueur (Moyenne ± IC 95%)",
                  status = "danger", solidHeader = TRUE, width = 12,
                  shiny::p(class = "text-muted small",
                    shiny::icon("info-circle"),
                    " Ruban = IC 95% autour de la moyenne. Chaque point = une visite."
                  ),
                  plotly::plotlyOutput(ns("plot_biomarker"), height = "420px")
                )
              )
            ),
            shiny::fluidRow(
              shiny::column(12,
                bs4Dash::bs4Card(
                  title = "Tableau de résumé par visite",
                  status = "secondary", solidHeader = FALSE, width = 12,
                  DT::DTOutput(ns("table_biomarker"))
                )
              )
            )
          )
        )
      ),

      # ── Tab 4 : Suivi des épisodes dans le temps ──────────────────────────
      shiny::tabPanel(
        shiny::tagList(shiny::icon("calendar-days"), " Suivi des épisodes"),
        shiny::fluidRow(
          shiny::column(3,
            bs4Dash::bs4Card(
              title = "Paramètres", status = "info",
              solidHeader = TRUE, width = 12,
              shinyWidgets::pickerInput(
                ns("var_episode"), "Variable épisode paludisme",
                choices = NULL
              ),
              shinyWidgets::pickerInput(
                ns("var_visite_ep"), "Variable visite / période",
                choices = NULL
              ),
              shinyWidgets::pickerInput(
                ns("var_groupe_ep"), "Stratifier par",
                choices = NULL
              ),
              shiny::actionButton(
                ns("btn_episode"),
                shiny::tagList(shiny::icon("chart-bar"), " Tracer"),
                class = "btn-info btn-block mt-2"
              )
            )
          ),
          shiny::column(9,
            bs4Dash::bs4Card(
              title = "Incidence cumulée des épisodes par visite",
              status = "info", solidHeader = TRUE, width = 12,
              plotly::plotlyOutput(ns("plot_episode"), height = "420px")
            )
          )
        )
      ),

      # ── Tab 5 : [EXPERT] Modèle mixte lme4 ──────────────────────────────
      shiny::tabPanel(
        shiny::tagList(shiny::icon("chart-line"),
          shiny::tags$span(class="badge badge-danger ml-1", "EXPERT"),
          " Modèle Mixte"
        ),
        shiny::div(
          class = "callout callout-danger",
          shiny::icon("graduation-cap"), " Le ",
          shiny::strong("modèle linéaire mixte (lme4)"),
          " tient compte de la ", shiny::tags$i("non-indépendance"),
          " des mesures répétées sur le même sujet (effet aléatoire sujet).",
          " L'ICC mesure la proportion de variance due aux sujets."
        ),
        shiny::fluidRow(
          shiny::column(3,
            bs4Dash::bs4Card(
              title = "Paramètres", status = "danger",
              solidHeader = TRUE, width = 12,
              shinyWidgets::pickerInput(ns("lme_outcome"), "Variable réponse (continue)", choices = NULL),
              shinyWidgets::pickerInput(ns("lme_temps"),   "Variable temps / visite",    choices = NULL),
              shinyWidgets::pickerInput(ns("lme_groupe"),  "Interaction avec groupe",     choices = NULL),
              shiny::actionButton(
                ns("btn_lme"),
                shiny::tagList(shiny::icon("play"), " Ajuster le modèle"),
                class = "btn-danger btn-block mt-2"
              )
            )
          ),
          shiny::column(9,
            shiny::fluidRow(
              shiny::column(4,
                bs4Dash::bs4Card(title="ICC", status="danger", solidHeader=TRUE, width=12,
                  shiny::uiOutput(ns("lme_icc")))
              ),
              shiny::column(4,
                bs4Dash::bs4Card(title="AIC", status="secondary", solidHeader=FALSE, width=12,
                  shiny::uiOutput(ns("lme_aic")))
              ),
              shiny::column(4,
                bs4Dash::bs4Card(title="Formule", status="secondary", solidHeader=FALSE, width=12,
                  shiny::uiOutput(ns("lme_formula")))
              )
            ),
            shiny::fluidRow(
              shiny::column(12,
                bs4Dash::bs4Card(
                  title = "Effets fixes (modèle mixte)",
                  status = "danger", solidHeader = TRUE, width = 12,
                  DT::DTOutput(ns("table_lme"))
                )
              )
            )
          )
        )
      ),

      # ── Tab 6 : [EXPERT] Cochran-Armitage + Binomial Négatif ────────────
      shiny::tabPanel(
        shiny::tagList(shiny::icon("arrow-trend-up"),
          shiny::tags$span(class="badge badge-warning ml-1", "EXPERT"),
          " Tendance & NB"
        ),
        shiny::div(
          class = "callout callout-warning",
          shiny::icon("graduation-cap"), " ",
          shiny::strong("Test de Cochran-Armitage"),
          " (tendance linéaire sur données ordinales) + ",
          shiny::strong("Régression Binomiale Négative"),
          " pour modéliser les comptages d'épisodes surdispersés (IRR par bras)."
        ),
        shiny::fluidRow(
          shiny::column(3,
            bs4Dash::bs4Card(
              title="Cochran-Armitage", status="warning",
              solidHeader=TRUE, width=12,
              shinyWidgets::pickerInput(ns("ca_var_cas"),     "Variable binaire (cas)", choices=NULL),
              shinyWidgets::pickerInput(ns("ca_var_ordinal"), "Variable ordinale",      choices=NULL),
              shiny::actionButton(ns("btn_ca"),
                shiny::tagList(shiny::icon("arrow-trend-up"), " Tester"),
                class="btn-warning btn-block mt-2")
            ),
            bs4Dash::bs4Card(
              title="Binomial Négatif", status="info",
              solidHeader=TRUE, width=12,
              shinyWidgets::pickerInput(ns("nb_var_count"), "Variable comptage",  choices=NULL),
              shinyWidgets::pickerInput(ns("nb_covariables"), "Covariables (IRR)",
                choices=NULL, multiple=TRUE,
                options=list(`actions-box`=TRUE)),
              shiny::actionButton(ns("btn_nb"),
                shiny::tagList(shiny::icon("calculator"), " Ajuster NB"),
                class="btn-info btn-block mt-2")
            )
          ),
          shiny::column(9,
            bs4Dash::bs4Card(
              title="Résultat Cochran-Armitage", status="warning",
              solidHeader=TRUE, width=12,
              shiny::uiOutput(ns("ca_result"))
            ),
            bs4Dash::bs4Card(
              title="Incidence Rate Ratios (IR — Binomial Négatif)",
              status="info", solidHeader=TRUE, width=12,
              plotly::plotlyOutput(ns("plot_nb"), height="320px"),
              DT::DTOutput(ns("table_nb"))
            )
          )
        )
      ),

      # ── Tab 7 : Données brutes ────────────────────────────────────────────
      shiny::tabPanel(
        shiny::tagList(shiny::icon("table"), " Données"),
        shiny::fluidRow(
          shiny::column(12,
            bs4Dash::bs4Card(
              title = "Données longitudinales (format long)",
              status = "secondary", solidHeader = FALSE, width = 12,
              shiny::downloadButton(ns("dl_data"), "CSV",
                                    class = "btn-sm btn-outline-primary mb-2"),
              DT::DTOutput(ns("table_data"))
            )
          )
        )
      )
    )
  )
}


# =============================================================================
# SERVEUR
# =============================================================================

#' Serveur du module Études Longitudinales
#' @param id Namespace
#' @param df Reactive tibble (peut être NULL)
#' @export
mod_longitudinales_server <- function(id, df = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    rv <- shiny::reactiveValues(data = NULL)

    # Palette de couleurs
    COLORS <- c("#e74c3c","#3498db","#27ae60","#f39c12","#9b59b6","#1abc9c")

    # ── Chargement ────────────────────────────────────────────────────────
    shiny::observeEvent(input$btn_charger, sans_erreur(function() {
      if ((input$source_data %||% "sim") == "sim") {
        rv$data <- simulate_longitudinale(
          n_sujets  = input$n_sujets %||% 200L,
          n_visites = input$n_visites %||% 6L
        )
        shinyWidgets::sendSweetAlert(session, title = "Chargé",
          text = paste0((input$n_sujets %||% 200L), " sujets × ",
                        (input$n_visites %||% 6L),
                        " visites = ", nrow(rv$data), " lignes."),
          type = "success")
      } else {
        d <- if (!is.null(df)) tryCatch(df(), error = function(e) NULL) else NULL
        if (is.null(d) || nrow(d) == 0) {
          shinyWidgets::sendSweetAlert(session, title = "Aucune donnée",
            text = "Importez des données via le module Import.", type = "warning")
          return()
        }
        rv$data <- d
      }

      cols     <- names(rv$data)
      cols_num <- cols[sapply(rv$data, is.numeric)]
      cols_bin <- cols[sapply(rv$data, function(x) {
        u <- sort(unique(na.omit(x))); length(u) == 2 && all(u %in% c(0L,1L))
      })]
      cols_cat <- cols[sapply(rv$data, function(x)
        is.character(x) || is.factor(x))]

      shinyWidgets::updatePickerInput(session, "var_event",
        choices = if (length(cols_bin)>0) cols_bin else cols_num,
        selected = if (length(cols_bin)>0) cols_bin[1] else cols_num[1])
      shinyWidgets::updatePickerInput(session, "var_temps",   choices = cols_num,
        selected = utils::head(cols_num, 1))
      shinyWidgets::updatePickerInput(session, "var_episode", choices = cols_bin)
      shinyWidgets::updatePickerInput(session, "var_visite_ep",choices = cols_num)
      shinyWidgets::updatePickerInput(session, "var_biomarker",choices = cols_num,
        selected = utils::head(cols_num, 1))
      shinyWidgets::updatePickerInput(session, "var_temps_bio",choices = cols_num)
      for (id_pick in c("var_groupe_inc","var_groupe_ret","var_groupe_bio",
                         "var_groupe_ep"))
        shinyWidgets::updatePickerInput(session, id_pick,
          choices = c("Aucun" = "", cols_cat), selected = "")
      shinyWidgets::updatePickerInput(session, "var_present",
        choices = cols_bin)
    }, session, titre = "Chargement impossible", contexte = "[LONGI] chargement"))

    # ── KPIs ─────────────────────────────────────────────────────────────
    output$kpi_n_sujets <- shiny::renderUI({
      d <- rv$data
      n <- if (!is.null(d) && "sujet_id" %in% names(d))
        dplyr::n_distinct(d$sujet_id) else if (!is.null(d)) nrow(d) else 0
      kpi_box(n, "Sujets", icon = shiny::icon("users"),
                           color = "success", width = 12)
    })
    output$kpi_n_visites <- shiny::renderUI({
      d <- rv$data
      n <- if (!is.null(d) && "visite_num" %in% names(d))
        max(d$visite_num, na.rm = TRUE) else 0
      kpi_box(n, "Visites (max)", icon = shiny::icon("calendar-check"),
                           color = "info", width = 12)
    })
    output$kpi_n_events <- shiny::renderUI({
      d <- rv$data; v <- input$var_event
      n <- if (!is.null(d) && !is.null(v) && v %in% names(d))
        sum(d[[v]] == 1, na.rm = TRUE) else 0
      kpi_box(n, "\u00c9v\u00e9nements", icon = shiny::icon("virus"),
                           color = "danger", width = 12)
    })
    output$kpi_retention <- shiny::renderUI({
      d <- rv$data; v <- input$var_present
      pct <- if (!is.null(d) && !is.null(v) && v %in% names(d))
        round(100 * mean(d[[v]] == 1, na.rm = TRUE), 1) else 0
      kpi_box(paste0(pct, "%"), "Présence aux visites",
                           icon = shiny::icon("user-check"),
                           color = if (pct >= 90) "success" else "warning",
                           width = 12)
    })

    # ── Taux d'Incidence (Tab 1) ───────────────────────────────────────────
    shiny::observeEvent(input$btn_incidence, sans_erreur(function() {
      d  <- shiny::req(rv$data)
      ve <- shiny::req(input$var_event)
      vt <- shiny::req(input$var_temps)
      # Inputs fantômes : unite_temps/var_groupe_inc peuvent ne pas être
      # délivrés → grepl(NULL) ou nchar(NULL) tuerait l'observer en silence.
      vg <- input$var_groupe_inc %||% ""
      un <- input$unite_temps %||% "mois"

      # Facteur de conversion selon unité
      fact <- if (grepl("ann", un)) 365 else 30

      calcul_taux <- function(dd) {
        n_ev <- sum(dd[[ve]] == 1, na.rm = TRUE)
        pt   <- sum(dd[[vt]], na.rm = TRUE) / fact
        if (pt <= 0) return(NULL)
        res  <- calculate_incidence_rate_poisson(n_ev, pt, unite = un)
        data.frame(n_events = n_ev, person_time = round(pt,1),
                   taux = res$taux, lower = res$lower, upper = res$upper,
                   label = res$label, stringsAsFactors = FALSE)
      }

      if (nchar(vg) > 0 && vg %in% names(d)) {
        df_res <- d |>
          dplyr::group_by(groupe = .data[[vg]]) |>
          dplyr::group_modify(~ calcul_taux(.x)) |>
          dplyr::ungroup()
        y_col  <- "groupe"
      } else {
        r <- calcul_taux(d)
        df_res <- if (!is.null(r)) dplyr::mutate(r, groupe = "Global") else NULL
        y_col  <- "groupe"
      }
      shiny::req(!is.null(df_res), nrow(df_res) > 0)

      output$plot_incidence <- plotly::renderPlotly({
        plotly::plot_ly(df_res,
          x = ~taux, y = ~.data[[y_col]],
          type = "bar", orientation = "h",
          error_x = list(type = "data", symmetric = FALSE,
                         arrayminus = ~taux - lower, array = ~upper - taux),
          marker    = list(color = COLORS[seq_len(nrow(df_res))]),
          text      = ~paste0(.data[[y_col]], "<br>Taux = ", round(taux,2),
                              "<br>IC 95% : ", label,
                              "<br>Événements : ", n_events,
                              "<br>Personnes-temps : ", person_time),
          hoverinfo = "text"
        ) |>
          plotly::layout(
            xaxis = list(title = paste("Taux pour 1 000", un)),
            yaxis = list(title = "", autorange = "reversed")
          )
      })

      output$table_incidence <- DT::renderDT({
        DT::datatable(df_res |> dplyr::mutate(
          taux  = round(taux, 2), lower = round(lower,2), upper = round(upper,2)),
          rownames = FALSE,
          options = list(pageLength = 15, scrollX = TRUE))
      })

    # ── IRR entre groupes (person-temps, IC exact, test de Poisson) ──────
    output$irr_resultats <- shiny::renderUI({
      d <- rv$data
      if (is.null(d) || nrow(d) == 0 ||
          !"episode" %in% names(d) || !"groupe" %in% names(d)) {
        return(shiny::div(class = "alert alert-warning",
          " Données longitudinales requises (colonnes episode + groupe)."))
      }
      par_groupe <- d |>
        dplyr::group_by(groupe) |>
        dplyr::summarise(
          episodes = sum(episode, na.rm = TRUE),
          pt = sum(jours_suivi, na.rm = TRUE) / 365,  # années-personnes
          .groups = "drop"
        )
      if (nrow(par_groupe) < 2) {
        return(shiny::div(class = "alert alert-warning",
          " Deux groupes nécessaires pour l'IRR."))
      }
      groupes <- par_groupe$groupe
      g1 <- par_groupe |> dplyr::filter(groupe == groupes[1])
      g0 <- par_groupe |> dplyr::filter(groupe == groupes[2])
      res <- irr_poisson(g1$episodes[1], g1$pt[1], g0$episodes[1], g0$pt[1])
      couleur <- if (!is.na(res$p_value) && res$p_value < 0.05)
        "danger" else "success"
      shiny::div(class = paste0("alert alert-", couleur),
        shiny::strong(paste0("IRR (", groupes[1], " vs ", groupes[2], ") : ",
          if (!is.na(res$IRR)) paste0(round(res$IRR, 2), "×") else "N/D")),
        shiny::br(),
        shiny::tags$small(paste0(
          "IC 95 % : [", if (!is.na(res$lower)) round(res$lower, 2) else "N/D",
          " – ", if (!is.na(res$upper)) round(res$upper, 2) else "N/D",
          "] — p = ",
          if (!is.na(res$p_value)) {
            if (res$p_value < 0.001) "< 0.001" else round(res$p_value, 4)
          } else "N/D")),
        shiny::br(),
        shiny::tags$small(paste0(
          "Événements : ", g1$episodes[1], " (", round(g1$pt[1], 1), " années-personnes) vs ",
          g0$episodes[1], " (", round(g0$pt[1], 1), " années-personnes)")))
    })

    # ── Puissance cohorte (événements requis) ────────────────────────────
    output$pwr_longi_resultat <- shiny::renderUI({
      if (is.null(rv$data) || nrow(rv$data) == 0) {
        return(shiny::div(class = "alert alert-warning",
          " Chargez des données pour calculer la puissance observée."))
      }
      # Puissance OBSERVÉE à partir des données réelles
      par_g <- rv$data |>
        dplyr::group_by(groupe) |>
        dplyr::summarise(
          ep = sum(episode, na.rm = TRUE),
          pt = sum(jours_suivi, na.rm = TRUE) / 365,
          .groups = "drop"
        )
      if (nrow(par_g) < 2) return(NULL)
      g1 <- par_g$ep[1]; pt1 <- par_g$pt[1]
      g0 <- par_g$ep[2]; pt0 <- par_g$pt[2]
      irr_obs <- (g1 / pt1) / (g0 / pt0)
      se <- sqrt(1 / g1 + 1 / g0)
      z <- stats::qnorm(0.975)
      pui <- if (irr_obs > 1)
        stats::pnorm(abs(log(irr_obs)) / se - z) else
        stats::pnorm(abs(log(irr_obs)) / se - z)
      couleur <- if (pui >= 0.8) "success" else if (pui >= 0.5) "warning" else "danger"
      shiny::div(class = paste0("alert alert-", couleur),
        shiny::strong("Puissance OBSERVÉE de l'étude : "),
        shiny::strong(paste0(round(pui * 100, 0), "%")),
        shiny::br(),
        shiny::tags$small(paste0("IRR observé : ", round(irr_obs, 2),
          " — événements totaux : ", g1 + g0,
          " — puissance ≥ 80% = conclusion fiable.")))
    })


    }, session, titre = "Calcul d'incidence impossible", contexte = "[LONGI] incidence"))

    # ── Rétention (Tab 2) ──────────────────────────────────────────────────
    shiny::observeEvent(input$btn_retention, sans_erreur(function() {
      d  <- shiny::req(rv$data)
      vp <- shiny::req(input$var_present)
      vg <- input$var_groupe_ret

      shiny::req("visite_num" %in% names(d))

      calcul_ret <- function(dd) {
        dd |>
          dplyr::group_by(visite_num) |>
          dplyr::summarise(
            n_total   = dplyr::n(),
            n_present = sum(.data[[vp]] == 1, na.rm = TRUE),
            retention = round(100 * n_present / n(), 1),
            .groups   = "drop"
          )
      }

      output$plot_retention <- plotly::renderPlotly({
        p <- plotly::plot_ly()

        if (nchar(vg) > 0 && vg %in% names(d)) {
          groupes <- unique(na.omit(d[[vg]]))
          for (i in seq_along(groupes)) {
            df_g <- calcul_ret(d[d[[vg]] == groupes[i], ])
            p <- p |> plotly::add_lines(
              data = df_g, x = ~visite_num, y = ~retention,
              name   = groupes[i],
              line   = list(color = COLORS[i], width = 2.5),
              marker = list(size = 8, color = COLORS[i]),
              mode   = "lines+markers",
              text   = ~paste0("Visite ", visite_num, " — ", groupes[i],
                               "<br>Rétention : ", retention,
                               "%<br>n = ", n_present, "/", n_total),
              hoverinfo = "text"
            )
          }
        } else {
          df_g <- calcul_ret(d)
          p <- p |> plotly::add_lines(
            data = df_g, x = ~visite_num, y = ~retention,
            name   = "Global", line = list(color = COLORS[1], width = 2.5),
            marker = list(size = 8), mode = "lines+markers"
          )
        }
        p |> plotly::layout(
          xaxis     = list(title = "Num\u00e9ro de visite"),
          yaxis     = list(title = "Rétention (%)", range = c(0, 105)),
          hovermode = "x unified",
          shapes    = list(list(type="line", x0=0, x1=1, y0=80, y1=80,
                                xref="paper", line=list(dash="dash",
                                color="#e74c3c", width=1.5)))
        )
      })
    }, session, titre = "Calcul de rétention impossible", contexte = "[LONGI] rétention"))

    # ── Trajectoire biomarqueur (Tab 3) ────────────────────────────────────
    shiny::observeEvent(input$btn_biomarker, sans_erreur(function() {
      d  <- shiny::req(rv$data)
      vb <- shiny::req(input$var_biomarker)
      vt <- shiny::req(input$var_temps_bio)
      vg <- input$var_groupe_bio

      grp <- if (nchar(vg) > 0 && vg %in% names(d)) vg else NULL
      traj <- calculate_biomarker_trajectory(d, vt, vb, col_groupe = grp)

      output$plot_biomarker <- plotly::renderPlotly({
        p <- plotly::plot_ly()
        groupes <- if (!is.null(grp)) unique(na.omit(traj[[grp]])) else "Global"

        for (i in seq_along(groupes)) {
          dt <- if (!is.null(grp)) traj[traj[[grp]] == groupes[i],] else traj
          p <- p |>
            plotly::add_ribbons(
              data = dt, x = ~.data[[vt]],
              ymin = ~lower, ymax = ~upper,
              fillcolor = paste0(sprintf("%s40", substr(COLORS[i],1,7))),
              line = list(color = "transparent"), showlegend = FALSE,
              name = paste0(groupes[i], " (IC 95%)")
            ) |>
            plotly::add_lines(
              data = dt, x = ~.data[[vt]], y = ~moy,
              name   = groupes[i],
              line   = list(color = COLORS[i], width = 2.5),
              marker = list(size = 8, color = COLORS[i]),
              mode   = "lines+markers",
              text   = ~paste0(groupes[i], " — ", .data[[vt]],
                               "<br>Moyenne : ", round(moy,2),
                               "<br>IC 95% : [", round(lower,2), ";\u00a0", round(upper,2), "]",
                               "<br>n = ", n),
              hoverinfo = "text"
            )
        }
        p |> plotly::layout(
          xaxis     = list(title = vt),
          yaxis     = list(title = vb),
          hovermode = "x unified"
        )
      })

      output$table_biomarker <- DT::renderDT({
        DT::datatable(
          traj |> dplyr::mutate(
            dplyr::across(c(moy, se, lower, upper), ~round(.x, 2))),
          rownames = FALSE,
          options  = list(pageLength = 15, scrollX = TRUE)
        )
      })
    }, session, titre = "Trajectoire de biomarqueur impossible",
      contexte = "[LONGI] biomarqueur"))

    # ── Épisodes par visite (Tab 4) ────────────────────────────────────────
    shiny::observeEvent(input$btn_episode, sans_erreur(function() {
      d  <- shiny::req(rv$data)
      ve <- shiny::req(input$var_episode)
      vv <- shiny::req(input$var_visite_ep)
      vg <- input$var_groupe_ep

      calcul_ep <- function(dd) {
        dd |>
          dplyr::group_by(visite = .data[[vv]]) |>
          dplyr::summarise(
            n_total    = dplyr::n(),
            n_episodes = sum(.data[[ve]] == 1, na.rm = TRUE),
            pct        = round(100 * n_episodes / n(), 1),
            .groups    = "drop"
          )
      }

      output$plot_episode <- plotly::renderPlotly({
        p <- plotly::plot_ly()
        if (nchar(vg) > 0 && vg %in% names(d)) {
          groupes <- unique(na.omit(d[[vg]]))
          for (i in seq_along(groupes)) {
            dg <- calcul_ep(d[d[[vg]] == groupes[i], ])
            p <- p |> plotly::add_lines(
              data = dg, x = ~visite, y = ~pct,
              name = groupes[i],
              line = list(color = COLORS[i], width = 2.5),
              mode = "lines+markers",
              text = ~paste0("Visite ", visite, " — ", groupes[i],
                             "<br>Épisodes : ", pct, "%<br>n = ", n_total),
              hoverinfo = "text"
            )
          }
        } else {
          dg <- calcul_ep(d)
          p <- p |> plotly::add_lines(
            data = dg, x = ~visite, y = ~pct,
            name = "Global", line = list(color = COLORS[1], width = 2.5),
            mode = "lines+markers"
          )
        }
        p |> plotly::layout(
          xaxis     = list(title = vv),
          yaxis     = list(title = "% avec \u00e9pisode"),
          hovermode = "x unified"
        )
      })
    }, session, titre = "Calcul des épisodes impossible",
      contexte = "[LONGI] épisodes"))

    # ── [EXPERT] Sync pickers ──────────────────────────────────────────────
    shiny::observeEvent(rv$data, sans_erreur(function() {
      d <- rv$data; if (is.null(d)) return()
      cols_num <- names(d)[sapply(d, is.numeric)]
      cols_cat <- names(d)[sapply(d, function(x) is.character(x)||is.factor(x))]
      cols_bin <- names(d)[sapply(d, function(x) {
        u <- sort(unique(na.omit(x))); length(u)==2 && all(u%in%c(0L,1L)) })]
      shinyWidgets::updatePickerInput(session, "lme_outcome", choices=cols_num)
      shinyWidgets::updatePickerInput(session, "lme_temps",   choices=cols_num)
      shinyWidgets::updatePickerInput(session, "lme_groupe",  choices=c("Aucun"="",cols_cat))
      shinyWidgets::updatePickerInput(session, "ca_var_cas",  choices=cols_bin)
      shinyWidgets::updatePickerInput(session, "ca_var_ordinal", choices=c(cols_cat,cols_num))
      shinyWidgets::updatePickerInput(session, "nb_var_count", choices=cols_num)
      shinyWidgets::updatePickerInput(session, "nb_covariables", choices=cols_cat,
        selected=utils::head(cols_cat,2))
    }, session, titre = "Synchronisation des variables impossible",
      contexte = "[LONGI] sync variables"))

    # ── [EXPERT] Modèle mixte lme4 (Tab 5) ───────────────────────────────
    shiny::observeEvent(input$btn_lme, sans_erreur(function() {
      d   <- shiny::req(rv$data)
      vy  <- shiny::req(input$lme_outcome)
      vt  <- shiny::req(input$lme_temps)
      vg  <- input$lme_groupe
      shiny::validate(shiny::need("sujet_id" %in% names(d),
        "Colonne 'sujet_id' requise pour l'effet aléatoire."))

      grp <- if (nchar(vg)>0 && vg %in% names(d)) vg else NULL
      res <- tryCatch(
        fit_mixed_model(d, vy, vt, var_groupe=grp, var_sujet="sujet_id"),
        error = function(e) { shinyWidgets::sendSweetAlert(
          session, title="Erreur lme4", text=e$message, type="error"); NULL }
      )
      shiny::req(!is.null(res))

      output$lme_icc <- shiny::renderUI(shiny::h3(
        paste0(round(res$ICC*100,1),"%"),
        class="text-center text-danger",
        title="Intraclass Correlation Coefficient"
      ))
      output$lme_aic <- shiny::renderUI(shiny::h3(
        round(res$AIC,1), class="text-center text-muted"))
      output$lme_formula <- shiny::renderUI(shiny::code(res$formula))

      output$table_lme <- DT::renderDT({
        cf <- as.data.frame(res$summary)
        cf$term <- rownames(cf)
        DT::datatable(
          cf |> dplyr::select(term, dplyr::everything()) |>
            dplyr::mutate(dplyr::across(where(is.numeric), ~round(.x,4))),
          rownames=FALSE,
          options=list(pageLength=15, scrollX=TRUE)
        )
      })
    }, session, titre = "Modèle mixte impossible", contexte = "[LONGI] lme4"))

    # ── [EXPERT] Cochran-Armitage (Tab 6) ────────────────────────────────
    shiny::observeEvent(input$btn_ca, sans_erreur(function() {
      d  <- shiny::req(rv$data)
      vc <- shiny::req(input$ca_var_cas)
      vo <- shiny::req(input$ca_var_ordinal)
      d$.cas <- as.integer(d[[vc]]==1)

      res <- tryCatch(
        cochran_armitage_test(d, ".cas", vo),
        error = function(e) { shinyWidgets::sendSweetAlert(
          session, title="Erreur CA", text=e$message, type="error"); NULL }
      )
      shiny::req(!is.null(res))

      output$ca_result <- shiny::renderUI(shiny::tagList(
        shiny::fluidRow(
          shiny::column(4, bs4Dash::bs4Card(
            title="Statistique T", status="warning",
            solidHeader=TRUE, width=12,
            shiny::h2(round(res$statistic,3), class="text-center text-warning")
          )),
          shiny::column(4, bs4Dash::bs4Card(
            title="p-valeur",
            status=if(res$p_value<.05)"danger" else "secondary",
            solidHeader=TRUE, width=12,
            shiny::h2(round(res$p_value,5), class="text-center")
          )),
          shiny::column(4, bs4Dash::bs4Card(
            title="Interprétation", status="info",
            solidHeader=TRUE, width=12,
            shiny::p(res$interpretation, class="text-center font-weight-bold small")
          ))
        ),
        shiny::div(class="mt-2",
          plotly::renderPlotly(plotly::plot_ly(
            x=as.character(res$levels), y=res$proportions*100,
            type="bar", marker=list(color="#f39c12"),
            text=paste0(round(res$proportions*100,1),"%"),
            textposition="outside"
          ) |> plotly::layout(
            xaxis=list(title=vo),
            yaxis=list(title="% positifs",range=c(0,100))
          ))
        )
      ))
    }, session, titre = "Test de Cochran-Armitage impossible",
      contexte = "[LONGI] Cochran-Armitage"))

    # ── [EXPERT] Binomial Négatif (Tab 6) ──────────────────────────────
    shiny::observeEvent(input$btn_nb, sans_erreur(function() {
      d   <- shiny::req(rv$data)
      vct <- shiny::req(input$nb_var_count)
      cvs <- shiny::req(input$nb_covariables)

      res <- tryCatch(
        fit_negative_binomial(d, vct, cvs),
        error = function(e) { shinyWidgets::sendSweetAlert(
          session, title="Erreur NB", text=e$message, type="error"); NULL }
      )
      shiny::req(!is.null(res))

      res$couleur <- ifelse(!is.na(res$p_value) & res$p_value<.05 & res$IRR>1,
                     "#e74c3c",
                     ifelse(!is.na(res$p_value) & res$p_value<.05 & res$IRR<1,
                     "#27ae60", "#95a5a6"))

      output$plot_nb <- plotly::renderPlotly(
        plotly::plot_ly(res,
          x=~IRR, y=~variable, type="scatter", mode="markers",
          error_x=list(type="data", symmetric=FALSE,
                       arrayminus=~IRR-lower, array=~upper-IRR),
          marker=list(size=10, color=~couleur),
          text=~paste0(variable,"<br>IRR=",round(IRR,3),
                       "<br>IC:[{",round(lower,3),";",round(upper,3),"]",
                       "<br>p=",round(p_value,4)),
          hoverinfo="text"
        ) |>
        plotly::add_lines(x=c(1,1), y=c(0,1),
          line=list(color="#7f8c8d",dash="dash"), inherit=FALSE,
          showlegend=FALSE, yref="paper") |>
        plotly::layout(
          xaxis=list(title="IRR (IC 95%)", type="log"),
          yaxis=list(title="", autorange="reversed")
        )
      )

      output$table_nb <- DT::renderDT(
        DT::datatable(
          res |> dplyr::select(-couleur) |>
            dplyr::mutate(dplyr::across(c(IRR,lower,upper), ~round(.x,3)),
                          p_value=round(p_value,4)),
          rownames=FALSE,
          options=list(pageLength=15, scrollX=TRUE)
        ) |> DT::formatStyle("p_value",
          backgroundColor=DT::styleInterval(.05, c("#d4edda","white")))
      )
    }, session, titre = "Régression binomiale négative impossible",
      contexte = "[LONGI] binomial négatif"))

    # ── Données brutes (Tab 7) ─────────────────────────────────────────────
    output$table_data <- DT::renderDT({
      d <- shiny::req(rv$data)
      DT::datatable(d, rownames = FALSE,
                    options = list(pageLength = 15, scrollX = TRUE))
    })

    output$dl_data <- shiny::downloadHandler(
      filename = function() paste0("longitudinale_", Sys.Date(), ".csv"),
      content  = function(file) {
        if (!is.null(rv$data)) utils::write.csv(rv$data, file, row.names = FALSE)
      }
    )
  })
}
