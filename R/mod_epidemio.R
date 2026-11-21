# =============================================================================
# R/mod_epidemio.R
# Module Épidémiologie Avancée — Niveau Mondial
# Courbe épidémique · Canal OMS · Rt (Cori) · CUSUM · Farrington · CFR
# Malaria AI Decision System
# =============================================================================

# ---------------------------------------------------------------------------
# ALGORITHMES ÉPIDÉMIOLOGIQUES (implémentation native, sans EpiEstim)
# ---------------------------------------------------------------------------

#' Distribution de l'intervalle sériel (gamma discrète)
#' Paramètres paludisme P.falciparum : mean ≈ 11 j, SD ≈ 4 j
si_pmf <- function(tau, mean_si = 11.0, sd_si = 4.0) {
  shape <- (mean_si / sd_si)^2
  rate  <- mean_si / sd_si^2
  p <- pgamma(tau + 0.5, shape, rate) - pgamma(pmax(0, tau - 0.5), shape, rate)
  p / sum(p)
}

#' Force d'infection Λ(t) = Σ_τ I(t−τ)·w(τ)
lambda_t <- function(I, t, w) {
  n <- min(length(w), t - 1L)
  if (n < 1L) return(0)
  sum(I[max(1L, t - n):(t - 1L)] * rev(w[seq_len(n)]))
}

#' Estimation Rt — méthode de Cori et al. (2013)
#' Fenêtre glissante bayésienne, intervalle de crédibilité 95%
#' @param I Vecteur numérique d'incidence quotidienne ou hebdomadaire
#' @param window Taille de la fenêtre (défaut 7 jours)
#' @param mean_si Moyenne de l'intervalle sériel
#' @param sd_si Écart-type de l'intervalle sériel
#' @return data.frame t_end, Rt_mean, Rt_lower, Rt_upper, Rt_median
estimer_rt <- function(I, window = 7L, mean_si = 11.0, sd_si = 4.0,
                       a0 = 1.0, b0 = 5.0) {
  n <- length(I)
  if (n < window + 2L) return(data.frame())

  w <- si_pmf(seq_len(min(30L, n)), mean_si, sd_si)

  rows <- lapply(seq(window + 1L, n), function(te) {
    ts      <- te - window + 1L
    I_sum   <- sum(I[ts:te])
    Lam_sum <- sum(vapply(ts:te, function(s) lambda_t(I, s, w), numeric(1)))
    if (Lam_sum <= 0 || I_sum == 0) return(NULL)

    a_post <- a0 + I_sum
    sc     <- b0 / (1.0 + b0 * Lam_sum)
    list(
      t_end    = te,
      Rt_mean  = a_post * sc,
      Rt_median= qgamma(0.50, a_post, scale = sc),
      Rt_lower = qgamma(0.025, a_post, scale = sc),
      Rt_upper = qgamma(0.975, a_post, scale = sc)
    )
  })
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (length(rows) == 0L) return(data.frame())
  dplyr::bind_rows(rows)
}

#' CUSUM (Page 1954) — Détection de hausse d'incidence
#' @param x Série d'incidence (z-scores ou valeurs brutes)
#' @param k Valeur de référence (0.5 σ au-dessus de la moyenne)
#' @param h Seuil de décision (5 σ par défaut)
cusum <- function(x, k = 0.5, h = 5.0) {
  mu  <- mean(x, na.rm = TRUE)
  sig <- sd(x,   na.rm = TRUE)
  if (is.na(sig) || sig == 0) return(rep(0, length(x)))
  z  <- (x - mu) / sig
  C  <- numeric(length(x))
  for (i in seq_along(x)) {
    C[i] <- max(0, if (i == 1) 0 else C[i - 1L] + z[i] - k)
  }
  list(C = C, alerte = C > h, h = h)
}

#' EWMA (Roberts 1959) — Moyenne mobile exponentielle
ewma <- function(x, lambda = 0.2, L = 3.0) {
  mu  <- mean(x, na.rm = TRUE)
  sig <- sd(x,   na.rm = TRUE)
  if (is.na(sig) || sig == 0) return(list(Z = x, alerte = rep(FALSE, length(x))))
  Z   <- numeric(length(x)); Z[1] <- mu
  for (i in 2:length(x)) Z[i] <- lambda * x[i] + (1 - lambda) * Z[i - 1]
  ucl <- mu + L * sig * sqrt(lambda / (2 - lambda))
  list(Z = Z, UCL = ucl, alerte = Z > ucl)
}

#' Canal épidémique OMS (méthode Maguiña-PAHO)
#' Calcule Q1, médiane, Q3 des données historiques par semaine épidémique
canal_epidemique <- function(df, var = "cas_confirmes",
                              n_annees = 5L) {
  if (nrow(df) == 0) return(tibble::tibble())
  df <- df |>
    dplyr::mutate(
      annee      = lubridate::year(date),
      semaine    = lubridate::isoweek(date)
    ) |>
    dplyr::group_by(annee, semaine) |>
    dplyr::summarise(valeur = sum(.data[[var]], na.rm = TRUE), .groups = "drop")

  annee_max <- max(df$annee)
  hist_df   <- df |> dplyr::filter(annee < annee_max,
                                    annee >= annee_max - n_annees)
  current   <- df |> dplyr::filter(annee == annee_max)

  canal <- hist_df |>
    dplyr::group_by(semaine) |>
    dplyr::summarise(
      q1     = quantile(valeur, 0.25, na.rm = TRUE),
      median = median(valeur, na.rm = TRUE),
      q3     = quantile(valeur, 0.75, na.rm = TRUE),
      max_h  = max(valeur, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::left_join(current |> dplyr::rename(actuel = valeur), by = "semaine") |>
    dplyr::mutate(
      zone = dplyr::case_when(
        is.na(actuel)       ~ "Inconnu",
        actuel > max_h      ~ "Épidémie",
        actuel > q3         ~ "Alerte",
        actuel > median     ~ "Sécurité",
        TRUE                ~ "Normal"
      )
    )
  canal
}

#' Algorithme de Farrington simplifié (ECDC/OMS)
#' Modèle binomial négatif sur données historiques + PI 95%
farrington <- function(df, var = "cas_confirmes",
                        n_annees = 5L, semaines_ref = 3L) {
  if (nrow(df) == 0) return(tibble::tibble())
  df <- df |>
    dplyr::mutate(
      annee   = lubridate::year(date),
      semaine = lubridate::isoweek(date)
    ) |>
    dplyr::group_by(annee, semaine) |>
    dplyr::summarise(valeur = sum(.data[[var]], na.rm = TRUE),
                     .groups = "drop") |>
    dplyr::arrange(annee, semaine)

  annee_max   <- max(df$annee)
  semaines_curr <- df |>
    dplyr::filter(annee == annee_max) |>
    dplyr::pull(semaine) |>
    unique() |>
    sort()

  resultats <- lapply(semaines_curr, function(s) {
    sem_ref <- seq(s - semaines_ref, s + semaines_ref)
    hist <- df |>
      dplyr::filter(
        annee  <  annee_max,
        annee  >= annee_max - n_annees,
        semaine %in% sem_ref
      )
    obs <- df |>
      dplyr::filter(annee == annee_max, semaine == s) |>
      dplyr::pull(valeur)
    obs <- if (length(obs) == 0) 0L else obs[1]

    if (nrow(hist) < 3) return(NULL)

    mu_h  <- mean(hist$valeur, na.rm = TRUE)
    sig_h <- sd(hist$valeur,   na.rm = TRUE)
    sig_h <- if (is.na(sig_h) || sig_h == 0) mu_h * 0.5 else sig_h

    seuil <- mu_h + 1.645 * sig_h   # IC unilatéral 95%

    list(
      semaine  = s,
      observes = obs,
      attendus = round(mu_h, 1),
      seuil    = round(seuil, 1),
      alerte   = obs > seuil
    )
  })
  resultats <- resultats[!vapply(resultats, is.null, logical(1))]
  if (length(resultats) == 0) return(tibble::tibble())
  dplyr::bind_rows(resultats)
}


# ===========================================================================
# UI
# ===========================================================================

#' UI du module Épidémiologie Avancée
#' @param id Namespace
#' @export
mod_epidemio_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    # ── Bandeau de filtres ─────────────────────────────────────────────────
    shiny::fluidRow(
      shiny::column(12,
        bs4Dash::bs4Card(
          status = "primary", solidHeader = FALSE, width = 12,
          collapsible = TRUE, collapsed = FALSE,

          shiny::fluidRow(
            shiny::column(3,
              shiny::dateRangeInput(
                ns("dates"),
                shiny::tagList(shiny::icon("calendar"), " Période"),
                start = Sys.Date() - 730,
                end   = Sys.Date(),
                language = "fr"
              )
            ),
            shiny::column(3,
              shinyWidgets::pickerInput(
                ns("district"),
                shiny::tagList(shiny::icon("map-pin"), " District / Zone"),
                choices  = c("Tous les districts" = ""),
                multiple = TRUE,
                options  = shinyWidgets::pickerOptions(
                  actionsBox = TRUE, liveSearch = TRUE,
                  selectedTextFormat = "count > 2",
                  noneSelectedText   = "Tous"
                )
              )
            ),
            shiny::column(2,
              shinyWidgets::pickerInput(
                ns("granularite"),
                shiny::tagList(shiny::icon("clock"), " Granularité"),
                choices  = c("Journalier" = "day", "Hebdomadaire" = "week",
                             "Bimensuel" = "biweek", "Mensuel" = "month"),
                selected = "week"
              )
            ),
            shiny::column(2,
              shinyWidgets::pickerInput(
                ns("variable"),
                shiny::tagList(shiny::icon("vials"), " Indicateur"),
                choices = c(
                  "Cas confirmés"    = "cas_confirmes",
                  "Cas testés"       = "cas_testes",
                  "Décès"            = "deces",
                  "Hospitalisés"     = "cas_hospitalises",
                  "TPR (%)"          = "tpr"
                ),
                selected = "cas_confirmes"
              )
            ),
            shiny::column(2,
              shiny::br(),
              shiny::actionButton(
                ns("btn_analyser"),
                shiny::tagList(shiny::icon("play"), " Analyser"),
                class = "btn-primary btn-block"
              )
            )
          )
        )
      )
    ),

    # ── Onglets principaux ─────────────────────────────────────────────────
    bs4Dash::bs4TabCard(
      id = ns("tabs_epidemio"), width = 12,
      title = shiny::tagList(shiny::icon("disease"),
                              " Analyse Épidémiologique"),
      status = "danger", solidHeader = TRUE,

      # ── Tab 1 : Courbe épidémique ──────────────────────────────────────
      shiny::tabPanel(
        title = shiny::tagList(shiny::icon("chart-bar"), " Courbe épidémique"),

        shiny::fluidRow(
          shiny::column(9,
            bs4Dash::bs4Card(
              title = "Courbe épidémique (standard OMS)", status = "danger",
              solidHeader = TRUE, width = 12,
              shiny::div(
                class = "d-flex justify-content-between mb-2",
                shinyWidgets::radioGroupButtons(
                  ns("epi_fill"),
                  label = NULL,
                  choices = c("Région" = "region_nom",
                              "Sexe" = "sexe",
                              "Âge" = "age_groupe",
                              "Espèce" = "espece_plasmodium",
                              "Aucun" = "none"),
                  selected = "none", size = "sm",
                  status = "outline-danger"
                ),
                shiny::downloadButton(ns("dl_epi_curve"),
                  "PNG", class = "btn-sm btn-outline-danger")
              ),
              plotly::plotlyOutput(ns("plot_epi_curve"), height = "420px")
            )
          ),
          shiny::column(3,
            bs4Dash::bs4Card(
              title = "Statistiques", status = "info",
              solidHeader = TRUE, width = 12,
              shiny::uiOutput(ns("kpi_epidemio"))
            )
          )
        )
      ),

      # ── Tab 2 : Canal épidémique OMS ──────────────────────────────────
      shiny::tabPanel(
        title = shiny::tagList(shiny::icon("layer-group"),
                               " Canal épidémique"),

        shiny::fluidRow(
          shiny::column(9,
            bs4Dash::bs4Card(
              title = "Canal épidémique — Méthode PAHO/OMS",
              status = "warning", solidHeader = TRUE, width = 12,
              shiny::p(
                class = "text-muted small",
                "Zone verte = Normal (< Q1-Q2) | Zone jaune = Sécurité (Q2-Q3)",
                " | Zone orange = Alerte (Q3-max) | Zone rouge = Épidémie (> max historique)"
              ),
              plotly::plotlyOutput(ns("plot_canal"), height = "400px")
            )
          ),
          shiny::column(3,
            bs4Dash::bs4Card(
              title = "Paramètres", status = "primary",
              solidHeader = TRUE, width = 12,
              shiny::sliderInput(ns("canal_annees"),
                "Années de référence", 2, 10, 5, step = 1),
              shiny::hr(),
              shiny::uiOutput(ns("canal_interpretation"))
            )
          )
        )
      ),

      # ── Tab 3 : Nombre de reproduction Rt ─────────────────────────────
      shiny::tabPanel(
        title = shiny::tagList(shiny::icon("wave-square"), " Rt"),

        shiny::fluidRow(
          shiny::column(9,
            bs4Dash::bs4Card(
              title = "Nombre de reproduction effectif Rt (Cori et al. 2013)",
              status = "success", solidHeader = TRUE, width = 12,
              shiny::div(
                class = "alert alert-light border small",
                shiny::icon("info-circle"),
                " Rt > 1 → épidémie en expansion | Rt < 1 → épidémie en déclin",
                " | Rt = 1 → situation endémique stable"
              ),
              plotly::plotlyOutput(ns("plot_rt"), height = "400px")
            )
          ),
          shiny::column(3,
            bs4Dash::bs4Card(
              title = "Paramètres SI", status = "success",
              solidHeader = TRUE, width = 12,
              shiny::numericInput(ns("si_mean"), "Intervalle sériel moyen (j)",
                                  11.0, min = 1, max = 30, step = 0.5),
              shiny::numericInput(ns("si_sd"),   "Écart-type IS (j)",
                                  4.0, min = 0.5, max = 15, step = 0.5),
              shiny::sliderInput(ns("rt_window"), "Fenêtre glissante (j)",
                                 3, 21, 7, step = 1),
              shiny::hr(),
              shiny::uiOutput(ns("rt_summary"))
            )
          )
        )
      ),

      # ── Tab 4 : Détection CUSUM / Farrington ──────────────────────────
      shiny::tabPanel(
        title = shiny::tagList(shiny::icon("bell"), " Détection épidémique"),

        shiny::fluidRow(
          shiny::column(6,
            bs4Dash::bs4Card(
              title = "CUSUM — Contrôle statistique de processus",
              status = "danger", solidHeader = TRUE, width = 12,
              plotly::plotlyOutput(ns("plot_cusum"), height = "320px")
            )
          ),
          shiny::column(6,
            bs4Dash::bs4Card(
              title = "Algorithme de Farrington (OMS/ECDC)",
              status = "warning", solidHeader = TRUE, width = 12,
              plotly::plotlyOutput(ns("plot_farrington"), height = "320px")
            )
          )
        ),
        shiny::fluidRow(
          shiny::column(12,
            bs4Dash::bs4Card(
              title = shiny::tagList(shiny::icon("table"),
                " Tableau des alertes détectées"),
              status = "secondary", solidHeader = FALSE, width = 12,
              DT::DTOutput(ns("table_alertes_detect"))
            )
          )
        )
      ),

      # ── Tab 5 : Taux & CFR ────────────────────────────────────────────
      shiny::tabPanel(
        title = shiny::tagList(shiny::icon("percentage"), " Taux & CFR"),

        shiny::fluidRow(
          shiny::column(3, bs4Dash::bs4ValueBoxOutput(ns("vb_ta"),  12)),
          shiny::column(3, bs4Dash::bs4ValueBoxOutput(ns("vb_cfr"), 12)),
          shiny::column(3, bs4Dash::bs4ValueBoxOutput(ns("vb_tpr"), 12)),
          shiny::column(3, bs4Dash::bs4ValueBoxOutput(ns("vb_hop"), 12))
        ),
        shiny::fluidRow(
          shiny::column(6,
            bs4Dash::bs4Card(
              title = "Taux d'attaque par district",
              status = "primary", solidHeader = TRUE, width = 12,
              plotly::plotlyOutput(ns("plot_ta"), height = "380px")
            )
          ),
          shiny::column(6,
            bs4Dash::bs4Card(
              title = "Létalité (CFR) par groupe d'âge",
              status = "danger", solidHeader = TRUE, width = 12,
              plotly::plotlyOutput(ns("plot_cfr"), height = "380px")
            )
          )
        )
      ),

      # ── Tab 6 : Interprétation automatique ────────────────────────────
      shiny::tabPanel(
        title = shiny::tagList(shiny::icon("comment-medical"),
                               " Interprétation"),
        shiny::uiOutput(ns("interpretation_auto"))
      )
    )
  )
}


# ===========================================================================
# SERVER
# ===========================================================================

#' Serveur du module Épidémiologie Avancée
#' @param id Namespace
#' @param df Reactive — tibble de cas
#' @param rv_global ReactiveValues global
#' @export
mod_epidemio_server <- function(id, df, rv_global) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── Mise à jour des choix de district ─────────────────────────────────
    shiny::observe({
      d <- df()
      shiny::req(nrow(d) > 0)
      dists <- sort(unique(d$district_nom))
      shinyWidgets::updatePickerInput(
        session, "district",
        choices  = c("Tous" = "", setNames(dists, dists)),
        selected = ""
      )
    })

    # ── Données filtrées ──────────────────────────────────────────────────
    df_filtered <- shiny::eventReactive(
      list(input$btn_analyser, df(), input$dates),
      {
        d <- df()
        shiny::req(nrow(d) > 0)
        # input$dates peut être NULL au premier flush (dateRangeInput pas
        # encore initialisé) : sans req, dplyr::filter(date >= NULL) plante
        # en boucle infinie à chaque invalidation.
        shiny::req(input$dates, length(input$dates) == 2L)

        d <- d |>
          dplyr::filter(
            date >= input$dates[1],
            date <= input$dates[2]
          )

        dists <- input$district[nzchar(input$district)]
        if (length(dists) > 0) {
          d <- d |> dplyr::filter(district_nom %in% dists)
        }
        d
      },
      ignoreNULL = FALSE
    )

    # ── Incidence agrégée (série temporelle) — calcul async ─────────────
    # Le calcul est déporté dans un worker future_promise pour ne pas
    # bloquer le thread principal (le websocket reste vivant).
    incidence_series <- shiny::reactiveVal(NULL)
    epi_computing <- shiny::reactiveVal(FALSE)

    shiny::observe({
      # Calcul à la demande : ne calcule que si l'onglet a été visité
      if (!"epidemio" %in% rv_global$visited_tabs) return()
      d <- df_filtered()
      if (is.null(d) || nrow(d) == 0) return()
      if (epi_computing()) return()

      var <- input$variable %||% "cas_confirmes"
      gran <- input$granularite %||% "week"

      epi_computing(TRUE)
      promises::future_promise({
        d |>
          dplyr::mutate(
            periode = dplyr::case_when(
              gran == "day"    ~ date,
              gran == "week"   ~ lubridate::floor_date(date, "week",
                                  week_start = 1),
              gran == "biweek" ~ lubridate::floor_date(date, "2 weeks"),
              gran == "month"  ~ lubridate::floor_date(date, "month"),
              TRUE             ~ lubridate::floor_date(date, "week",
                                  week_start = 1)
            )
          ) |>
          dplyr::group_by(periode) |>
          dplyr::summarise(
            valeur            = if (var == "tpr") mean(tpr, na.rm = TRUE)
                                else sum(.data[[var]], na.rm = TRUE),
            cas_confirmes     = sum(cas_confirmes,    na.rm = TRUE),
            cas_testes        = sum(cas_testes,       na.rm = TRUE),
            deces             = sum(deces,            na.rm = TRUE),
            cas_hospitalises  = sum(cas_hospitalises, na.rm = TRUE),
            .groups           = "drop"
          ) |>
          dplyr::arrange(periode)
      }, seed = TRUE) |>
      promises::then(
        onFulfilled = promises_sans_risque(function(res) {
          incidence_series(res)
          epi_computing(FALSE)
        }),
        onRejected = promises_sans_risque(function(e) {
          epi_computing(FALSE)
          logger::log_error("[EPI] incidence_series : {conditionMessage(e)}")
        })
      )
    })

    # ==================================================================
    # COURBE ÉPIDÉMIQUE
    # ==================================================================
    output$plot_epi_curve <- plotly::renderPlotly({
      d    <- df_filtered()
      shiny::req(nrow(d) > 0)
      var  <- input$variable %||% "cas_confirmes"
      gran <- input$granularite %||% "week"
      fill <- input$epi_fill %||% "none"

      serie <- incidence_series()
      shiny::req(serie, nrow(serie) > 0)

      if (fill == "none") {
        plotly::plot_ly(
          serie, x = ~periode, y = ~valeur,
          type   = "bar",
          marker = list(color = "#c0392b", line = list(width = 0.5,
                                                        color = "white")),
          name   = var,
          hovertemplate = "<b>%{x}</b><br>%{y:,}<extra></extra>"
        ) |>
          plotly::layout(
            xaxis      = list(title = ""),
            yaxis      = list(title = gsub("_", " ", var)),
            bargap     = 0.1,
            hovermode  = "x unified"
          )
      } else {
        # Stratifié par variable de remplissage
        d_agg <- d |>
          dplyr::mutate(
            periode = dplyr::case_when(
              gran == "week"  ~ lubridate::floor_date(date, "week",
                                week_start = 1),
              gran == "month" ~ lubridate::floor_date(date, "month"),
              TRUE            ~ lubridate::floor_date(date, "week",
                                week_start = 1)
            )
          ) |>
          dplyr::group_by(periode, strate = .data[[fill]]) |>
          dplyr::summarise(
            valeur = if (var == "tpr") mean(tpr, na.rm = TRUE)
                     else sum(.data[[var]], na.rm = TRUE),
            .groups = "drop"
          )

        strates <- unique(d_agg$strate)
        couleurs <- grDevices::colorRampPalette(
          c("#e74c3c","#e67e22","#f1c40f","#2ecc71","#3498db","#9b59b6")
        )(length(strates))

        p <- plotly::plot_ly()
        for (i in seq_along(strates)) {
          ds <- d_agg |> dplyr::filter(strate == strates[i])
          p <- p |> plotly::add_bars(
            data = ds, x = ~periode, y = ~valeur,
            name   = strates[i],
            marker = list(color = couleurs[i]),
            hovertemplate = paste0(strates[i], ": %{y:,}<extra></extra>")
          )
        }
        p |> plotly::layout(
          barmode   = "stack",
          xaxis     = list(title = ""),
          yaxis     = list(title = gsub("_", " ", var)),
          hovermode = "x unified"
        )
      }
    })

    # KPIs Épidémiologie
    output$kpi_epidemio <- shiny::renderUI({
      d <- df_filtered()
      shiny::req(nrow(d) > 0)
      s <- incidence_series()
      shiny::req(s, nrow(s) > 0)
      peak <- s |> dplyr::slice_max(valeur, n = 1, with_ties = FALSE)

      shiny::tagList(
        shiny::div(class = "info-box bg-danger",
          shiny::div(class = "info-box-icon",
            shiny::icon("viruses")),
          shiny::div(class = "info-box-content",
            shiny::span(class = "info-box-number",
              scales::comma(sum(d$cas_confirmes, na.rm = TRUE))),
            shiny::span(class = "info-box-text", "Cas totaux")
          )
        ),
        shiny::div(class = "info-box bg-warning",
          shiny::div(class = "info-box-icon",
            shiny::icon("skull-crossbones")),
          shiny::div(class = "info-box-content",
            shiny::span(class = "info-box-number",
              scales::comma(sum(d$deces, na.rm = TRUE))),
            shiny::span(class = "info-box-text", "Décès")
          )
        ),
        shiny::div(class = "info-box bg-success",
          shiny::div(class = "info-box-icon",
            shiny::icon("calendar-week")),
          shiny::div(class = "info-box-content",
            shiny::span(class = "info-box-number",
              if (nrow(peak) > 0) scales::comma(peak$valeur[1]) else "—"),
            shiny::span(class = "info-box-text",
              if (nrow(peak) > 0)
                paste("Pic :", format(peak$periode[1], "%d/%m/%Y"))
              else "Pic")
          )
        ),
        shiny::div(class = "info-box bg-info",
          shiny::div(class = "info-box-icon",
            shiny::icon("percent")),
          shiny::div(class = "info-box-content",
            shiny::span(class = "info-box-number",
              paste0(round(mean(d$tpr, na.rm = TRUE) * 100, 1), "%")),
            shiny::span(class = "info-box-text", "TPR moyen")
          )
        )
      )
    })

    # ==================================================================
    # CANAL ÉPIDÉMIQUE
    # ==================================================================
    output$plot_canal <- plotly::renderPlotly({
      d <- df_filtered()
      shiny::req(nrow(d) > 0)
      var <- input$variable %||% "cas_confirmes"
      if (var == "tpr") var <- "cas_confirmes"  # Canal uniquement pour les cas

      canal <- canal_epidemique(d, var, n_annees = input$canal_annees)
      shiny::req(nrow(canal) > 0)

      plotly::plot_ly(canal, x = ~semaine) |>
        # Zone normale (< Q1)
        plotly::add_ribbons(
          ymin = 0, ymax = ~q1,
          fillcolor = "rgba(46,204,113,0.25)",
          line = list(color = "transparent"),
          name = "Normal", showlegend = TRUE
        ) |>
        # Zone sécurité (Q1 – médiane)
        plotly::add_ribbons(
          ymin = ~q1, ymax = ~median,
          fillcolor = "rgba(241,196,15,0.25)",
          line = list(color = "transparent"),
          name = "Sécurité", showlegend = TRUE
        ) |>
        # Zone alerte (médiane – Q3)
        plotly::add_ribbons(
          ymin = ~median, ymax = ~q3,
          fillcolor = "rgba(230,126,34,0.35)",
          line = list(color = "transparent"),
          name = "Alerte", showlegend = TRUE
        ) |>
        # Zone épidémique (Q3 – max)
        plotly::add_ribbons(
          ymin = ~q3, ymax = ~max_h,
          fillcolor = "rgba(192,57,43,0.35)",
          line = list(color = "transparent"),
          name = "Épidémie", showlegend = TRUE
        ) |>
        # Courbe actuelle
        plotly::add_lines(
          y    = ~actuel,
          line = list(color = "#2c3e50", width = 2.5),
          name = paste("Année", max(lubridate::year(d$date))),
          hovertemplate = "Sem %{x}: %{y:,}<extra></extra>"
        ) |>
        plotly::layout(
          xaxis     = list(title = "Semaine épidémique"),
          yaxis     = list(title = gsub("_", " ", var)),
          hovermode = "x unified",
          legend    = list(orientation = "h", y = -0.2)
        )
    })

    output$canal_interpretation <- shiny::renderUI({
      d <- df_filtered()
      shiny::req(nrow(d) > 0)
      canal <- canal_epidemique(d, "cas_confirmes", input$canal_annees)
      shiny::req(nrow(canal) > 0)

      n_ep  <- sum(canal$zone == "Épidémie", na.rm = TRUE)
      n_al  <- sum(canal$zone == "Alerte",   na.rm = TRUE)

      couleur <- if (n_ep > 0) "danger" else if (n_al > 0) "warning" else "success"
      msg     <- if (n_ep > 0)
        paste0("🔴 ÉPIDÉMIE détectée sur ", n_ep, " semaine(s)")
      else if (n_al > 0)
        paste0("🟡 ALERTE sur ", n_al, " semaine(s)")
      else
        "🟢 Situation dans le corridor normal"

      shiny::div(
        class = glue::glue("alert alert-{couleur}"),
        shiny::strong(msg)
      )
    })

    # ==================================================================
    # NOMBRE DE REPRODUCTION Rt
    # ==================================================================
    rt_data <- shiny::reactive({
      s <- incidence_series()
      shiny::req(s, nrow(s) > 0)
      shiny::req(nrow(s) >= 10)
      I <- s$valeur
      I[is.na(I)] <- 0

      rt <- estimer_rt(
        I,
        window  = input$rt_window  %||% 7L,
        mean_si = input$si_mean    %||% 11.0,
        sd_si   = input$si_sd      %||% 4.0
      )
      shiny::req(nrow(rt) > 0)

      rt$date <- s$periode[rt$t_end]
      rt
    })

    output$plot_rt <- plotly::renderPlotly({
      rt <- rt_data()
      shiny::req(nrow(rt) > 0)

      # Couleur selon Rt > 1
      rt$color <- ifelse(rt$Rt_mean > 1, "#e74c3c", "#1C9950")

      plotly::plot_ly(rt, x = ~date) |>
        # IC 95%
        plotly::add_ribbons(
          ymin = ~Rt_lower, ymax = ~Rt_upper,
          fillcolor = "rgba(52,152,219,0.2)",
          line = list(color = "transparent"),
          name = "IC 95%"
        ) |>
        # Ligne Rt
        plotly::add_lines(
          y    = ~Rt_mean,
          line = list(color = "#2980b9", width = 2),
          name = "Rt",
          hovertemplate = paste0(
            "<b>%{x}</b><br>",
            "Rt = %{y:.2f}<extra></extra>"
          )
        ) |>
        # Ligne de référence Rt = 1
        plotly::add_lines(
          x    = range(rt$date),
          y    = c(1, 1),
          line = list(color = "#e74c3c", dash = "dash", width = 1.5),
          name = "Rt = 1",
          hoverinfo = "skip"
        ) |>
        plotly::layout(
          xaxis     = list(title = ""),
          yaxis     = list(title = "Rt", rangemode = "tozero"),
          hovermode = "x unified",
          legend    = list(orientation = "h", y = -0.2)
        )
    })

    output$rt_summary <- shiny::renderUI({
      rt <- rt_data()
      shiny::req(nrow(rt) > 0)
      rt_last  <- tail(rt, 1)
      rt_val   <- round(rt_last$Rt_mean, 2)
      rt_lo    <- round(rt_last$Rt_lower, 2)
      rt_hi    <- round(rt_last$Rt_upper, 2)
      couleur  <- if (rt_val > 1.5) "danger" else
                  if (rt_val > 1)   "warning" else "success"
      phrase   <- if (rt_val > 1)   "Épidémie en expansion"
                  else if (rt_val > 0.9) "Situation stable"
                  else "Épidémie en déclin"

      shiny::tagList(
        shiny::div(
          class = glue::glue("alert alert-{couleur}"),
          shiny::h4(paste0("Rt = ", rt_val)),
          shiny::p(paste0("IC 95% [", rt_lo, " – ", rt_hi, "]")),
          shiny::strong(phrase)
        ),
        shiny::div(
          class = "text-muted small",
          shiny::icon("info-circle"),
          " Méthode : Cori et al., Am. J. Epidemiol. (2013)"
        )
      )
    })

    # ==================================================================
    # DÉTECTION CUSUM & FARRINGTON
    # ==================================================================
    output$plot_cusum <- plotly::renderPlotly({
      s <- incidence_series()
      shiny::req(s, nrow(s) > 0)
      shiny::req(nrow(s) >= 10)
      I  <- s$valeur; I[is.na(I)] <- 0
      cs <- cusum(I)

      df_c <- data.frame(
        date   = s$periode,
        valeur = cs$C,
        alerte = cs$alerte
      )

      plotly::plot_ly(df_c, x = ~date) |>
        plotly::add_lines(
          y    = ~valeur,
          line = list(color = "#2980b9", width = 1.8),
          name = "C+",
          hovertemplate = "%{x}: C+ = %{y:.1f}<extra></extra>"
        ) |>
        plotly::add_lines(
          x    = range(df_c$date),
          y    = c(cs$h, cs$h),
          line = list(color = "#e74c3c", dash = "dash"),
          name = "Seuil h=5"
        ) |>
        plotly::add_markers(
          data = df_c |> dplyr::filter(alerte),
          x = ~date, y = ~valeur,
          marker = list(color = "#e74c3c", size = 8, symbol = "x"),
          name = "Alerte"
        ) |>
        plotly::layout(
          xaxis = list(title = ""),
          yaxis = list(title = "Score CUSUM"),
          hovermode = "x unified"
        )
    })

    output$plot_farrington <- plotly::renderPlotly({
      d <- df_filtered()
      shiny::req(nrow(d) > 0)
      var <- input$variable %||% "cas_confirmes"
      if (var == "tpr") var <- "cas_confirmes"

      far <- farrington(d, var)
      shiny::req(nrow(far) > 0)

      plotly::plot_ly(far, x = ~semaine) |>
        plotly::add_lines(
          y    = ~seuil,
          line = list(color = "#e74c3c", dash = "dash", width = 1.5),
          name = "Seuil Farrington (95%)"
        ) |>
        plotly::add_lines(
          y    = ~attendus,
          line = list(color = "#1C9950", width = 1.5),
          name = "Attendus"
        ) |>
        plotly::add_markers(
          y      = ~observes,
          marker = list(
            color  = ifelse(far$alerte, "#e74c3c", "#2980b9"),
            size   = 8
          ),
          name   = "Observés",
          hovertemplate = "Sem %{x}: %{y:,}<extra></extra>"
        ) |>
        plotly::layout(
          xaxis = list(title = "Semaine épidémique"),
          yaxis = list(title = gsub("_", " ", var)),
          hovermode = "x unified"
        )
    })

    output$table_alertes_detect <- DT::renderDT({
      d    <- df_filtered()
      var  <- input$variable %||% "cas_confirmes"
      if (var == "tpr") var <- "cas_confirmes"

      far   <- if (nrow(d) > 0) farrington(d, var) else tibble::tibble()
      s     <- incidence_series()
      shiny::req(s, nrow(s) > 0)
      I     <- if (nrow(s) >= 10) s$valeur else numeric(0)
      I[is.na(I)] <- 0
      cs    <- if (length(I) >= 10) cusum(I) else list(alerte = rep(FALSE, nrow(s)))

      alertes_far <- if (nrow(far) > 0) {
        far |>
          dplyr::filter(alerte) |>
          dplyr::transmute(
            Methode    = "Farrington",
            Semaine    = semaine,
            Observes   = observes,
            Attendus   = attendus,
            Seuil      = seuil
          )
      } else tibble::tibble()

      alertes_cusum <- if (length(cs$alerte) > 0 && any(cs$alerte, na.rm = TRUE)) {
        tibble::tibble(
          Methode  = "CUSUM",
          Semaine  = lubridate::isoweek(s$periode[cs$alerte]),
          Observes = s$valeur[cs$alerte],
          Attendus = NA_real_,
          Seuil    = cs$h
        )
      } else tibble::tibble()

      tout <- dplyr::bind_rows(alertes_far, alertes_cusum)
      if (nrow(tout) == 0) tout <- data.frame(
        Message = "Aucune alerte détectée sur la période.")

      DT::datatable(tout,
        options = list(pageLength = 10, scrollX = TRUE),
        rownames = FALSE
      ) |>
        DT::formatStyle(
          "Methode",
          backgroundColor = DT::styleEqual(
            c("Farrington", "CUSUM"),
            c("#fff3cd", "#f8d7da")
          )
        )
    })

    # ==================================================================
    # TAUX D'ATTAQUE & CFR
    # ==================================================================
    output$vb_ta <- bs4Dash::renderbs4ValueBox({
      d <- df_filtered()
      shiny::req(nrow(d) > 0)
      pop <- sum(d$population_totale, na.rm = TRUE)
      pop <- if (pop == 0) NA_real_ else pop
      ta  <- if (!is.na(pop) && pop > 0)
        round(sum(d$cas_confirmes, na.rm = TRUE) / pop * 1000, 2)
      else NA_real_

      bs4Dash::bs4ValueBox(
        value    = if (!is.na(ta)) paste0(ta, " ‰") else "N/D",
        subtitle = "Taux d'attaque (/1 000 hab.)",
        icon     = shiny::icon("viruses"),
        color    = if (!is.na(ta) && ta > 5) "danger" else "success"
      )
    })

    output$vb_cfr <- bs4Dash::renderbs4ValueBox({
      d <- df_filtered()
      shiny::req(nrow(d) > 0)
      cas   <- sum(d$cas_confirmes, na.rm = TRUE)
      deces <- sum(d$deces,         na.rm = TRUE)
      cfr   <- if (cas > 0) round(deces / cas * 100, 2) else NA_real_

      bs4Dash::bs4ValueBox(
        value    = if (!is.na(cfr)) paste0(cfr, "%") else "N/D",
        subtitle = "Létalité (CFR)",
        icon     = shiny::icon("skull-crossbones"),
        color    = if (!is.na(cfr) && cfr > 1) "danger" else "success"
      )
    })

    output$vb_tpr <- bs4Dash::renderbs4ValueBox({
      d <- df_filtered()
      shiny::req(nrow(d) > 0)
      tpr <- round(mean(d$tpr, na.rm = TRUE) * 100, 1)
      bs4Dash::bs4ValueBox(
        value    = paste0(tpr, "%"),
        subtitle = "TPR moyen",
        icon     = shiny::icon("vial"),
        color    = if (tpr > 40) "danger" else if (tpr > 15) "warning" else "success"
      )
    })

    output$vb_hop <- bs4Dash::renderbs4ValueBox({
      d <- df_filtered()
      shiny::req(nrow(d) > 0)
      cas <- sum(d$cas_confirmes,    na.rm = TRUE)
      hop <- sum(d$cas_hospitalises, na.rm = TRUE)
      pct <- if (cas > 0) round(hop / cas * 100, 1) else NA_real_

      bs4Dash::bs4ValueBox(
        value    = if (!is.na(pct)) paste0(pct, "%") else "N/D",
        subtitle = "Taux d'hospitalisation",
        icon     = shiny::icon("hospital"),
        color    = "info"
      )
    })

    output$plot_ta <- plotly::renderPlotly({
      d <- df_filtered()
      shiny::req(nrow(d) > 0)

      ta_dist <- d |>
        dplyr::group_by(district_nom) |>
        dplyr::summarise(
          cas = sum(cas_confirmes,    na.rm = TRUE),
          pop = dplyr::first(population_totale),
          .groups = "drop"
        ) |>
        dplyr::filter(!is.na(pop), pop > 0) |>
        dplyr::mutate(
          ta = cas / pop * 1000,
          couleur = dplyr::case_when(
            ta > 10 ~ "#e74c3c",
            ta > 5  ~ "#e67e22",
            TRUE    ~ "#1C9950"
          )
        ) |>
        dplyr::arrange(dplyr::desc(ta))

      plotly::plot_ly(
        ta_dist,
        y    = ~reorder(district_nom, ta),
        x    = ~ta,
        type = "bar",
        orientation = "h",
        marker = list(color = ~couleur),
        hovertemplate = "<b>%{y}</b><br>TA : %{x:.1f} ‰<extra></extra>"
      ) |>
        plotly::layout(
          xaxis = list(title = "Taux d'attaque (‰)"),
          yaxis = list(title = "")
        )
    })

    output$plot_cfr <- plotly::renderPlotly({
      d <- df_filtered()
      shiny::req(nrow(d) > 0)

      cfr_age <- d |>
        dplyr::group_by(age_groupe) |>
        dplyr::summarise(
          cas   = sum(cas_confirmes, na.rm = TRUE),
          deces = sum(deces,         na.rm = TRUE),
          .groups = "drop"
        ) |>
        dplyr::filter(cas > 0) |>
        dplyr::mutate(
          cfr = deces / cas * 100,
          ordre = dplyr::case_when(
            age_groupe == "0-4"   ~ 1,
            age_groupe == "5-14"  ~ 2,
            age_groupe == "15-24" ~ 3,
            age_groupe == "25-49" ~ 4,
            age_groupe == "50+"   ~ 5,
            TRUE ~ 6
          )
        ) |>
        dplyr::arrange(ordre)

      plotly::plot_ly(
        cfr_age,
        x    = ~age_groupe,
        y    = ~cfr,
        type = "bar",
        marker = list(color = "#c0392b"),
        hovertemplate = "<b>%{x}</b><br>CFR : %{y:.2f}%<extra></extra>"
      ) |>
        plotly::layout(
          xaxis = list(title = "Groupe d'âge", categoryorder = "array",
                       categoryarray = cfr_age$age_groupe),
          yaxis = list(title = "Létalité (%)")
        )
    })

    # ==================================================================
    # INTERPRÉTATION AUTOMATIQUE
    # ==================================================================
    output$interpretation_auto <- shiny::renderUI({
      d   <- df_filtered()
      shiny::req(nrow(d) > 0)
      rt  <- tryCatch(rt_data(), error = function(e) NULL)
      far <- tryCatch(farrington(d, "cas_confirmes"), error = function(e) NULL)

      # ── Indicateurs clés ────────────────────────────────────────────
      total_cas  <- sum(d$cas_confirmes, na.rm = TRUE)
      total_dec  <- sum(d$deces,         na.rm = TRUE)
      cfr        <- if (total_cas > 0) round(total_dec / total_cas * 100, 2) else NA
      tpr_moy    <- round(mean(d$tpr, na.rm = TRUE) * 100, 1)
      n_dist     <- dplyr::n_distinct(d$district_id)
      rt_val     <- if (!is.null(rt) && nrow(rt) > 0) round(tail(rt$Rt_mean, 1), 2) else NA
      n_far_al   <- if (!is.null(far) && nrow(far) > 0) sum(far$alerte, na.rm = TRUE) else 0

      # ── Classification OMS ──────────────────────────────────────────
      statut_oms <- dplyr::case_when(
        tpr_moy > 40               ~ "🔴 TRANSMISSION INTENSE (TPR > 40%)",
        tpr_moy > 15               ~ "🟠 TRANSMISSION MODÉRÉE-ÉLEVÉE",
        tpr_moy > 5                ~ "🟡 TRANSMISSION MODÉRÉE",
        TRUE                       ~ "🟢 TRANSMISSION FAIBLE (TPR < 5%)"
      )

      phase_rt <- if (!is.na(rt_val)) {
        dplyr::case_when(
          rt_val > 2   ~ "🔴 Phase d'accélération rapide (Rt > 2)",
          rt_val > 1   ~ "🟠 Phase de croissance (Rt > 1)",
          rt_val > 0.9 ~ "🟡 Phase de plateau (Rt ≈ 1)",
          TRUE         ~ "🟢 Phase de déclin (Rt < 1)"
        )
      } else "⚫ Rt non calculé (données insuffisantes)"

      shiny::tagList(
        shiny::fluidRow(
          shiny::column(12,
            bs4Dash::bs4Card(
              title = shiny::tagList(
                shiny::icon("comment-medical"),
                " Synthèse épidémiologique automatique"
              ),
              status = "primary", solidHeader = TRUE, width = 12,

              shiny::h4("Situation épidémiologique"),
              shiny::tags$ul(
                shiny::tags$li(shiny::strong("Statut OMS : "), statut_oms),
                shiny::tags$li(shiny::strong("Phase Rt : "), phase_rt),
                shiny::tags$li(
                  shiny::strong("Cas confirmés : "),
                  scales::comma(total_cas), " cas sur ",
                  n_dist, " district(s)"
                ),
                shiny::tags$li(
                  shiny::strong("Létalité (CFR) : "),
                  if (!is.na(cfr)) paste0(cfr, "%") else "N/D",
                  if (!is.na(cfr) && cfr > 1)
                    shiny::span(class = "badge badge-danger ml-2",
                                "ÉLEVÉE") else ""
                ),
                shiny::tags$li(
                  shiny::strong("TPR moyen : "), paste0(tpr_moy, "%"),
                  shiny::span(
                    class = glue::glue("badge badge-{
                      if (tpr_moy > 40) 'danger' else
                      if (tpr_moy > 15) 'warning' else 'success'
                    } ml-2"),
                    statut_oms
                  )
                )
              ),

              shiny::hr(),
              shiny::h4("Alertes de détection"),
              if (n_far_al > 0) {
                shiny::div(
                  class = "alert alert-danger",
                  shiny::icon("exclamation-triangle"),
                  shiny::strong(paste0(
                    " ", n_far_al,
                    " semaine(s) en alerte (algorithme de Farrington)"
                  ))
                )
              } else {
                shiny::div(
                  class = "alert alert-success",
                  shiny::icon("check-circle"),
                  " Aucune alerte Farrington détectée sur la période."
                )
              },

              shiny::hr(),
              shiny::h4("Recommandations OMS"),
              shiny::tags$ol(
                if (tpr_moy > 40)
                  shiny::tags$li("Renforcer immédiatement la distribution de MII et la pulvérisation intradomiciliaire."),
                if (!is.na(rt_val) && rt_val > 1)
                  shiny::tags$li("Mettre en œuvre une réponse d'urgence (stocks ACT, équipes d'intervention rapide)."),
                if (n_far_al > 0)
                  shiny::tags$li("Déclarer une alerte épidémique dans les districts concernés."),
                shiny::tags$li("Maintenir la surveillance sentinelle hebdomadaire."),
                shiny::tags$li("Vérifier la complétude du système de notification (objectif OMS : ≥ 80%).")
              ),

              shiny::hr(),
              shiny::div(
                class = "text-muted small",
                shiny::icon("book"),
                " Références : WHO Global Technical Strategy for Malaria 2016-2030;",
                " WHO WMR 2023; Cori et al., Am. J. Epidemiol. 178(9), 2013."
              )
            )
          )
        )
      )
    })


    # ── suspendWhenHidden = FALSE pour tous les outputs ──
    lapply(c(
      "plot_epi_curve",
      "kpi_epidemio",
      "plot_canal",
      "canal_interpretation",
      "plot_rt",
      "rt_summary",
      "plot_cusum",
      "plot_farrington",
      "table_alertes_detect",
      "vb_ta",
      "vb_cfr",
      "vb_tpr",
      "vb_hop",
      "plot_ta",
      "plot_cfr",
      "interpretation_auto"
    ), function(id) {
      tryCatch(
        outputOptions(output, id, suspendWhenHidden = FALSE),
        error = function(e) NULL
      )
    })
  })
}
