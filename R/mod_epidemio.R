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
  if (is.null(df) || nrow(df) == 0 || !"date" %in% names(df)) {
    return(tibble::tibble())
  }
  dt <- suppressWarnings(as.Date(df$date))
  if (all(is.na(dt))) return(tibble::tibble())
  df <- df |>
    dplyr::mutate(
      annee      = lubridate::year(dt),
      semaine    = lubridate::isoweek(dt),
      .val       = if (var %in% names(df))
        suppressWarnings(as.numeric(.data[[var]])) else NA_real_
    ) |>
    dplyr::filter(!is.na(annee), !is.na(semaine)) |>
    dplyr::group_by(annee, semaine) |>
    dplyr::summarise(
      valeur = if (all(is.na(.val))) NA_real_ else sum(.val, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::filter(!is.na(valeur))
  if (nrow(df) == 0) return(tibble::tibble())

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

#' Algorithme de Farrington (ECDC/OMS) — implémentation fidèle
#' GLM quasi-Poisson avec tendance + downweighting itératif des outliers
#' (Farrington et al. 1996 ; Nuñez-Garcia & Abellan 2017)
#' @param df data.frame avec colonne `date` et la variable d'incidence
#' @param var variable d'incidence agrégée
#' @param n_annees profondeur historique (5 ans OMS)
#' @param semaines_ref demi-fenêtre de référence (±3 semaines OMS)
#' @param reweight_iters itérations de downweighting (défaut 3)
#' @return tibble semaine, observes, attendus, seuil, alerte, p_value
farrington <- function(df, var = "cas_confirmes",
                        n_annees = 5L, semaines_ref = 3L,
                        reweight_iters = 3L) {
  if (is.null(df) || nrow(df) == 0 || !"date" %in% names(df)) {
    return(tibble::tibble())
  }
  dt <- suppressWarnings(as.Date(df$date))
  if (all(is.na(dt))) return(tibble::tibble())
  df <- df |>
    dplyr::mutate(
      annee   = lubridate::year(dt),
      semaine = lubridate::isoweek(dt),
      .val    = if (var %in% names(df))
        suppressWarnings(as.numeric(.data[[var]])) else NA_real_
    ) |>
    dplyr::filter(!is.na(annee), !is.na(semaine)) |>
    dplyr::group_by(annee, semaine) |>
    dplyr::summarise(
      valeur = if (all(is.na(.val))) NA_real_ else sum(.val, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::filter(!is.na(valeur)) |>
    dplyr::arrange(annee, semaine)
  if (nrow(df) == 0) return(tibble::tibble())

  annee_max   <- max(df$annee)
  semaines_curr <- df |>
    dplyr::filter(annee == annee_max) |>
    dplyr::pull(semaine) |>
    unique() |>
    sort()

  resultats <- lapply(semaines_curr, function(s) {
    sem_ref <- seq(s - semaines_ref, s + semaines_ref)
    # Semaines ISO enroulent : 52±3 → 49..55 → garder 1..53 aussi
    hist <- df |>
      dplyr::filter(
        annee  <  annee_max,
        annee  >= annee_max - n_annees,
        semaine %in% sem_ref | semaine %in% (sem_ref %% 53L + 1L)
      )
    obs <- df |>
      dplyr::filter(annee == annee_max, semaine == s) |>
      dplyr::pull(valeur)
    obs <- if (length(obs) == 0) 0L else obs[1]

    if (nrow(hist) < 5) return(NULL)

    # ── GLM quasi-Poisson avec tendance temporelle ──────────────────────
    hist <- hist |> dplyr::arrange(annee, semaine)
    hist$idx <- seq_len(nrow(hist))

    poids <- rep(1, nrow(hist))
    fit <- NULL
    for (it in seq_len(max(1L, reweight_iters))) {
      fit <- tryCatch(
        stats::glm(valeur ~ idx, family = stats::quasipoisson(),
                   data = hist, weights = poids),
        error = function(e) NULL
      )
      if (is.null(fit)) break
      # Downweighting Farrington : seules les observations DÉPASSANT la
      # tendance (résidus de Pearson positifs) sont sous-pondérées —
      # w = (1 + r)^(-2) pour r > seuil (Nuñez-Garcia 2017)
      res <- suppressWarnings(as.numeric(
        stats::residuals(fit, type = "pearson")))
      res[is.na(res)] <- 0
      if (length(res) != nrow(hist)) break
      r_pos <- sqrt(pmax(res, 0))
      nouveau_poids <- ifelse(r_pos > 2, (1 + r_pos)^(-2), 1)
      if (isTRUE(all.equal(nouveau_poids, poids))) break
      poids <- nouveau_poids
    }
    if (is.null(fit)) {
      # repli : moyenne historique pondérée
      mu_h <- stats::weighted.mean(hist$valeur, poids, na.rm = TRUE)
      sig_h <- max(stats::sd(hist$valeur, na.rm = TRUE) * 0.5, 0.5)
      attendus <- mu_h
      seuil <- mu_h + 1.645 * sig_h
      p_val <- stats::pnorm(obs, mean = mu_h, sd = sig_h,
                            lower.tail = FALSE)
    } else {
      nd <- data.frame(idx = nrow(hist) + 0.5)
      pred <- tryCatch(stats::predict(fit, newdata = nd, se.fit = TRUE),
                       error = function(e) NULL)
      if (is.null(pred)) return(NULL)
      attendus <- max(as.numeric(exp(pred$fit)), 0.01)
      # Seuil : quantile 97.5 % de la prédiction (approx. normale sur l'échelle
      # log) × correction de sur-dispersion
      disp <- max(summary(fit)$dispersion, 1)
      se_log <- as.numeric(pred$se.fit) * sqrt(disp)
      seuil <- exp(as.numeric(pred$fit) + stats::qnorm(0.975) * se_log)
      p_val <- stats::pnorm(obs, mean = attendus, sd = sqrt(attendus * disp),
                            lower.tail = FALSE)
    }

    list(
      semaine  = s,
      observes = obs,
      attendus = round(attendus, 1),
      seuil    = round(seuil, 1),
      alerte   = obs > seuil,
      p_value  = round(min(1, p_val), 5)
    )
  })
  resultats <- resultats[!vapply(resultats, is.null, logical(1))]
  if (length(resultats) == 0) return(tibble::tibble())
  dplyr::bind_rows(resultats)
}

#' Exhaustivité de notification (indicateur OMS)
#' % de districts ayant rapporté au moins 1 cas par semaine épidémique
#' @return tibble semaine, n_rapportant, n_total, pct_exhaustivite
exhaustivite_notification <- function(df, n_total_ref = NULL) {
  if (is.null(df) || nrow(df) == 0 ||
      !all(c("date", "district_id") %in% names(df))) {
    return(tibble::tibble())
  }
  dt <- suppressWarnings(as.Date(df$date))
  if (all(is.na(dt))) return(tibble::tibble())
  par_sem <- df |>
    dplyr::mutate(semaine = lubridate::floor_date(dt, "week",
                                                   week_start = 1)) |>
    dplyr::filter(!is.na(semaine)) |>
    dplyr::group_by(semaine) |>
    dplyr::summarise(
      n_rapportant = dplyr::n_distinct(district_id, na.rm = TRUE),
      .groups = "drop"
    )
  # Référence = nombre total de districts ayant déjà rapporté sur la période
  n_total <- if (!is.null(n_total_ref) && n_total_ref > 0) n_total_ref else
    dplyr::n_distinct(df$district_id, na.rm = TRUE)
  par_sem |>
    dplyr::mutate(
      pct_exhaustivite = if (n_total > 0)
        round(.data$n_rapportant / n_total * 100, 1) else NA_real_,
      n_total = n_total
    )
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

      # ── Tab 5 : Surveillance OMS (saisonnalité · EWMA · exhaustivité) ─
      shiny::tabPanel(
        title = shiny::tagList(shiny::icon("globe-africa"), " Surveillance OMS"),

        shiny::fluidRow(
          shiny::column(8,
            bs4Dash::bs4Card(
              title = "Saisonnalité — heatmap année × semaine épidémique",
              status = "info", solidHeader = TRUE, width = 12,
              shiny::p(class = "text-muted small",
                "Chaque ligne = une année. Le profil saisonnier typique et la ",
                "position de la semaine courante y sont lisibles d'un coup d'œil."),
              plotly::plotlyOutput(ns("plot_saisonnalite"), height = "380px")
            )
          ),
          shiny::column(4,
            bs4Dash::bs4Card(
              title = "EWMA (Roberts 1959)", status = "warning",
              solidHeader = TRUE, width = 12,
              plotly::plotlyOutput(ns("plot_ewma"), height = "380px")
            )
          )
        ),
        shiny::fluidRow(
          shiny::column(8,
            bs4Dash::bs4Card(
              title = shiny::tagList(shiny::icon("clipboard-check"),
                " Exhaustivité de notification (objectif OMS ≥ 80 %)"),
              status = "success", solidHeader = TRUE, width = 12,
              plotly::plotlyOutput(ns("plot_exhaustivite"), height = "300px")
            )
          ),
          shiny::column(4,
            bs4Dash::bs4Card(
              title = "Export des alertes", status = "secondary",
              solidHeader = TRUE, width = 12,
              shiny::p(class = "text-muted small",
                "Les alertes combinées (Farrington · CUSUM · EWMA) au format CSV,",
                " prêtes pour le rapport hebdomadaire OMS / DHIS2."),
              shiny::downloadButton(ns("dl_alertes"),
                "Alertes CSV (3 méthodes)", class = "btn-outline-danger"),
              shiny::br(), shiny::br(),
              shiny::uiOutput(ns("vb_exhaustivite"))
            )
          )
        )
      ),

      # ── Tab 6 : Taux & CFR ────────────────────────────────────────────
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
# COURBE ÉPIDÉMIQUE : agrégation et graphique statique (export PNG)
# ===========================================================================

#' Libellés des indicateurs de la courbe épidémique
.indicateurs_epidemio <- c(
  cas_confirmes    = "Cas confirmés",
  cas_testes       = "Cas testés",
  deces            = "Décès",
  cas_hospitalises = "Hospitalisés",
  tpr              = "TPR (%)"
)

#' Libellés des granularités
.granularites_epidemio <- c(
  day = "par jour", week = "par semaine", biweek = "par quinzaine",
  month = "par mois"
)

#' Date de début de période épidémique de chaque observation
#'
#' Semaines commençant le lundi ; quinzaines alignées sur les semaines
#' paires et impaires de l'année (ISO). Tout autre découpage inconnu tombe
#' sur la semaine.
#'
#' @param date Vecteur de dates (classe Date)
#' @param granularite « day », « week », « biweek » ou « month »
#' @return Vecteur de dates (classe Date)
#' @export
periode_epidemio <- function(date, granularite = "week") {
  switch(granularite,
    day    = date,
    week   = lubridate::floor_date(date, "week", week_start = 1),
    biweek = lubridate::floor_date(date, "week", week_start = 1) -
               ((lubridate::isoweek(date) - 1L) %% 2L) * 7,
    month  = lubridate::floor_date(date, "month"),
    lubridate::floor_date(date, "week", week_start = 1)
  )
}

#' Agrège les observations par période épidémique, éventuellement par strate
#'
#' @param d Tibble de cas (colonnes « date » et de l'indicateur agrégé)
#' @param var Indicateur agrégé : somme de la colonne, sauf « tpr » (moyenne)
#' @param granularite « day », « week », « biweek » ou « month »
#' @param strate Colonne de stratification (NULL : une seule série)
#' @return Tibble (periode, strate, valeur) triée par période puis strate
#' @export
agreger_courbe_epidemique <- function(d, var = "cas_confirmes",
                                      granularite = "week", strate = NULL) {
  vide <- tibble::tibble(periode = as.Date(character(0)),
                         strate = character(0), valeur = numeric(0))
  if (is.null(d) || nrow(d) == 0L || !"date" %in% names(d)) return(vide)
  if (!var %in% names(d)) d[[var]] <- NA_real_
  if (!is.null(strate) && !strate %in% names(d)) d[[strate]] <- NA_character_
  d <- dplyr::mutate(
    d,
    periode = periode_epidemio(.data$date, granularite),
    strate  = if (is.null(strate)) {
      .indicateurs_epidemio[[var]] %||% var
    } else {
      x <- as.character(.data[[strate]])
      dplyr::if_else(is.na(x) | !nzchar(x), "Non renseigné", x)
    },
    .val = suppressWarnings(as.numeric(.data[[var]]))
  ) |>
    dplyr::filter(!is.na(.data$periode))
  d |>
    dplyr::group_by(periode, strate) |>
    dplyr::summarise(
      valeur = if (all(is.na(.data$.val))) {
        NA_real_
      } else if (identical(var, "tpr")) {
        mean(.data$.val, na.rm = TRUE)
      } else {
        sum(.data$.val, na.rm = TRUE)
      },
      .groups = "drop"
    ) |>
    dplyr::arrange(periode, strate)
}

#' Graphique statique de la courbe épidémique (export PNG)
#'
#' Même données et mêmes couleurs que le graphique interactif.
#'
#' @param donnees Tibble (periode, strate, valeur) issu de
#'   \code{\link{agreger_courbe_epidemique}}
#' @param var Indicateur agrégé (libellé de l'axe des ordonnées)
#' @param granularite « day », « week », « biweek » ou « month »
#' @param periode Dates de début et de fin des données affichées
#' @return Objet ggplot
#' @export
graphique_courbe_epidemique <- function(donnees, var = "cas_confirmes",
                                        granularite = "week",
                                        periode = NULL) {
  libelle   <- .indicateurs_epidemio[[var]] %||% gsub("_", " ", var)
  strates   <- unique(donnees$strate)
  ecarts    <- as.numeric(diff(sort(unique(donnees$periode))))
  largeur   <- if (length(ecarts) > 0L) stats::median(ecarts, na.rm = TRUE) else 1
  largeur   <- min(max(largeur, 1), 31) * 0.9
  sous_titre <- paste0(libelle, " ",
                       .granularites_epidemio[[granularite]] %||% "par période")
  if (!is.null(periode) && length(periode) == 2L && !any(is.na(periode))) {
    sous_titre <- paste0(sous_titre, " — du ",
                         format(periode[1], "%d/%m/%Y"), " au ",
                         format(periode[2], "%d/%m/%Y"))
  }

  p <- ggplot2::ggplot(
    donnees,
    ggplot2::aes(x = .data$periode, y = .data$valeur)
  )
  if (length(strates) > 1L) {
    couleurs <- grDevices::colorRampPalette(
      c("#e74c3c", "#e67e22", "#f1c40f", "#2ecc71", "#3498db", "#9b59b6")
    )(length(strates))
    p <- p +
      ggplot2::aes(fill = .data$strate) +
      ggplot2::geom_col(width = largeur) +
      ggplot2::scale_fill_manual(values = couleurs, name = NULL)
  } else {
    p <- p + ggplot2::geom_col(fill = "#c0392b", width = largeur)
  }
  p +
    ggplot2::scale_x_date(date_labels = "%m/%Y") +
    ggplot2::labs(
      title    = "Courbe épidémique",
      subtitle = sous_titre,
      x = NULL, y = libelle,
      caption  = paste0("Malaria AI Decision System — exporté le ",
                        format(Sys.time(), "%d/%m/%Y %H:%M"))
    ) +
    ggplot2::theme_minimal(base_size = 13) +
    ggplot2::theme(
      plot.title        = ggplot2::element_text(face = "bold"),
      panel.grid.minor  = ggplot2::element_blank(),
      plot.caption      = ggplot2::element_text(colour = "#64748b", size = 9),
      legend.position   = if (length(strates) > 1L) "bottom" else "none"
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
    memo_districts <- shiny::reactiveVal(NULL)
    shiny::observe(sans_erreur(function() {
      d <- df()
      shiny::req(nrow(d) > 0)
      dists <- if ("district_nom" %in% names(d))
        sort(unique(stats::na.omit(as.character(d$district_nom)))) else
        character(0)
      dists <- dists[nzchar(dists)]
      # Garde anti-boucle : ne mettre à jour que si la liste change, et
      # conserver la sélection en cours (sinon reset à chaque invalidation
      # de df(), qui invalide df_filtered() en cascade).
      if (identical(memo_districts(), dists)) return()
      memo_districts(dists)
      sel_act <- shiny::isolate(input$district %||% "")
      shinyWidgets::updatePickerInput(
        session, "district",
        choices  = c("Tous" = "", setNames(dists, dists)),
        selected = if (length(sel_act) && all(sel_act %in% dists)) sel_act else ""
      )
    }, session, titre = "Mise à jour des districts impossible",
      contexte = "[EPI] districts"))

    # ── Données filtrées ──────────────────────────────────────────────────
    df_filtered <- shiny::eventReactive(
      list(input$btn_analyser, df()),
      {
        d <- df()
        shiny::validate(shiny::need(
          is.data.frame(d) && nrow(d) > 0,
          "Aucune donnée disponible. Importez un jeu de données."
        ))
        # input$dates ne parvient pas toujours côté serveur (binding
        # dateRange enregistré sous un nom suffixé) : on ne le met PAS dans
        # les déclencheurs et on retombe sur la plage des données.
        dates <- input$dates
        if ("date" %in% names(d)) {
          dt <- suppressWarnings(as.Date(d$date))
          if (any(!is.na(dt))) {
            rng <- range(dt, na.rm = TRUE)
            if (is.null(dates) || length(dates) != 2L || any(is.na(dates))) {
              dates <- rng
            }
            dates <- as.Date(dates)
            if (!any(dt >= dates[1] & dt <= dates[2], na.rm = TRUE)) {
              dates <- rng
            }
            d <- d[!is.na(dt) & dt >= dates[1] & dt <= dates[2], , drop = FALSE]
          }
        }
        shiny::validate(shiny::need(
          nrow(d) > 0,
          "Aucune observation sur la période sélectionnée."
        ))

        dists <- input$district
        dists <- if (is.null(dists)) character(0) else dists[nzchar(dists)]
        if (length(dists) > 0) {
          shiny::validate(shiny::need(
            "district_nom" %in% names(d),
            "Colonne de district absente : filtre par district impossible."
          ))
          d <- d[!is.na(d$district_nom) & d$district_nom %in% dists, , drop = FALSE]
          shiny::validate(shiny::need(
            nrow(d) > 0,
            "Aucune observation pour les districts sélectionnés."
          ))
        }
        d
      },
      ignoreNULL = FALSE
    )

    # ── Auto-calibrage de la période sur les données disponibles ────────
    # Le défaut (730 derniers jours) peut ne couvrir aucune observation
    # (base historique) : on recadre la période sur min-max des données.
    shiny::observeEvent(df(), sans_erreur(function() {
      d <- df()
      shiny::req(is.data.frame(d), nrow(d) > 0, "date" %in% names(d))
      dt <- suppressWarnings(as.Date(d$date))
      if (all(is.na(dt))) return()
      rng <- range(dt, na.rm = TRUE)
      if (!all(!is.na(rng))) return()
      cur <- input$dates
      if (is.null(cur) || length(cur) != 2 || any(is.na(cur)) ||
          rng[2] < cur[1] || rng[1] > cur[2]) {
        shiny::updateDateRangeInput(session, "dates",
          start = rng[1], end = rng[2])
      }
    }, session, titre = "Recadrage de la période impossible",
      contexte = "[EPI] période"))

    # ── Incidence agrégée (série temporelle) — calcul async ─────────────
    # Le calcul est déporté dans un worker future_promise pour ne pas
    # bloquer le thread principal (le websocket reste vivant).
    incidence_series <- shiny::reactiveVal(NULL)
    epi_computing <- shiny::reactiveVal(FALSE)

    shiny::observe(sans_erreur(function() {
      # Calcul à la demande : ne calcule que si l'onglet a été visité.
      # NOTE : on lit df() DIRECTEMENT (pas df_filtered, dont la chaîne
      # eventReactive + debounce se figeait lorsqu'évaluée depuis un
      # observer pendant les tempêtes d'invalidation du login). Les
      # filtres dates/districts sont appliqués DANS le worker.
      if (!"epidemio" %in% rv_global$visited_tabs) return()
      d <- df()
      if (is.null(d) || nrow(d) == 0 || !"date" %in% names(d)) return()
      dt0 <- suppressWarnings(as.Date(d$date))
      if (all(is.na(dt0))) return()
      # ISOLATE : la lecture réactive de epi_computing créerait une boucle —
      # sa remise à FALSE dans onFulfilled ré-invaliderait cet observer qui
      # re-soumettrait le worker indéfiniment (churn de sortie → client vide).
      if (isTRUE(shiny::isolate(epi_computing()))) return()

      var  <- input$variable %||% "cas_confirmes"
      gran <- input$granularite %||% "week"
      if (!is.character(gran) || length(gran) != 1L || is.na(gran)) {
        gran <- "week"
      }
      # input$dates peut ne jamais arriver côté serveur (le binding
      # dateRange s'enregistre sous un nom suffixé :shiny.date selon les
      # versions) : repli ROBUSTE sur la plage des données elles-mêmes.
      dates <- input$dates
      rng <- range(dt0, na.rm = TRUE)
      if (is.null(dates) || length(dates) != 2 || any(is.na(dates))) {
        dates <- rng
      }
      dates <- as.Date(dates)
      # Clamp : la valeur PAR DÉFAUT du dateRangeInput peut exclure toutes
      # les données (base historique + horloge du poste) et l'update client
      # ne remonte pas (binding :shiny.date) → recadrage sur les données.
      if (!any(dt0 >= dates[1] & dt0 <= dates[2], na.rm = TRUE)) {
        dates <- rng
      }
      dists_sel <- input$district
      dists_sel <- if (is.null(dists_sel)) character(0) else dists_sel[nzchar(dists_sel)]

      epi_computing(TRUE)
      future_promise_isole({
        d$.date_epi <- dt0
        d <- d[!is.na(d$.date_epi) & d$.date_epi >= dates[1] &
                 d$.date_epi <= dates[2], , drop = FALSE]
        if (length(dists_sel) > 0 && "district_nom" %in% names(d)) {
          d <- d[!is.na(d$district_nom) & d$district_nom %in% dists_sel, ,
                 drop = FALSE]
        }
        if (nrow(d) == 0) {
          return(tibble::tibble(
            periode = as.Date(character(0)), valeur = numeric(0),
            cas_confirmes = numeric(0), cas_testes = numeric(0),
            deces = numeric(0), cas_hospitalises = numeric(0)))
        }
        # Calcul vectorise hors mutate (evite le case_when a condition
        # scalaire, deprecie dans dplyr 1.2)
        d$periode <- switch(
          gran,
          day    = d$.date_epi,
          week   = lubridate::floor_date(d$.date_epi, "week", week_start = 1),
          biweek = lubridate::floor_date(d$.date_epi, "week", week_start = 1) -
            ((lubridate::isoweek(d$.date_epi) - 1L) %% 2L) * 7,
          month  = lubridate::floor_date(d$.date_epi, "month"),
          lubridate::floor_date(d$.date_epi, "week", week_start = 1)
        )
        num <- function(nm) if (nm %in% names(d)) {
          suppressWarnings(as.numeric(d[[nm]]))
        } else rep(NA_real_, nrow(d))
        d$.v_cas  <- num("cas_confirmes")
        d$.v_test <- num("cas_testes")
        d$.v_dec  <- num("deces")
        d$.v_hosp <- num("cas_hospitalises")
        d$.v_tpr  <- num("tpr")
        d$.v_var  <- if (var == "tpr") d$.v_tpr else
          if (var %in% c("cas_confirmes", "cas_testes", "deces",
                         "cas_hospitalises")) num(var) else
            rep(NA_real_, nrow(d))
        s <- function(x) if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
        m <- function(x) if (all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
        d |>
          dplyr::group_by(periode) |>
          dplyr::summarise(
            valeur            = if (var == "tpr") m(.v_var) else s(.v_var),
            cas_confirmes     = s(.v_cas),
            cas_testes        = s(.v_test),
            deces             = s(.v_dec),
            cas_hospitalises  = s(.v_hosp),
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
    }, session, titre = "Calcul d'incidence impossible",
      contexte = "[EPI] incidence"))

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
      shiny::validate(shiny::need(
        any(!is.na(serie$valeur)),
        "Indicateur non renseigné sur la période sélectionnée : courbe non calculable."
      ))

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
        # Stratifié par variable de remplissage (même découpage temporel que
        # la courbe simple : jour, semaine, quinzaine ou mois)
        d_agg <- agreger_courbe_epidemique(d, var, gran, strate = fill)
        shiny::validate(shiny::need(
          any(!is.na(d_agg$valeur)),
          "Indicateur non renseigné sur la période sélectionnée : courbe non calculable."
        ))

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

    # Export PNG de la courbe : mêmes données que le graphique affiché
    # (série calculée par le worker, ou agrégation stratifiée à l'identique).
    # Sans données pour la période, l'image porte la mention « aucune donnée »
    # plutôt que de rester vide.
    output$dl_epi_curve <- shiny::downloadHandler(
      filename = function() {
        glue::glue("courbe_epidemio_{format(Sys.Date(), '%Y%m%d')}.png")
      },
      content = function(file) {
        var  <- input$variable %||% "cas_confirmes"
        gran <- input$granularite %||% "week"
        fill <- input$epi_fill %||% "none"
        d    <- tryCatch(df_filtered(), error = function(e) NULL)
        bornes <- if (is.null(d) || nrow(d) == 0L || !"date" %in% names(d)) {
          rep(Sys.Date(), 2)
        } else {
          dts <- suppressWarnings(as.Date(d$date))
          if (any(!is.na(dts))) range(dts, na.rm = TRUE) else rep(Sys.Date(), 2)
        }
        donnees <- if (is.null(d) || nrow(d) == 0L) {
          agreger_courbe_epidemique(NULL)
        } else if (identical(fill, "none")) {
          s <- incidence_series()
          if (is.null(s) || nrow(s) == 0L) {
            agreger_courbe_epidemique(d, var, gran)
          } else {
            tibble::tibble(periode = s$periode,
                           strate  = .indicateurs_epidemio[[var]] %||% var,
                           valeur = s$valeur)
          }
        } else {
          agreger_courbe_epidemique(d, var, gran, strate = fill)
        }

        p <- if (nrow(donnees) == 0L) {
          ggplot2::ggplot() +
            ggplot2::annotate("text", x = 0, y = 0,
                              label = "Aucune donnée pour la période sélectionnée",
                              colour = "#64748b", size = 5) +
            ggplot2::theme_void()
        } else {
          graphique_courbe_epidemique(donnees, var, gran, periode = bornes)
        }
        grDevices::png(file, width = 2000, height = 760, res = 160,
                       type = if (capabilities("cairo")) "cairo" else
                         getOption("bitmapType"))
        on.exit(grDevices::dev.off(), add = TRUE)
        print(p)
      }
    )

    # KPIs Épidémiologie
    output$kpi_epidemio <- shiny::renderUI({
      d <- df_filtered()
      shiny::req(nrow(d) > 0)
      s <- incidence_series()
      shiny::req(s, nrow(s) > 0)
      s_ok <- s[!is.na(s$valeur), , drop = FALSE]
      peak <- s_ok |> dplyr::slice_max(valeur, n = 1, with_ties = FALSE)
      cas_tot <- dash_somme(d$cas_confirmes)
      dec_tot <- dash_somme(d$deces)
      tpr_moy <- dash_moyenne(d$tpr)

      shiny::tagList(
        shiny::div(class = "info-box bg-danger",
          shiny::div(class = "info-box-icon",
            shiny::icon("viruses")),
          shiny::div(class = "info-box-content",
            shiny::span(class = "info-box-number",
              if (is.na(cas_tot)) "—" else scales::comma(cas_tot)),
            shiny::span(class = "info-box-text", "Cas totaux")
          )
        ),
        shiny::div(class = "info-box bg-warning",
          shiny::div(class = "info-box-icon",
            shiny::icon("skull-crossbones")),
          shiny::div(class = "info-box-content",
            shiny::span(class = "info-box-number",
              if (is.na(dec_tot)) "—" else scales::comma(dec_tot)),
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
              if (is.na(tpr_moy)) "—" else
                paste0(round(tpr_moy * 100, 1), "%")),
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

      canal <- tryCatch(
        canal_epidemique(d, var, n_annees = input$canal_annees %||% 5L),
        error = function(e) {
          logger::log_error("[EPI] canal épidémique : {conditionMessage(e)}")
          NULL
        })
      shiny::req(!is.null(canal), nrow(canal) > 0)

      p_canal <- tryCatch(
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
          name = {
            yrs <- suppressWarnings(lubridate::year(as.Date(d$date)))
            if (any(!is.na(yrs))) paste("Année", max(yrs, na.rm = TRUE))
            else "Année"
          },
          hovertemplate = "Sem %{x}: %{y:,}<extra></extra>"
        ) |>
        plotly::layout(
          xaxis     = list(title = "Semaine épidémique"),
          yaxis     = list(title = gsub("_", " ", var)),
          hovermode = "x unified",
          legend    = list(orientation = "h", y = -0.2)
        ),
        error = function(e) {
          logger::log_error("[EPI] plot_canal : {conditionMessage(e)}")
          plotly::plot_ly()
        }
      )
      p_canal
    })

    output$canal_interpretation <- shiny::renderUI({
      d <- df_filtered()
      shiny::req(nrow(d) > 0)
      canal <- tryCatch(
        canal_epidemique(d, "cas_confirmes", input$canal_annees %||% 5L),
        error = function(e) {
          logger::log_error("[EPI] canal_interpretation : {conditionMessage(e)}")
          NULL
        })
      shiny::req(!is.null(canal), nrow(canal) > 0)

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
      shiny::validate(shiny::need(
        any(!is.na(s$valeur)),
        "Indicateur non renseigné sur la période sélectionnée : Rt non calculable."
      ))
      shiny::validate(shiny::need(
        all(!is.na(s$valeur)),
        "Valeurs manquantes sur certaines périodes : Rt non calculable sans imputation."
      ))
      shiny::req(nrow(s) >= 10)
      I <- s$valeur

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

      p_rt <- tryCatch(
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
        ),
        error = function(e) {
          logger::log_error("[EPI] plot_rt : {conditionMessage(e)}")
          plotly::plot_ly()
        }
      )
      p_rt
    })

    output$rt_summary <- shiny::renderUI({
      rt <- rt_data()
      shiny::req(nrow(rt) > 0)
      rt_last  <- tail(rt, 1)
      rt_val   <- round(rt_last$Rt_mean, 2)
      rt_lo    <- round(rt_last$Rt_lower, 2)
      rt_hi    <- round(rt_last$Rt_upper, 2)
      if (is.na(rt_val)) {
        return(shiny::div(class = "alert alert-secondary",
          "Rt non estimable sur la période sélectionnée."))
      }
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
      shiny::validate(shiny::need(
        any(!is.na(s$valeur)),
        "Indicateur non renseigné sur la période sélectionnée : CUSUM non calculable."
      ))
      shiny::validate(shiny::need(
        all(!is.na(s$valeur)),
        "Valeurs manquantes sur certaines périodes : CUSUM non calculable sans imputation."
      ))
      shiny::req(nrow(s) >= 10)
      I  <- s$valeur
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
          name = "Seuil Farrington (GLM, 97.5%)"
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

    # ── Alertes combinées (3 méthodes) — partagées tableau / export ──────
    alertes_combinees <- shiny::reactive({
      d    <- df_filtered()
      var  <- input$variable %||% "cas_confirmes"
      if (var == "tpr") var <- "cas_confirmes"

      s <- incidence_series()
      shiny::req(s, nrow(s) > 0)
      shiny::validate(shiny::need(
        any(!is.na(s$valeur)),
        "Indicateur non renseigné sur la période sélectionnée : alertes non calculables."
      ))
      shiny::validate(shiny::need(
        all(!is.na(s$valeur)),
        "Valeurs manquantes sur certaines périodes : alertes non calculables sans imputation."
      ))
      I  <- s$valeur

      far <- if (nrow(d) > 0)
        tryCatch(farrington(d, var), error = function(e) tibble::tibble())
        else tibble::tibble()
      cs <- if (length(I) >= 10) cusum(I) else NULL
      ew <- if (length(I) >= 10) ewma(I)  else NULL

      al_far <- if (nrow(far) > 0) {
        far |>
          dplyr::filter(alerte) |>
          dplyr::transmute(
            Methode  = "Farrington (GLM OMS)",
            Semaine  = semaine,
            Observes = observes,
            Attendus = attendus,
            Seuil    = seuil,
            p_value  = p_value
          )
      } else tibble::tibble()

      al_cusum <- if (!is.null(cs) && any(cs$alerte, na.rm = TRUE)) {
        idx <- which(cs$alerte)
        tibble::tibble(
          Methode  = "CUSUM",
          Semaine  = lubridate::isoweek(s$periode[idx]),
          Observes = s$valeur[idx],
          Attendus = NA_real_,
          Seuil    = cs$h,
          p_value  = NA_real_
        )
      } else tibble::tibble()

      al_ewma <- if (!is.null(ew) && any(ew$alerte, na.rm = TRUE)) {
        idx <- which(ew$alerte)
        tibble::tibble(
          Methode  = "EWMA",
          Semaine  = lubridate::isoweek(s$periode[idx]),
          Observes = s$valeur[idx],
          Attendus = round(mean(I, na.rm = TRUE), 1),
          Seuil    = round(ew$UCL, 1),
          p_value  = NA_real_
        )
      } else tibble::tibble()

      tout <- dplyr::bind_rows(al_far, al_cusum, al_ewma)
      if (nrow(tout) > 0) tout <- tout |> dplyr::arrange(Semaine, Methode)
      tout
    })

    output$table_alertes_detect <- DT::renderDT({
      tout <- shiny::req(alertes_combinees())
      if (nrow(tout) == 0) tout <- data.frame(
        Message = "Aucune alerte détectée sur la période.")

      dt <- DT::datatable(tout,
        options = list(pageLength = 10, scrollX = TRUE),
        rownames = FALSE
      )
      if ("Methode" %in% names(tout)) {
        dt <- dt |>
          DT::formatStyle(
            "Methode",
            backgroundColor = DT::styleEqual(
              c("Farrington (GLM OMS)", "CUSUM", "EWMA"),
              c("#fff3cd", "#f8d7da", "#ffe8cc")
            )
          )
      }
      dt
    })

    # ── Export CSV des alertes combinées ────────────────────────────────
    output$dl_alertes <- shiny::downloadHandler(
      filename = function()
        glue::glue("alertes_epidemio_{format(Sys.Date(), '%Y%m%d')}.csv"),
      content  = function(file) {
        tout <- shiny::req(alertes_combinees())
        utils::write.csv(tout, file, row.names = FALSE,
                         fileEncoding = "UTF-8")
      }
    )

    # ==================================================================
    # SURVEILLANCE OMS : saisonnalité · EWMA · exhaustivité
    # ==================================================================
    saisonnalite_data <- shiny::reactive({
      s <- incidence_series()
      shiny::req(s, nrow(s) > 0)
      s |>
        dplyr::mutate(
          annee = lubridate::year(periode),
          sem   = lubridate::isoweek(periode)
        )
    })

    output$plot_saisonnalite <- plotly::renderPlotly({
      sd_ <- shiny::req(saisonnalite_data())
      shiny::validate(shiny::need(
        any(!is.na(sd_$valeur)),
        "Indicateur non renseigné sur la période sélectionnée : saisonnalité non calculable."
      ))
      sd_ <- sd_[!is.na(sd_$valeur), , drop = FALSE]
      annees <- sort(unique(sd_$annee))
      shiny::validate(shiny::need(
        length(annees) >= 2,
        "Au moins deux années de données sont nécessaires pour la saisonnalité."
      ))

      plotly::plot_ly(
        sd_,
        x    = ~sem,
        y    = ~factor(annee, levels = annees),
        z    = ~valeur,
        type = "heatmap",
        colorscale = "YlOrRd",
        hovertemplate = paste0(
          "Année %{y}<br>Semaine %{x}<br>",
          "Cas : %{z:,}<extra></extra>"
        ),
        colorbar = list(title = "Cas", len = 0.9)
      ) |>
        plotly::layout(
          xaxis = list(title = "Semaine épidémique (ISO)", dtick = 4),
          yaxis = list(title = "Année", autorange = "reversed"),
          margin = list(l = 40, r = 10, t = 10, b = 40)
        )
    })

    output$plot_ewma <- plotly::renderPlotly({
      s <- incidence_series()
      shiny::validate(shiny::need(
        any(!is.na(s$valeur)),
        "Indicateur non renseigné sur la période sélectionnée : EWMA non calculable."
      ))
      shiny::validate(shiny::need(
        all(!is.na(s$valeur)),
        "Valeurs manquantes sur certaines périodes : EWMA non calculable sans imputation."
      ))
      shiny::req(nrow(s) >= 10)
      I <- s$valeur
      ew <- ewma(I)

      df_e <- data.frame(
        date   = s$periode,
        Z      = ew$Z,
        alerte = ew$alerte
      )

      plotly::plot_ly(df_e, x = ~date) |>
        plotly::add_lines(
          y    = ~Z,
          line = list(color = "#e67e22", width = 1.8),
          name = "EWMA",
          hovertemplate = "%{x}: EWMA = %{y:.1f}<extra></extra>"
        ) |>
        plotly::add_lines(
          x    = range(df_e$date),
          y    = c(ew$UCL, ew$UCL),
          line = list(color = "#e74c3c", dash = "dash"),
          name = "UCL (μ+3σ)"
        ) |>
        plotly::add_markers(
          data = df_e |> dplyr::filter(alerte),
          x = ~date, y = ~Z,
          marker = list(color = "#e74c3c", size = 8, symbol = "x"),
          name = "Alerte"
        ) |>
        plotly::layout(
          xaxis = list(title = ""),
          yaxis = list(title = "EWMA"),
          hovermode = "x unified"
        )
    })

    exhaustivite_r <- shiny::reactive({
      d <- df_filtered()
      shiny::req(nrow(d) > 0)
      exhaustivite_notification(d)
    })

    output$plot_exhaustivite <- plotly::renderPlotly({
      ex <- shiny::req(exhaustivite_r())
      shiny::req(nrow(ex) > 0)
      shiny::validate(shiny::need(
        any(!is.na(ex$pct_exhaustivite)),
        "Exhaustivité non calculable : district ou date non renseigné."
      ))
      ex <- ex[!is.na(ex$pct_exhaustivite), , drop = FALSE]

      couleurs <- ifelse(ex$pct_exhaustivite >= 80, "#1C9950",
                         ifelse(ex$pct_exhaustivite >= 50, "#e67e22", "#c0392b"))

      plotly::plot_ly(ex, x = ~semaine) |>
        plotly::add_bars(
          y    = ~pct_exhaustivite,
          marker = list(color = couleurs),
          hovertemplate = paste0(
            "<b>Sem %{x|%d/%m/%Y}</b><br>",
            "%{y:.0f}% des districts<extra></extra>"
          )
        ) |>
        plotly::add_lines(
          x    = range(ex$semaine),
          y    = c(80, 80),
          line = list(color = "#2980b9", dash = "dash", width = 1.5),
          name = "Cible OMS 80%",
          hoverinfo = "skip"
        ) |>
        plotly::layout(
          xaxis      = list(title = ""),
          yaxis      = list(title = "% districts rapportant",
                            range = c(0, 105)),
          hovermode  = "x unified",
          showlegend = FALSE
        )
    })

    output$vb_exhaustivite <- shiny::renderUI({
      ex <- shiny::req(exhaustivite_r())
      shiny::req(nrow(ex) > 0)
      ex_ok <- ex[!is.na(ex$pct_exhaustivite), , drop = FALSE]
      if (nrow(ex_ok) == 0) {
        return(shiny::div(class = "alert alert-secondary",
          "Exhaustivité non calculable : district ou date non renseigné."))
      }
      moy <- round(mean(ex_ok$pct_exhaustivite), 0)
      n_sous <- sum(ex_ok$pct_exhaustivite < 80)

      couleur <- if (moy >= 80) "success" else
                 if (moy >= 50) "warning" else "danger"
      shiny::div(
        class = glue::glue("alert alert-{couleur}"),
        shiny::strong(paste0("Exhaustivité moyenne : ", moy, "%")),
        shiny::br(),
        if (n_sous > 0)
          paste0(n_sous, " semaine(s) sous la cible OMS de 80%.")
        else "Objectif OMS atteint sur toute la période."
      )
    })


    # ==================================================================
    # TAUX D'ATTAQUE & CFR
    # ==================================================================
    output$vb_ta <- bs4Dash::renderbs4ValueBox({
      d <- df_filtered()
      shiny::req(nrow(d) > 0)
      pop <- if ("population_totale" %in% names(d))
        dash_somme(d$population_totale) else NA_integer_
      cas <- dash_somme(d$cas_confirmes)
      ta  <- if (!is.na(pop) && pop > 0 && !is.na(cas))
        round(cas / pop * 1000, 2) else NA_real_

      bs4Dash::bs4ValueBox(
        value    = if (!is.na(ta)) paste0(ta, " ‰") else "N/D",
        subtitle = "Taux d'attaque (/1 000 hab.)",
        icon     = shiny::icon("viruses"),
        color    = if (is.na(ta)) "secondary" else
                   if (ta > 5) "danger" else "success"
      )
    })

    output$vb_cfr <- bs4Dash::renderbs4ValueBox({
      d <- df_filtered()
      shiny::req(nrow(d) > 0)
      cas   <- dash_somme(d$cas_confirmes)
      deces <- dash_somme(d$deces)
      cfr   <- if (!is.na(cas) && cas > 0 && !is.na(deces))
        round(deces / cas * 100, 2) else NA_real_

      bs4Dash::bs4ValueBox(
        value    = if (!is.na(cfr)) paste0(cfr, "%") else "N/D",
        subtitle = "Létalité (CFR)",
        icon     = shiny::icon("skull-crossbones"),
        color    = if (is.na(cfr)) "secondary" else
                   if (cfr > 1) "danger" else "success"
      )
    })

    output$vb_tpr <- bs4Dash::renderbs4ValueBox({
      d <- df_filtered()
      shiny::req(nrow(d) > 0)
      tpr_m <- dash_moyenne(d$tpr)
      tpr <- if (is.na(tpr_m)) NA_real_ else round(tpr_m * 100, 1)
      bs4Dash::bs4ValueBox(
        value    = if (is.na(tpr)) "—" else paste0(tpr, "%"),
        subtitle = "TPR moyen",
        icon     = shiny::icon("vial"),
        color    = if (is.na(tpr)) "secondary" else
                   if (tpr > 40) "danger" else
                   if (tpr > 15) "warning" else "success"
      )
    })

    output$vb_hop <- bs4Dash::renderbs4ValueBox({
      d <- df_filtered()
      shiny::req(nrow(d) > 0)
      cas <- dash_somme(d$cas_confirmes)
      hop <- dash_somme(d$cas_hospitalises)
      pct <- if (!is.na(cas) && cas > 0 && !is.na(hop))
        round(hop / cas * 100, 1) else NA_real_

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

      shiny::validate(
        shiny::need("district_nom" %in% names(d),
                    "Colonne de district absente : taux d'attaque par district non calculable."),
        shiny::need("population_totale" %in% names(d),
                    "Population absente : taux d'attaque par district non calculable."),
        shiny::need(any(!is.na(d$cas_confirmes)),
                    "Cas confirmés non renseignés.")
      )
      ta_dist <- d |>
        dplyr::group_by(district_nom) |>
        dplyr::summarise(
          cas = if (all(is.na(cas_confirmes))) NA_real_
                else sum(cas_confirmes, na.rm = TRUE),
          pop = dplyr::first(population_totale),
          .groups = "drop"
        ) |>
        dplyr::filter(!is.na(cas), !is.na(pop), pop > 0) |>
        dplyr::mutate(
          ta = cas / pop * 1000,
          couleur = dplyr::case_when(
            ta > 10 ~ "#e74c3c",
            ta > 5  ~ "#e67e22",
            TRUE    ~ "#1C9950"
          )
        ) |>
        dplyr::arrange(dplyr::desc(ta))
      shiny::validate(shiny::need(
        nrow(ta_dist) > 0,
        "Aucun district avec cas et population exploitables."
      ))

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

      shiny::validate(
        shiny::need("age_groupe" %in% names(d),
                    "Colonne d'âge absente : létalité par âge non calculable."),
        shiny::need(any(!is.na(d$cas_confirmes)),
                    "Cas confirmés non renseignés."),
        shiny::need(any(!is.na(d$deces)),
                    "Décès non renseignés : létalité par âge non calculable.")
      )
      cfr_age <- d |>
        dplyr::group_by(age_groupe) |>
        dplyr::summarise(
          cas   = if (all(is.na(cas_confirmes))) NA_real_
                  else sum(cas_confirmes, na.rm = TRUE),
          deces = if (all(is.na(deces))) NA_real_
                  else sum(deces, na.rm = TRUE),
          .groups = "drop"
        ) |>
        dplyr::filter(!is.na(cas), cas > 0, !is.na(deces)) |>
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
      shiny::validate(shiny::need(
        nrow(cfr_age) > 0,
        "Aucun groupe d'âge avec cas et décès exploitables."
      ))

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
      all_alertes <- tryCatch(alertes_combinees(), error = function(e) NULL)
      ex <- tryCatch(exhaustivite_r(), error = function(e) NULL)

      # ── Indicateurs clés (NA si colonne absente ou vide) ────────────
      total_cas  <- dash_somme(d$cas_confirmes)
      total_dec  <- dash_somme(d$deces)
      cfr        <- if (!is.na(total_cas) && total_cas > 0 && !is.na(total_dec))
        round(total_dec / total_cas * 100, 2) else NA_real_
      tpr_m      <- dash_moyenne(d$tpr)
      tpr_moy    <- if (is.na(tpr_m)) NA_real_ else round(tpr_m * 100, 1)
      n_dist     <- if ("district_id" %in% names(d))
        dplyr::n_distinct(d$district_id) else NA_integer_
      rt_val     <- if (!is.null(rt) && nrow(rt) > 0) round(tail(rt$Rt_mean, 1), 2) else NA
      n_far_al   <- if (!is.null(far) && nrow(far) > 0)
        as.integer(sum(far$alerte, na.rm = TRUE)) else NA_integer_
      n_alertes  <- if (!is.null(all_alertes)) nrow(all_alertes) else NA_integer_
      n_meth     <- if (!is.null(all_alertes) && nrow(all_alertes) > 0)
        dplyr::n_distinct(all_alertes$Methode) else
          if (!is.null(all_alertes)) 0L else NA_integer_
      ex_moy     <- if (!is.null(ex) && nrow(ex) > 0 &&
                       any(!is.na(ex$pct_exhaustivite)))
        round(mean(ex$pct_exhaustivite, na.rm = TRUE), 0) else NA_real_
      ex_statut  <- if (!is.na(ex_moy)) {
        if (ex_moy >= 80) paste0("🟢 Exhaustivité ", ex_moy, "% (objectif atteint)")
        else paste0("🔴 Exhaustivité ", ex_moy, "% (sous l'objectif OMS de 80%)")
      } else "⚫ Exhaustivité non calculée"

      # ── Classification OMS (uniquement si TPR renseigné) ────────────
      statut_oms <- if (is.na(tpr_moy)) {
        "⚫ Statut OMS non déterminé (TPR non renseigné)"
      } else dplyr::case_when(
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
                  if (is.na(total_cas)) "—" else scales::comma(total_cas),
                  " cas sur ",
                  if (is.na(n_dist)) "N/D" else n_dist, " district(s)"
                ),
                shiny::tags$li(
                  shiny::strong("Létalité (CFR) : "),
                  if (!is.na(cfr)) paste0(cfr, "%") else "N/D",
                  if (!is.na(cfr) && cfr > 1)
                    shiny::span(class = "badge badge-danger ml-2",
                                "ÉLEVÉE") else ""
                ),
                shiny::tags$li(
                  shiny::strong("TPR moyen : "),
                  if (is.na(tpr_moy)) "—" else paste0(tpr_moy, "%"),
                  shiny::span(
                    class = glue::glue("badge badge-{
                      if (is.na(tpr_moy)) 'secondary' else
                      if (tpr_moy > 40) 'danger' else
                      if (tpr_moy > 15) 'warning' else 'success'
                    } ml-2"),
                    statut_oms
                  )
                ),
                shiny::tags$li(shiny::strong("Notification : "), ex_statut)
              ),

              shiny::hr(),
              shiny::h4("Alertes de détection"),
              if (is.na(n_alertes)) {
                shiny::div(
                  class = "alert alert-warning",
                  shiny::icon("circle-question"),
                  " Alertes non calculables : données manquantes ou insuffisantes (aucune conclusion)."
                )
              } else if (n_alertes > 0) {
                shiny::div(
                  class = "alert alert-danger",
                  shiny::icon("exclamation-triangle"),
                  shiny::strong(paste0(
                    " ", n_alertes,
                    " semaine(s) en alerte — ", n_meth,
                    " méthode(s) sur 3 (Farrington GLM · CUSUM · EWMA)"
                  ))
                )
              } else {
                shiny::div(
                  class = "alert alert-success",
                  shiny::icon("check-circle"),
                  " Aucune alerte détectée (Farrington GLM · CUSUM · EWMA)."
                )
              },
                      shiny::hr(),
              shiny::h4("Recommandations OMS"),
              shiny::tags$ol(
                if (!is.na(tpr_moy) && tpr_moy > 40)
                  shiny::tags$li("Renforcer immédiatement la distribution de MII et la pulvérisation intradomiciliaire."),
                if (!is.na(rt_val) && rt_val > 1)
                  shiny::tags$li("Mettre en œuvre une réponse d'urgence (stocks ACT, équipes d'intervention rapide)."),
                if (isTRUE(n_far_al > 0))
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


    # Sorties en rendu paresseux (défaut Shiny) : elles ne se calculent
    # qu'à la visite de l'onglet. Le forçage suspendWhenHidden=FALSE
    # précédent rendait 21 sorties au login, dont plot_canal en récursion
    # d'évaluations imbriquées qui figeait la session.

  })
}
