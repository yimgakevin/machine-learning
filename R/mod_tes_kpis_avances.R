# =============================================================================
# R/mod_tes_kpis_avances.R
# Module TES — KPIs Avancés pour Essais Cliniques Contrôlés
# Suivi détaillé : Baseline, Épidémiologie, Observance, Attrition, Clinique
# =============================================================================

# =============================================================================
# UI
# =============================================================================

#' UI des KPIs Avancés TES
#' @param id Namespace Shiny
#' @export
mod_tes_kpis_avances_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(

    # ── Système de navigation par onglets ──────────────────────────────────────
    bs4Dash::bs4TabCard(
      id = ns("kpis_tabs"), width = 12,
      status = "primary", solidHeader = TRUE,
      side = "left",

      # ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
      # Onglet 1 — INCLUSION & BASELINE
      # ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
      shiny::tabPanel(
        shiny::tagList(shiny::icon("user-check"), " Inclusion & Baseline"),

        # KPIs de couverture et d'équilibre
        shiny::fluidRow(
          shiny::uiOutput(ns("kpi_total_inclus")),
          shiny::uiOutput(ns("kpi_balance_arms")),
          shiny::uiOutput(ns("kpi_couverture_geo")),
          shiny::uiOutput(ns("kpi_ratio_sexe"))
        ),

        # Tableau d'équilibre des bras
        shiny::fluidRow(
          shiny::column(6,
            bs4Dash::bs4Card(
              title = shiny::tagList(
                shiny::icon("balance-scale"),
                " Équilibre des Bras (Allocation J0)"
              ),
              status = "info", solidHeader = TRUE, width = 12,
              collapsible = TRUE,
              shiny::tableOutput(ns("table_balance_arms"))
            )
          ),

          # Score de gravité
          shiny::column(6,
            bs4Dash::bs4Card(
              title = shiny::tagList(
                shiny::icon("heartbeat"),
                " Score de Gravité à l'Inclusion (J0)"
              ),
              status = "warning", solidHeader = TRUE, width = 12,
              collapsible = TRUE,
              shiny::tableOutput(ns("table_severity_baseline"))
            )
          )
        ),

        # Répartition géographique
        shiny::fluidRow(
          shiny::column(12,
            bs4Dash::bs4Card(
              title = shiny::tagList(
                shiny::icon("globe"),
                " Couverture Géographique"
              ),
              status = "primary", solidHeader = TRUE, width = 12,
              collapsible = TRUE,
              shiny::fluidRow(
                shiny::column(6,
                  plotly::plotlyOutput(ns("plot_geo_coverage"), height = "350px")
                ),
                shiny::column(6,
                  shiny::tableOutput(ns("table_geo_sites"))
                )
              )
            )
          )
        )
      ),

      # ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
      # Onglet 2 — EFFICACITÉ & ÉPIDÉMIOLOGIE
      # ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
      shiny::tabPanel(
        shiny::tagList(shiny::icon("chart-line"), " Efficacité"),

        # KPIs d'incidence
        shiny::fluidRow(
          shiny::uiOutput(ns("kpi_person_time")),
          shiny::uiOutput(ns("kpi_incidence_density")),
          shiny::uiOutput(ns("kpi_rrr")),
          shiny::uiOutput(ns("kpi_median_first_episode"))
        ),

        # Densité d'incidence par bras
        shiny::fluidRow(
          shiny::column(6,
            bs4Dash::bs4Card(
              title = shiny::tagList(
                shiny::icon("calculator"),
                " Densité d'Incidence (événements/personne-mois)"
              ),
              status = "danger", solidHeader = TRUE, width = 12,
              collapsible = TRUE,
              shiny::tableOutput(ns("table_incidence_density"))
            )
          ),

          # Réduction du risque relatif
          shiny::column(6,
            bs4Dash::bs4Card(
              title = shiny::tagList(
                shiny::icon("percent"),
                " Réduction du Risque Relatif (vs Placebo)"
              ),
              status = "success", solidHeader = TRUE, width = 12,
              collapsible = TRUE,
              shiny::tableOutput(ns("table_rrr_comparison"))
            )
          )
        ),

        # Courbe de Kaplan-Meier
        shiny::fluidRow(
          shiny::column(12,
            bs4Dash::bs4Card(
              title = shiny::tagList(
                shiny::icon("line-chart"),
                " Survie (Kaplan-Meier) : Délai avant 1er accès palustre"
              ),
              status = "info", solidHeader = TRUE, width = 12,
              collapsible = TRUE,
              shinyWidgets::pickerInput(ns("km_strate"),
                "Strate (variable de comparaison)",
                choices = c("Sexe" = "sexe", "Groupe d'âge" = "age_groupe",
                            "District" = "district_nom"),
                selected = "sexe"),
              plotly::plotlyOutput(ns("plot_km_curve"), height = "400px"),
              shiny::uiOutput(ns("logrank_resultat"))
            )
          )
        )
      ),

      # ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
      # Onglet 3 — OBSERVANCE & SÉCURITÉ
      # ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
      shiny::tabPanel(
        shiny::tagList(shiny::icon("tasks"), " Observance & Sécurité"),

        # KPIs d'observance
        shiny::fluidRow(
          shiny::uiOutput(ns("kpi_tct")),
          shiny::uiOutput(ns("kpi_indice_surveillance")),
          shiny::uiOutput(ns("kpi_ae_total")),
          shiny::uiOutput(ns("kpi_sae_total"))
        ),

        # Taux de complétude du traitement
        shiny::fluidRow(
          shiny::column(6,
            bs4Dash::bs4Card(
              title = shiny::tagList(
                shiny::icon("pills"),
                " Taux de Complétude du Traitement (TCT) par Bras"
              ),
              status = "warning", solidHeader = TRUE, width = 12,
              collapsible = TRUE,
              plotly::plotlyOutput(ns("plot_tct_by_arm"), height = "350px")
            )
          ),

          # Indice de surveillance
          shiny::column(6,
            bs4Dash::bs4Card(
              title = shiny::tagList(
                shiny::icon("calendar-check"),
                " Indice de Densité de Surveillance"
              ),
              status = "info", solidHeader = TRUE, width = 12,
              collapsible = TRUE,
              plotly::plotlyOutput(ns("plot_surveillance_density"), height = "350px")
            )
          )
        ),

        # Tableau des effets indésirables
        shiny::fluidRow(
          shiny::column(12,
            bs4Dash::bs4Card(
              title = shiny::tagList(
                shiny::icon("exclamation-triangle"),
                " Profil de Tolérance — Fièvre et Signes de Danger par Bras"
              ),
              status = "danger", solidHeader = TRUE, width = 12,
              collapsible = TRUE,
              shiny::div(
                style = "max-height: 400px; overflow-y: auto;",
                shiny::tableOutput(ns("table_adverse_events"))
              )
            )
          )
        )
      ),

      # ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
      # Onglet 4 — ATTRITION & SUIVI DE COHORTE
      # ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
      shiny::tabPanel(
        shiny::tagList(shiny::icon("chart-bar"), " Attrition"),

        # KPIs d'attrition
        shiny::fluidRow(
          shiny::uiOutput(ns("kpi_retention_rate")),
          shiny::uiOutput(ns("kpi_churn_rate")),
          shiny::uiOutput(ns("kpi_censure_diff")),
          shiny::uiOutput(ns("kpi_ltfu"))
        ),

        # Vitesse d'attrition par mois
        shiny::fluidRow(
          shiny::column(6,
            bs4Dash::bs4Card(
              title = shiny::tagList(
                shiny::icon("chart-area"),
                " Sorties (LTFU / Retrait) par Dernière Visite et par Bras"
              ),
              status = "danger", solidHeader = TRUE, width = 12,
              collapsible = TRUE,
              plotly::plotlyOutput(ns("plot_churn_monthly"), height = "350px")
            )
          ),

          # Effectifs restants
          shiny::column(6,
            bs4Dash::bs4Card(
              title = shiny::tagList(
                shiny::icon("users"),
                " Effectifs Présents par Jour d'Étude et par Bras"
              ),
              status = "info", solidHeader = TRUE, width = 12,
              collapsible = TRUE,
              plotly::plotlyOutput(ns("plot_cohort_size"), height = "350px")
            )
          )
        ),

        # Répartition des raisons de sortie
        shiny::fluidRow(
          shiny::column(12,
            bs4Dash::bs4Card(
              title = shiny::tagList(
                shiny::icon("door-open"),
                " Typologie des Sorties d'Étude (Issue OMS)"
              ),
              status = "warning", solidHeader = TRUE, width = 12,
              collapsible = TRUE,
              plotly::plotlyOutput(ns("plot_dropout_categories"), height = "380px")
            )
          )
        )
      ),

      # ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
      # Onglet 5 — PARAMÈTRES CLINIQUES & BIOLOGIQUES
      # ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━
      shiny::tabPanel(
        shiny::tagList(shiny::icon("flask"), " Paramètres Cliniques"),

        # KPIs biologiques
        shiny::fluidRow(
          shiny::uiOutput(ns("kpi_parasitemia_baseline")),
          shiny::uiOutput(ns("kpi_hb_baseline")),
          shiny::uiOutput(ns("kpi_hb_gain")),
          shiny::uiOutput(ns("kpi_parasitemia_clearance"))
        ),

        # Évolution de la parasitémie
        shiny::fluidRow(
          shiny::column(6,
            bs4Dash::bs4Card(
              title = shiny::tagList(
                shiny::icon("chart-line"),
                " Parasitémie Moyenne par Jour d'Étude (J0–J28)"
              ),
              status = "danger", solidHeader = TRUE, width = 12,
              collapsible = TRUE,
              plotly::plotlyOutput(ns("plot_parasitemia_trend"), height = "350px")
            )
          ),

          # Évolution de l'hémoglobine
          shiny::column(6,
            bs4Dash::bs4Card(
              title = shiny::tagList(
                shiny::icon("heart"),
                " Hémoglobine Moyenne par Jour d'Étude (J0–J28)"
              ),
              status = "success", solidHeader = TRUE, width = 12,
              collapsible = TRUE,
              plotly::plotlyOutput(ns("plot_hb_trend"), height = "350px")
            )
          )
        ),

        # Tableau récapitulatif
        shiny::fluidRow(
          shiny::column(12,
            bs4Dash::bs4Card(
              title = shiny::tagList(
                shiny::icon("table"),
                " Récapitulatif des Paramètres Biologiques par Bras"
              ),
              status = "info", solidHeader = TRUE, width = 12,
              collapsible = TRUE,
              shiny::tableOutput(ns("table_clinical_summary"))
            )
          )
        )
      )
    )
  )
}


# =============================================================================
# SERVER
# =============================================================================

#' Server des KPIs Avancés TES
#' @param id Namespace Shiny
#' @param reactive_data Objet réactif contenant les données d'étude TES
#' @export
mod_tes_kpis_avances_server <- function(id, reactive_data) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── Helpers ─────────────────────────────────────────────────────────────

    # Le site d'inclusion s'appelle `site_id` dans patients_tes ; certains
    # jeux importés le nomment `site`. NA si le jeu ne le porte pas.
    colonne_site <- function(data) {
      intersect(c("site_id", "site"), names(data))[1]
    }
    nb_sites <- function(data) {
      cs <- colonne_site(data)
      if (nrow(data) == 0 || is.na(cs)) return(NA_integer_)
      x <- as.character(data[[cs]])
      if (!any(!is.na(x) & nzchar(trimws(x)))) return(NA_integer_)
      dplyr::n_distinct(x[!is.na(x) & nzchar(trimws(x))])
    }

    fmt_num <- function(x, digits = 1) {
      x <- suppressWarnings(as.numeric(unname(x)))
      ifelse(
        is.na(x) | !is.finite(x), "N/D",
        formatC(x, format = "f", digits = digits, big.mark = " ")
      )
    }
    fmt_int <- function(x) fmt_num(x, digits = 0)

    table_message <- function(msg) {
      data.frame(Message = msg, check.names = FALSE, stringsAsFactors = FALSE)
    }

    plot_vide <- function(titre, message) {
      plotly::plot_ly(
        x = numeric(0), y = numeric(0), type = "scatter", mode = "lines"
      ) |>
        plotly::layout(
          title = list(text = titre),
          xaxis = list(visible = FALSE),
          yaxis = list(visible = FALSE),
          annotations = list(list(
            x = 0.5, y = 0.5, xref = "paper", yref = "paper",
            text = message, showarrow = FALSE,
            font = list(size = 13, color = "#6c757d")
          ))
        )
    }

    # Visites longitudinales rattachées à la cohorte (attribut posé par
    # enrichir_cohorte_tes) : source réelle des KPI d'observance, de tolérance
    # et des évolutions parasitémie / hémoglobine.
    visites_cohorte <- shiny::reactive({
      d <- reactive_data()
      v <- attr(d, "visites_tes")
      if (!is.data.frame(v) || nrow(v) == 0) return(NULL)
      v
    })

    # Visites réellement observées (présentes) : base du profil de tolérance
    visites_presentes <- shiny::reactive({
      v <- visites_cohorte()
      if (is.null(v)) return(NULL)
      vv <- as.data.frame(v)
      if ("present" %in% names(vv)) vv <- vv[vv$present %in% TRUE, , drop = FALSE]
      vv
    })

    # Nombre de visites planifiées (J0..J28 = 8 dans le schéma actuel)
    n_visites_planifiees <- shiny::reactive({
      v <- visites_cohorte()
      if (!is.null(v) && "jour_etude" %in% names(v)) {
        n <- dplyr::n_distinct(v$jour_etude, na.rm = TRUE)
        if (is.finite(n) && n >= 1) return(as.numeric(n))
      }
      8
    })

    # Dernière valeur observée par patient (visites présentes uniquement)
    derniere_valeur_visite <- function(colonne) {
      v <- visites_cohorte()
      if (is.null(v) ||
          !all(c("patient_id", "jour_etude", "present", colonne) %in% names(v))) {
        return(NULL)
      }
      vv <- as.data.frame(v)
      vv <- vv[vv$present %in% TRUE & !is.na(vv$jour_etude) &
                 !is.na(vv[[colonne]]), , drop = FALSE]
      if (nrow(vv) == 0) return(NULL)
      vv <- vv[order(vv$patient_id, vv$jour_etude), , drop = FALSE]
      vv$valeur <- suppressWarnings(as.numeric(vv[[colonne]]))
      vv |>
        dplyr::group_by(patient_id) |>
        dplyr::summarise(valeur = dplyr::last(valeur), .groups = "drop")
    }

    # ─────────────────────────────────────────────────────────────────────────
    # ONGLET 1 : INCLUSION & BASELINE
    # ─────────────────────────────────────────────────────────────────────────

    # KPI 1: Total inclus
    output$kpi_total_inclus <- shiny::renderUI({
      data <- reactive_data()
      n <- nrow(data)
      kpi_box(
        value = if (n == 0) NA_integer_ else n,
        subtitle = "Patients inclus",
        icon = shiny::icon("users"),
        color = if (n == 0) "secondary" else "primary",
        href = NULL
      )
    })

    # KPI 2: Équilibre des bras
    output$kpi_balance_arms <- shiny::renderUI({
      data <- reactive_data()
      if (nrow(data) == 0 || !("bras_traitement" %in% names(data))) {
        ratio_text <- "N/D"
        color <- "secondary"
      } else {
        br <- as.character(data$bras_traitement)
        br <- br[!is.na(br) & nzchar(trimws(br))]
        by_arm <- table(br)
        if (length(by_arm) == 0) {
          ratio_text <- "N/D"
          color <- "secondary"
        } else if (length(by_arm) > 1) {
          ratio_text <- paste(as.integer(by_arm), collapse = ":")
          cv <- stats::sd(as.numeric(by_arm)) / mean(as.numeric(by_arm))
          color <- if (!is.finite(cv)) "secondary"
                   else if (cv < 0.2) "success"
                   else if (cv < 0.3) "warning"
                   else "danger"
        } else {
          ratio_text <- paste(as.integer(by_arm), "seul")
          color <- "secondary"
        }
      }

      kpi_box(
        value = ratio_text,
        subtitle = "Ratio d'allocation",
        icon = shiny::icon("balance-scale"),
        color = color,
        href = NULL
      )
    })

    # KPI 3: Couverture géographique
    output$kpi_couverture_geo <- shiny::renderUI({
      data <- reactive_data()
      n_sites <- nb_sites(data)
      kpi_box(
        value = n_sites,
        subtitle = "Sites / Aires de santé",
        icon = shiny::icon("globe"),
        color = "info",
        href = NULL
      )
    })

    # KPI 4: Ratio sexe (M:F)
    output$kpi_ratio_sexe <- shiny::renderUI({
      data <- reactive_data()
      ratio_text <- "N/D"
      if (nrow(data) > 0 && "sexe" %in% names(data)) {
        sx <- toupper(trimws(as.character(data$sexe)))
        n_m <- sum(sx %in% c("M", "MASCULIN", "MALE", "H"), na.rm = TRUE)
        n_f <- sum(sx %in% c("F", "FEMININ", "FÉMININ", "FEMALE"), na.rm = TRUE)
        if (n_m + n_f > 0) ratio_text <- paste0(n_m, ":", n_f)
      }

      kpi_box(
        value = ratio_text,
        subtitle = "Ratio M:F",
        icon = shiny::icon("mars-double"),
        color = "secondary",
        href = NULL
      )
    })

    # Tableau équilibre des bras
    output$table_balance_arms <- shiny::renderTable({
      data <- reactive_data()
      if (nrow(data) == 0 || !("bras_traitement" %in% names(data))) return(NULL)
      d <- data.frame(bras = as.character(data$bras_traitement),
                      stringsAsFactors = FALSE)
      d <- d[!is.na(d$bras) & nzchar(d$bras), , drop = FALSE]
      if (nrow(d) == 0) return(table_message("Aucun bras de traitement renseigné."))
      ct <- d |>
        dplyr::count(bras, name = "n") |>
        dplyr::arrange(bras) |>
        as.data.frame()
      n_tot <- sum(ct$n)
      attrib <- n_tot / nrow(ct)
      data.frame(
        Bras = ct$bras,
        "N inclus" = ct$n,
        "Attendu (équilibré)" = round(attrib, 1),
        "% du total" = paste0(round(100 * ct$n / n_tot, 1), "%"),
        Statut = ifelse(abs(ct$n - attrib) <= 1, "Équilibré", "Déséquilibré"),
        check.names = FALSE, stringsAsFactors = FALSE
      )
    }, striped = TRUE, hover = TRUE)

    # Tableau gravité baseline (valeurs réelles J0)
    output$table_severity_baseline <- shiny::renderTable({
      data <- reactive_data()
      if (nrow(data) == 0 || !all(c("bras_traitement", "parasitemie_j0") %in% names(data))) {
        return(NULL)
      }
      d <- data.frame(
        bras = as.character(data$bras_traitement),
        para = suppressWarnings(as.numeric(data$parasitemie_j0)),
        hb = if ("hemoglobine_j0" %in% names(data)) suppressWarnings(as.numeric(data$hemoglobine_j0)) else NA_real_,
        temp = if ("temperature_j0" %in% names(data)) suppressWarnings(as.numeric(data$temperature_j0)) else NA_real_,
        danger = if ("signes_danger_j0" %in% names(data)) dash_oui(data$signes_danger_j0) else NA,
        stringsAsFactors = FALSE
      )
      d <- d[!is.na(d$bras), , drop = FALSE]
      if (nrow(d) == 0) return(NULL)
      moy_ou_nd <- function(v, digits = 1) {
        v <- suppressWarnings(as.numeric(v))
        if (all(is.na(v))) "N/D" else fmt_num(mean(v, na.rm = TRUE), digits)
      }
      res <- lapply(sort(unique(d$bras)), function(b) {
        x <- d[d$bras == b, , drop = FALSE]
        data.frame(
          Bras = b,
          N = nrow(x),
          "Parasitémie moy. J0 (p/µL)" = moy_ou_nd(x$para, 0),
          "Hb moy. J0 (g/dL)" = moy_ou_nd(x$hb, 1),
          "Temp. moy. J0 (°C)" = moy_ou_nd(x$temp, 1),
          "Signes danger J0 (%)" = if (all(is.na(x$danger))) "N/D" else paste0(fmt_num(100 * mean(x$danger, na.rm = TRUE), 1), "%"),
          check.names = FALSE, stringsAsFactors = FALSE
        )
      })
      do.call(rbind, res)
    }, striped = TRUE, hover = TRUE)

    # Plot couverture géographique
    output$plot_geo_coverage <- plotly::renderPlotly({
      titre <- "Répartition des inclusions par site"
      data <- reactive_data()
      cs <- colonne_site(data)
      if (nrow(data) == 0 || is.na(cs)) {
        return(plot_vide(titre, "Aucun site d'inclusion renseigné."))
      }
      tmp <- data.frame(site = as.character(data[[cs]]), stringsAsFactors = FALSE)
      tmp <- tmp[!is.na(tmp$site) & nzchar(tmp$site), , drop = FALSE]
      if (nrow(tmp) == 0) return(plot_vide(titre, "Aucun site d'inclusion renseigné."))
      geo_data <- tmp |>
        dplyr::count(site, name = "n") |>
        dplyr::arrange(n) |>
        as.data.frame()
      geo_data$site <- factor(geo_data$site, levels = geo_data$site)

      plotly::plot_ly(
        data = geo_data,
        x = ~n, y = ~site,
        type = "bar", orientation = "h",
        marker = list(color = "#3498db"),
        hovertemplate = "Site %{y}<br>%{x} patients<extra></extra>"
      ) |>
        plotly::layout(
          title = titre,
          xaxis = list(title = "Nombre de patients"),
          yaxis = list(title = "Site"),
          hovermode = "closest",
          margin = list(l = 100)
        )
    })

    # Tableau sites
    output$table_geo_sites <- shiny::renderTable({
      data <- reactive_data()
      cs <- colonne_site(data)
      if (nrow(data) == 0 || is.na(cs)) return(NULL)
      tmp <- data.frame(site = as.character(data[[cs]]), stringsAsFactors = FALSE)
      tmp <- tmp[!is.na(tmp$site) & nzchar(tmp$site), , drop = FALSE]
      if (nrow(tmp) == 0) return(NULL)
      ct <- tmp |>
        dplyr::count(site, name = "n") |>
        dplyr::arrange(dplyr::desc(n)) |>
        as.data.frame()
      data.frame(
        "Site / Aire" = ct$site,
        "N patients" = ct$n,
        "% couverture" = paste0(round(100 * ct$n / nrow(data), 1), "%"),
        check.names = FALSE, stringsAsFactors = FALSE
      )
    }, striped = TRUE, hover = TRUE)

    # ─────────────────────────────────────────────────────────────────────────
    # ONGLET 2 : EFFICACITÉ & ÉPIDÉMIOLOGIE
    # ─────────────────────────────────────────────────────────────────────────

    # KPI: Person-time total
    output$kpi_person_time <- shiny::renderUI({
      data <- reactive_data()
      person_months <- if (nrow(data) > 0 && "mois_suivi" %in% names(data)) {
        pm <- suppressWarnings(as.numeric(data$mois_suivi))
        if (all(is.na(pm))) NA_real_ else sum(pm, na.rm = TRUE)
      } else NA_real_

      kpi_box(
        value = if (is.na(person_months)) "N/D" else fmt_int(person_months),
        subtitle = "Personne-mois de suivi",
        icon = shiny::icon("hourglass-half"),
        color = "info",
        href = NULL
      )
    })

    # KPI: Densité d'incidence
    output$kpi_incidence_density <- shiny::renderUI({
      data <- reactive_data()
      incidence_txt <- "N/D"
      if (nrow(data) > 0 &&
          all(c("premier_episode", "mois_suivi") %in% names(data))) {
        pe <- suppressWarnings(as.numeric(data$premier_episode))
        pm <- suppressWarnings(as.numeric(data$mois_suivi))
        ok <- !is.na(pe) & !is.na(pm)
        if (any(ok)) {
          n_cases <- sum(pe[ok] == 1)
          person_months <- sum(pm[ok])
          if (is.finite(person_months) && person_months > 0) {
            incidence_txt <- paste0(fmt_num(100 * n_cases / person_months, 2),
                                    " cas/100 PM")
          }
        }
      }

      kpi_box(
        value = incidence_txt,
        subtitle = "Densité d'incidence globale",
        icon = shiny::icon("calculator"),
        color = "danger",
        href = NULL
      )
    })

    # KPI: RRR (vs bras de référence)
    output$kpi_rrr <- shiny::renderUI({
      data <- reactive_data()
      rrr_txt <- "N/D"
      ref_txt <- "RRR vs bras de référence"
      couleur <- "secondary"
      if (nrow(data) > 0 &&
          all(c("bras_traitement", "premier_episode") %in% names(data))) {
        res <- tryCatch(calculate_rrr(data), error = function(e) NULL)
        if (!is.null(res) && nrow(res) > 0) {
          ref <- attr(res, "reference_arm") %||% "référence"
          ref_txt <- paste0("RRR vs bras de référence (", ref, ")")
          vals <- res$rrr[!res$reference & !is.na(res$rrr) & is.finite(res$rrr)]
          if (length(vals) > 0) {
            rrr_txt <- paste0(fmt_num(mean(vals), 1), "%")
            couleur <- if (mean(vals) > 0) "success" else "warning"
          } else {
            ref_txt <- paste0(ref_txt, " : non estimable (données insuffisantes)")
          }
        }
      }

      kpi_box(
        value = rrr_txt,
        subtitle = ref_txt,
        icon = shiny::icon("percent"),
        color = couleur,
        href = NULL
      )
    })

    # KPI: Délai médian 1er épisode (parmi les événements)
    output$kpi_median_first_episode <- shiny::renderUI({
      data <- reactive_data()
      median_txt <- "N/D"
      if (nrow(data) > 0 &&
          all(c("premier_episode", "delai_premier_episode") %in% names(data))) {
        ev <- suppressWarnings(as.numeric(data$premier_episode)) == 1
        delais <- suppressWarnings(as.numeric(data$delai_premier_episode))[ev %in% TRUE]
        delais <- delais[!is.na(delais)]
        median_txt <- if (length(delais) > 0) {
          paste0(fmt_int(stats::median(delais)), " j (n=", length(delais), ")")
        } else {
          "Aucun événement"
        }
      }

      kpi_box(
        value = median_txt,
        subtitle = "Délai médian avant 1er accès (événements)",
        icon = shiny::icon("heartbeat"),
        color = "warning",
        href = NULL
      )
    })

    # Tableau densité d'incidence
    output$table_incidence_density <- shiny::renderTable({
      data <- reactive_data()
      if (nrow(data) == 0) return(NULL)
      if (!all(c("bras_traitement", "premier_episode", "mois_suivi") %in% names(data))) {
        return(table_message(
          "Colonnes requises absentes (bras_traitement, premier_episode, mois_suivi)."
        ))
      }
      inc <- tryCatch(calculate_incidence_density(data), error = function(e) NULL)
      if (is.null(inc) || nrow(inc) == 0) {
        return(table_message("Densité d'incidence non calculable."))
      }
      data.frame(
        Bras = inc$bras_traitement,
        "N participants" = inc$n_participants,
        "N cas" = inc$n_cases,
        "Personne-mois" = fmt_num(inc$person_months, 1),
        "Densité / 100 PM" = fmt_num(inc$incidence_per_100pm, 2),
        check.names = FALSE, stringsAsFactors = FALSE
      )
    }, striped = TRUE, hover = TRUE)

    # Tableau RRR
    output$table_rrr_comparison <- shiny::renderTable({
      data <- reactive_data()
      if (nrow(data) == 0) return(NULL)
      if (!all(c("bras_traitement", "premier_episode") %in% names(data))) {
        return(table_message(
          "Colonnes requises absentes (bras_traitement, premier_episode)."
        ))
      }
      rrr_reel <- tryCatch(calculate_rrr(data), error = function(e) NULL)
      if (is.null(rrr_reel) || nrow(rrr_reel) == 0) {
        return(table_message("RRR non calculable sur ces données."))
      }
      rrr_lab <- ifelse(
        rrr_reel$reference, "Référence",
        ifelse(is.na(rrr_reel$rrr) | !is.finite(rrr_reel$rrr),
               "Non estimable (données insuffisantes)",
               paste0(fmt_num(rrr_reel$rrr, 1), " % [",
                      fmt_num(rrr_reel$ic_lower, 1), " ; ",
                      fmt_num(rrr_reel$ic_upper, 1), " ]"))
      )
      data.frame(
        Bras = rrr_reel$bras_traitement,
        N = rrr_reel$n_total,
        Cas = rrr_reel$n_cases,
        "Incidence (%)" = fmt_num(rrr_reel$incidence_pct, 2),
        "RRR vs référence" = rrr_lab,
        check.names = FALSE, stringsAsFactors = FALSE
      )
    }, striped = TRUE, hover = TRUE)

    # ── KM réel : délai avant récidive par patient (colonnes enrichies) ────
    km_data <- shiny::reactive({
      data <- reactive_data()
      strate_col <- input$km_strate %||% "sexe"
      cols <- c("premier_episode", "delai_premier_episode", strate_col)
      if (nrow(data) == 0 || !all(cols %in% names(data))) return(NULL)
      d <- data.frame(
        time = suppressWarnings(as.numeric(data$delai_premier_episode)),
        event = suppressWarnings(as.integer(data$premier_episode)),
        strate = as.character(data[[strate_col]]),
        stringsAsFactors = FALSE
      )
      d <- d[!is.na(d$time) & d$time >= 0 & !is.na(d$event), , drop = FALSE]
      d$strate[is.na(d$strate) | !nzchar(d$strate)] <- "Non renseigné"
      if (nrow(d) < 10 || length(unique(d$strate)) < 2) return(NULL)
      d
    })

    # Estimateur produits-limites natif (pas de dépendance survival)
    estimer_km <- function(d) {
      d <- d[order(d$time), , drop = FALSE]
      temps_ev <- sort(unique(d$time[d$event == 1]))
      surv <- 1
      out <- data.frame(time = 0, surv = 1)
      for (tt in temps_ev) {
        n_at <- sum(d$time >= tt)
        if (n_at == 0) next
        deces <- sum(d$time == tt & d$event == 1)
        surv <- surv * (1 - deces / n_at)
        out <- rbind(out, data.frame(time = tt, surv = surv))
      }
      tmax <- suppressWarnings(max(d$time, na.rm = TRUE))
      if (is.finite(tmax) && tmax > max(out$time)) {
        out <- rbind(out, data.frame(time = tmax, surv = surv))
      }
      out
    }

    output$plot_km_curve <- plotly::renderPlotly({
      titre <- "Courbe de Kaplan-Meier — Délai avant 1er accès palustre"
      d <- km_data()
      if (is.null(d) || nrow(d) < 10) {
        return(plot_vide(titre, "Données de survie insuffisantes (≥ 10 patients et ≥ 2 strates requis)."))
      }

      strates <- sort(unique(d$strate))
      couleurs <- grDevices::colorRampPalette(
        c("#c0392b", "#e67e22", "#2ecc71", "#3498db", "#9b59b6")
      )(length(strates))
      p <- plotly::plot_ly()
      for (i in seq_along(strates)) {
        ds <- d[d$strate == strates[i], , drop = FALSE]
        km <- estimer_km(ds)
        n_ev <- sum(ds$event == 1, na.rm = TRUE)
        p <- p |>
          plotly::add_lines(
            data = km, x = ~time, y = ~surv,
            line = list(shape = "hv", color = couleurs[i], width = 2),
            name = paste0(strates[i], " (n=", nrow(ds), ", ev=", n_ev, ")"),
            hovertemplate = paste0(strates[i], "<br>Jour %{x}<br>",
                                   "Sans récidive : %{y:.1%}<extra></extra>")
          )
      }
      p |>
        plotly::layout(
          title = titre,
          xaxis = list(title = "Jours depuis le début du suivi"),
          yaxis = list(title = "Proportion sans récidive", range = c(0, 1.02)),
          hovermode = "x unified",
          legend = list(orientation = "h", y = -0.25)
        )
    })

    output$logrank_resultat <- shiny::renderUI({
      d <- km_data()
      if (is.null(d) || nrow(d) < 10) {
        return(shiny::div(class = "alert alert-secondary",
          shiny::icon("flask"), " Test log-rank indisponible (données insuffisantes)."))
      }
      lr <- tryCatch(logrank_test(d$time, d$event, d$strate),
                     error = function(e) NULL)
      if (is.null(lr) || is.na(lr$p_value)) {
        return(shiny::div(class = "alert alert-warning",
          shiny::icon("flask"), " Test log-rank non calculable (données insuffisantes ou absence d'événement)."))
      }
      couleur <- if (lr$p_value < 0.05) "danger" else "success"
      msg <- if (lr$p_value < 0.05) {
        "DIFFÉRENCE SIGNIFICATIVE entre les strates (p < 0.05)"
      } else {
        "Pas de différence significative entre les strates (p ≥ 0.05)"
      }
      shiny::div(class = paste0("alert alert-", couleur),
        shiny::icon("flask"), " ",
        shiny::strong("Test log-rank : "), msg,
        shiny::br(),
        shiny::tags$small(paste0("χ² = ", round(lr$chisq, 2),
                            " — ddl = 1 — p = ",
                            if (lr$p_value < 0.001) "< 0.001" else round(lr$p_value, 4))))
    })

    # ─────────────────────────────────────────────────────────────────────────
    # ONGLET 3 : OBSERVANCE & SÉCURITÉ
    # ─────────────────────────────────────────────────────────────────────────

    # KPI: TCT (Taux de Complétude du Traitement)
    output$kpi_tct <- shiny::renderUI({
      data <- reactive_data()
      tct_txt <- "N/D"
      if (nrow(data) > 0 && "doses_administrees" %in% names(data)) {
        doses_v <- suppressWarnings(as.numeric(data$doses_administrees))
        if (any(!is.na(doses_v))) {
          doses_admin <- sum(doses_v, na.rm = TRUE)
          doses_prev <- sum(!is.na(doses_v)) * 28
          tct <- if (doses_prev > 0) 100 * doses_admin / doses_prev else NA_real_
          if (is.finite(tct)) tct_txt <- paste0(fmt_num(tct, 1), "%")
        }
      }

      kpi_box(
        value = tct_txt,
        subtitle = "Complétude du traitement (doses observées / 28 j)",
        icon = shiny::icon("pills"),
        color = "warning",
        href = NULL
      )
    })

    # KPI: Indice de surveillance
    output$kpi_indice_surveillance <- shiny::renderUI({
      data <- reactive_data()
      n_plan <- n_visites_planifiees()
      indice_txt <- "N/D"
      if (nrow(data) > 0 && "visites_effectuees" %in% names(data)) {
        vis_v <- suppressWarnings(as.numeric(data$visites_effectuees))
        if (any(!is.na(vis_v))) {
          visites_eff <- sum(vis_v, na.rm = TRUE)
          visites_prev <- sum(!is.na(vis_v)) * n_plan
          indice <- if (visites_prev > 0) 100 * visites_eff / visites_prev else NA_real_
          if (is.finite(indice)) indice_txt <- paste0(fmt_num(indice, 1), "%")
        }
      }

      kpi_box(
        value = indice_txt,
        subtitle = paste0("Densité de surveillance (", n_plan, " visites planifiées)"),
        icon = shiny::icon("calendar-check"),
        color = "info",
        href = NULL
      )
    })

    # KPI: Fièvre (signe clinique de tolérance suivi dans visites_tes)
    output$kpi_ae_total <- shiny::renderUI({
      v <- visites_presentes()
      n <- if (!is.null(v) && "fievre" %in% names(v)) {
        f <- dash_oui(v$fievre)
        if (all(is.na(f))) NA_integer_ else as.integer(sum(f %in% TRUE))
      } else NA_integer_

      kpi_box(
        value = if (is.na(n)) "N/D" else n,
        subtitle = "Visites avec fièvre",
        icon = shiny::icon("thermometer-half"),
        color = "warning",
        href = NULL
      )
    })

    # KPI: Signes de danger (critère de gravité suivi dans visites_tes)
    output$kpi_sae_total <- shiny::renderUI({
      v <- visites_presentes()
      n <- if (!is.null(v) && "signes_danger" %in% names(v)) {
        dg <- dash_oui(v$signes_danger)
        if (all(is.na(dg))) NA_integer_ else as.integer(sum(dg %in% TRUE))
      } else NA_integer_

      kpi_box(
        value = if (is.na(n)) "N/D" else n,
        subtitle = "Visites avec signes de danger",
        icon = shiny::icon("exclamation-triangle"),
        color = if (!is.na(n) && n > 0) "danger" else "success",
        href = NULL
      )
    })

    # Plot TCT par bras
    output$plot_tct_by_arm <- plotly::renderPlotly({
      titre <- "Taux de Complétude du Traitement par Bras"
      data <- reactive_data()
      if (nrow(data) == 0 ||
          !all(c("bras_traitement", "doses_administrees") %in% names(data))) {
        return(plot_vide(titre, "Données de complétude indisponibles (doses administrées)."))
      }
      d <- data.frame(
        bras = as.character(data$bras_traitement),
        doses = suppressWarnings(as.numeric(data$doses_administrees)),
        stringsAsFactors = FALSE
      )
      d <- d[!is.na(d$bras), , drop = FALSE]
      if (nrow(d) == 0) return(plot_vide(titre, "Aucun bras de traitement renseigné."))

      agg <- d |>
        dplyr::group_by(bras) |>
        dplyr::summarise(
          n = sum(!is.na(doses)),
          doses_obs = sum(doses, na.rm = TRUE),
          .groups = "drop"
        ) |>
        dplyr::mutate(
          tct = ifelse(n > 0, 100 * doses_obs / (n * 28), NA_real_)
        ) |>
        dplyr::filter(is.finite(tct)) |>
        dplyr::arrange(bras) |>
        as.data.frame()
      if (nrow(agg) == 0) return(plot_vide(titre, "Taux de complétude non calculable."))

      plotly::plot_ly(
        data = agg, x = ~bras, y = ~tct,
        type = "bar",
        marker = list(color = "#27ae60"),
        text = ~paste0(round(tct, 1), "%"),
        textposition = "outside",
        hovertemplate = "%{x}<br>TCT : %{y:.1f}%<extra></extra>"
      ) |>
        plotly::layout(
          title = titre,
          xaxis = list(title = "Bras"),
          yaxis = list(title = "TCT (%)", range = c(0, 105)),
          hovermode = "closest",
          margin = list(t = 60)
        )
    })

    # Plot densité de surveillance
    output$plot_surveillance_density <- plotly::renderPlotly({
      titre <- "Indice de Densité de Surveillance par Bras"
      data <- reactive_data()
      n_plan <- n_visites_planifiees()
      if (nrow(data) == 0 ||
          !all(c("bras_traitement", "visites_effectuees") %in% names(data))) {
        return(plot_vide(titre, "Données de surveillance indisponibles (visites effectuées)."))
      }
      d <- data.frame(
        bras = as.character(data$bras_traitement),
        visites = suppressWarnings(as.numeric(data$visites_effectuees)),
        stringsAsFactors = FALSE
      )
      d <- d[!is.na(d$bras), , drop = FALSE]
      if (nrow(d) == 0) return(plot_vide(titre, "Aucun bras de traitement renseigné."))

      agg <- d |>
        dplyr::group_by(bras) |>
        dplyr::summarise(
          n = sum(!is.na(visites)),
          visites_obs = sum(visites, na.rm = TRUE),
          .groups = "drop"
        ) |>
        dplyr::mutate(
          indice = ifelse(n > 0, 100 * visites_obs / (n * n_plan), NA_real_)
        ) |>
        dplyr::filter(is.finite(indice)) |>
        dplyr::arrange(bras) |>
        as.data.frame()
      if (nrow(agg) == 0) return(plot_vide(titre, "Indice de surveillance non calculable."))

      plotly::plot_ly(
        data = agg, x = ~bras, y = ~indice,
        type = "bar",
        marker = list(color = "#3498db"),
        text = ~paste0(round(indice, 1), "%"),
        textposition = "outside",
        hovertemplate = "%{x}<br>Indice : %{y:.1f}%<extra></extra>"
      ) |>
        plotly::layout(
          title = titre,
          xaxis = list(title = "Bras"),
          yaxis = list(title = "Indice (%)", range = c(0, 105)),
          hovermode = "closest",
          margin = list(t = 60)
        )
    })

    # Tableau tolérance (fièvre, signes de danger, température) par bras
    output$table_adverse_events <- shiny::renderTable({
      v <- visites_presentes()
      if (is.null(v) || nrow(v) == 0 || !"bras_traitement" %in% names(v)) {
        return(table_message(
          "Données de visites TES requises absentes (profil de tolérance indisponible)."
        ))
      }
      vv <- as.data.frame(v)
      vv$bras <- as.character(vv$bras_traitement)
      vv <- vv[!is.na(vv$bras), , drop = FALSE]
      if (nrow(vv) == 0) return(table_message("Bras de traitement non renseigné dans les visites."))

      res <- lapply(sort(unique(vv$bras)), function(b) {
        x <- vv[vv$bras == b, , drop = FALSE]
        n <- nrow(x)
        fievre_lab <- "N/D"
        if ("fievre" %in% names(x)) {
          f <- dash_oui(x$fievre)
          if (any(!is.na(f))) {
            fievre_lab <- paste0(sum(f %in% TRUE), " (",
                                 fmt_num(100 * mean(f, na.rm = TRUE), 1), "%)")
          }
        }
        danger_lab <- "N/D"
        if ("signes_danger" %in% names(x)) {
          dg <- dash_oui(x$signes_danger)
          if (any(!is.na(dg))) {
            danger_lab <- paste0(sum(dg %in% TRUE), " (",
                                 fmt_num(100 * mean(dg, na.rm = TRUE), 1), "%)")
          }
        }
        temp_lab <- "N/D"
        if ("temperature" %in% names(x)) {
          t <- suppressWarnings(as.numeric(x$temperature))
          if (!all(is.na(t))) temp_lab <- fmt_num(mean(t, na.rm = TRUE), 1)
        }
        data.frame(
          Bras = b,
          Visites = n,
          "Fièvre n (%)" = fievre_lab,
          "Signes de danger n (%)" = danger_lab,
          "Température moy. (°C)" = temp_lab,
          check.names = FALSE, stringsAsFactors = FALSE
        )
      })
      do.call(rbind, res)
    }, striped = TRUE, hover = TRUE)

    # ─────────────────────────────────────────────────────────────────────────
    # ONGLET 4 : ATTRITION & SUIVI DE COHORTE
    # ─────────────────────────────────────────────────────────────────────────

    # KPI: Rétention
    output$kpi_retention_rate <- shiny::renderUI({
      data <- reactive_data()
      retention_txt <- "N/D"
      if (nrow(data) > 0 && "statut_final" %in% names(data)) {
        st <- as.character(data$statut_final)
        ok <- !is.na(st) & nzchar(trimws(st))
        if (any(ok)) {
          n_ret <- sum(st[ok] %in% c("ACPR", "ETF", "LCF", "LPF"))
          retention_txt <- paste0(fmt_num(100 * n_ret / sum(ok), 1), "%")
        }
      }

      kpi_box(
        value = retention_txt,
        subtitle = "Taux de rétention (issue documentée)",
        icon = shiny::icon("users"),
        color = "success",
        href = NULL
      )
    })

    # KPI: Churn rate
    output$kpi_churn_rate <- shiny::renderUI({
      data <- reactive_data()
      churn_txt <- "N/D"
      if (nrow(data) > 0 && "statut_final" %in% names(data)) {
        st <- as.character(data$statut_final)
        ok <- !is.na(st) & nzchar(trimws(st))
        if (any(ok)) {
          n_drop <- sum(st[ok] %in% c("LTFU", "Retrait"))
          churn_txt <- paste0(fmt_num(100 * n_drop / sum(ok), 1), "%")
        }
      }

      kpi_box(
        value = churn_txt,
        subtitle = "Taux d'attrition (LTFU / Retrait)",
        icon = shiny::icon("door-open"),
        color = "danger",
        href = NULL
      )
    })

    # KPI: Censure différentielle
    output$kpi_censure_diff <- shiny::renderUI({
      data <- reactive_data()
      censure_txt <- "N/D"
      if (nrow(data) > 0 &&
          all(c("bras_traitement", "statut_final") %in% names(data))) {
        st <- as.character(data$statut_final)
        br <- as.character(data$bras_traitement)
        ok <- !is.na(br) & !is.na(st) & nzchar(trimws(st))
        d <- data.frame(
          bras = br[ok],
          dropout = st[ok] %in% c("LTFU", "Retrait"),
          stringsAsFactors = FALSE
        )
        if (nrow(d) > 0) {
          att <- d |>
            dplyr::group_by(bras) |>
            dplyr::summarise(pct = 100 * mean(dropout), .groups = "drop")
          if (nrow(att) <= 1) {
            censure_txt <- "Monoarm"
          } else if (!is.finite(stats::sd(att$pct)) || mean(att$pct) <= 0) {
            censure_txt <- "Équilibré"
          } else {
            cv <- stats::sd(att$pct) / mean(att$pct)
            censure_txt <- if (cv < 0.15) "Équilibré" else "Différentiel"
          }
        }
      }

      kpi_box(
        value = censure_txt,
        subtitle = "Biais de censure (attrition par bras)",
        icon = shiny::icon("warning"),
        color = "info",
        href = NULL
      )
    })

    # KPI: LTFU
    output$kpi_ltfu <- shiny::renderUI({
      data <- reactive_data()
      ltfu_n <- if (nrow(data) > 0 && "statut_final" %in% names(data)) {
        st <- as.character(data$statut_final)
        if (all(is.na(st))) NA_integer_ else sum(st == "LTFU", na.rm = TRUE)
      } else NA_integer_

      kpi_box(
        value = if (is.na(ltfu_n)) "N/D" else ltfu_n,
        subtitle = "Perdus de vue",
        icon = shiny::icon("question-circle"),
        color = "warning",
        href = NULL
      )
    })

    # Plot sorties par dernière visite et par bras
    output$plot_churn_monthly <- plotly::renderPlotly({
      titre <- "Sorties (LTFU / Retrait) par Dernière Visite et par Bras"
      data <- reactive_data()
      v <- visites_cohorte()
      if (nrow(data) == 0 || !("id" %in% names(data)) ||
          !("statut_final" %in% names(data)) ||
          is.null(v) ||
          !all(c("patient_id", "jour_etude", "present", "bras_traitement") %in% names(v))) {
        return(plot_vide(titre, "Visites longitudinales requises pour l'attrition."))
      }
      st <- as.character(data$statut_final)
      ids_sortie <- as.character(data$id[st %in% c("LTFU", "Retrait") & !is.na(st)])
      if (length(ids_sortie) == 0) {
        return(plot_vide(titre, "Aucune sortie (LTFU / Retrait) dans la cohorte."))
      }
      vv <- as.data.frame(v)
      vv <- vv[vv$present %in% TRUE &
                 as.character(vv$patient_id) %in% ids_sortie &
                 !is.na(vv$jour_etude), , drop = FALSE]
      if (nrow(vv) == 0) {
        return(plot_vide(titre, "Aucune visite observée pour les patients sortis."))
      }
      vv <- vv[order(vv$patient_id, vv$jour_etude), , drop = FALSE]
      dernier <- vv |>
        dplyr::group_by(patient_id) |>
        dplyr::summarise(
          jour = max(jour_etude, na.rm = TRUE),
          bras = as.character(dplyr::last(bras_traitement)),
          .groups = "drop"
        )
      tab <- dernier |>
        dplyr::count(jour, bras, name = "n") |>
        dplyr::arrange(jour, bras) |>
        as.data.frame()
      tab$jour_lab <- factor(
        paste0("J", tab$jour),
        levels = paste0("J", sort(unique(tab$jour)))
      )

      plotly::plot_ly(
        data = tab, x = ~jour_lab, y = ~n, color = ~bras,
        type = "bar",
        colors = c("#1b9e77", "#d95f02", "#7570b3", "#e7298a", "#66a61e"),
        hovertemplate = "%{x}<br>%{y} sortie(s)<extra>%{fullData.name}</extra>"
      ) |>
        plotly::layout(
          title = titre,
          barmode = "stack",
          xaxis = list(title = "Dernière visite observée", type = "category"),
          yaxis = list(title = "Nombre de sorties"),
          hovermode = "x unified",
          legend = list(title = list(text = "Bras"))
        )
    })

    # Plot effectifs présents par jour d'étude et par bras
    output$plot_cohort_size <- plotly::renderPlotly({
      titre <- "Effectifs Présents par Jour d'Étude et par Bras"
      v <- visites_cohorte()
      if (is.null(v) ||
          !all(c("jour_etude", "present", "bras_traitement") %in% names(v))) {
        return(plot_vide(titre, "Visites longitudinales requises."))
      }
      vv <- as.data.frame(v)
      vv <- vv[vv$present %in% TRUE & !is.na(vv$jour_etude) &
                 !is.na(vv$bras_traitement), , drop = FALSE]
      if (nrow(vv) == 0) return(plot_vide(titre, "Aucune visite présente enregistrée."))

      jours <- sort(unique(vv$jour_etude))
      bras_lv <- sort(unique(as.character(vv$bras_traitement)))
      p <- plotly::plot_ly()
      for (b in bras_lv) {
        eb <- vv[as.character(vv$bras_traitement) == b, , drop = FALSE] |>
          dplyr::count(jour = jour_etude, name = "n") |>
          as.data.frame()
        eb <- merge(data.frame(jour = jours), eb, by = "jour", all.x = TRUE)
        eb$n[is.na(eb$n)] <- 0
        eb <- eb[order(eb$jour), , drop = FALSE]
        p <- p |>
          plotly::add_trace(
            data = eb, x = ~jour, y = ~n, name = b,
            type = "scatter", mode = "lines+markers",
            line = list(width = 2), marker = list(size = 7),
            hovertemplate = paste0(b, " — J%{x}<br>%{y} patients présents<extra></extra>")
          )
      }
      p |>
        plotly::layout(
          title = titre,
          xaxis = list(title = "Jour d'étude"),
          yaxis = list(title = "Patients présents"),
          hovermode = "x unified",
          legend = list(orientation = "h", y = -0.2)
        )
    })

    # Plot typologie des sorties (issue OMS)
    output$plot_dropout_categories <- plotly::renderPlotly({
      titre <- "Typologie des Sorties d'Étude (Issue OMS) par Bras"
      data <- reactive_data()
      if (nrow(data) == 0 ||
          !all(c("bras_traitement", "classification") %in% names(data))) {
        return(plot_vide(titre, "Issue OMS (classification) requise pour la typologie des sorties."))
      }
      d <- data.frame(
        bras = as.character(data$bras_traitement),
        cls = as.character(data$classification),
        motif = if ("motif" %in% names(data)) as.character(data$motif) else NA_character_,
        stringsAsFactors = FALSE
      )
      d <- d[!is.na(d$bras) & !is.na(d$cls) & nzchar(d$cls), , drop = FALSE]
      if (nrow(d) == 0) return(plot_vide(titre, "Aucune issue OMS renseignée."))
      d$cat <- d$cls
      lt <- d$cls == "LTFU" & !is.na(d$motif) & grepl("J[0-9]+", d$motif)
      if (any(lt)) {
        jours <- sub(".*(J[0-9]+).*", "\\1", d$motif[lt])
        d$cat[lt] <- paste0("LTFU (", jours, ")")
      }
      tab <- d |>
        dplyr::count(bras, cat, name = "n") |>
        dplyr::arrange(bras, cat) |>
        as.data.frame()

      plotly::plot_ly(
        data = tab, x = ~bras, y = ~n, color = ~cat,
        type = "bar",
        colors = c("#27ae60", "#e67e22", "#c0392b", "#8e44ad", "#2980b9"),
        hovertemplate = "%{x}<br>%{y} patient(s)<extra>%{fullData.name}</extra>"
      ) |>
        plotly::layout(
          title = titre,
          barmode = "stack",
          xaxis = list(title = "Bras"),
          yaxis = list(title = "Nombre de patients"),
          hovermode = "x unified",
          legend = list(title = list(text = "Issue OMS"))
        )
    })

    # ─────────────────────────────────────────────────────────────────────────
    # ONGLET 5 : PARAMÈTRES CLINIQUES
    # ─────────────────────────────────────────────────────────────────────────

    # KPI: Parasitémie baseline
    output$kpi_parasitemia_baseline <- shiny::renderUI({
      data <- reactive_data()
      para_txt <- "N/D"
      if (nrow(data) > 0 && "parasitemie_j0" %in% names(data)) {
        para <- suppressWarnings(as.numeric(data$parasitemie_j0))
        if (!all(is.na(para))) {
          para_txt <- paste0(fmt_int(mean(para, na.rm = TRUE)), " p/µL")
        }
      }

      kpi_box(
        value = para_txt,
        subtitle = "Parasitémie moyenne J0",
        icon = shiny::icon("bug"),
        color = "danger",
        href = NULL
      )
    })

    # KPI: Hb baseline
    output$kpi_hb_baseline <- shiny::renderUI({
      data <- reactive_data()
      hb_txt <- "N/D"
      if (nrow(data) > 0 && "hemoglobine_j0" %in% names(data)) {
        hb <- suppressWarnings(as.numeric(data$hemoglobine_j0))
        if (!all(is.na(hb))) {
          hb_txt <- paste0(fmt_num(mean(hb, na.rm = TRUE), 1), " g/dL")
        }
      }

      kpi_box(
        value = hb_txt,
        subtitle = "Hémoglobine moyenne J0",
        icon = shiny::icon("heart"),
        color = "info",
        href = NULL
      )
    })

    # KPI: Gain d'Hb (dernière visite observée - J0)
    output$kpi_hb_gain <- shiny::renderUI({
      data <- reactive_data()
      gain_txt <- "N/D"
      fin <- derniere_valeur_visite("hemoglobine")
      if (nrow(data) > 0 && all(c("id", "hemoglobine_j0") %in% names(data)) &&
          !is.null(fin)) {
        d0 <- data.frame(
          patient_id = as.character(data$id),
          hb_j0 = suppressWarnings(as.numeric(data$hemoglobine_j0)),
          stringsAsFactors = FALSE
        )
        m <- dplyr::inner_join(d0, fin, by = "patient_id")
        m$gain <- m$valeur - m$hb_j0
        gain <- mean(m$gain, na.rm = TRUE)
        if (is.finite(gain)) {
          gain_txt <- paste0(if (gain >= 0) "+" else "", fmt_num(gain, 1), " g/dL")
        }
      }

      kpi_box(
        value = gain_txt,
        subtitle = "Gain d'Hb moyen (dernière visite - J0)",
        icon = shiny::icon("arrow-up"),
        color = "success",
        href = NULL
      )
    })

    # KPI: Clairance parasitologique à J3 (parasitémie nulle)
    output$kpi_parasitemia_clearance <- shiny::renderUI({
      v <- visites_cohorte()
      clear_txt <- "N/D"
      if (!is.null(v) &&
          all(c("jour_etude", "present", "parasitemie") %in% names(v))) {
        vv <- as.data.frame(v)
        z <- vv[vv$jour_etude == 3 & vv$present %in% TRUE &
                  !is.na(vv$parasitemie), , drop = FALSE]
        if (nrow(z) > 0) {
          p3 <- suppressWarnings(as.numeric(z$parasitemie))
          clear_txt <- paste0(fmt_num(100 * mean(p3 == 0, na.rm = TRUE), 1), "%")
        }
      }

      kpi_box(
        value = clear_txt,
        subtitle = "Clairance parasitologique à J3 (parasitémie nulle)",
        icon = shiny::icon("check-circle"),
        color = "warning",
        href = NULL
      )
    })

    # Tracé d'une moyenne longitudinale par jour d'étude et par bras
    tracer_tendance <- function(colonne, titre, titre_y, log_y = FALSE,
                                fmt_y = ".2f") {
      v <- visites_cohorte()
      if (is.null(v) ||
          !all(c("jour_etude", "present", "bras_traitement", colonne) %in% names(v))) {
        return(plot_vide(titre, "Visites TES requises absentes."))
      }
      vv <- as.data.frame(v)
      vv <- vv[vv$present %in% TRUE & !is.na(vv$jour_etude) &
                 !is.na(vv[[colonne]]), , drop = FALSE]
      if (nrow(vv) == 0) return(plot_vide(titre, "Aucune mesure disponible."))
      vv$jour <- as.numeric(vv$jour_etude)
      vv$valeur <- suppressWarnings(as.numeric(vv[[colonne]]))
      vv$bras <- as.character(vv$bras_traitement)
      agg <- vv |>
        dplyr::group_by(jour, bras) |>
        dplyr::summarise(
          moy = mean(valeur, na.rm = TRUE),
          n = sum(!is.na(valeur)),
          .groups = "drop"
        ) |>
        dplyr::filter(is.finite(moy)) |>
        as.data.frame()
      if (nrow(agg) == 0) return(plot_vide(titre, "Aucune mesure disponible."))
      agg <- agg[order(agg$bras, agg$jour), , drop = FALSE]

      p <- plotly::plot_ly()
      for (b in sort(unique(agg$bras))) {
        ab <- agg[agg$bras == b, , drop = FALSE]
        p <- p |>
          plotly::add_trace(
            data = ab, x = ~jour, y = ~moy,
            type = "scatter", mode = "lines+markers",
            name = b,
            line = list(width = 2),
            marker = list(size = 7),
            hovertemplate = paste0(b, " — J%{x}<br>%{y:", fmt_y, "}<extra></extra>")
          )
      }
      type_y <- if (log_y && all(agg$moy > 0)) "log" else "linear"
      p |>
        plotly::layout(
          title = titre,
          xaxis = list(title = "Jour d'étude"),
          yaxis = list(title = titre_y, type = type_y),
          hovermode = "x unified",
          legend = list(orientation = "h", y = -0.25)
        )
    }

    # Plot parasitémie
    output$plot_parasitemia_trend <- plotly::renderPlotly({
      tracer_tendance(
        "parasitemie", "Parasitémie Moyenne par Jour d'Étude",
        "Parasites/µL", log_y = TRUE, fmt_y = ",.0f"
      )
    })

    # Plot Hb
    output$plot_hb_trend <- plotly::renderPlotly({
      tracer_tendance(
        "hemoglobine", "Hémoglobine Moyenne par Jour d'Étude",
        "Hémoglobine (g/dL)", log_y = FALSE, fmt_y = ".2f"
      )
    })

    # Tableau récapitulatif clinique par bras
    output$table_clinical_summary <- shiny::renderTable({
      data <- reactive_data()
      if (nrow(data) == 0 || !("bras_traitement" %in% names(data))) {
        return(table_message("Données TES requises absentes (bras_traitement)."))
      }
      d <- data.frame(
        patient_id = if ("id" %in% names(data)) as.character(data$id) else as.character(seq_len(nrow(data))),
        bras = as.character(data$bras_traitement),
        pj0 = if ("parasitemie_j0" %in% names(data)) suppressWarnings(as.numeric(data$parasitemie_j0)) else NA_real_,
        hbj0 = if ("hemoglobine_j0" %in% names(data)) suppressWarnings(as.numeric(data$hemoglobine_j0)) else NA_real_,
        stringsAsFactors = FALSE
      )
      d <- d[!is.na(d$bras), , drop = FALSE]
      if (nrow(d) == 0) return(NULL)

      hb_fin <- derniere_valeur_visite("hemoglobine")
      if (!is.null(hb_fin)) {
        hb_fin <- dplyr::rename(hb_fin, hb_fin = valeur)
        d <- dplyr::left_join(d, hb_fin, by = "patient_id")
      } else {
        d$hb_fin <- NA_real_
      }

      v <- visites_cohorte()
      if (!is.null(v) &&
          all(c("patient_id", "jour_etude", "present", "parasitemie") %in% names(v))) {
        vv <- as.data.frame(v)
        z <- vv[vv$jour_etude == 3 & vv$present %in% TRUE &
                  !is.na(vv$parasitemie), , drop = FALSE]
        if (nrow(z) > 0) {
          cl <- data.frame(
            patient_id = as.character(z$patient_id),
            clair_j3 = suppressWarnings(as.numeric(z$parasitemie)) == 0,
            stringsAsFactors = FALSE
          )
          d <- dplyr::left_join(d, cl, by = "patient_id")
        } else {
          d$clair_j3 <- NA
        }
      } else {
        d$clair_j3 <- NA
      }

      d$gain <- d$hb_fin - d$hbj0
      res <- lapply(sort(unique(d$bras)), function(b) {
        x <- d[d$bras == b, , drop = FALSE]
        data.frame(
          Bras = b,
          N = nrow(x),
          "Parasitémie moy. J0 (p/µL)" = fmt_int(mean(x$pj0, na.rm = TRUE)),
          "Hb moy. J0 (g/dL)" = fmt_num(mean(x$hbj0, na.rm = TRUE), 1),
          "Hb moy. dernière visite (g/dL)" = fmt_num(mean(x$hb_fin, na.rm = TRUE), 1),
          "Gain Hb moyen (g/dL)" = fmt_num(mean(x$gain, na.rm = TRUE), 1),
          "Clairance J3 (%)" = if (all(is.na(x$clair_j3))) "N/D" else paste0(fmt_num(100 * mean(x$clair_j3, na.rm = TRUE), 1), "%"),
          check.names = FALSE, stringsAsFactors = FALSE
        )
      })
      do.call(rbind, res)
    }, striped = TRUE, hover = TRUE)
  })
}
