# =============================================================================
# R/dashboard_tab_epidemio.R
# SOUS-VUE 2 — PROFIL ÉPIDÉMIOLOGIQUE
#
# Distribution de l'âge, sexe, cas confirmés croisés âge/sexe, évolution
# mensuelle et saisonnière, comparaison entre districts, catégories de
# population (bras d'étude).
# =============================================================================

#' @export
dash_epidemio_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::fluidRow(
    shiny::column(6,
      bs4Dash::bs4Card(
        title = shiny::tagList(shiny::icon("users"), " Cas confirmés par groupe d'âge"),
        status = "warning", solidHeader = TRUE, width = 12,
        plotly::plotlyOutput(ns("age_pos"), height = "350px")
      )
    ),
    shiny::column(6,
      bs4Dash::bs4Card(
        title = shiny::tagList(shiny::icon("venus-mars"), " Cas confirmés selon le sexe"),
        status = "info", solidHeader = TRUE, width = 12,
        plotly::plotlyOutput(ns("sexe_pos"), height = "350px")
      )
    ),
    shiny::column(6,
      bs4Dash::bs4Card(
        title = shiny::tagList(shiny::icon("calendar"),
                               " Évolution mensuelle des cas confirmés"),
        status = "primary", solidHeader = TRUE, width = 12,
        plotly::plotlyOutput(ns("evol_mens"), height = "350px")
      )
    ),
    shiny::column(6,
      bs4Dash::bs4Card(
        title = shiny::tagList(shiny::icon("cloud-rain"), " Saisonnalité"),
        status = "secondary", solidHeader = TRUE, width = 12,
        shiny::p(class = "text-muted small",
          "Répartition des cas par trimestre calendaire (proxy de saisonnalité)."),
        plotly::plotlyOutput(ns("saison"), height = "300px")
      )
    ),
    shiny::column(12,
      bs4Dash::bs4Card(
        title = shiny::tagList(shiny::icon("ranking-star"),
                               " Comparaison entre districts"),
        status = "success", solidHeader = TRUE, width = 12,
        plotly::plotlyOutput(ns("dist_comp"), height = "380px")
      )
    ),
    shiny::column(12,
      bs4Dash::bs4Card(
        title = shiny::tagList(shiny::icon("layer-group"),
                               " Répartition par catégorie de population (bras d'étude)"),
        status = "gray-dark", solidHeader = TRUE, width = 12,
        shiny::conditionalPanel(
          condition = sprintf("output['%s'] === null", ns("pop_plot")),
          shiny::p("Variable non disponible.")
        ),
        plotly::plotlyOutput(ns("pop_plot"), height = "320px")
      )
    )
  )
}

#' @export
dash_epidemio_server <- function(id, data) {
  shiny::moduleServer(id, function(input, output, session) {

    pos_vec <- function(d) {
      if ("cas_positif" %in% names(d)) return(d$cas_positif %in% 1)
      dash_positif(d[[dash_col(d, c("test_TDR", "tdr"))]]) |
        dash_positif(d[[dash_col(d, c("goutte_epaisse"))]])
    }

    output$age_pos <- plotly::renderPlotly({
      d <- data()
      age_num <- suppressWarnings(as.numeric(d$age))
      shiny::req(!all(is.na(age_num)))
      g <- data.frame(
        classe = dash_classe_age(age_num),
        pos = pos_vec(d)
      ) |>
        tidyr::drop_na(classe) |>
        dplyr::group_by(classe) |>
        dplyr::summarise(
          Confirmes = sum(pos, na.rm = TRUE),
          Patients = dplyr::n(),
          .groups = "drop"
        )
      plotly::plot_ly(g) |>
        plotly::add_bars(x = ~classe, y = ~Patients, name = "Consultations",
                         marker = list(color = "#d5dbdb")) |>
        plotly::add_bars(x = ~classe, y = ~Confirmes, name = "Cas confirmés",
                         marker = list(color = PAL_POS)) |>
        plotly::layout(
          barmode = "group",
          xaxis = list(title = "", categoryorder = "array",
                       categoryarray = c("0–11 mois", "12–23 mois", "24–59 mois",
                                         "5–14 ans", "15–24 ans", "25–49 ans", "50+ ans")),
          yaxis = list(title = "Effectif"),
          legend = list(orientation = "h", x = 0, y = 1.12),
          margin = list(l = 10, r = 10, t = 10, b = 60)
        )
    })

    output$sexe_pos <- plotly::renderPlotly({
      d <- data()
      shiny::req("sexe" %in% names(d))
      g <- data.frame(sexe = toupper(as.character(d$sexe)), pos = pos_vec(d)) |>
        tidyr::drop_na(sexe) |>
        dplyr::group_by(sexe) |>
        dplyr::summarise(
          Confirmes = sum(pos, na.rm = TRUE),
          Patients = dplyr::n(),
          .groups = "drop"
        ) |>
        dplyr::mutate(sexe = dplyr::if_else(sexe == "F", "Féminin", "Masculin"))
      plotly::plot_ly(g) |>
        plotly::add_bars(x = ~sexe, y = ~Patients, name = "Consultations",
                         marker = list(color = "#d5dbdb")) |>
        plotly::add_bars(x = ~sexe, y = ~Confirmes, name = "Cas confirmés",
                         marker = list(color = PAL_POS)) |>
        plotly::layout(
          barmode = "group",
          xaxis = list(title = ""), yaxis = list(title = "Effectif"),
          legend = list(orientation = "h", x = 0, y = 1.12),
          margin = list(l = 10, r = 10, t = 10, b = 40)
        )
    })

    output$evol_mens <- plotly::renderPlotly({
      d <- data()
      dt <- suppressWarnings(as.Date(d$date))
      shiny::req(!all(is.na(dt)))
      g <- data.frame(
        mois = lubridate::floor_date(dt, unit = "month"),
        pos = as.numeric(pos_vec(d))
      ) |>
        dplyr::group_by(mois) |>
        dplyr::summarise(confirmes = sum(pos, na.rm = TRUE), .groups = "drop") |>
        dplyr::arrange(mois)
      plotly::plot_ly(g, x = ~mois, y = ~confirmes) |>
        plotly::add_bars(name = "Cas confirmés", marker = list(color = PAL_POS),
                         hovertemplate = "%{x|%b %Y}<br>%{y:,.0f} cas<extra></extra>") |>
        plotly::layout(
          xaxis = list(title = ""), yaxis = list(title = "Cas confirmés"),
          margin = list(l = 10, r = 10, t = 10, b = 40)
        )
    })

    output$saison <- plotly::renderPlotly({
      d <- data()
      dt <- suppressWarnings(as.Date(d$date))
      shiny::req(!all(is.na(dt)))
      g <- data.frame(
        pos = as.numeric(pos_vec(d)),
        trimestre = lubridate::quarter(dt, type = "quarter")
      ) |>
        tidyr::drop_na(trimestre) |>
        dplyr::group_by(trimestre) |>
        dplyr::summarise(confirmes = sum(pos, na.rm = TRUE),
                         consultations = dplyr::n(), .groups = "drop") |>
        dplyr::mutate(
          trimestre = paste0("T", trimestre),
          tpr = ifelse(consultations > 0, round(100 * confirmes / consultations, 1), NA)
        )
      plotly::plot_ly(g, x = ~trimestre, y = ~tpr) |>
        plotly::add_bars(name = "TPR (%)", marker = list(color = PAL_WARN),
                         hovertemplate = "%{x}<br>TPR %{y}%<extra></extra>") |>
        plotly::layout(
          xaxis = list(title = ""), yaxis = list(title = "TPR (%)"),
          margin = list(l = 10, r = 10, t = 10, b = 40)
        )
    })

    output$dist_comp <- plotly::renderPlotly({
      d <- data()
      col_d <- dash_col(d, c("district_nom", "district_sanitaire", "district"))
      shiny::req(col_d)
      g <- data.frame(
        district = as.character(d[[col_d]]),
        pos = as.numeric(pos_vec(d))
      ) |>
        dplyr::group_by(district) |>
        dplyr::summarise(
          Confirmes = sum(pos, na.rm = TRUE),
          Consultations = dplyr::n(),
          .groups = "drop"
        ) |>
        dplyr::mutate(TPR = ifelse(Consultations > 0,
                                   round(100 * Confirmes / Consultations, 1), NA)) |>
        dplyr::arrange(desc(Confirmes))
      plotly::plot_ly(g, y = ~reorder(district, Confirmes)) |>
        plotly::add_bars(x = ~Confirmes, name = "Cas confirmés",
                         marker = list(color = PAL_POS), orientation = "h") |>
        plotly::add_bars(x = ~Consultations, name = "Consultations",
                         marker = list(color = "#d5dbdb"), orientation = "h") |>
        plotly::layout(
          barmode = "group",
          xaxis = list(title = "Effectif"),
          yaxis = list(title = ""),
          legend = list(orientation = "h", x = 0, y = 1.12),
          margin = list(l = 10, r = 10, t = 10, b = 40)
        )
    })

    output$pop_plot <- plotly::renderPlotly({
      d <- data()
      col_pop <- dash_col(d, c("bras_etude", "population_category",
                               "categorie_population"))
      shiny::req(col_pop)
      g <- data.frame(
        pop = as.character(d[[col_pop]]),
        pos = as.numeric(pos_vec(d))
      ) |>
        tidyr::drop_na(pop) |>
        dplyr::group_by(pop) |>
        dplyr::summarise(Confirmes = sum(pos, na.rm = TRUE), .groups = "drop")
      plotly::plot_ly(g, labels = ~pop, values = ~Confirmes, type = "pie",
                      hole = 0.45, textinfo = "label+percent") |>
        plotly::layout(showlegend = FALSE,
                       margin = list(l = 20, r = 20, t = 20, b = 20))
    })
  })
}
