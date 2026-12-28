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

    pos_vec <- function(d) dash_est_positif(d)

    output$age_pos <- plotly::renderPlotly({
      d <- data()
      shiny::validate(shiny::need(
        is.data.frame(d) && nrow(d) > 0,
        "Aucune donnée pour les filtres sélectionnés."
      ))
      shiny::validate(shiny::need(
        "age" %in% names(d),
        "Colonne âge absente des données : répartition par âge non calculable."
      ))
      age_num <- suppressWarnings(as.numeric(d$age))
      shiny::validate(shiny::need(
        any(!is.na(age_num)),
        "Âge non renseigné dans les données : répartition par âge non calculable."
      ))
      pos <- pos_vec(d)
      shiny::validate(shiny::need(
        any(!is.na(pos)),
        "Statut diagnostique (TDR / goutte épaisse) non renseigné : cas confirmés par âge non calculables."
      ))
      g <- data.frame(
        classe = dash_classe_age(age_num),
        pos = pos
      ) |>
        dplyr::filter(!is.na(classe)) |>
        dplyr::group_by(classe) |>
        dplyr::summarise(
          Confirmes = if (all(is.na(pos))) NA_integer_ else sum(pos, na.rm = TRUE),
          Patients = dplyr::n(),
          .groups = "drop"
        )
      shiny::validate(shiny::need(nrow(g) > 0, "Aucune classe d'âge exploitable."))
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
      shiny::validate(shiny::need(
        is.data.frame(d) && nrow(d) > 0,
        "Aucune donnée pour les filtres sélectionnés."
      ))
      shiny::validate(shiny::need(
        "sexe" %in% names(d),
        "Colonne sexe absente des données : répartition par sexe non calculable."
      ))
      pos <- pos_vec(d)
      g <- data.frame(sexe = toupper(trimws(as.character(d$sexe))), pos = pos) |>
        dplyr::filter(!is.na(sexe), nzchar(sexe)) |>
        dplyr::group_by(sexe) |>
        dplyr::summarise(
          Confirmes = if (all(is.na(pos))) NA_integer_ else sum(pos, na.rm = TRUE),
          Patients = dplyr::n(),
          .groups = "drop"
        ) |>
        dplyr::mutate(sexe = dplyr::if_else(sexe == "F", "Féminin", "Masculin"))
      shiny::validate(shiny::need(nrow(g) > 0, "Sexe non renseigné dans les données."))
      shiny::validate(shiny::need(
        any(!is.na(g$Confirmes)),
        "Statut diagnostique (TDR / goutte épaisse) non renseigné : cas confirmés par sexe non calculables."
      ))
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
      shiny::validate(shiny::need(
        is.data.frame(d) && nrow(d) > 0,
        "Aucune donnée pour les filtres sélectionnés."
      ))
      shiny::validate(shiny::need(
        "date" %in% names(d),
        "Colonne date absente des données : évolution mensuelle non calculable."
      ))
      dt <- suppressWarnings(as.Date(d$date))
      shiny::validate(shiny::need(
        any(!is.na(dt)),
        "Dates non renseignées dans les données : évolution mensuelle non calculable."
      ))
      pos <- pos_vec(d)
      shiny::validate(shiny::need(
        any(!is.na(pos)),
        "Statut diagnostique (TDR / goutte épaisse) non renseigné : évolution des cas non calculable."
      ))
      g <- data.frame(
        mois = lubridate::floor_date(dt, unit = "month"),
        pos = as.numeric(pos)
      ) |>
        dplyr::filter(!is.na(mois)) |>
        dplyr::group_by(mois) |>
        dplyr::summarise(
          confirmes = if (all(is.na(pos))) NA_integer_ else sum(pos, na.rm = TRUE),
          .groups = "drop"
        ) |>
        dplyr::arrange(mois)
      shiny::validate(shiny::need(nrow(g) > 0, "Aucune période exploitable."))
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
      shiny::validate(shiny::need(
        is.data.frame(d) && nrow(d) > 0,
        "Aucune donnée pour les filtres sélectionnés."
      ))
      shiny::validate(shiny::need(
        "date" %in% names(d),
        "Colonne date absente des données : saisonnalité non calculable."
      ))
      dt <- suppressWarnings(as.Date(d$date))
      shiny::validate(shiny::need(
        any(!is.na(dt)),
        "Dates non renseignées dans les données : saisonnalité non calculable."
      ))
      pos <- pos_vec(d)
      tests <- dash_est_teste(d)
      shiny::validate(shiny::need(
        any(!is.na(tests)),
        "Colonnes de test (TDR / goutte épaisse) absentes : TPR non calculable."
      ))
      shiny::validate(shiny::need(
        any(!is.na(pos)),
        "Statut diagnostique non renseigné : TPR non calculable."
      ))
      g <- data.frame(
        pos = as.numeric(pos),
        teste = as.numeric(tests),
        trimestre = lubridate::quarter(dt, type = "quarter")
      ) |>
        dplyr::filter(!is.na(trimestre)) |>
        dplyr::group_by(trimestre) |>
        dplyr::summarise(
          confirmes = if (all(is.na(pos))) NA_integer_ else sum(pos, na.rm = TRUE),
          testes = sum(teste, na.rm = TRUE),
          .groups = "drop"
        ) |>
        dplyr::mutate(
          trimestre = paste0("T", trimestre),
          tpr = ifelse(testes > 0 & !is.na(confirmes),
                       round(100 * confirmes / testes, 1), NA_real_)
        )
      shiny::validate(shiny::need(
        any(!is.na(g$tpr)),
        "Aucun test réalisé : TPR non calculable."
      ))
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
      shiny::validate(shiny::need(
        is.data.frame(d) && nrow(d) > 0,
        "Aucune donnée pour les filtres sélectionnés."
      ))
      col_d <- dash_col(d, c("district_nom", "district_sanitaire", "district"))
      shiny::validate(shiny::need(
        !is.null(col_d),
        "Aucune colonne de district : comparaison entre districts non calculable."
      ))
      pos <- pos_vec(d)
      tests <- dash_est_teste(d)
      g <- data.frame(
        district = trimws(as.character(d[[col_d]])),
        pos = as.numeric(pos),
        teste = as.numeric(tests)
      ) |>
        dplyr::filter(!is.na(district), nzchar(district)) |>
        dplyr::group_by(district) |>
        dplyr::summarise(
          Confirmes = if (all(is.na(pos))) NA_integer_ else sum(pos, na.rm = TRUE),
          Consultations = dplyr::n(),
          Tests = if (all(is.na(teste))) NA_integer_ else sum(teste, na.rm = TRUE),
          .groups = "drop"
        ) |>
        dplyr::mutate(TPR = ifelse(
          !is.na(Tests) & Tests > 0 & !is.na(Confirmes),
          round(100 * Confirmes / Tests, 1), NA_real_
        )) |>
        dplyr::arrange(dplyr::desc(Confirmes))
      shiny::validate(shiny::need(nrow(g) > 0, "Aucun district renseigné."))
      shiny::validate(shiny::need(
        any(!is.na(g$Confirmes)),
        "Statut diagnostique non renseigné : cas confirmés par district non calculables."
      ))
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
      shiny::validate(shiny::need(
        is.data.frame(d) && nrow(d) > 0,
        "Aucune donnée pour les filtres sélectionnés."
      ))
      col_pop <- dash_col(d, c("bras_etude", "population_category",
                               "categorie_population"))
      shiny::validate(shiny::need(
        !is.null(col_pop),
        "Variable de catégorie de population absente des données."
      ))
      pop <- trimws(as.character(d[[col_pop]]))
      shiny::validate(shiny::need(
        any(!is.na(pop) & nzchar(pop)),
        "Catégorie de population non renseignée dans les données."
      ))
      pos <- pos_vec(d)
      shiny::validate(shiny::need(
        any(!is.na(pos)),
        "Statut diagnostique non renseigné : cas confirmés par catégorie non calculables."
      ))
      g <- data.frame(
        pop = pop,
        pos = as.numeric(pos)
      ) |>
        dplyr::filter(!is.na(pop), nzchar(pop)) |>
        dplyr::group_by(pop) |>
        dplyr::summarise(
          Confirmes = if (all(is.na(pos))) NA_integer_ else sum(pos, na.rm = TRUE),
          .groups = "drop"
        )
      shiny::validate(shiny::need(nrow(g) > 0, "Aucune catégorie de population exploitable."))
      plotly::plot_ly(g, labels = ~pop, values = ~Confirmes, type = "pie",
                      hole = 0.45, textinfo = "label+percent") |>
        plotly::layout(showlegend = FALSE,
                       margin = list(l = 20, r = 20, t = 20, b = 20))
    })
  })
}
