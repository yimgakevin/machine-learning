# =============================================================================
# R/mod_anomalies.R
# Module Détection d'Anomalies
# Malaria AI Decision System
# =============================================================================

#' UI du module Anomalies
#' @param id Namespace Shiny
#' @export
mod_anomalies_ui <- function(id) {
  ns <- shiny::NS(id)
  
  shiny::tagList(
    shiny::fluidRow(
      shiny::column(3,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("sliders"), " Paramètres"),
          status = "primary", solidHeader = TRUE, width = 12,
          
          shinyhelper::helper(
            shinyWidgets::pickerInput(
              ns("methode"),
              "Méthode de détection",
              choices = c(
                "IQR (Interquartile)"    = "iqr",
                "Z-Score"               = "zscore",
                "LOF (Isolation locale)" = "lof",
                "Moyenne mobile"        = "ma"
              ),
              selected = "iqr"
            ),
            type = "inline", size = "m",
            title = "Méthode de détection",
            content = c(
              "<b>IQR</b> : robuste aux extrêmes. Recommandé en première analyse.",
              "<b>Z-Score</b> : suppose une distribution normale.",
              "<b>LOF</b> : Local Outlier Factor — détecte les anomalies locales, plus puissant mais plus lent.",
              "<b>Moyenne mobile</b> : adapté aux séries avec tendance saisonnière."
            )
          ),

          shinyhelper::helper(
            shiny::sliderInput(
              ns("seuil"),
              "Seuil de détection",
              min = 1, max = 5, value = 3, step = 0.5
            ),
            type = "inline", size = "s",
            title = "Seuil de sensibilité",
            content = "Seuil bas (1.5-2) = plus d'anomalies détectées, risque de faux positifs. Seuil haut (3-4) = seules les anomalies très marquées. Standard : 3."
          ),
          
          shiny::uiOutput(ns("var_analyse_ui")),
          
          shiny::hr(),
          
          shiny::actionButton(
            ns("btn_detect"),
            "Détecter les anomalies",
            icon = shiny::icon("search"),
            class = "btn-warning btn-block"
          )
        )
      ),
      
      shiny::column(9,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("chart-line"), " Série temporelle avec anomalies"),
          status = "info", solidHeader = TRUE, width = 12,
          plotly::plotlyOutput(ns("plot_anomalies"), height = "400px")
        )
      )
    ),
    
    shiny::fluidRow(
      shiny::column(6,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("exclamation-circle"), " Anomalies détectées"),
          status = "danger", solidHeader = TRUE, width = 12,
          DT::DTOutput(ns("table_anomalies"))
        )
      ),
      
      shiny::column(6,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("info-circle"), " Résumé"),
          status = "success", solidHeader = TRUE, width = 12,
          shiny::uiOutput(ns("resume_anomalies"))
        )
      )
    )
  )
}

#' Serveur du module Anomalies
#' @param id Namespace
#' @param df Reactive — tibble de cas
#' @export
mod_anomalies_server <- function(id, df) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    w <- make_waiter(ns("plot_anomalies"), "Détection en cours…")

    # Sélecteur dynamique de variable numérique
    output$var_analyse_ui <- shiny::renderUI({
      d <- df()
      shiny::req(is.data.frame(d), nrow(d) > 0)
      cols_num <- names(d)[sapply(d, is.numeric)]
      shinyWidgets::pickerInput(
        ns("var_analyse"), "Variable à analyser",
        choices = cols_num,
        selected = if (length(cols_num) > 0) cols_num[1] else NULL,
        options = list(`live-search` = TRUE)
      )
    })

    # Détection des anomalies
    anomalies_result <- shiny::eventReactive(input$btn_detect, {
      w$show()
      on.exit(w$hide(), add = TRUE)
      d <- df()
      if (is.null(d) || nrow(d) == 0) {
        notify_warn("Aucune donnée — importez des données d'abord.")
        return(NULL)
      }
      
      var <- input$var_analyse
      methode <- input$methode
      seuil <- input$seuil
      
      # Trouver la colonne date dynamiquement
      date_cols <- names(d)[sapply(d, function(x) inherits(x, "Date") || inherits(x, "POSIXt"))]
      if (length(date_cols) == 0) {
        # Chercher par nom
        date_cols <- names(d)[grepl("date|jour|day", names(d), ignore.case = TRUE)]
      }
      if (length(date_cols) == 0) {
        notify_warn("Aucune colonne de date détectée dans les données.")
        return(NULL)
      }
      date_col <- date_cols[1]
      d$date_agg <- tryCatch(as.Date(d[[date_col]]), error = function(e) {
        as.Date(d[[date_col]], origin = "1970-01-01")
      })
      
      # Agréger par date
      df_agg <- d |>
        dplyr::filter(!is.na(date_agg)) |>
        dplyr::group_by(date = date_agg) |>
        dplyr::summarise(
          valeur = sum(.data[[var]], na.rm = TRUE),
          .groups = "drop"
        ) |>
        dplyr::arrange(date)
      
      # Détection selon la méthode
      anomalies <- switch(methode,
        "iqr"    = detect_iqr(df_agg$valeur, seuil),
        "zscore" = detect_zscore(df_agg$valeur, seuil),
        "lof"    = detect_lof(df_agg$valeur, seuil),
        "ma"     = detect_ma(df_agg$valeur, seuil),
        rep(FALSE, nrow(df_agg))
      )
      
      df_agg$anomalie <- anomalies
      df_agg$methode <- methode
      
      list(
        data = df_agg,
        n_anomalies = sum(anomalies),
        pct_anomalies = sum(anomalies) / length(anomalies) * 100
      )
    })
    
    # Graphique des anomalies
    output$plot_anomalies <- plotly::renderPlotly({
      res <- anomalies_result()
      shiny::validate(shiny::need(!is.null(res), "Cliquez sur 'Détecter' pour lancer l'analyse."))
      d <- res$data
      
      p <- plotly::plot_ly() |>
        plotly::add_lines(
          data = d,
          x = ~date,
          y = ~valeur,
          line = list(color = "#2980b9"),
          name = "Valeur"
        )
      
      # Points anormaux
      d_anomalies <- d |> dplyr::filter(anomalie)
      
      if (nrow(d_anomalies) > 0) {
        p <- p |> plotly::add_markers(
          data = d_anomalies,
          x = ~date,
          y = ~valeur,
          marker = list(color = "#c0392b", size = 12, symbol = "x"),
          name = "Anomalie"
        )
      }
      
      p |> plotly::layout(
        xaxis = list(title = ""),
        yaxis = list(title = input$var_analyse),
        hovermode = "x unified"
      )
    })
    
    # Tableau des anomalies
    output$table_anomalies <- DT::renderDT({
      res <- anomalies_result()
      shiny::validate(shiny::need(!is.null(res), "Lancez la détection d'abord."))
      d <- res$data |> dplyr::filter(anomalie)
      
      if (nrow(d) == 0) {
        return(data.frame(Message = "Aucune anomalie détectée"))
      }
      
      d |>
        dplyr::select(
          Date = date,
          Valeur = valeur
        ) |>
        dplyr::mutate(
          Date = format(Date, "%d/%m/%Y"),
          Valeur = round(Valeur, 2)
        ) |>
        DT::datatable(options = list(pageLength = 10))
    })
    
    # Résumé
    output$resume_anomalies <- shiny::renderUI({
      res <- anomalies_result()
      if (is.null(res)) return(empty_state("Lancez la détection pour voir le résumé."))
      
      shiny::tagList(
        shiny::p(
          shiny::strong("Méthode : "), input$methode
        ),
        shiny::p(
          shiny::strong("Anomalies détectées : "), res$n_anomalies
        ),
        shiny::p(
          shiny::strong("Proportion : "), round(res$pct_anomalies, 2), "%"
        ),
        shiny::hr(),
        shiny::p(
          "Les anomalies (points rouges) représentent des valeurs inhabituelles 
           qui pourraient indiquer des erreurs de saisie ou des événements épidémiologiques exceptionnels.",
          class = "text-muted"
        )
      )
    })
  })
}

# Fonctions de détection d'anomalies

detect_iqr <- function(x, k = 1.5) {
  q1 <- quantile(x, 0.25, na.rm = TRUE)
  q3 <- quantile(x, 0.75, na.rm = TRUE)
  iqr <- q3 - q1
  
  seuil_bas <- q1 - k * iqr
  seuil_haut <- q3 + k * iqr
  
  x < seuil_bas | x > seuil_haut
}

detect_zscore <- function(x, seuil = 3) {
  # scale() retourne une matrice — as.vector() obligatoire
  z <- as.vector(scale(x))
  is.na(z) | abs(z) > seuil
}

#' Détection par Local Outlier Factor (dbscan::lof)
#' @param x Vecteur numérique
#' @param seuil Seuil LOF au-dessus duquel un point est anomalie
detect_lof <- function(x, seuil = 2) {
  if (!requireNamespace("dbscan", quietly = TRUE)) {
    warning("Package dbscan requis pour LOF — bascule sur IQR")
    return(detect_iqr(x, 1.5))
  }
  # LOF nécessite une matrice
  mat   <- matrix(x, ncol = 1)
  k_nn  <- max(3L, min(10L, floor(length(x) * 0.1)))
  scores <- dbscan::lof(mat, minPts = k_nn)
  scores > seuil
}

detect_ma <- function(x, seuil = 2) {
  # Moyenne mobile
  ma <- zoo::rollmean(x, k = 7, fill = NA, align = "center")
  residus <- x - ma
  
  # Seuil basé sur l'écart-type des résidus
  sd_residus <- sd(residus, na.rm = TRUE)
  abs(residus) > seuil * sd_residus
}
