# =============================================================================
# R/mod_qualite.R
# Module Contrôle Qualité des Données
# Malaria AI Decision System
# =============================================================================

#' UI du module Qualité
#' @param id Namespace Shiny
#' @export
mod_qualite_ui <- function(id) {
  ns <- shiny::NS(id)
  
  shiny::tagList(
    shiny::fluidRow(
      shiny::column(3,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("sliders"), " Contrôles"),
          status = "primary", solidHeader = TRUE, width = 12,
          
          shinyWidgets::pickerInput(
            ns("type_controle"),
            "Type de contrôle",
            choices = c(
              "Tous" = "all",
              "Complétude" = "completude",
              "Cohérence" = "coherence",
              "Plausibilité" = "plausibilite"
            ),
            selected = "all"
          ),
          
          shiny::hr(),
          
          shiny::actionButton(
            ns("btn_verifier"),
            "Lancer les vérifications",
            icon = shiny::icon("play"),
            class = "btn-primary btn-block"
          )
        )
      ),
      
      shiny::column(9,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("chart-pie"), " Résumé de la qualité"),
          status = "info", solidHeader = TRUE, width = 12,
          
          shiny::fluidRow(
            shiny::column(3, shiny::uiOutput(ns("score_global"))),
            shiny::column(3, shiny::uiOutput(ns("nb_erreurs"))),
            shiny::column(3, shiny::uiOutput(ns("nb_avertissements"))),
            shiny::column(3, shiny::uiOutput(ns("nb_valides")))
          )
        )
      )
    ),
    
    shiny::fluidRow(
      shiny::column(12,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("exclamation-triangle"), " Problèmes détectés"),
          status = "danger", solidHeader = TRUE, width = 12,
          DT::DTOutput(ns("table_problemes"))
        )
      )
    ),
    
    shiny::fluidRow(
      shiny::column(6,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("table"), " Complétude par colonne"),
          status = "success", solidHeader = TRUE, width = 12,
          plotly::plotlyOutput(ns("plot_completude"), height = "300px")
        )
      ),
      
      shiny::column(6,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("chart-bar"), " Distribution des erreurs"),
          status = "warning", solidHeader = TRUE, width = 12,
          plotly::plotlyOutput(ns("plot_erreurs"), height = "300px")
        )
      )
    )
  )
}

#' Serveur du module Qualité
#' @param id Namespace
#' @param con Reactive — connexion DB
#' @param df Reactive — tibble de cas
#' @export
mod_qualite_server <- function(id, con, df) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # Résultats des contrôles
    controles_result <- shiny::eventReactive(input$btn_verifier, {
      d <- df()
      shiny::req(nrow(d) > 0)
      
      problemes <- data.frame(
        type = character(),
        severite = character(),
        description = character(),
        ligne = integer(),
        stringsAsFactors = FALSE
      )
      
      # Contrôle de complétude
      if (input$type_controle %in% c("all", "completude")) {
        cols_requises <- c("date", "district_id", "cas_confirmes")
        for (col in cols_requises) {
          if (col %in% names(d)) {
            na_rows <- which(is.na(d[[col]]))
            if (length(na_rows) > 0) {
              problemes <- rbind(problemes, data.frame(
                type = "Complétude",
                severite = "Erreur",
                description = paste0("Valeur manquante dans ", col),
                ligne = na_rows,
                stringsAsFactors = FALSE
              ))
            }
          }
        }
      }
      
      # Contrôle de cohérence
      if (input$type_controle %in% c("all", "coherence")) {
        # TPR > 1
        if ("tpr" %in% names(d)) {
          invalid_tpr <- which(d$tpr > 1 | d$tpr < 0)
          if (length(invalid_tpr) > 0) {
            problemes <- rbind(problemes, data.frame(
              type = "Cohérence",
              severite = "Erreur",
              description = "TPR hors limites [0,1]",
              ligne = invalid_tpr,
              stringsAsFactors = FALSE
            ))
          }
        }
        
        # Cas confirmés > cas testés
        if (all(c("cas_confirmes", "cas_testes") %in% names(d))) {
          invalid_cas <- which(d$cas_confirmes > d$cas_testes)
          if (length(invalid_cas) > 0) {
            problemes <- rbind(problemes, data.frame(
              type = "Cohérence",
              severite = "Erreur",
              description = "Cas confirmés > cas testés",
              ligne = invalid_cas,
              stringsAsFactors = FALSE
            ))
          }
        }
      }
      
      # Contrôle de plausibilité
      if (input$type_controle %in% c("all", "plausibilite")) {
        # Valeurs extrêmes
        if ("cas_confirmes" %in% names(d)) {
          q99 <- quantile(d$cas_confirmes, 0.99, na.rm = TRUE)
          extremes <- which(d$cas_confirmes > q99 * 2)
          if (length(extremes) > 0) {
            problemes <- rbind(problemes, data.frame(
              type = "Plausibilité",
              severite = "Avertissement",
              description = "Valeur extrême (cas_confirmes)",
              ligne = extremes,
              stringsAsFactors = FALSE
            ))
          }
        }
      }
      
      # Score global
      n_erreurs <- sum(problemes$severite == "Erreur")
      n_avert <- sum(problemes$severite == "Avertissement")
      score <- max(0, 100 - n_erreurs * 5 - n_avert * 2)
      
      list(
        problemes = problemes,
        score = score,
        n_erreurs = n_erreurs,
        n_avertissements = n_avert,
        n_valides = nrow(d) - nrow(problemes)
      )
    })
    
    # Score global
    output$score_global <- shiny::renderUI({
      res <- controles_result()
      
      couleur <- if (res$score >= 90) "success" else if (res$score >= 70) "warning" else "danger"
      
      bs4Dash::bs4ValueBox(
        value = paste0(res$score, "%"),
        subtitle = "Score de qualité",
        icon = shiny::icon("check-circle"),
        color = couleur
      )
    })
    
    # Nombre d'erreurs
    output$nb_erreurs <- shiny::renderUI({
      res <- controles_result()
      
      bs4Dash::bs4ValueBox(
        value = res$n_erreurs,
        subtitle = "Erreurs",
        icon = shiny::icon("times-circle"),
        color = "danger"
      )
    })
    
    # Nombre d'avertissements
    output$nb_avertissements <- shiny::renderUI({
      res <- controles_result()
      
      bs4Dash::bs4ValueBox(
        value = res$n_avertissements,
        subtitle = "Avertissements",
        icon = shiny::icon("exclamation-triangle"),
        color = "warning"
      )
    })
    
    # Nombre de validés
    output$nb_valides <- shiny::renderUI({
      res <- controles_result()
      
      bs4Dash::bs4ValueBox(
        value = res$n_valides,
        subtitle = "Lignes valides",
        icon = shiny::icon("check"),
        color = "success"
      )
    })
    
    # Tableau des problèmes
    output$table_problemes <- DT::renderDT({
      res <- controles_result()
      
      if (nrow(res$problemes) == 0) {
        return(data.frame(Message = "Aucun problème détecté"))
      }
      
      res$problemes |>
        DT::datatable(options = list(pageLength = 15)) |>
        DT::formatStyle(
          "severite",
          backgroundColor = DT::styleEqual(
            c("Erreur", "Avertissement"),
            c("#c0392b", "#e67e22")
          ),
          color = "white"
        )
    })
    
    # Plot complétude
    output$plot_completude <- plotly::renderPlotly({
      d <- df()

      # Garde : pas de données chargées (norme démarrage vide)
      if (is.null(d) || !is.data.frame(d) || nrow(d) == 0 || ncol(d) == 0) {
        return(plotly::plot_ly() |> plotly::add_annotations(
          text = "Aucune donnée chargée — importez un jeu de données",
          showarrow = FALSE,
          font = list(size = 14, color = "#607983")
        ) |> plotly::layout(
          xaxis = list(visible = FALSE),
          yaxis = list(visible = FALSE, range = c(0, 100))
        ))
      }

      completude <- sapply(names(d), function(col) {
        mean(!is.na(d[[col]])) * 100
      })

      df_comp <- data.frame(
        Colonne = names(completude),
        Completude = completude
      )

      plotly::plot_ly(
        df_comp,
        x = ~reorder(Colonne, Completude),
        y = ~Completude,
        type = "bar",
        marker = list(color = "#1C9950")
      ) |> plotly::layout(
        xaxis = list(title = "", tickangle = -45),
        yaxis = list(title = "% complétude", range = c(0, 100))
      )
    })
    
    # Plot erreurs
    output$plot_erreurs <- plotly::renderPlotly({
      res <- controles_result()
      
      if (nrow(res$problemes) == 0) {
        return(plotly::plot_ly() |> plotly::add_annotations(
          text = "Aucune erreur",
          showarrow = FALSE
        ))
      }
      
      df_err <- res$problemes |>
        dplyr::count(type, severite)
      
      plotly::plot_ly(
        df_err,
        x = ~type,
        y = ~n,
        color = ~severite,
        type = "bar",
        colors = c("Erreur" = "#c0392b", "Avertissement" = "#e67e22")
      ) |> plotly::layout(
        xaxis = list(title = ""),
        yaxis = list(title = "Nombre"),
        barmode = "stack"
      )
    })
  })
}
