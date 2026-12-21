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
          shiny::downloadButton(ns("dl_problemes"), "Exporter les problèmes (CSV)",
                                class = "btn-sm btn-outline-danger mb-2"),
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
#' @param df Reactive — tibble de cas
#' @export
mod_qualite_server <- function(id, df) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # Résultats des contrôles
    controles_result <- shiny::eventReactive(input$btn_verifier, {
      d <- df()
      shiny::validate(shiny::need(nrow(d) > 0,
        "Aucune donnée chargée — importez un jeu de données."))

      blocs <- list()
      ajoute <- function(type, sev, desc, lignes) {
        lignes <- as.integer(lignes)
        lignes <- lignes[!is.na(lignes)]
        if (length(lignes) == 0) return(invisible(NULL))
        blocs[[length(blocs) + 1]] <<- data.frame(
          type = type, severite = sev, description = desc, ligne = lignes,
          stringsAsFactors = FALSE)
        invisible(NULL)
      }

      # Colonnes requises (résolues via le dictionnaire de candidats)
      requis <- list(
        date = c("date", "date_consultation", "date_inclusion"),
        district = c("district_nom", "district_sanitaire", "district"),
        cas_confirmes = c("cas_confirmes", "cas_positif", "cas")
      )
      res_cols <- lapply(requis, function(cand) dash_col(d, cand))
      for (nm in names(requis)) {
        if (is.null(res_cols[[nm]])) {
          ajoute("Complétude", "Erreur",
                 paste0("Colonne requise absente : ", nm), 0L)
        }
      }

      # ── Complétude ────────────────────────────────────────────────────────
      if (input$type_controle %in% c("all", "completude")) {
        for (col in unique(unlist(res_cols))) {
          if (!is.null(col)) {
            ajoute("Complétude", "Erreur", paste0("Valeur manquante dans ", col),
                   which(is.na(d[[col]])))
          }
        }
        ajoute("Complétude", "Avertissement", "Ligne strictement dupliquée",
               which(duplicated(d)))
      }

      # ── Cohérence ─────────────────────────────────────────────────────────
      if (input$type_controle %in% c("all", "coherence")) {
        col_tpr <- dash_col(d, c("tpr"))
        if (!is.null(col_tpr)) {
          v <- suppressWarnings(as.numeric(d[[col_tpr]]))
          ajoute("Cohérence", "Erreur", "TPR hors limites [0,1]",
                 which(!is.na(v) & (v > 1 | v < 0)))
        }
        cas_col <- res_cols$cas_confirmes
        test_col <- dash_col(d, c("cas_testes"))
        if (!is.null(cas_col) && !is.null(test_col)) {
          ajoute("Cohérence", "Erreur", "Cas confirmés > cas testés",
                 which(suppressWarnings(as.numeric(d[[cas_col]])) >
                       suppressWarnings(as.numeric(d[[test_col]]))))
        }
        dec_col <- dash_col(d, c("deces"))
        if (!is.null(cas_col) && !is.null(dec_col)) {
          ajoute("Cohérence", "Erreur", "Décès > cas confirmés",
                 which(suppressWarnings(as.numeric(d[[dec_col]])) >
                       suppressWarnings(as.numeric(d[[cas_col]]))))
        }
        for (cc in c(cas_col, test_col, dec_col)) {
          if (!is.null(cc)) {
            ajoute("Cohérence", "Erreur", paste0("Valeur négative dans ", cc),
                   which(suppressWarnings(as.numeric(d[[cc]])) < 0))
          }
        }
        date_col <- res_cols$date
        if (!is.null(date_col)) {
          dates_v <- suppressWarnings(as.Date(d[[date_col]]))
          ajoute("Cohérence", "Avertissement", "Date dans le futur",
                 which(!is.na(dates_v) & dates_v > Sys.Date() + 1))
        }
      }

      # ── Plausibilité ──────────────────────────────────────────────────────
      if (input$type_controle %in% c("all", "plausibilite")) {
        cas_col <- res_cols$cas_confirmes
        if (!is.null(cas_col)) {
          v <- suppressWarnings(as.numeric(d[[cas_col]]))
          q99 <- stats::quantile(v, 0.99, na.rm = TRUE)
          ajoute("Plausibilité", "Avertissement", "Valeur extrême (cas_confirmes)",
                 which(!is.na(v) & v > q99 * 2))
        }
        age_col <- dash_col(d, c("age"))
        if (!is.null(age_col)) {
          v <- suppressWarnings(as.numeric(d[[age_col]]))
          ajoute("Plausibilité", "Avertissement", "Âge hors limites [0,120] ans",
                 which(!is.na(v) & (v < 0 | v > 120)))
        }
        temp_col <- dash_col(d, c("temperature", "temperature_axillaire_c"))
        if (!is.null(temp_col)) {
          v <- suppressWarnings(as.numeric(d[[temp_col]]))
          ajoute("Plausibilité", "Avertissement", "Température hors limites [30,45] °C",
                 which(!is.na(v) & (v < 30 | v > 45)))
        }
      }

      problemes <- if (length(blocs)) do.call(rbind, blocs) else data.frame(
        type = character(), severite = character(),
        description = character(), ligne = integer(),
        stringsAsFactors = FALSE)

      # Score : lignes distinctes (une ligne en erreur coûte 100/N points,
      # un avertissement la moitié) — jamais négatif, jamais > 100.
      lignes_err <- unique(problemes$ligne[problemes$severite == "Erreur" &
                                           problemes$ligne > 0])
      lignes_avt <- unique(problemes$ligne[problemes$severite == "Avertissement" &
                                          problemes$ligne > 0])
      score <- max(0, min(100, round(
        100 * (1 - (length(lignes_err) + 0.5 * length(lignes_avt)) / nrow(d)))))

      list(
        problemes = problemes,
        score = score,
        n_erreurs = sum(problemes$severite == "Erreur"),
        n_avertissements = sum(problemes$severite == "Avertissement"),
        n_valides = length(setdiff(seq_len(nrow(d)),
                                   unique(problemes$ligne[problemes$ligne > 0]))),
        n_lignes = nrow(d)
      )
    })

    output$dl_problemes <- shiny::downloadHandler(
      filename = function() paste0("problemes_qualite_", Sys.Date(), ".csv"),
      content = function(file) {
        res <- tryCatch(controles_result(), error = function(e) NULL)
        tbl <- if (!is.null(res)) res$problemes else
          data.frame(Message = "Lancez d'abord les vérifications.")
        utils::write.csv(tbl, file, row.names = FALSE)
      }
    )

    # Score global
    output$score_global <- shiny::renderUI({
      res <- controles_result()
      shiny::validate(shiny::need(!is.null(res),
        "Lancez les vérifications avec le bouton ci-dessus."))
      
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
      shiny::validate(shiny::need(!is.null(res),
        "Lancez les vérifications avec le bouton ci-dessus."))
      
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
      shiny::validate(shiny::need(!is.null(res),
        "Lancez les vérifications avec le bouton ci-dessus."))
      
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
      shiny::validate(shiny::need(!is.null(res),
        "Lancez les vérifications avec le bouton ci-dessus."))
      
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
      shiny::validate(shiny::need(!is.null(res),
        "Lancez les vérifications avec le bouton ci-dessus."))
      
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
        marker = list(color = ifelse(df_comp$Completude < 80, "#c0392b",
                                     ifelse(df_comp$Completude < 95, "#e67e22", "#1C9950")))
      ) |> plotly::layout(
        xaxis = list(title = "", tickangle = -45),
        yaxis = list(title = "% complétude", range = c(0, 100))
      )
    })
    
    # Plot erreurs
    output$plot_erreurs <- plotly::renderPlotly({
      res <- controles_result()
      shiny::validate(shiny::need(!is.null(res),
        "Lancez les vérifications avec le bouton ci-dessus."))
      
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
