# =============================================================================
# R/mod_ts_forecast.R
# Module de prévisions de séries temporelles - Version dynamique
# S'adapte à n'importe quelle structure temporelle
# =============================================================================

#' UI du module Forecast (version dynamique)
#' @param id Namespace
#' @export
mod_ts_forecast_ui <- function(id) {
  ns <- shiny::NS(id)
  
  shiny::tagList(
    shiny::fluidRow(
      # === Panneau de configuration ===
      shiny::column(3,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("sliders"), " Configuration"),
          status = "primary", solidHeader = TRUE, width = 12,
          
          # Validation
          mod_validation_status_ui(ns("validation")),
          
          shiny::hr(),
          
          # Sélection de la date
          shiny::h5(shiny::icon("calendar"), " Variable temporelle"),
          mod_selecteur_variable_unique_ui(
            ns("var_date"),
            label = NULL,
            types_autorises = c("date")
          ),
          
          shiny::hr(),
          
          # Sélection de la valeur
          shiny::h5(shiny::icon("chart-line"), " Variable à prévoir"),
          mod_selecteur_variable_unique_ui(
            ns("var_valeur"),
            label = NULL,
            types_autorises = c("numerique")
          ),
          
          shiny::hr(),
          
          # Regroupement (optionnel)
          shiny::h5(shiny::icon("layer-group"), " Regrouper par (optionnel)"),
          mod_selecteur_variables_ui(
            ns("var_groupe"),
            label = NULL,
            multiple = TRUE,
            types_autorises = c("categoriel", "identifiant")
          ),
          
          shiny::hr(),
          
          # Fréquence
          shiny::selectInput(ns("frequence"),
            label = shiny::tagList(shiny::icon("clock"), " Fréquence"),
            choices = c(
              "Auto-détectée" = "auto",
              "Quotidienne" = "daily",
              "Hebdomadaire" = "weekly",
              "Mensuelle" = "monthly",
              "Trimestrielle" = "quarterly",
              "Annuelle" = "yearly"
            )
          ),
          
          shiny::hr(),
          
          # Horizon
          shiny::numericInput(ns("horizon"),
            label = shiny::tagList(shiny::icon("forward"), " Horizon (périodes)"),
            value = 12, min = 1, max = 52
          ),
          
          shiny::hr(),
          
          # Méthodes
          shinyWidgets::pickerInput(ns("methodes"),
            label = shiny::tagList(shiny::icon("robot"), " Méthodes"),
            choices = c(
              "ARIMA" = "arima",
              "ETS" = "ets",
              "TBATS" = "tbats",
              "Prophet" = "prophet",
              "Ensemble" = "ensemble"
            ),
            multiple = TRUE,
            selected = c("arima", "ets", "ensemble")
          ),
          
          shiny::hr(),
          
          # Bouton
          shiny::uiOutput(ns("ui_btn_prevoir"))
        )
      ),
      
      # === Résultats ===
      shiny::column(9,
        shiny::uiOutput(ns("ui_resultats"))
      )
    )
  )
}

#' Server du module Forecast (version dynamique)
#' @param id Namespace
#' @param data_r Reactive - données
#' @param metadata_r Reactive - métadonnées
#' @export
mod_ts_forecast_server <- function(id, data_r, metadata_r, rv_global = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # === Validation ===
    validation <- mod_validation_status_server(
      "validation",
      nom_module = "forecast",
      metadata_r = metadata_r
    )
    
    # === Sélecteurs ===
    var_date <- mod_selecteur_variable_unique_server(
      "var_date",
      metadata_r = metadata_r,
      types_autorises = c("date")
    )
    
    var_valeur <- mod_selecteur_variable_unique_server(
      "var_valeur",
      metadata_r = metadata_r,
      types_autorises = c("numerique")
    )
    
    var_groupe <- mod_selecteur_variables_server(
      "var_groupe",
      metadata_r = metadata_r,
      types_autorises = c("categoriel", "identifiant")
    )
    
    # === Détection automatique de la fréquence ===
    frequence_detectee <- shiny::reactive({
      if (is.null(rv_global) || !"ts_forecast" %in% (rv_global$visited_tabs %||% c())) return(NULL)
      shiny::req(var_date()$variables)
      shiny::req(data_r())
      
      dates <- data_r()[[var_date()$variables]]
      dates <- sort(unique(na.omit(as.Date(dates))))
      
      if (length(dates) < 2) return("unknown")
      
      # Calculer les écarts
      diffs <- diff(dates)
      diff_median <- as.numeric(median(diffs))
      
      # Détecter la fréquence
      if (diff_median == 1) {
        "daily"
      } else if (diff_median >= 6 && diff_median <= 8) {
        "weekly"
      } else if (diff_median >= 28 && diff_median <= 31) {
        "monthly"
      } else if (diff_median >= 89 && diff_median <= 92) {
        "quarterly"
      } else if (diff_median >= 365 && diff_median <= 366) {
        "yearly"
      } else {
        "unknown"
      }
    })
    
    # Mettre à jour le selectInput de fréquence
    shiny::observeEvent(var_date()$variables, sans_erreur(function() {
      freq <- frequence_detectee()
      # frequence_detectee() est NULL hors de l'onglet : sans garde,
      # if (NULL != "unknown") plante en boucle à chaque invalidation de df()
      shiny::req(freq)

      if (freq != "unknown") {
        labels <- c(
          daily = "Quotidienne - Détectée",
          weekly = "Hebdomadaire - Détectée",
          monthly = "Mensuelle - Détectée",
          quarterly = "Trimestrielle - Détectée",
          yearly = "Annuelle - Détectée"
        )
        
        shiny::updateSelectInput(session, "frequence",
          choices = c(
            stats::setNames("auto", labels[freq]),
            "Quotidienne" = "daily",
            "Hebdomadaire" = "weekly",
            "Mensuelle" = "monthly",
            "Trimestrielle" = "quarterly",
            "Annuelle" = "yearly"
          ),
          selected = "auto"
        )
      }
    }, session, titre = "Détection de fréquence impossible",
      contexte = "[TS] fréquence"))
    
    # === Fréquence finale ===
    frequence_finale <- shiny::reactive({
      if (input$frequence == "auto") {
        frequence_detectee()
      } else {
        input$frequence
      }
    })
    
    # === Préparation de la série temporelle ===
    serie_ts <- shiny::reactive({
      shiny::req(var_date()$variables)
      shiny::req(var_valeur()$variables)
      shiny::req(data_r())
      
      df <- data_r()
      date_col <- var_date()$variables
      val_col <- var_valeur()$variables
      
      # Convertir en date
      df[[date_col]] <- as.Date(df[[date_col]])
      
      # Agréger si nécessaire (enlever les doublons de date)
      df_agg <- df |>
        dplyr::group_by(!!rlang::sym(date_col)) |>
        dplyr::summarise(
          valeur = mean(!!rlang::sym(val_col), na.rm = TRUE),
          .groups = "drop"
        ) |>
        dplyr::arrange(!!rlang::sym(date_col))
      
      # Créer la série temporelle
      freq_num <- switch(frequence_finale(),
        daily = 365,
        weekly = 52,
        monthly = 12,
        quarterly = 4,
        yearly = 1,
        12  # default
      )
      
      ts_data <- stats::ts(df_agg$valeur, frequency = freq_num)
      
      list(
        ts_obj = ts_data,
        dates = df_agg[[date_col]],
        valeurs = df_agg$valeur,
        frequence = freq_num,
        nom_frequence = frequence_finale()
      )
    })
    
    # === Bouton de prévision ===
    output$ui_btn_prevoir <- shiny::renderUI({
      date_ok <- var_date()$valide && !is.null(var_date()$variables)
      val_ok <- var_valeur()$valide && !is.null(var_valeur()$variables)
      validation_ok <- validation()$peut_fonctionner
      
      if (date_ok && val_ok && validation_ok) {
        shiny::actionButton(
          ns("btn_prevoir"),
          shiny::tagList(shiny::icon("chart-line"), " Prévoir"),
          class = "btn-success btn-block btn-lg"
        )
      } else {
        shiny::div(
          class = "alert alert-warning",
          shiny::icon("info-circle"), " ",
          "Sélectionnez une date et une valeur à prévoir"
        )
      }
    })
    
    # === État des résultats ===
    rv <- shiny::reactiveValues(
      resultats = NULL,
      en_cours = FALSE,
      erreur = NULL
    )
    
    # === Calcul asynchrone ===
    shiny::observeEvent(input$btn_prevoir, sans_erreur(function() {
      shiny::req(var_date()$valide, var_valeur()$valide)
      
      serie <- serie_ts()
      h <- input$horizon
      methodes <- input$methodes
      
      if (length(serie$valeurs) < 2 * serie$frequence) {
        shiny::showNotification(
          paste("Série trop courte. Minimum recommandé:", 2 * serie$frequence, "observations"),
          type = "warning"
        )
      }
      
      rv$en_cours <- TRUE
      rv$erreur <- NULL
      rv$resultats <- NULL
      
      promises::future_promise({
        
        results <- list()
        
        # ARIMA (saisonnalité seulement si la période est raisonnable :
        # auto.arima saisonnier avec m=52 peut tourner indéfiniment)
        if ("arima" %in% methodes) {
          tryCatch({
            fit <- forecast::auto.arima(
              serie$ts_obj,
              seasonal = isTRUE(serie$frequence <= 24),
              stepwise = TRUE, approximation = TRUE
            )
            prev <- forecast::forecast(fit, h = h)
            results$arima <- list(
              model = fit,
              forecast = prev,
              aic = fit$aic,
              method = "ARIMA"
            )
          }, error = function(e) NULL)
        }
        
        # ETS (même garde pour la période saisonnière)
        if ("ets" %in% methodes) {
          tryCatch({
            fit <- forecast::ets(
              serie$ts_obj,
              seasonal = if (isTRUE(serie$frequence > 24)) FALSE else "multiplicative"
            )
            prev <- forecast::forecast(fit, h = h)
            results$ets <- list(
              model = fit,
              forecast = prev,
              aic = fit$aic,
              method = "ETS"
            )
          }, error = function(e) NULL)
        }
        
        # TBATS
        if ("tbats" %in% methodes) {
          tryCatch({
            fit <- forecast::tbats(serie$ts_obj)
            prev <- forecast::forecast(fit, h = h)
            results$tbats <- list(
              model = fit,
              forecast = prev,
              aic = fit$AIC,
              method = "TBATS"
            )
          }, error = function(e) NULL)
        }
        
        # Ensemble
        if ("ensemble" %in% methodes && length(results) >= 2) {
          # Moyenne des prévisions
          all_means <- lapply(results, function(r) as.vector(r$forecast$mean))
          mean_ens <- Reduce("+", all_means) / length(all_means)
          
          results$ensemble <- list(
            model = NULL,
            forecast = list(mean = mean_ens),
            method = "Ensemble",
            composants = names(results)[names(results) != "ensemble"]
          )
        }
        
        # Choisir le meilleur par AIC
        aics <- sapply(results, function(r) r$aic %||% Inf)
        meilleur <- names(which.min(aics))
        
        list(
          modeles = results,
          meilleur = meilleur,
          serie = serie,
          config = list(
            horizon = h,
            frequence = serie$nom_frequence
          )
        )
        
      }, seed = TRUE) |>
      promises::then(
        onFulfilled = function(result) {
          rv$resultats <- result
          rv$en_cours <- FALSE
          shiny::showNotification("Prévision terminée !", type = "message")
        },
        onRejected = function(e) {
          rv$erreur <- conditionMessage(e)
          rv$en_cours <- FALSE
          logger::log_error("[TS] worker prévision : {conditionMessage(e)}")
          shiny::showNotification(paste("Erreur:", conditionMessage(e)), type = "error")
        }
      )
    }, session, titre = "Prévision impossible", contexte = "[TS] prévision"))
    
    # === Interface des résultats ===
    output$ui_resultats <- shiny::renderUI({
      
      if (rv$en_cours) {
        return(shiny::div(
          class = "alert alert-info text-center",
          shiny::h4(shiny::icon("spinner fa-spin"), " Calcul en cours..."),
          shiny::p("Préparation des modèles de prévision")
        ))
      }
      
      if (!is.null(rv$erreur)) {
        return(shiny::div(
          class = "alert alert-danger",
          shiny::h4(shiny::icon("exclamation-circle"), " Erreur"),
          shiny::p(rv$erreur)
        ))
      }
      
      if (is.null(rv$resultats)) {
        return(shiny::div(
          class = "alert alert-info text-center",
          shiny::h4(shiny::icon("info-circle"), " Prêt"),
          shiny::p("Configurez les paramètres et cliquez sur 'Prévoir'")
        ))
      }
      
      res <- rv$resultats
      
      shiny::tagList(
        # === Graphique principal ===
        shiny::fluidRow(
          shiny::column(12,
            bs4Dash::bs4Card(
              title = shiny::tagList(
                shiny::icon("chart-line"), 
                " Prévision - Meilleur modèle : ", tools::toTitleCase(res$meilleur)
              ),
              status = "success", solidHeader = TRUE, width = 12,
              
              shiny::plotOutput(ns("plot_forecast"), height = "450px"),
              
              shiny::hr(),
              
              shiny::fluidRow(
                shiny::column(4, shiny::uiOutput(ns("info_model"))),
                shiny::column(4, shiny::uiOutput(ns("info_horizon"))),
                shiny::column(4, shiny::downloadButton(
                  ns("dl_previsions"),
                  "Télécharger les prévisions",
                  class = "btn-outline-success"
                ))
              )
            )
          )
        ),
        
        # === Comparaison des modèles ===
        shiny::fluidRow(
          shiny::column(12,
            bs4Dash::bs4Card(
              title = shiny::tagList(shiny::icon("table"), " Comparaison des modèles"),
              status = "primary", width = 12,
              DT::DTOutput(ns("table_comparaison"))
            )
          )
        ),
        
        # === Diagnostics ===
        shiny::fluidRow(
          shiny::column(6,
            bs4Dash::bs4Card(
              title = shiny::tagList(shiny::icon("magnifying-glass-chart"), " ACF"),
              status = "info", width = 12,
              shiny::plotOutput(ns("plot_acf"), height = "300px")
            )
          ),
          shiny::column(6,
            bs4Dash::bs4Card(
              title = shiny::tagList(shiny::icon("wave-square"), " Décomposition"),
              status = "info", width = 12,
              shiny::plotOutput(ns("plot_decomp"), height = "300px")
            )
          )
        )
      )
    })
    
    # === Graphique de prévision ===
    output$plot_forecast <- shiny::renderPlot({
      shiny::req(rv$resultats)
      
      res <- rv$resultats
      serie <- res$serie
      meilleur <- res$modeles[[res$meilleur]]
      
      # Historique
      n_hist <- length(serie$valeurs)
      n_prev <- length(meilleur$forecast$mean)
      
      # Créer les dates futures
      last_date <- max(serie$dates)
      freq <- serie$frequence
      
      dates_futurs <- seq(last_date, by = switch(res$config$frequence,
        daily = "day",
        weekly = "week",
        monthly = "month",
        quarterly = "3 months",
        yearly = "year",
        "month"
      ), length.out = n_prev + 1)[-1]
      
      # Plot
      ylim <- range(c(serie$valeurs, meilleur$forecast$mean), na.rm = TRUE)
      
      plot(serie$dates, serie$valeurs, type = "l", col = "black", lwd = 2,
           xlab = "Date", ylab = var_valeur()$variables,
           main = paste("Prévision", res$config$frequence, "-", meilleur$method),
           ylim = ylim * c(0.9, 1.1))
      
      lines(dates_futurs, meilleur$forecast$mean, col = "blue", lwd = 2, lty = 2)
      
      # Intervalles de confiance si disponibles
      if (!is.null(meilleur$forecast$lower) && !is.null(meilleur$forecast$upper)) {
        polygon(
          c(dates_futurs, rev(dates_futurs)),
          c(meilleur$forecast$lower[, 2], rev(meilleur$forecast$upper[, 2])),
          col = adjustcolor("blue", alpha.f = 0.2),
          border = NA
        )
      }
      
      legend("topleft",
             legend = c("Historique", "Prévision", "IC 95%"),
             col = c("black", "blue", adjustcolor("blue", alpha.f = 0.2)),
             lty = c(1, 2, NA),
             fill = c(NA, NA, adjustcolor("blue", alpha.f = 0.2)),
             border = c(NA, NA, NA),
             bty = "n")
    })
    
    # === Info modèle ===
    output$info_model <- shiny::renderUI({
      shiny::req(rv$resultats)
      
      res <- rv$resultats
      meilleur <- res$modeles[[res$meilleur]]
      
      shiny::tagList(
        shiny::p(shiny::strong("Modèle : "), meilleur$method),
        if (!is.null(meilleur$aic)) shiny::p(shiny::strong("AIC : "), round(meilleur$aic, 2))
      )
    })
    
    # === Info horizon ===
    output$info_horizon <- shiny::renderUI({
      shiny::req(rv$resultats)
      
      shiny::p(
        shiny::strong("Horizon : "),
        rv$resultats$config$horizon, "périodes",
        paste0("(", rv$resultats$config$frequence, ")")
      )
    })
    
    # === Tableau de comparaison ===
    output$table_comparaison <- DT::renderDT({
      shiny::req(rv$resultats)
      
      res <- rv$resultats
      
      comp_data <- data.frame(
        Modele = sapply(res$modeles, function(m) m$method),
        AIC = sapply(res$modeles, function(m) m$aic %||% NA),
        stringsAsFactors = FALSE
      )
      
      # Trier par AIC
      comp_data <- comp_data[order(comp_data$AIC), ]
      
      DT::datatable(
        comp_data,
        rownames = FALSE,
        options = list(dom = 't', pageLength = 10),
        class = "cell-border stripe"
      ) |>
        DT::formatRound("AIC", digits = 2) |>
        DT::formatStyle(
          "AIC",
          backgroundColor = DT::styleEqual(
            min(comp_data$AIC, na.rm = TRUE),
            "#d4edda"
          )
        )
    })
    
    # === ACF ===
    output$plot_acf <- shiny::renderPlot({
      shiny::req(rv$resultats)
      
      serie <- rv$resultats$serie
      forecast::Acf(serie$ts_obj, main = "Fonction d'autocorrélation")
    })
    
    # === Décomposition ===
    output$plot_decomp <- shiny::renderPlot({
      shiny::req(rv$resultats)
      
      serie <- rv$resultats$serie
      
      tryCatch({
        decomp <- stats::stl(serie$ts_obj, s.window = "periodic")
        plot(decomp, main = "Décomposition STL")
      }, error = function(e) {
        plot(1, type = "n", main = "Décomposition impossible",
             xlab = "", ylab = "")
        text(1, 1, "Série trop courte ou non saisonnière")
      })
    })
    
    # === Téléchargement ===
    output$dl_previsions <- shiny::downloadHandler(
      filename = function() {
        paste0("previsions_", rv$resultats$config$frequence, "_", Sys.Date(), ".csv")
      },
      content = function(file) {
        res <- rv$resultats
        meilleur <- res$modeles[[res$meilleur]]
        
        # Créer le dataframe de sortie
        last_date <- max(res$serie$dates)
        n_prev <- length(meilleur$forecast$mean)
        
        dates_futurs <- seq(last_date, by = switch(res$config$frequence,
          daily = "day",
          weekly = "week",
          monthly = "month",
          quarterly = "3 months",
          yearly = "year",
          "month"
        ), length.out = n_prev + 1)[-1]
        
        df_out <- data.frame(
          Date = dates_futurs,
          Prevision = as.vector(meilleur$forecast$mean)
        )
        
        if (!is.null(meilleur$forecast$lower)) {
          df_out$IC80_bas <- meilleur$forecast$lower[, 1]
          df_out$IC80_haut <- meilleur$forecast$upper[, 1]
          df_out$IC95_bas <- meilleur$forecast$lower[, 2]
          df_out$IC95_haut <- meilleur$forecast$upper[, 2]
        }
        
        df_out$Modele <- meilleur$method
        
        write.csv(df_out, file, row.names = FALSE)
      }
    )
    


    # ── suspendWhenHidden = FALSE pour tous les outputs ──
    lapply(c(
      "ui_btn_prevoir",
      "ui_resultats",
      "plot_forecast",
      "info_model",
      "info_horizon",
      "table_comparaison",
      "plot_acf",
      "plot_decomp",
      "dl_previsions"
    ), function(id) {
      tryCatch(
        outputOptions(output, id, suspendWhenHidden = FALSE),
        error = function(e) NULL
      )
    })
  })
}
