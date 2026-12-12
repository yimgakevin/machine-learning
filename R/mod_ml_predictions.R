# =============================================================================
# R/mod_ml_predictions.R
# Module de Machine Learning complètement dynamique
# S'adapte à n'importe quel jeu de données
# =============================================================================

#' UI du module ML Prédictions (version dynamique)
#' @param id Namespace
#' @export
mod_ml_predictions_ui <- function(id) {
  ns <- shiny::NS(id)
  
  shiny::tagList(
    shiny::fluidRow(
      # === Panneau de configuration ===
      shiny::column(3,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("sliders"), " Configuration ML"),
          status = "primary", solidHeader = TRUE, width = 12,
          
          # Statut de validation
          mod_validation_status_ui(ns("validation")),
          
          shiny::hr(),
          
          # Sélection de la variable cible
          shiny::h5(shiny::icon("bullseye"), " Variable à prédire (Y)"),
          mod_selecteur_variable_unique_ui(
            ns("var_cible"),
            label = NULL,
            types_autorises = c("numerique", "binaire", "categoriel")
          ),
          
          shiny::hr(),
          
          # Sélection des features
          shiny::h5(shiny::icon("list"), " Variables explicatives (X)"),
          mod_selecteur_variables_ui(
            ns("var_features"),
            label = NULL,
            multiple = TRUE,
            types_autorises = c("tous")
          ),
          
          shiny::hr(),
          
          # Type de problème (auto-détecté mais modifiable)
          shiny::selectInput(ns("type_probleme"),
            label = shiny::tagList(shiny::icon("puzzle-piece"), " Type de problème"),
            choices = c(
              "Auto-détecté" = "auto",
              "Régression (continu)" = "regression",
              "Classification binaire" = "binary",
              "Classification multi-classe" = "multiclass"
            )
          ),
          
          shiny::hr(),
          
          # Algorithmes
          shinyWidgets::pickerInput(ns("algorithmes"),
            label = shiny::tagList(shiny::icon("robot"), " Algorithmes"),
            choices = c(
              "Random Forest" = "rf",
              "XGBoost" = "xgb",
              "Ridge/Lasso" = "glmnet",
              "SVM" = "svm",
              "Arbre de décision" = "tree"
            ),
            multiple = TRUE,
            selected = c("rf", "xgb"),
            options = shinyWidgets::pickerOptions(
              actionsBox = TRUE,
              selectedTextFormat = "count > 2"
            )
          ),
          
          # Options avancées
          shiny::hr(),
          shiny::checkboxInput(ns("opt_normaliser"), 
            "Normaliser les variables numériques", value = TRUE),
          shiny::checkboxInput(ns("opt_imputer"), 
            "Imputer les valeurs manquantes", value = TRUE),
          
          shiny::hr(),
          
          # Bouton d'entraînement
          shiny::uiOutput(ns("ui_btn_entrainer"))
        ),
        
        # Info sur les variables sélectionnées
        shiny::uiOutput(ns("info_config"))
      ),
      
      # === Panneau de résultats ===
      shiny::column(9,
        shiny::uiOutput(ns("ui_resultats"))
      )
    )
  )
}

#' Server du module ML Prédictions (version dynamique)
#' 
#' @param id Namespace
#' @param data_r Reactive - données
#' @param metadata_r Reactive - métadonnées
#' @export
mod_ml_predictions_server <- function(id, data_r, metadata_r) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # === Validation du module ===
    validation <- mod_validation_status_server(
      "validation",
      nom_module = "predictions",
      metadata_r = metadata_r
    )
    
    # === Sélecteurs de variables ===
    var_cible <- mod_selecteur_variable_unique_server(
      "var_cible",
      metadata_r = metadata_r,
      types_autorises = c("numerique", "binaire", "categoriel")
    )
    
    var_features <- mod_selecteur_variables_server(
      "var_features",
      metadata_r = metadata_r,
      types_autorises = c("tous"),
      variables_exclues = shiny::reactive(var_cible()$variables)
    )
    
    # === Auto-détection du type de problème ===
    type_probleme_detecte <- shiny::reactive({
      shiny::req(var_cible()$variables)
      shiny::req(data_r())
      
      y <- data_r()[[var_cible()$variables]]
      y_unique <- length(unique(na.omit(y)))
      
      if (is.numeric(y) && y_unique > 5) {
        "regression"
      } else if (y_unique == 2) {
        "binary"
      } else if (y_unique <= 10) {
        "multiclass"
      } else {
        "regression"
      }
    })
    
    # Mettre à jour le selectInput quand la cible change
    shiny::observeEvent(var_cible()$variables, sans_erreur(function() {
      type_detecte <- type_probleme_detecte()
      
      # Mettre à jour le label du type détecté
      labels <- c(
        regression = "Régression (continu) - Détecté",
        binary = "Classification binaire - Détecté",
        multiclass = "Classification multi-classe - Détecté"
      )
      
      shiny::updateSelectInput(session, "type_probleme",
        choices = c(
          stats::setNames("auto", labels[type_detecte]),
          "Régression (continu)" = "regression",
          "Classification binaire" = "binary",
          "Classification multi-classe" = "multiclass"
        ),
        selected = "auto"
      )
    }, session, titre = "Détection du type de problème impossible",
      contexte = "[ML] type de problème"))
    
    # === Type de problème final ===
    type_probleme_final <- shiny::reactive({
      if (input$type_probleme == "auto") {
        type_probleme_detecte()
      } else {
        input$type_probleme
      }
    })
    
    # === Bouton d'entraînement (conditionnel) ===

    # ── Contre la suspension des sorties imbriquées ──
    # Les uiOutputs de ce composant vivent dans des panes/cartes qui
    # s'affichent plus tard : bs4Dash ne réveille pas fiablement les
    # sorties suspendues, laissant les sélecteurs vides. On désactive la
    # suspension pour ce composant (coût négligeable).
    suspend_off <- function(.output) {
      for (o in names(.output)) {
        tryCatch(shiny::outputOptions(.output, o, suspendWhenHidden = FALSE),
                 error = function(e) NULL)
      }
    }

    output$ui_btn_entrainer <- shiny::renderUI({
      # Vérifier que tout est valide
      cible_ok <- var_cible()$valide && !is.null(var_cible()$variables)
      features_ok <- var_features()$valide && !is.null(var_features()$variables)
      validation_ok <- validation()$peut_fonctionner
      
      if (cible_ok && features_ok && validation_ok) {
        shiny::actionButton(
          ns("btn_entrainer"),
          shiny::tagList(shiny::icon("play"), " Entraîner les modèles"),
          class = "btn-success btn-block btn-lg"
        )
      } else {
        shiny::div(
          class = "alert alert-warning",
          shiny::icon("info-circle"), " ",
          "Sélectionnez une variable cible et au moins une variable explicative"
        )
      }
    })
    
    # === Info sur la configuration ===
    output$info_config <- shiny::renderUI({
      shiny::req(var_cible()$variables)
      
      n_features <- length(var_features()$variables %||% character(0))
      
      bs4Dash::bs4Card(
        title = "Résumé",
        status = "info", width = 12,
        
        shiny::p(
          shiny::strong("Cible : "), var_cible()$variables
        ),
        shiny::p(
          shiny::strong("Type : "), type_probleme_final()
        ),
        shiny::p(
          shiny::strong("Features : "), n_features, " variable(s)"
        ),
        shiny::p(
          shiny::strong("Observations : "), nrow(data_r())
        )
      )
    })
    
    # === État réactif des résultats ===
    rv <- shiny::reactiveValues(
      resultats = NULL,
      en_cours = FALSE,
      erreur = NULL
    )
    
    # === Entraînement asynchrone ===
    shiny::observeEvent(input$btn_entrainer, sans_erreur(function() {
      shiny::req(var_cible()$valide, var_features()$valide)
      
      # Capturer les valeurs pour le worker
      df <- data_r()
      cible <- var_cible()$variables
      features <- var_features()$variables
      type_prob <- type_probleme_final()
      algos <- input$algorithmes %||% character(0)
      pkgs_algos <- c(rf = "ranger", xgb = "xgboost", glmnet = "glmnet",
                      svm = "e1071", tree = "rpart")
      algos <- intersect(algos, names(pkgs_algos))
      indispo <- algos[!vapply(algos, function(a)
        requireNamespace(pkgs_algos[[a]], quietly = TRUE), logical(1))]
      algos <- setdiff(algos, indispo)
      if (length(indispo)) {
        shiny::showNotification(
          paste("Algorithmes écartés (package manquant) :",
                paste(indispo, collapse = ", ")), type = "warning")
      }
      if (!length(algos)) {
        shiny::showNotification(
          "Aucun algorithme disponible (packages manquants).", type = "error")
        return()
      }
      normaliser <- input$opt_normaliser
      imputer <- input$opt_imputer
      
      # Validation préalable
      if (length(features) == 0) {
        shiny::showNotification("Sélectionnez au moins une variable explicative", type = "error")
        return()
      }
      
      if (cible %in% features) {
        shiny::showNotification("La variable cible ne peut pas être dans les features", type = "error")
        return()
      }
      
      # Passer en état "en cours"
      rv$en_cours <- TRUE
      rv$erreur <- NULL
      rv$resultats <- NULL
      
      shiny::withProgress(message = "Préparation des données...", {
        # Préparer les données
        df_model <- df[, c(cible, features), drop = FALSE]
        
        # Supprimer les lignes avec NA dans la cible
        df_model <- df_model[!is.na(df_model[[cible]]), ]
        
        if (nrow(df_model) < 30) {
          rv$en_cours <- FALSE
          rv$erreur <- "Pas assez d'observations complètes (minimum 30 requis)"
          return()
        }
        
        setProgress(0.1, message = "Entraînement en cours...")
        
        # Lancer l'entraînement dans un worker
        promises::future_promise({
          
          # === Préparation des features ===
          y <- df_model[[cible]]
          X <- df_model[, features, drop = FALSE]
          
          # Encodage des variables catégorielles
          X_prep <- ml_preparer_features(X, normaliser = normaliser, imputer = imputer)
          
          # Split train/test (80/20)
          set.seed(42)
          n <- nrow(X_prep)
          idx_train <- sample(n, 0.8 * n)
          idx_test <- setdiff(1:n, idx_train)
          
          X_train <- X_prep[idx_train, , drop = FALSE]
          X_test <- X_prep[idx_test, , drop = FALSE]
          y_train <- y[idx_train]
          y_test <- y[idx_test]
          
          # === Entraînement des modèles ===
          results <- list()
          
          if ("rf" %in% algos) {
            results$rf <- ml_entrainer_rf(X_train, y_train, X_test, y_test, type_prob)
          }
          
          if ("xgb" %in% algos) {
            results$xgb <- ml_entrainer_xgb(X_train, y_train, X_test, y_test, type_prob)
          }
          
          if ("glmnet" %in% algos) {
            results$glmnet <- ml_entrainer_glmnet(X_train, y_train, X_test, y_test, type_prob)
          }
          
          if ("svm" %in% algos) {
            results$svm <- ml_entrainer_svm(X_train, y_train, X_test, y_test, type_prob)
          }
          
          if ("tree" %in% algos) {
            results$tree <- ml_entrainer_tree(X_train, y_train, X_test, y_test, type_prob)
          }
          
          # Comparaison des modèles
          comparison <- ml_comparer_modeles(results, type_prob)
          
          list(
            modeles = results,
            comparaison = comparison,
            config = list(
              cible = cible,
              features = features,
              type_probleme = type_prob,
              n_train = length(idx_train),
              n_test = length(idx_test)
            )
          )
          
        }, seed = TRUE) |> 
        promises::then(
          onFulfilled = function(result) {
            rv$resultats <- result
            rv$en_cours <- FALSE
            shiny::showNotification("Entraînement terminé !", type = "message")
          },
          onRejected = function(e) {
            rv$erreur <- conditionMessage(e)
            rv$en_cours <- FALSE
            logger::log_error("[ML] worker entraînement : {conditionMessage(e)}")
            shiny::showNotification(paste("Erreur:", conditionMessage(e)), type = "error")
          }
        )
      })
    }, session, titre = "Entraînement ML impossible", contexte = "[ML] entraînement"))
    
    # === Interface des résultats ===
    output$ui_resultats <- shiny::renderUI({
      
      # État de chargement
      if (rv$en_cours) {
        return(shiny::div(
          class = "alert alert-info text-center",
          shiny::h4(shiny::icon("spinner fa-spin"), " Entraînement en cours..."),
          shiny::p("Cela peut prendre quelques instants selon la taille des données")
        ))
      }
      
      # État d'erreur
      if (!is.null(rv$erreur)) {
        return(shiny::div(
          class = "alert alert-danger",
          shiny::h4(shiny::icon("exclamation-circle"), " Erreur"),
          shiny::p(rv$erreur)
        ))
      }
      
      # Aucun résultat encore
      if (is.null(rv$resultats)) {
        return(shiny::div(
          class = "alert alert-info text-center",
          shiny::h4(shiny::icon("info-circle"), " Prêt à entraîner"),
          shiny::p("Configurez vos variables et cliquez sur 'Entraîner les modèles'")
        ))
      }
      
      # Afficher les résultats
      resultats <- rv$resultats
      comp <- resultats$comparaison
      
      shiny::tagList(
        # === Résumé du meilleur modèle ===
        shiny::fluidRow(
          shiny::column(12,
            bs4Dash::bs4Callout(
              title = shiny::tagList(shiny::icon("trophy"), " Meilleur modèle"),
              status = "success",
              width = 12,
              shiny::h4(comp$meilleur_modele),
              shiny::p("Métrique principale : ", round(comp$meilleur_score, 4))
            )
          )
        ),
        
        # === Tableau comparatif ===
        shiny::fluidRow(
          shiny::column(12,
            bs4Dash::bs4Card(
              title = shiny::tagList(shiny::icon("table"), " Comparaison des modèles"),
              status = "primary", width = 12,
              DT::DTOutput(ns("table_comparaison"))
            )
          )
        ),
        
        # === Métriques par modèle ===
        shiny::fluidRow(
          lapply(names(resultats$modeles), function(nom_model) {
            mod <- resultats$modeles[[nom_model]]
            shiny::column(4,
              bs4Dash::bs4Card(
                title = tools::toTitleCase(nom_model),
                status = "info", width = 12,
                
                shiny::fluidRow(
                  shiny::column(6, shiny::h1(round(mod$metrique_principale, 3), class = "text-center")),
                  shiny::column(6, shiny::p(mod$nom_metrique, class = "text-muted"))
                ),
                
                shiny::hr(),
                
                shiny::downloadButton(
                  ns(paste0("dl_model_", nom_model)),
                  "Télécharger le modèle",
                  class = "btn-sm btn-block"
                )
              )
            )
          })
        ),
        
        # === Importance des variables ===
        shiny::fluidRow(
          shiny::column(12,
            bs4Dash::bs4Card(
              title = shiny::tagList(shiny::icon("ranking-star"), " Importance des variables"),
              status = "warning", width = 12,
              shiny::plotOutput(ns("plot_importance"), height = "400px")
            )
          )
        ),
        
        # === Prédictions vs Réel ===
        shiny::fluidRow(
          shiny::column(6,
            bs4Dash::bs4Card(
              title = shiny::tagList(shiny::icon("scatter-chart"), " Prédictions vs Réel"),
              status = "success", width = 12,
              shiny::plotOutput(ns("plot_pred_vs_real"), height = "350px")
            )
          ),
          shiny::column(6,
            bs4Dash::bs4Card(
              title = shiny::tagList(shiny::icon("chart-line"), " Résidus"),
              status = "danger", width = 12,
              shiny::plotOutput(ns("plot_residus"), height = "350px")
            )
          )
        )
      )
    })
    
    # === Tableau de comparaison ===
    output$table_comparaison <- DT::renderDT({
      shiny::req(rv$resultats)
      
      comp <- rv$resultats$comparaison$tableau
      
      DT::datatable(
        comp,
        rownames = FALSE,
        options = list(pageLength = 10, dom = 't'),
        class = "cell-border stripe"
      ) |>
        DT::formatRound(columns = names(comp)[sapply(comp, is.numeric)], digits = 4) |>
        DT::formatStyle(
          rv$resultats$comparaison$nom_metrique,
          backgroundColor = DT::styleEqual(
            max(comp[[rv$resultats$comparaison$nom_metrique]]),
            "#d4edda"
          )
        )
    })
    
    # === Graphique d'importance ===
    output$plot_importance <- shiny::renderPlot({
      shiny::req(rv$resultats)
      
      # Utiliser le meilleur modèle
      meilleur <- rv$resultats$comparaison$meilleur_modele
      mod <- rv$resultats$modeles[[meilleur]]
      
      if (!is.null(mod$importance)) {
        imp <- mod$importance
        imp <- head(imp[order(imp, decreasing = TRUE)], 15)
        
        par(mar = c(5, 10, 2, 2))
        barplot(imp, horiz = TRUE, las = 1, 
                main = paste("Importance des variables -", tools::toTitleCase(meilleur)),
                xlab = "Importance")
      }
    })
    
    # === Prédictions vs Réel ===
    output$plot_pred_vs_real <- shiny::renderPlot({
      shiny::req(rv$resultats)
      
      meilleur <- rv$resultats$comparaison$meilleur_modele
      mod <- rv$resultats$modeles[[meilleur]]
      
      y_real <- mod$y_test
      y_pred <- mod$predictions
      
      if (rv$resultats$config$type_probleme == "regression") {
        plot(y_real, y_pred, 
             xlab = "Valeurs réelles", ylab = "Valeurs prédites",
             main = "Prédictions vs Réel",
             pch = 19, col = alpha("steelblue", 0.6))
        abline(0, 1, col = "red", lty = 2, lwd = 2)
      } else {
        # Classification : matrice de confusion
        cm <- table(Real = y_real, Predit = y_pred)
        fourfoldplot(cm, main = "Matrice de confusion")
      }
    })
    
    # === Résidus ===
    output$plot_residus <- shiny::renderPlot({
      shiny::req(rv$resultats)
      
      meilleur <- rv$resultats$comparaison$meilleur_modele
      mod <- rv$resultats$modeles[[meilleur]]
      
      if (rv$resultats$config$type_probleme == "regression") {
        residus <- mod$y_test - mod$predictions
        
        par(mfrow = c(1, 2))
        
        # Résidus vs prédits
        plot(mod$predictions, residus,
             xlab = "Valeurs prédites", ylab = "Résidus",
             main = "Résidus vs Prédits",
             pch = 19, col = alpha("steelblue", 0.6))
        abline(h = 0, col = "red", lty = 2)
        
        # Q-Q plot
        qqnorm(residus, main = "Q-Q Plot des résidus")
        qqline(residus, col = "red")
        
        par(mfrow = c(1, 1))
      }
    })
    
    suspend_off(output)
  })
}

# =============================================================================
# FONCTIONS ML INTERNES
# =============================================================================

#' Prépare les features pour le ML (encodage, normalisation, imputation)
ml_preparer_features <- function(X, normaliser = TRUE, imputer = TRUE) {
  
  # Identifier types de colonnes
  cols_num <- names(X)[sapply(X, is.numeric)]
  cols_cat <- names(X)[sapply(X, function(x) is.factor(x) || is.character(x))]
  
  # Imputation
  if (imputer) {
    # Numériques : médiane
    for (col in cols_num) {
      if (any(is.na(X[[col]]))) {
        X[[col]][is.na(X[[col]])] <- median(X[[col]], na.rm = TRUE)
      }
    }
    
    # Catégorielles : mode
    for (col in cols_cat) {
      if (any(is.na(X[[col]]))) {
        mode_val <- names(sort(table(X[[col]]), decreasing = TRUE))[1]
        X[[col]][is.na(X[[col]])] <- mode_val
      }
    }
  }
  
  # Encodage one-hot pour catégorielles
  if (length(cols_cat) > 0) {
    for (col in cols_cat) {
      X[[col]] <- as.factor(X[[col]])
      dummies <- model.matrix(~ . - 1, data = X[, col, drop = FALSE])
      X[[col]] <- NULL
      X <- cbind(X, as.data.frame(dummies))
    }
  }
  
  # Normalisation
  if (normaliser) {
    for (col in names(X)) {
      if (is.numeric(X[[col]])) {
        m <- mean(X[[col]], na.rm = TRUE)
        s <- sd(X[[col]], na.rm = TRUE)
        if (s > 0) {
          X[[col]] <- (X[[col]] - m) / s
        }
      }
    }
  }
  
  as.matrix(X)
}

#' Entraîne un Random Forest
ml_entrainer_rf <- function(X_train, y_train, X_test, y_test, type_prob) {
  
  if (type_prob == "regression") {
    model <- ranger::ranger(
      x = X_train, y = y_train,
      num.trees = 500,
      importance = "impurity"
    )
    
    preds <- predict(model, X_test)$predictions
    metrique <- cor(preds, y_test, use = "complete.obs")^2  # R²
    nom_metrique <- "R²"
    
  } else {
    model <- ranger::ranger(
      x = X_train, y = as.factor(y_train),
      num.trees = 500,
      importance = "impurity",
      probability = (type_prob == "binary")
    )
    
    preds <- predict(model, X_test)$predictions
    
    if (type_prob == "binary") {
      preds_class <- ifelse(preds[, 2] > 0.5, levels(as.factor(y_train))[2], 
                            levels(as.factor(y_train))[1])
      metrique <- mean(preds_class == y_test)  # Accuracy
    } else {
      preds_class <- colnames(preds)[max.col(preds)]
      metrique <- mean(preds_class == y_test)
    }
    nom_metrique <- "Accuracy"
  }
  
  list(
    model = model,
    predictions = if (type_prob == "regression") preds else preds_class,
    metrique_principale = metrique,
    nom_metrique = nom_metrique,
    importance = if (!is.null(model$variable.importance)) model$variable.importance else NULL,
    y_test = y_test
  )
}

#' Entraîne XGBoost
ml_entrainer_xgb <- function(X_train, y_train, X_test, y_test, type_prob) {
  
  dtrain <- xgboost::xgb.DMatrix(X_train, label = y_train)
  dtest <- xgboost::xgb.DMatrix(X_test, label = y_test)
  
  params <- list(
    objective = switch(type_prob,
                       regression = "reg:squarederror",
                       binary = "binary:logistic",
                       multiclass = "multi:softprob"),
    eval_metric = switch(type_prob,
                         regression = "rmse",
                         binary = "auc",
                         multiclass = "mlogloss"),
    max_depth = 6,
    eta = 0.1,
    nthread = 2
  )
  
  if (type_prob == "multiclass") {
    params$num_class <- length(unique(y_train))
  }
  
  model <- xgboost::xgb.train(
    params = params,
    data = dtrain,
    nrounds = 100,
    verbose = 0
  )
  
  preds <- predict(model, dtest)
  
  if (type_prob == "regression") {
    metrique <- cor(preds, y_test, use = "complete.obs")^2
    nom_metrique <- "R²"
  } else if (type_prob == "binary") {
    preds_class <- ifelse(preds > 0.5, 1, 0)
    metrique <- mean(preds_class == y_test)
    nom_metrique <- "Accuracy"
  } else {
    preds <- matrix(preds, ncol = params$num_class, byrow = TRUE)
    preds_class <- max.col(preds) - 1
    metrique <- mean(preds_class == y_test)
    nom_metrique <- "Accuracy"
  }
  
  imp <- xgboost::xgb.importance(model = model)
  importance <- setNames(imp$Gain, imp$Feature)
  
  list(
    model = model,
    predictions = if (type_prob == "regression") preds else preds_class,
    metrique_principale = metrique,
    nom_metrique = nom_metrique,
    importance = importance,
    y_test = y_test
  )
}

#' Entraîne GLMNET (Ridge/Lasso)
ml_entrainer_glmnet <- function(X_train, y_train, X_test, y_test, type_prob) {
  
  family <- switch(type_prob,
                   regression = "gaussian",
                   binary = "binomial",
                   multiclass = "multinomial")
  
  # Validation croisée pour choisir lambda
  cv_fit <- glmnet::cv.glmnet(
    X_train, y_train,
    family = family,
    alpha = 0.5,  # Elastic net
    nfolds = 5
  )
  
  preds <- predict(cv_fit, X_test, s = "lambda.min", type = "response")
  
  if (type_prob == "regression") {
    metrique <- cor(as.vector(preds), y_test, use = "complete.obs")^2
    nom_metrique <- "R²"
    preds_class <- as.vector(preds)
  } else if (type_prob == "binary") {
    preds_class <- ifelse(preds > 0.5, 1, 0)
    metrique <- mean(preds_class == y_test)
    nom_metrique <- "Accuracy"
  } else {
    preds_class <- max.col(preds) - 1
    metrique <- mean(preds_class == y_test)
    nom_metrique <- "Accuracy"
  }
  
  # Importance = coefficients absolus
  coefs <- coef(cv_fit, s = "lambda.min")
  if (is.list(coefs)) coefs <- coefs[[1]]
  importance <- abs(as.vector(coefs))[-1]  # Exclure l'intercept
  names(importance) <- colnames(X_train)
  
  list(
    model = cv_fit,
    predictions = preds_class,
    metrique_principale = metrique,
    nom_metrique = nom_metrique,
    importance = importance,
    y_test = y_test
  )
}

#' Entraîne SVM
ml_entrainer_svm <- function(X_train, y_train, X_test, y_test, type_prob) {
  
  if (type_prob == "regression") {
    model <- e1071::svm(X_train, y_train, kernel = "radial")
    preds <- predict(model, X_test)
    metrique <- cor(preds, y_test, use = "complete.obs")^2
    nom_metrique <- "R²"
  } else {
    model <- e1071::svm(X_train, as.factor(y_train), kernel = "radial", probability = TRUE)
    preds <- predict(model, X_test)
    metrique <- mean(preds == y_test)
    nom_metrique <- "Accuracy"
  }
  
  list(
    model = model,
    predictions = preds,
    metrique_principale = metrique,
    nom_metrique = nom_metrique,
    importance = NULL,  # SVM n'a pas d'importance native
    y_test = y_test
  )
}

#' Entraîne un arbre de décision
ml_entrainer_tree <- function(X_train, y_train, X_test, y_test, type_prob) {
  
  df_train <- as.data.frame(X_train)
  df_train$y <- y_train
  
  if (type_prob == "regression") {
    model <- rpart::rpart(y ~ ., data = df_train, method = "anova")
    preds <- predict(model, as.data.frame(X_test))
    metrique <- cor(preds, y_test, use = "complete.obs")^2
    nom_metrique <- "R²"
  } else {
    df_train$y <- as.factor(df_train$y)
    model <- rpart::rpart(y ~ ., data = df_train, method = "class")
    preds <- predict(model, as.data.frame(X_test), type = "class")
    metrique <- mean(preds == y_test)
    nom_metrique <- "Accuracy"
  }
  
  list(
    model = model,
    predictions = preds,
    metrique_principale = metrique,
    nom_metrique = nom_metrique,
    importance = model$variable.importance,
    y_test = y_test
  )
}

#' Compare les modèles et retourne le meilleur
ml_comparer_modeles <- function(results, type_prob) {
  
  # Créer le tableau de comparaison
  comp_data <- data.frame(
    Modele = names(results),
    stringsAsFactors = FALSE
  )
  
  # Ajouter les métriques
  for (i in seq_along(results)) {
    comp_data$Metrique[i] <- results[[i]]$metrique_principale
    comp_data$Nom_Metrique[i] <- results[[i]]$nom_metrique
  }
  
  # Déterminer le meilleur
  meilleur_idx <- which.max(comp_data$Metrique)
  meilleur_modele <- comp_data$Modele[meilleur_idx]
  meilleur_score <- comp_data$Metrique[meilleur_idx]
  
  list(
    tableau = comp_data,
    meilleur_modele = meilleur_modele,
    meilleur_score = meilleur_score,
    nom_metrique = results[[1]]$nom_metrique
  )
}

#' Fonction utilitaire pour transparence
dalpha <- function(couleur, alpha) {
  adjustcolor(couleur, alpha.f = alpha)
}
