# =============================================================================
# R/mod_tests_statistiques.R
# Module Tests Statistiques
# Malaria AI Decision System
# =============================================================================

#' UI du module Tests Statistiques
#' @param id Namespace Shiny
#' @export
mod_tests_statistiques_ui <- function(id) {
  ns <- shiny::NS(id)
  
  shiny::tagList(
    shiny::fluidRow(
      shiny::column(4,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("vial"), " Sélection du test"),
          status = "primary", solidHeader = TRUE, width = 12,
          
          shinyWidgets::pickerInput(
            ns("type_test"),
            "Type de test",
            choices = c(
              "Test t de Student" = "t_test",
              "Test t apparié" = "t_paired",
              "Test de Wilcoxon" = "wilcoxon",
              "Test exact de Fisher" = "fisher",
              "Test de McNemar" = "mcnemar",
              "Test du Chi²" = "chi2",
              "ANOVA" = "anova",
              "Test de Kruskal-Wallis" = "kruskal",
              "Test de Friedman" = "friedman",
              "Corrélation de Pearson" = "cor_pearson",
              "Corrélation de Spearman" = "cor_spearman",
              "Shapiro-Wilk (normalité)" = "shapiro",
              "Kolmogorov-Smirnov" = "ks_test",
              "Levene (homogénéité)" = "levene",
              "Bartlett (variances)" = "bartlett",
              "Tukey HSD (post-hoc)" = "tukey_hsd",
              "MANOVA" = "manova"
            ),
            selected = "t_test"
          ),
          
          shiny::conditionalPanel(
            condition = sprintf("input['%s'] == 't_test' || input['%s'] == 'wilcoxon' || input['%s'] == 't_paired' || input['%s'] == 'shapiro' || input['%s'] == 'ks_test'", ns("type_test"), ns("type_test"), ns("type_test"), ns("type_test"), ns("type_test")),
            shinyWidgets::pickerInput(
              ns("var_quant"),
              "Variable quantitative",
              choices = NULL, options = list(`live-search` = TRUE)
            ),
            shinyWidgets::pickerInput(
              ns("var_binaire"),
              "Variable binaire",
              choices = NULL, options = list(`live-search` = TRUE)
            )
          ),
          
          shiny::conditionalPanel(
            condition = sprintf("input['%s'] == 'anova' || input['%s'] == 'kruskal' || input['%s'] == 'friedman' || input['%s'] == 'tukey_hsd' || input['%s'] == 'manova' || input['%s'] == 'levene' || input['%s'] == 'bartlett'", ns("type_test"), ns("type_test"), ns("type_test"), ns("type_test"), ns("type_test"), ns("type_test"), ns("type_test")),
            shinyWidgets::pickerInput(
              ns("var_quant_anova"),
              "Variable dépendante",
              choices = NULL, options = list(`live-search` = TRUE)
            ),
            shinyWidgets::pickerInput(
              ns("var_factor"),
              "Variable factorielle",
              choices = NULL, options = list(`live-search` = TRUE)
            )
          ),
          
          shiny::conditionalPanel(
            condition = sprintf("input['%s'] == 'chi2' || input['%s'] == 'fisher' || input['%s'] == 'mcnemar'", ns("type_test"), ns("type_test"), ns("type_test")),
            shinyWidgets::pickerInput(
              ns("var_chi2_a"), "Variable 1",
              choices = NULL, options = list(`live-search` = TRUE)
            ),
            shinyWidgets::pickerInput(
              ns("var_chi2_b"), "Variable 2",
              choices = NULL, options = list(`live-search` = TRUE)
            )
          ),

          shiny::conditionalPanel(
            condition = sprintf("input['%s'] == 'cor_pearson' || input['%s'] == 'cor_spearman'", ns("type_test"), ns("type_test")),
            shinyWidgets::pickerInput(
              ns("var_x"),
              "Variable X",
              choices = NULL, options = list(`live-search` = TRUE)
            ),
            shinyWidgets::pickerInput(
              ns("var_y"),
              "Variable Y",
              choices = NULL, options = list(`live-search` = TRUE)
            )
          ),
          
          shiny::hr(),
          
          shiny::sliderInput(
            ns("alpha"),
            "Seuil de significativité (α)",
            min = 0.01, max = 0.10, value = 0.05, step = 0.01
          ),
          
          shiny::actionButton(
            ns("btn_run_test"),
            "Exécuter le test",
            icon = shiny::icon("play"),
            class = "btn-primary btn-block"
          )
        )
      ),
      
      shiny::column(8,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("file-lines"), " Résultats"),
          status = "info", solidHeader = TRUE, width = 12,
          
          shiny::verbatimTextOutput(ns("resultat_test")),
          
          shiny::hr(),
          
          shiny::uiOutput(ns("interpretation"))
        )
      )
    ),
    
    shiny::fluidRow(
      shiny::column(6,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("chart-line"), " Visualisation"),
          status = "success", solidHeader = TRUE, width = 12,
          plotly::plotlyOutput(ns("plot_test"), height = "400px")
        )
      ),
      
      shiny::column(6,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("table"), " Tableau de contingence / Résumé"),
          status = "warning", solidHeader = TRUE, width = 12,
          DT::DTOutput(ns("table_resume"))
        )
      )
    )
  )
}

#' Serveur du module Tests Statistiques
#' @param id Namespace
#' @param df Reactive — tibble de cas
#' @export
mod_tests_statistiques_server <- function(id, df) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    # Mise à jour dynamique des pickers
    shiny::observeEvent(df(), sans_erreur(function() {
      d <- df()
      shiny::req(is.data.frame(d), nrow(d) > 0)
      cols <- names(d)
      cols_num <- cols[sapply(d, is.numeric)]
      cols_cat <- cols[sapply(d, function(x) is.character(x) || is.factor(x))]
      cols_bin <- cols[sapply(d, function(x) { 
        u <- sort(unique(stats::na.omit(x)))
        length(u) == 2 
      })]
      if (length(cols_bin) == 0 && length(cols_cat) > 0) cols_bin <- cols_cat 
      
      if(length(cols_num) > 0) {
        shinyWidgets::updatePickerInput(session, "var_quant", choices = cols_num, selected = cols_num[1])
        shinyWidgets::updatePickerInput(session, "var_quant_anova", choices = cols_num, selected = cols_num[1])
        shinyWidgets::updatePickerInput(session, "var_x", choices = cols_num, selected = cols_num[1])
        shinyWidgets::updatePickerInput(session, "var_y", choices = cols_num, selected = if(length(cols_num) > 1) cols_num[2] else cols_num[1])
      }
      
      if(length(cols_cat) > 0) {
        shinyWidgets::updatePickerInput(session, "var_factor", choices = cols_cat, selected = cols_cat[1])
      }
      
      if(length(cols_bin) > 0) {
        shinyWidgets::updatePickerInput(session, "var_binaire", choices = cols_bin, selected = cols_bin[1])
      }

      cols_chi2 <- unique(c(cols_cat, cols_bin))
      if (length(cols_chi2) > 0) {
        shinyWidgets::updatePickerInput(session, "var_chi2_a", choices = cols_chi2, selected = cols_chi2[1])
        shinyWidgets::updatePickerInput(session, "var_chi2_b", choices = cols_chi2,
                                        selected = if (length(cols_chi2) > 1) cols_chi2[2] else cols_chi2[1])
      }
    }, session, titre = "Mise à jour des variables impossible",
      contexte = "[TESTS] variables"))
    
    # Résultat du test réactif — calcul async dans un worker (future_promise)
    # Le thread principal reste libre (websocket vivant) pendant les tests.
    # Règles worker : valeurs lues AVANT, passées en arguments.
    test_result <- shiny::reactiveVal(NULL)
    ts_running <- shiny::reactiveVal(FALSE)

    shiny::observeEvent(input$btn_run_test, sans_erreur(function() {
      if (isTRUE(ts_running())) return()

      d <- df()
      shiny::req(nrow(d) > 0)

      type <- input$type_test
      alpha <- input$alpha
      v_quant  <- input$var_quant
      v_bin    <- input$var_binaire
      v_factor <- input$var_factor %||% "age_groupe"
      v_q_anova <- input$var_quant_anova
      v_x <- input$var_x
      v_y <- input$var_y
      v_chi_a <- input$var_chi2_a
      v_chi_b <- input$var_chi2_b

      ts_running(TRUE)
      test_result(NULL)

      promises::future_promise({
        tryCatch({
          res <- switch(type,
            "t_test" = run_t_test(d, v_quant, v_bin),
            "wilcoxon" = run_wilcoxon(d, v_quant, v_bin),
            "t_paired" = run_t_paired(d, v_quant, v_bin),
            "fisher" = run_fisher(d, v_chi_a, v_chi_b),
            "mcnemar" = run_mcnemar(d, v_chi_a, v_chi_b),
            "chi2" = run_chi2(d, v_chi_a, v_chi_b),
            "anova" = run_anova(d, v_q_anova, v_factor),
            "kruskal" = run_kruskal(d, v_q_anova, v_factor),
            "friedman" = run_friedman(d, v_q_anova, v_factor, v_bin),
            "shapiro" = run_shapiro(d, v_quant),
            "ks_test" = run_ks(d, v_quant, v_bin),
            "levene" = run_levene(d, v_q_anova, v_factor),
            "bartlett" = run_bartlett(d, v_q_anova, v_factor),
            "tukey_hsd" = run_tukey(d, v_q_anova, v_factor),
            "manova" = run_manova(d, v_q_anova, v_factor),
            "cor_pearson" = run_correlation(d, v_x, v_y, "pearson"),
            "cor_spearman" = run_correlation(d, v_x, v_y, "spearman"),
            list(erreur = "Type de test non reconnu")
          )
          res$alpha <- alpha
          res$type  <- type
          res
        }, error = function(e) {
          list(erreur = conditionMessage(e))
        })
      }, seed = TRUE) |>
        promises::then(
          onFulfilled = promises_sans_risque(function(res) {
            test_result(res_utf8(res))
            ts_running(FALSE)
          }),
          onRejected = promises_sans_risque(function(e) {
            test_result(list(erreur = conditionMessage(e)))
            ts_running(FALSE)
            logger::log_error("[TESTS] worker : {conditionMessage(e)}")
          })
        )
    }, session, titre = "Test statistique impossible", contexte = "[TESTS] calcul"))
    
    # Affichage des résultats
    output$resultat_test <- shiny::renderPrint({
      res <- test_result()
      shiny::req(!is.null(res$erreur) || !is.null(res$test))
      
      if (!is.null(res$erreur)) {
        cat("ERREUR :", res$erreur)
        return()
      }

      if (!is.null(res$avertissement)) {
        cat("⚠ ", res$avertissement, "\n\n")
      }

      print(res$test)
    })
    
    # Interprétation
    output$interpretation <- shiny::renderUI({
      res <- test_result()
      shiny::req(!is.null(res$p_value))
      
      significatif <- res$p_value < res$alpha
      
      couleur <- if (significatif) "success" else "danger"
      icone <- if (significatif) shiny::icon("check-circle") else shiny::icon("times-circle")
      message <- if (significatif) {
        paste0("Résultat significatif (p < ", res$alpha, "). ", res$interpretation_significant)
      } else {
        paste0("Résultat non significatif (p >= ", res$alpha, "). ", res$interpretation_nonsignificant)
      }
      
      bs4Dash::bs4Callout(
        title = shiny::tagList(icone, " Interprétation"),
        status = couleur,
        message
      )
    })
    
    # Visualisation
    output$plot_test <- plotly::renderPlotly({
      res <- test_result()
      d <- df()
      shiny::req(!is.null(res$type))
      
      type <- res$type
      
      if (type %in% c("cor_pearson", "cor_spearman")) {
        # Nuage de points pour corrélation
        var_x <- input$var_x
        var_y <- input$var_y
        
        plotly::plot_ly(
          data = d,
          x = ~.data[[var_x]],
          y = ~.data[[var_y]],
          type = "scatter",
          mode = "markers",
          marker = list(color = "#2980b9", size = 8, opacity = 0.6)
        ) |> plotly::layout(
          xaxis = list(title = var_x),
          yaxis = list(title = var_y)
        )
      } else if (type %in% c("t_test", "wilcoxon")) {
        # Boxplot pour tests comparatifs
        var_quant <- input$var_quant
        var_bin <- input$var_binaire
        
        if (var_bin %in% names(d)) {
          plotly::plot_ly(
            data = d,
            y = ~.data[[var_quant]],
            color = ~.data[[var_bin]],
            type = "box"
          ) |> plotly::layout(
            yaxis = list(title = var_quant)
          )
        }
      } else {
        plotly::plot_ly() |> plotly::add_annotations(
          text = "Visualisation non disponible pour ce type de test",
          showarrow = FALSE
        )
      }
    })
    
    # Tableau résumé
    output$table_resume <- DT::renderDT({
      res <- test_result()
      d <- df()
      shiny::req(!is.null(res$type))
      
      type <- res$type
      
      if (type == "chi2") {
        # Tableau de contingence
        if (input$var_binaire %in% names(d) && input$var_factor %in% names(d)) {
          tab <- table(d[[input$var_binaire]], d[[input$var_factor]])
          as.data.frame.matrix(tab)
        }
      } else {
        # Résumé des groupes
        data.frame(
          Parametre = c("Statistique", "p-value", "Degres de liberte", "Alpha"),
          Valeur = c(
            round(res$statistic %||% NA, 4),
            format(res$p_value, digits = 4, scientific = TRUE),
            res$df %||% "N/A",
            res$alpha
          )
        )
      }
    }, options = list(dom = 't', paging = FALSE))
  })
}

# Fonctions de tests statistiques

run_t_test <- function(df, var_quant, var_binaire) {
  if (!var_quant %in% names(df) || !var_binaire %in% names(df)) {
    return(list(erreur = "Variables non trouvées"))
  }
  
  groups <- split(df[[var_quant]], df[[var_binaire]])
  if (length(groups) < 2) {
    return(list(erreur = "Besoin d'au moins 2 groupes"))
  }
  
  test <- t.test(groups[[1]], groups[[2]])
  
  list(
    test = test,
    p_value = test$p.value,
    statistic = test$statistic,
    df = test$parameter,
    interpretation_significant = paste0("Il existe une différence significative de ", var_quant, " entre les groupes."),
    interpretation_nonsignificant = paste0("Pas de différence significative de ", var_quant, " entre les groupes.")
  )
}

run_wilcoxon <- function(df, var_quant, var_binaire) {
  if (!var_quant %in% names(df) || !var_binaire %in% names(df)) {
    return(list(erreur = "Variables non trouvées"))
  }
  
  groups <- split(df[[var_quant]], df[[var_binaire]])
  if (length(groups) < 2) {
    return(list(erreur = "Besoin d'au moins 2 groupes"))
  }
  
  test <- wilcox.test(groups[[1]], groups[[2]])
  
  list(
    test = test,
    p_value = test$p.value,
    statistic = test$statistic,
    interpretation_significant = "Distribution significativement différente entre les groupes.",
    interpretation_nonsignificant = "Pas de différence significative de distribution entre les groupes."
  )
}

run_chi2 <- function(df, var1, var2, max_modalites = 6L) {
  if (!var1 %in% names(df) || !var2 %in% names(df)) {
    return(list(erreur = "Variables non trouvées"))
  }

  avertissement <- character(0)

  # ── Regroupement des modalités rares ─────────────────────────────────
  # Au-delà de max_modalites niveaux, on conserve les plus fréquents et
  # on regroupe le reste en « Autre » : un chi² sur une table creuse ou
  # géante (ex : 67 districts × 67 districts) n'est pas fiable.
  reduire <- function(v) {
    v <- as.character(v)
    v[is.na(v) | v == ""] <- "Non renseigné"
    tab_freq <- sort(table(v), decreasing = TRUE)
    if (length(tab_freq) > max_modalites) {
      gardes <- names(tab_freq)[seq_len(max_modalites)]
      v[!v %in% gardes] <- "Autre"
      avertissement <<- c(avertissement, sprintf(
        "modalités rares de « %s » regroupées dans « Autre » (au-delà de %d niveaux)",
        var1, max_modalites))
    }
    v
  }
  v1 <- reduire(df[[var1]])
  v2 <- reduire(df[[var2]])

  tab <- table(v1, v2)
  tab <- tab[rowSums(tab) > 0, , drop = FALSE]
  tab <- tab[, colSums(tab) > 0, drop = FALSE]

  # ── Validité : effectifs théoriques ≥ 5 pour ≤ 20 % des cellules ─────
  expctd <- suppressWarnings(chisq.test(tab, correct = FALSE)$expected)
  pct_faibles <- mean(expctd < 5)
  if (pct_faibles > 0.2) {
    avertissement <<- c(avertissement, sprintf(
      "%.0f%% des effectifs théoriques sont < 5 : le X² est indicatif, interprétez avec prudence",
      100 * pct_faibles))
  }

  test <- chisq.test(tab)

  list(
    test = test,
    p_value = test$p.value,
    statistic = test$statistic,
    df = test$parameter,
    avertissement = if (length(avertissement)) paste0(
      "Table trop grande / creuse corrigée : ", paste(avertissement, collapse = " ; "),
      ".") else NULL,
    interpretation_significant = "Les variables sont significativement associées.",
    interpretation_nonsignificant = "Pas d'association significative entre les variables."
  )
}


# ── Tests expert supplémentaires ─────────────────────────────────────────────

run_fisher <- function(df, var1, var2) {
  if (!var1 %in% names(df) || !var2 %in% names(df)) {
    return(list(erreur = "Variables non trouvées"))
  }
  tab <- table(df[[var1]], df[[var2]])
  test <- fisher.test(tab)
  list(
    test = test, p_value = test$p.value,
    estimate = test$estimate,
    interpretation_significant = "Association significative entre les variables.",
    interpretation_nonsignificant = "Pas d'association significative.",
    avertissement = if (!is.null(test$warning)) "Approximation par simulation Monte Carlo." else NULL
  )
}

run_mcnemar <- function(df, var1, var2) {
  if (!var1 %in% names(df) || !var2 %in% names(df)) {
    return(list(erreur = "Variables non trouvées"))
  }
  tab <- table(df[[var1]], df[[var2]])
  test <- mcnemar.test(tab)
  list(
    test = test, p_value = test$p.value,
    statistic = test$statistic,
    interpretation_significant = "Différence significative entre les proportions appariées.",
    interpretation_nonsignificant = "Pas de différence significative entre les proportions."
  )
}

run_shapiro <- function(df, var) {
  if (!var %in% names(df)) return(list(erreur = "Variable non trouvée"))
  x <- df[[var]][!is.na(df[[var]])]
  if (length(x) < 3 || length(x) > 5000) {
    return(list(erreur = "Taille d'échantillon hors limites (3–5000)."))
  }
  test <- shapiro.test(x)
  list(
    test = test, p_value = test$p.value,
    statistic = test$statistic,
    interpretation_significant = "Distribution non normale (rejeter H0).",
    interpretation_nonsignificant = "Distribution compatible avec la normalité."
  )
}

run_ks <- function(df, var1, var2) {
  if (!var1 %in% names(df) || !var2 %in% names(df)) {
    return(list(erreur = "Variables non trouvées"))
  }
  x1 <- df[[var1]][!is.na(df[[var1]])]
  x2 <- df[[var2]][!is.na(df[[var2]])]
  test <- ks.test(x1, x2)
  list(
    test = test, p_value = test$p.value,
    statistic = test$statistic,
    interpretation_significant = "Les deux distributions sont significativement différentes.",
    interpretation_nonsignificant = "Pas de différence significative entre les distributions."
  )
}

run_levene <- function(df, var_quant, var_factor) {
  if (!var_quant %in% names(df) || !var_factor %in% names(df)) {
    return(list(erreur = "Variables non trouvées"))
  }
  d <- df[!is.na(df[[var_quant]]) & !is.na(df[[var_factor]]), ]
  res <- car::leveneTest(as.formula(paste(var_quant, "~", var_factor)), data = d)
  list(
    test = res, p_value = res[["Pr(>F)"]][1],
    statistic = res[["F value"]][1],
    interpretation_significant = "Variances hétérogènes (violer l'hypothèse d'homogénéité).",
    interpretation_nonsignificant = "Variances homogènes entre les groupes."
  )
}

run_bartlett <- function(df, var_quant, var_factor) {
  if (!var_quant %in% names(df) || !var_factor %in% names(df)) {
    return(list(erreur = "Variables non trouvées"))
  }
  form <- as.formula(paste(var_quant, "~", var_factor))
  test <- bartlett.test(form, data = df)
  list(
    test = test, p_value = test$p.value,
    statistic = test$statistic,
    interpretation_significant = "Variances significativement différentes entre les groupes.",
    interpretation_nonsignificant = "Variances homogènes entre les groupes."
  )
}

run_t_paired <- function(df, v1, v2) {
  if (!v1 %in% names(df) || !v2 %in% names(df)) {
    return(list(erreur = "Variables non trouvées"))
  }
  x1 <- df[[v1]][!is.na(df[[v1]]) & !is.na(df[[v2]])]
  x2 <- df[[v2]][!is.na(df[[v1]]) & !is.na(df[[v2]])]
  if (length(x1) < 2) return(list(erreur = "Trop peu de paires valides."))
  test <- t.test(x1, x2, paired = TRUE)
  d_cohen <- mean(x1 - x2, na.rm = TRUE) / sd(x1 - x2, na.rm = TRUE)
  list(
    test = test, p_value = test$p.value,
    statistic = test$statistic,
    cohens_d = round(d_cohen, 3),
    interpretation_significant = "Différence significative entre les mesures appariées.",
    interpretation_nonsignificant = "Pas de différence significative entre les mesures."
  )
}

run_tukey <- function(df, var_quant, var_factor) {
  if (!var_quant %in% names(df) || !var_factor %in% names(df)) {
    return(list(erreur = "Variables non trouvées"))
  }
  form <- as.formula(paste(var_quant, "~", var_factor))
  fit <- aov(form, data = df)
  tk <- TukeyHSD(fit)
  list(
    test = tk, p_value = NA_real_,
    interpretation_significant = "Comparaisons multiples par méthode de Tukey HSD.",
    interpretation_nonsignificant = ""
  )
}

run_manova <- function(df, vars_quant, var_factor) {
  if (!all(vars_quant %in% names(df)) || !var_factor %in% names(df)) {
    return(list(erreur = "Variables non trouvées"))
  }
  d <- df[complete.cases(df[, c(vars_quant, var_factor)]), ]
  y <- as.matrix(d[, vars_quant, drop = FALSE])
  fit <- manova(y ~ d[[var_factor]])
  s <- summary(fit, test = "Wilks")
  p_val <- s$stats[1, "Pr(>F)"]
  list(
    test = s, p_value = p_val,
    statistic = s$stats[1, "approx F"],
    interpretation_significant = "Effet multivarié significatif du facteur.",
    interpretation_nonsignificant = "Pas d'effet multivarié significatif."
  )
}

run_friedman <- function(df, var_quant, var_factor, bloc) {
  if (!var_quant %in% names(df)) return(list(erreur = "Variable non trouvée"))
  wide <- reshape(df[, c(bloc, var_factor, var_quant)],
                  idvar = bloc, timevar = var_factor, direction = "wide")
  mat <- as.matrix(wide[, -1])
  if (ncol(mat) < 2) return(list(erreur = "Au moins 2 mesures appariées requises."))
  test <- friedman.test(mat)
  list(
    test = test, p_value = test$p.value,
    statistic = test$statistic,
    interpretation_significant = "Différence significative entre les mesures répétées.",
    interpretation_nonsignificant = "Pas de différence significative."
  )
}

run_anova <- function(df, var_quant, var_factor) {
  if (!var_quant %in% names(df) || !var_factor %in% names(df)) {
    return(list(erreur = "Variables non trouvées"))
  }
  
  formula <- as.formula(paste(var_quant, "~", var_factor))
  test <- aov(formula, data = df)
  summary_test <- summary(test)
  
  list(
    test = summary_test,
    p_value = summary_test[[1]][[1, "Pr(>F)"]],
    statistic = summary_test[[1]][[1, "F value"]],
    df = paste(summary_test[[1]][[1, "Df"]], ",", nrow(df) - 1),
    interpretation_significant = "Au moins un groupe diffère significativement des autres.",
    interpretation_nonsignificant = "Pas de différence significative entre les groupes."
  )
}

run_kruskal <- function(df, var_quant, var_factor) {
  if (!var_quant %in% names(df) || !var_factor %in% names(df)) {
    return(list(erreur = "Variables non trouvées"))
  }
  
  test <- kruskal.test(df[[var_quant]] ~ df[[var_factor]])
  
  list(
    test = test,
    p_value = test$p.value,
    statistic = test$statistic,
    df = test$parameter,
    interpretation_significant = "Distribution significativement différente entre les groupes.",
    interpretation_nonsignificant = "Pas de différence significative de distribution entre les groupes."
  )
}

run_correlation <- function(df, var_x, var_y, method) {
  if (!var_x %in% names(df) || !var_y %in% names(df)) {
    return(list(erreur = "Variables non trouvées"))
  }
  
  test <- cor.test(df[[var_x]], df[[var_y]], method = method)
  
  force <- if (abs(test$estimate) > 0.7) "forte" else if (abs(test$estimate) > 0.3) "modérée" else "faible"
  direction <- if (test$estimate > 0) "positive" else "négative"
  
  list(
    test = test,
    p_value = test$p.value,
    statistic = test$statistic,
    df = test$parameter,
    interpretation_significant = paste0("Corrélation ", force, " et ", direction, " entre les variables (r = ", round(test$estimate, 3), ")."),
    interpretation_nonsignificant = "Pas de corrélation significative entre les variables."
  )
}
