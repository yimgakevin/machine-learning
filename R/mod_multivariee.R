# =============================================================================
# R/mod_multivariee.R
# MODULE ANALYSE MULTIVARIÉE — niveau expert
#
# 7 méthodes : ACP, CAH, K-means, LDA, MDS, Heatmap, MANOVA
# Tous les graphiques sont en plotly (interactifs, zoom, hover).
# Sélection de variables avec recherche + boutons rapides.
# Interprétation automatique pour chaque méthode.
# =============================================================================

#' UI du module Analyse Multivariée
#' @param id Namespace Shiny
#' @export
mod_multivariee_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::fluidRow(
      # ── Panneau de configuration ──────────────────────────────────────────
      shiny::column(3,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("cubes"), " Méthode"),
          status = "primary", solidHeader = TRUE, width = 12,

          shinyWidgets::pickerInput(
            ns("methode"), "Méthode d'analyse",
            choices = c(
              "ACP — Composantes Principales" = "pca",
              "CAH — Classification Hiérarchique" = "cah",
              "K-means" = "kmeans",
              "LDA — Analyse Discriminante" = "lda",
              "MDS — Scaling Multidim." = "mds",
              "Heatmap + Dendrogramme" = "heatmap",
              "MANOVA" = "manova"
            ),
            selected = "pca"
          ),
          # Paramètres conditionnels par méthode
          shiny::conditionalPanel(
            condition = sprintf("input['%s'] == 'cah' || input['%s'] == 'kmeans' || input['%s'] == 'heatmap'",
                                ns("methode"), ns("methode"), ns("methode")),
            shiny::sliderInput(ns("n_clust"), "Nombre de clusters",
              min = 2, max = 10, value = 3)
          ),
          shiny::conditionalPanel(
            condition = sprintf("input['%s'] == 'lda' || input['%s'] == 'manova'",
                                ns("methode"), ns("methode")),
            shiny::selectInput(ns("var_group"), "Variable de groupage",
              choices = NULL, selected = NULL)
          ),
          shiny::conditionalPanel(
            condition = sprintf("input['%s'] == 'pca'",
                                ns("methode")),
            shiny::sliderInput(ns("n_axes"), "Nombre d'axes affichés",
              min = 2, max = 5, value = 2)
          ),
          shiny::hr(),
          shiny::actionButton(ns("btn_run"),
            shiny::tagList(shiny::icon("play"), " Lancer l'analyse"),
            class = "btn-success btn-block"),
          shiny::br(),
          shiny::uiOutput(ns("statut_analyse"))
        ),

        # ── Sélection de variables ────────────────────────────────────────
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("check-square"),
                                 " Variables pour l'analyse"),
          status = "info", solidHeader = TRUE, width = 12,
          shiny::uiOutput(ns("vars_ui"))
        )
      ),

      # ── Résultats ────────────────────────────────────────────────────────
      shiny::column(9,
        # Statut / erreur
        shiny::uiOutput(ns("mv_statut")),
        # Résultats selon la méthode
        shiny::uiOutput(ns("ui_resultats"))
      )
    )
  )
}

#' Serveur du module Analyse Multivariée
#' @param id Namespace
#' @param df Reactive — data.frame des données
#' @export
mod_multivariee_server <- function(id, df) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # ── Peuplement du sélecteur de groupage ────────────────────────────────
    shiny::observeEvent(df(), {
      d <- df()
      shiny::req(is.data.frame(d), nrow(d) > 0)
      cols_cat <- names(d)[sapply(d, function(x) is.character(x) || is.factor(x))]
      if (length(cols_cat) > 0) {
        shiny::updateSelectInput(session, "var_group",
          choices = c("(Aucune)" = "", cols_cat),
          selected = cols_cat[1])
      }
    })

    # ── Données numériques ──────────────────────────────────────────────────
    d_num <- shiny::reactive({
      d <- df()
      shiny::req(is.data.frame(d), nrow(d) > 0)
      num <- names(d)[sapply(d, is.numeric)]
      shiny::req(length(num) >= 2)
      d[, num, drop = FALSE]
    })

    # ── Sélecteur de variables expert ───────────────────────────────────────
    MARQUEURS_PALU <- c(
      "age", "temperature_axillaire_c", "hemoglobine_g_dl",
      "densite_parasitaire_ul", "poids_kg", "taille_cm", "imc",
      "parasitemie_log10", "globules_blancs_10e9_l", "plaquettes_10e9_l",
      "hematocrite_pct", "cas_positif", "nb_criteres_severite_oms",
      "cas_confirmes", "deces", "tpr"
    )

    output$vars_ui <- shiny::renderUI({
      num <- names(d_num())
      shiny::tagList(
        shiny::p(shiny::strong(length(num)), " variables numériques détectées.",
                 style = "margin-bottom:8px;"),
        shiny::div(style = "display:flex; gap:6px; margin-bottom:8px;",
          shiny::actionButton(ns("sel_all"), "Tout",
            icon = shiny::icon("check-double"), class = "btn-outline-success btn-sm"),
          shiny::actionButton(ns("sel_none"), "Aucune",
            icon = shiny::icon("times"), class = "btn-outline-danger btn-sm"),
          shiny::actionButton(ns("sel_epi"), "Marqueurs palu",
            icon = shiny::icon("virus"), class = "btn-outline-info btn-sm",
            title = "Variables épidémiologiques clés")
        ),
        shinyWidgets::pickerInput(
          ns("vars_keep"), NULL,
          choices = num, selected = head(num, 8),
          multiple = TRUE,
          options = list(
            `actions-box` = TRUE, `live-search` = TRUE,
            `selected-text-format` = "count > 3", size = 10
          )
        ),
        shiny::p(style = "font-size:11px; color:#90a4ae; margin-top:6px;",
          "Recherche pour filtrer. Sélectionnez les variables pertinentes.")
      )
    })

    shiny::observeEvent(input$sel_all, {
      shinyWidgets::updatePickerInput(session, "vars_keep", selected = names(d_num()))
    })
    shiny::observeEvent(input$sel_none, {
      shinyWidgets::updatePickerInput(session, "vars_keep", selected = character(0))
    })
    shiny::observeEvent(input$sel_epi, {
      epi <- intersect(MARQUEURS_PALU, names(d_num()))
      if (length(epi) > 0) {
        shinyWidgets::updatePickerInput(session, "vars_keep", selected = epi)
      }
    })

    # ── Données sélectionnées + complete.cases ciblé ────────────────────────
    d_selected <- shiny::reactive({
      keep <- input$vars_keep
      d <- d_num()
      if (!is.null(keep) && length(keep) >= 2) {
        keep_ok <- intersect(keep, names(d))
        if (length(keep_ok) >= 2) d <- d[, keep_ok, drop = FALSE]
      }
      d
    })

    # ── ANALYSE (eventReactive avec gestion d'erreur complète) ──────────────
    result <- shiny::eventReactive(input$btn_run, {
      d_raw <- shiny::req(d_selected())
      methode <- input$methode %||% "pca"
      n_cl <- input$n_clust %||% 3

      # groupage pour LDA/MANOVA
      col_grp <- input$var_group %||% ""
      grp <- if (nzchar(col_grp) && col_grp %in% names(df())) {
        as.factor(df()[[col_grp]])
      } else rep("A", nrow(d_raw))

      tryCatch({
        # complete.cases sur les colonnes SÉLECTIONNÉES uniquement
        d <- d_raw[stats::complete.cases(d_raw), , drop = FALSE]
        if (nrow(d) < 3) {
          return(list(erreur = "Moins de 3 observations complètes après filtrage des NAs. Réduisez le nombre de variables sélectionnées."))
        }
        X <- scale(d)
        grp_sub <- grp[rownames(d_raw) %in% rownames(d)]
        if (length(grp_sub) != nrow(d)) grp_sub <- rep("A", nrow(d))

        if (methode == "pca") {
          pca <- prcomp(X, center = TRUE, scale. = TRUE)
          ve <- summary(pca)$importance[2, ]
          list(
            methode = "pca", obj = pca, data = d, grp = grp_sub,
            variance_expliquee = ve, loadings = pca$rotation, scores = pca$x,
            n_obs = nrow(d), n_vars = ncol(d),
            cols = colnames(d)
          )

        } else if (methode == "cah") {
          dist_mat <- dist(X, method = "euclidean")
          hcl <- hclust(dist_mat, method = "ward.D2")
          clusters <- cutree(hcl, k = n_cl)
          sil <- tryCatch(cluster::silhouette(clusters, dist_mat),
                          error = function(e) NULL)
          list(
            methode = "cah", hcl = hcl, clusters = clusters,
            data = d, grp = grp_sub, n_cl = n_cl,
            silhouette = sil, n_obs = nrow(d), cols = colnames(d)
          )

        } else if (methode == "kmeans") {
          set.seed(42)
          km <- kmeans(X, centers = n_cl, nstart = 25)
          sil <- tryCatch(cluster::silhouette(km$cluster, dist(X)),
                          error = function(e) NULL)
          list(
            methode = "kmeans", km = km, clusters = km$cluster,
            data = d, grp = grp_sub, n_cl = n_cl,
            tot_withinss = km$tot.withinss, silhouette = sil,
            n_obs = nrow(d), cols = colnames(d)
          )

        } else if (methode == "lda") {
          # LDA nécessite au moins 2 groupes
          if (length(unique(grp_sub)) < 2) {
            return(list(erreur = "LDA nécessite au moins 2 groupes. Sélectionnez une variable de groupage avec plusieurs modalités."))
          }
          suppressMessages({
            fit <- MASS::lda(x = X, grouping = grp_sub)
            pred <- predict(fit, X)
          })
          list(
            methode = "lda", fit = fit, predicted = pred,
            data = d, grp = grp_sub,
            precision = mean(pred$class == grp_sub),
            n_obs = nrow(d), cols = colnames(d)
          )

        } else if (methode == "mds") {
          dist_mat <- dist(X, method = "euclidean")
          mds <- cmdscale(dist_mat, k = 2, eig = TRUE, list. = TRUE)
          list(
            methode = "mds", mds = mds, data = d, grp = grp_sub,
            stress = sqrt(mds$GOF[1]), n_obs = nrow(d), cols = colnames(d)
          )

        } else if (methode == "heatmap") {
          # Limiter à 200 lignes pour la lisibilité
          idx_heat <- if (nrow(d) > 200) sample(seq_len(nrow(d)), 200) else seq_len(nrow(d))
          list(
            methode = "heatmap", data = X[idx_heat, , drop = FALSE],
            n_obs = nrow(d), n_heat = length(idx_heat), cols = colnames(d)
          )

        } else if (methode == "manova") {
          if (length(unique(grp_sub)) < 2) {
            return(list(erreur = "MANOVA nécessite au moins 2 groupes."))
          }
          fit <- manova(X ~ grp_sub)
          s <- summary(fit, test = "Wilks")
          list(
            methode = "manova", fit = fit, summary_manova = s,
            data = d, grp = grp_sub, n_obs = nrow(d), cols = colnames(d)
          )
        }
      }, error = function(e) {
        logger::log_error("[MV] erreur : {conditionMessage(e)}")
        list(erreur = conditionMessage(e))
      })
    })

    # ── Statut ───────────────────────────────────────────────────────────────
    output$mv_statut <- shiny::renderUI({
      r <- result()
      if (is.null(r)) return(NULL)
      if (!is.null(r$erreur)) {
        shiny::div(class = "alert alert-danger",
          shiny::icon("triangle-exclamation"), " ", r$erreur)
      } else {
        shiny::div(class = "alert alert-success",
          shiny::icon("circle-check"),
          paste0(" Analyse ", toupper(r$methode), " terminée — ",
                 r$n_obs, " observations, ", length(r$cols), " variables."))
      }
    })

    # ── INTERPRÉTATIONS AUTOMATIQUES ─────────────────────────────────────────
    interprete_pca <- function(r) {
      pct <- round(100 * r$variance_expliquee, 1)
      cum2 <- sum(pct[1:2])
      paste0(
        "Les 2 premières composantes expliquent ", cum2, "% de la variance totale.",
        if (cum2 >= 60) " La représentation PC1×PC2 est fiable."
        else if (cum2 >= 40) " La représentation PC1×PC2 est acceptable mais incomplète — considérez PC3."
        else " La variance est dispersée — ajoutez des axes ou réduisez les variables."
      )
    }

    interprete_clust <- function(r) {
      sil_avg <- if (!is.null(r$silhouette)) {
        round(mean(cluster::silhouette(r$silhouette)[, 3]), 2)
      } else NA
      qualite <- if (is.na(sil_avg)) "non évaluée"
        else if (sil_avg >= 0.5) "bonne"
        else if (sil_avg >= 0.25) "acceptable"
        else "faible — essayez un autre nombre de clusters"
      paste0(
        r$n_cl, " clusters identifiés. Qualité de séparation : ", qualite,
        if (!is.na(sil_avg)) paste0(" (silhouette moyenne = ", sil_avg, ")."),
        " Examinez le dendrogramme ou le graphique pour valider."
      )
    }

    interprete_lda <- function(r) {
      paste0(
        "Précision de classification : ", round(r$precision * 100, 1), "%.",
        if (r$precision >= 0.8) " Excellente séparation des groupes."
        else if (r$precision >= 0.6) " Séparation correcte mais perfectible."
        else " Séparation faible — les groupes se chevauchent dans l'espace des variables."
      )
    }

    interprete_manova <- function(r) {
      p_val <- r$summary_manova$stats[1, 6]
      paste0(
        "Test de Wilks : p-value = ", signif(p_val, 3), ". ",
        if (p_val < 0.05) "Différence significative entre les groupes sur l'ensemble des variables."
        else "Pas de différence significative détectée entre les groupes."
      )
    }

    # ── UI RÉSULTATS DYNAMIQUE ────────────────────────────────────────────────
    output$ui_resultats <- shiny::renderUI({
      r <- result()
      if (is.null(r)) {
        return(shiny::div(class = "alert alert-info mt-3",
          shiny::icon("info-circle"),
          " Sélectionnez les variables et cliquez sur ", shiny::strong("Lancer l'analyse"), "."))
      }
      if (!is.null(r$erreur)) return(NULL)  # l'erreur est déjà dans mv_statut

      m <- r$methode
      if (m == "pca") {
        shiny::tagList(
          shiny::fluidRow(
            shiny::column(12,
              bs4Dash::bs4Card(title = shiny::tagList(shiny::icon("comment"), " Interprétation"),
                status = "info", solidHeader = TRUE, width = 12,
                shiny::p(interprete_pca(r)))
            )
          ),
          shiny::fluidRow(
            shiny::column(6, bs4Dash::bs4Card(
              title = "PC1 × PC2 (scores)", status = "primary", solidHeader = TRUE, width = 12,
              plotly::plotlyOutput(ns("pca_scores"), height = "420px"))),
            shiny::column(6, bs4Dash::bs4Card(
              title = "Cercle des corrélations", status = "warning", solidHeader = TRUE, width = 12,
              plotly::plotlyOutput(ns("pca_loadings"), height = "420px")))
          ),
          shiny::fluidRow(
            shiny::column(6, bs4Dash::bs4Card(
              title = "Variance expliquée (scree plot)", status = "success", solidHeader = TRUE, width = 12,
              plotly::plotlyOutput(ns("pca_scree"), height = "300px"))),
            shiny::column(6, bs4Dash::bs4Card(
              title = "Contributions des variables (PC1-PC2)", status = "secondary",
              solidHeader = TRUE, width = 12,
              DT::DTOutput(ns("pca_table")) ))
          )
        )
      } else if (m %in% c("cah", "kmeans")) {
        shiny::tagList(
          shiny::fluidRow(
            shiny::column(12, bs4Dash::bs4Card(
              title = shiny::tagList(shiny::icon("comment"), " Interprétation"),
              status = "info", solidHeader = TRUE, width = 12,
              shiny::p(interprete_clust(r)))
            )
          ),
          shiny::fluidRow(
            shiny::column(6, bs4Dash::bs4Card(
              title = if (m == "cah") "Dendrogramme (Ward.D2)" else "Projection K-means (PC1 × PC2)",
              status = "primary", solidHeader = TRUE, width = 12,
              if (m == "cah") shiny::plotOutput(ns("clust_dendro"), height = "450px")
              else plotly::plotlyOutput(ns("clust_kmeans"), height = "450px"))),
            shiny::column(6, bs4Dash::bs4Card(
              title = "Silhouette par cluster", status = "success", solidHeader = TRUE, width = 12,
              plotly::plotlyOutput(ns("clust_silhouette"), height = "450px")))
          ),
          shiny::fluidRow(
            shiny::column(12, bs4Dash::bs4Card(
              title = "Effectifs par cluster", status = "secondary", solidHeader = TRUE, width = 12,
              plotly::plotlyOutput(ns("clust_effectifs"), height = "280px")))
          )
        )
      } else if (m == "lda") {
        shiny::tagList(
          shiny::fluidRow(
            shiny::column(12, bs4Dash::bs4Card(
              title = shiny::tagList(shiny::icon("comment"), " Interprétation"),
              status = "info", solidHeader = TRUE, width = 12,
              shiny::p(interprete_lda(r)))
            )
          ),
          shiny::fluidRow(
            shiny::column(12, bs4Dash::bs4Card(
              title = "Projection LDA (LD1 × LD2)", status = "primary", solidHeader = TRUE, width = 12,
              plotly::plotlyOutput(ns("lda_plot"), height = "450px")))
          )
        )
      } else if (m == "mds") {
        shiny::tagList(
          shiny::fluidRow(
            shiny::column(12, bs4Dash::bs4Card(
              title = "MDS — Scaling multidimensionnel", status = "primary",
              solidHeader = TRUE, width = 12,
              shiny::p(shiny::strong("Stress : "), paste0(round(r$stress * 100, 1), "%")),
              plotly::plotlyOutput(ns("mds_plot"), height = "450px")))
          )
        )
      } else if (m == "heatmap") {
        shiny::tagList(
          shiny::fluidRow(
            shiny::column(12, bs4Dash::bs4Card(
              title = "Heatmap + Dendrogramme", status = "primary", solidHeader = TRUE, width = 12,
              shiny::p(class = "text-muted small",
                paste0("Échantillon de ", r$n_heat, " observations sur ", r$n_obs, " (pour la lisibilité).")),
              shiny::plotOutput(ns("heatmap_plot"), height = "600px")))
          )
        )
      } else if (m == "manova") {
        shiny::tagList(
          shiny::fluidRow(
            shiny::column(12, bs4Dash::bs4Card(
              title = shiny::tagList(shiny::icon("comment"), " Interprétation"),
              status = "info", solidHeader = TRUE, width = 12,
              shiny::p(interprete_manova(r)))
            )
          ),
          shiny::fluidRow(
            shiny::column(12, bs4Dash::bs4Card(
              title = "Résumé MANOVA (Wilks)", status = "primary", solidHeader = TRUE, width = 12,
              shiny::verbatimTextOutput(ns("manova_out"))))
          )
        )
      }
    })

    # ── GRAPHIQUES PLOTLY PAR MÉTHODE ─────────────────────────────────────────

    # ACP — scores
    output$pca_scores <- plotly::renderPlotly({
      r <- result()
      shiny::req(r, !is.null(r$scores))
      grp <- as.factor(r$grp)
      grp_nom <- if (length(unique(grp)) > 1) grp else rep("Observations", nrow(r$scores))
      plotly::plot_ly(
        data = data.frame(PC1 = r$scores[, 1], PC2 = r$scores[, 2], grp = grp_nom),
        x = ~PC1, y = ~PC2, color = ~grp, type = "scatter", mode = "markers",
        marker = list(size = 8, opacity = 0.7),
        hovertemplate = paste0("PC1: %{x:.2f}<br>PC2: %{y:.2f}<br>%{fullData.name}<extra></extra>")
      ) |>
        plotly::layout(
          xaxis = list(title = paste0("PC1 (", round(100 * r$variance_expliquee[1], 1), "%)"),
                       gridcolor = "#eef1f2", zeroline = TRUE, zerolinecolor = "#ccc"),
          yaxis = list(title = paste0("PC2 (", round(100 * r$variance_expliquee[2], 1), "%)"),
                       gridcolor = "#eef1f2", zeroline = TRUE, zerolinecolor = "#ccc"),
          legend = list(orientation = "h", x = 0, y = -0.15),
          margin = list(l = 10, r = 10, t = 10, b = 50)
        )
    })

    # ACP — cercle des corrélations
    output$pca_loadings <- plotly::renderPlotly({
      r <- result()
      shiny::req(r, !is.null(r$loadings))
      rot <- as.data.frame(r$loadings[, 1:min(2, ncol(r$loadings))])
      names(rot) <- c("PC1", "PC2")
      rot$var <- rownames(r$loadings)
      plotly::plot_ly(rot) |>
        plotly::add_segments(x = 0, xend = ~PC1, y = 0, yend = ~PC2,
                             line = list(color = PAL_NEG, width = 1.5)) |>
        plotly::add_text(x = ~PC1 * 1.1, y = ~PC2 * 1.1, text = ~var,
                         textposition = "top right", textfont = list(size = 10, color = PAL_DARK)) |>
        plotly::add_markers(x = ~PC1, y = ~PC2, marker = list(size = 5, color = PAL_NEG)) |>
        plotly::layout(
          xaxis = list(title = "PC1", range = c(-1.1, 1.1), zeroline = TRUE, zerolinecolor = "#ccc"),
          yaxis = list(title = "PC2", range = c(-1.1, 1.1), zeroline = TRUE, zerolinecolor = "#ccc"),
          shapes = list(list(type = "circle", xref = "x", yref = "y",
                             x0 = -1, x1 = 1, y0 = -1, y1 = 1,
                             line = list(color = "#ccc", dash = "dash"), fillcolor = NA)),
          margin = list(l = 10, r = 10, t = 10, b = 40)
        )
    })

    # ACP — scree plot
    output$pca_scree <- plotly::renderPlotly({
      r <- result()
      shiny::req(r, !is.null(r$variance_expliquee))
      pct <- round(100 * r$variance_expliquee, 1)
      cum <- cumsum(pct)
      plotly::plot_ly(x = ~paste0("PC", seq_along(pct)), y = ~pct, type = "bar",
                      name = "Variance", marker = list(color = PAL_POS),
                      hovertemplate = "%{x}: %{y:.1f}%<extra></extra>") |>
        plotly::add_lines(x = ~paste0("PC", seq_along(pct)), y = ~cum,
                          name = "Cumul", line = list(color = PAL_INFO, width = 2),
                          yaxis = "y2") |>
        plotly::layout(
          xaxis = list(title = ""), yaxis = list(title = "Variance (%)"),
          yaxis2 = list(title = "Cumul (%)", overlaying = "y", side = "right",
                        range = c(0, 105)),
          legend = list(orientation = "h", x = 0, y = 1.15),
          margin = list(l = 10, r = 10, t = 10, b = 40)
        )
    })

    # ACP — table des loadings
    output$pca_table <- DT::renderDT({
      r <- result()
      shiny::req(r, !is.null(r$loadings))
      rot <- round(r$loadings[, 1:min(5, ncol(r$loadings))], 3)
      DT::datatable(as.data.frame(rot),
        colnames = paste0("PC", seq_len(ncol(rot))),
        options = list(pageLength = 12, scrollX = TRUE),
        class = "table-striped table-hover table-sm"
      )
    })

    # CAH — dendrogramme
    output$clust_dendro <- shiny::renderPlot({
      r <- result()
      shiny::req(r, r$methode == "cah")
      graphics::par(mar = c(2, 4, 2, 1))
      plot(r$hcl, main = "", xlab = "", sub = "",
           labels = FALSE, hang = -1)
      graphics::rect.hclust(r$hcl, k = r$n_cl, border = c(PAL_POS, PAL_NEG, PAL_WARN,
        PAL_INFO, "#8e44ad", "#e67e22", "#2c3e50", "#16a085", "#f39c12", "#7f8c8d")[seq_len(r$n_cl)])
    })

    # K-means — projection
    output$clust_kmeans <- plotly::renderPlotly({
      r <- result()
      shiny::req(r, r$methode == "kmeans", !is.null(r$data))
      pca_q <- tryCatch(prcomp(scale(r$data))$x[, 1:2], error = function(e) NULL)
      shiny::req(pca_q)
      g <- data.frame(PC1 = pca_q[, 1], PC2 = pca_q[, 2], cluster = as.factor(r$clusters))
      plotly::plot_ly(g, x = ~PC1, y = ~PC2, color = ~cluster,
                      type = "scatter", mode = "markers",
                      marker = list(size = 8, opacity = 0.7),
                      hovertemplate = "PC1: %{x:.2f}<br>PC2: %{y:.2f}<br>Cluster %{fullData.name}<extra></extra>") |>
        plotly::layout(
          xaxis = list(title = "PC1", gridcolor = "#eef1f2"),
          yaxis = list(title = "PC2", gridcolor = "#eef1f2"),
          legend = list(orientation = "h", x = 0, y = -0.15),
          margin = list(l = 10, r = 10, t = 10, b = 50)
        )
    })

    # Silhouette
    output$clust_silhouette <- plotly::renderPlotly({
      r <- result()
      shiny::req(r, !is.null(r$silhouette))
      sil_df <- as.data.frame(r$silhouette[, c("cluster", "sil_width")])
      g <- sil_df |>
        dplyr::arrange(cluster, desc(sil_width)) |>
        dplyr::mutate(idx = dplyr::row_number())
      avg <- round(mean(sil_df$sil_width), 2)
      plotly::plot_ly(g, x = ~sil_width, y = ~idx, type = "scatter", mode = "markers",
                      color = ~as.factor(cluster), marker = list(size = 5),
                      hovertemplate = "Cluster %{fullData.name}<br>Silhouette: %{x:.2f}<extra></extra>") |>
        plotly::layout(
          xaxis = list(title = "Largeur de silhouette"),
          yaxis = list(title = "", showticklabels = FALSE),
          shapes = list(list(type = "line", x0 = avg, x1 = avg, y0 = 0,
                             y1 = nrow(g), line = list(color = PAL_NEG, dash = "dash", width = 2)),
                        list(type = "line", x0 = 0, x1 = 0, y0 = 0, y1 = nrow(g),
                             line = list(color = "#999", width = 1))),
          annotations = list(text = paste0("Silhouette moy. = ", avg),
                             xref = "x", yref = "paper", x = avg, y = 1.05,
                             showarrow = FALSE, font = list(size = 11, color = PAL_NEG)),
          legend = list(orientation = "h", x = 0, y = -0.1),
          margin = list(l = 10, r = 10, t = 20, b = 40)
        )
    })

    # Effectifs par cluster
    output$clust_effectifs <- plotly::renderPlotly({
      r <- result()
      shiny::req(r, !is.null(r$clusters))
      g <- data.frame(cluster = as.factor(r$clusters)) |>
        dplyr::count(cluster)
      plotly::plot_ly(g, x = ~cluster, y = ~n, type = "bar",
                      marker = list(color = PAL_POS),
                      text = ~n, textposition = "outside",
                      hovertemplate = "Cluster %{x}: %{y} observations<extra></extra>") |>
        plotly::layout(
          xaxis = list(title = "Cluster"), yaxis = list(title = "Effectif"),
          margin = list(l = 10, r = 10, t = 10, b = 40)
        )
    })

    # LDA
    output$lda_plot <- plotly::renderPlotly({
      r <- result()
      shiny::req(r, r$methode == "lda", !is.null(r$predicted))
      pred_x <- r$predicted$x
      if (is.null(pred_x) || ncol(pred_x) < 1) return(plotly::plot_ly())
      ncol_x <- min(2, ncol(pred_x))
      g <- data.frame(
        LD1 = pred_x[, 1],
        LD2 = if (ncol_x >= 2) pred_x[, 2] else rep(0, nrow(pred_x)),
        grp = as.factor(r$grp)
      )
      plotly::plot_ly(g, x = ~LD1, y = ~LD2, color = ~grp,
                      type = "scatter", mode = "markers",
                      marker = list(size = 8, opacity = 0.7)) |>
        plotly::layout(
          xaxis = list(title = "LD1", gridcolor = "#eef1f2"),
          yaxis = list(title = "LD2", gridcolor = "#eef1f2"),
          legend = list(orientation = "h", x = 0, y = -0.15),
          margin = list(l = 10, r = 10, t = 10, b = 50)
        )
    })

    # MDS
    output$mds_plot <- plotly::renderPlotly({
      r <- result()
      shiny::req(r, r$methode == "mds", !is.null(r$mds$points))
      g <- data.frame(
        Dim1 = r$mds$points[, 1], Dim2 = r$mds$points[, 2],
        grp = as.factor(r$grp)
      )
      plotly::plot_ly(g, x = ~Dim1, y = ~Dim2, color = ~grp,
                      type = "scatter", mode = "markers",
                      marker = list(size = 8, opacity = 0.7)) |>
        plotly::layout(
          xaxis = list(title = "Dimension 1", gridcolor = "#eef1f2"),
          yaxis = list(title = "Dimension 2", gridcolor = "#eef1f2"),
          legend = list(orientation = "h", x = 0, y = -0.15),
          margin = list(l = 10, r = 10, t = 10, b = 50)
        )
    })

    # Heatmap
    output$heatmap_plot <- shiny::renderPlot({
      r <- result()
      shiny::req(r, r$methode == "heatmap", !is.null(r$data))
      op <- graphics::par(mar = c(5, 5, 3, 2))
      on.exit(graphics::par(op), add = TRUE)
      graphics::heatmap(
        r$data,
        scale = "column",
        main = paste0("Heatmap — ", r$n_heat, " obs. échantillonnées"),
        cexRow = 0.3, cexCol = 0.7,
        col = grDevices::colorRampPalette(c(PAL_POS, "#fff", PAL_NEG))(256)
      )
    })

    # MANOVA
    output$manova_out <- shiny::renderPrint({
      r <- result()
      shiny::req(r, r$methode == "manova")
      print(r$summary_manova)
    })
  })
}
