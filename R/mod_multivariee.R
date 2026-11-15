# =============================================================================
# R/mod_multivariee.R
# MODULE ANALYSE MULTIVARIÉE — niveau expert
#
# PCA (ACP), classification ascendante hiérarchique, k-means,
# analyse discriminante (LDA), MDS, heatmap + dendrogramme, MANOVA
# =============================================================================

#' UI du module Analyse Multivariée
#' @param id Namespace Shiny
#' @export
mod_multivariee_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::fluidRow(
      shiny::column(3,
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("cubes"), " Configuration"),
          status = "primary", solidHeader = TRUE, width = 12,

          shinyWidgets::pickerInput(
            ns("methode"), "Méthode d'analyse",
            choices = c(
              "ACP — Analyse en Composantes Principales" = "pca",
              "Classification Ascendante Hiérarchique" = "cah",
              "K-means" = "kmeans",
              "Analyse Discriminante (LDA)" = "lda",
              "Scaling Multidimensionnel (MDS)" = "mds",
              "Heatmap + Dendrogramme" = "heatmap",
              "MANOVA" = "manova"
            ),
            selected = "pca"
          ),
          shiny::sliderInput(ns("n_clust"), "Nombre de clusters (CAH/k-means)",
                             min = 2, max = 10, value = 3),
          shiny::selectInput(ns("var_factor"), "Variable de groupage (couleur)",
                             choices = NULL),
          shiny::actionButton(ns("btn_run"), "Lancer l'analyse",
            icon = shiny::icon("play"), class = "btn-success btn-block")
        ),
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("table"), " Variables sélectionnées"),
          status = "info", solidHeader = TRUE, width = 12,
          shiny::uiOutput(ns("vars_ui"))
        )
      ),
      shiny::column(9,
        shiny::tabsetPanel(
          shiny::tabPanel("Résultats principaux",
            shiny::plotOutput(ns("plot_principal"), height = "500px"),
            shiny::verbatimTextOutput(ns("summary_output"))
          ),
          shiny::tabPanel("PCA — Loadings & Scree",
            shiny::plotOutput(ns("plot_scree"), height = "300px"),
            shiny::plotOutput(ns("plot_loadings"), height = "420px"),
            DT::DTOutput(ns("table_loadings"))
          ),
          shiny::tabPanel("Clustering",
            shiny::plotOutput(ns("plot_dendro"), height = "450px"),
            DT::DTOutput(ns("table_clusters"))
          ),
          shiny::tabPanel("LDA",
            shiny::plotOutput(ns("plot_lda"), height = "450px"),
            shiny::verbatimTextOutput(ns("lda_summary"))
          ),
          shiny::tabPanel("MDS",
            shiny::plotOutput(ns("plot_mds"), height = "450px")
          ),
          shiny::tabPanel("Heatmap",
            shiny::plotOutput(ns("plot_heatmap"), height = "600px")
          ),
          shiny::tabPanel("MANOVA",
            shiny::verbatimTextOutput(ns("manova_output"))
          )
        )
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

    # ── Données numériques complètes ──
    d_num <- shiny::reactive({
      d <- df()
      shiny::req(is.data.frame(d), nrow(d) > 0)
      num <- names(d)[sapply(d, is.numeric)]
      shiny::req(length(num) >= 2)
      # PAS de complete.cases ici : avec 40+ colonnes cliniques aux NAs
      # dispersés, cela éliminait presque toutes les lignes. Le filtrage
      # se fait dans result() sur les colonnes sélectionnées uniquement.
      d[, num, drop = FALSE]
    })

    # ── UI : sélecteur de variables ──
    output$vars_ui <- shiny::renderUI({
      num <- names(d_num())
      shiny::tagList(
        shiny::p(shiny::strong(length(num)), " variables numériques détectées."),
        shiny::p(style = "font-size:12px; color:#607983;",
                 "Toutes sont incluses dans l'analyse par défaut."),
        shiny::checkboxGroupInput(ns("vars_keep"), "Variables à inclure",
                                  choices = num, selected = num)
      )
    })

    # ── Données filtrées par sélection utilisateur ──
    d_selected <- shiny::reactive({
      keep <- input$vars_keep
      if (is.null(keep) || length(keep) < 2) return(d_num())
      d_num()[, keep, drop = FALSE]
    })

    # ── Analyse ──
    result <- shiny::eventReactive(input$btn_run, {
      d <- shiny::req(d_selected())
      methode <- input$methode
      n_cl <- input$n_clust %||% 3
      facteur <- if ("region_nom" %in% names(df())) df()$region_nom else
                 if ("district_nom" %in% names(df())) df()$district_nom else rep("A", nrow(d))

      tryCatch({
        # complete.cases uniquement sur les colonnes sélectionnées
        d <- d[stats::complete.cases(d), , drop = FALSE]
        shiny::req(nrow(d) > 3)
        # Standardisation
        X <- scale(d)
        grp <- as.factor(facteur)

        if (methode == "pca") {
          pca <- prcomp(X, center = TRUE, scale. = TRUE)
          list(
            methode = "pca", obj = pca, data = d, grp = grp,
            variance_expliquee = summary(pca)$importance[2, ],
            loadings = pca$rotation,
            scores = pca$x
          )
        } else if (methode == "cah") {
          dist_mat <- dist(X, method = "euclidean")
          hcl <- hclust(dist_mat, method = "ward.D2")
          clusters <- cutree(hcl, k = n_cl)
          list(
            methode = "cah", hcl = hcl, clusters = clusters,
            data = d, grp = grp, n_cl = n_cl,
            silhouette = cluster::silhouette(clusters, dist_mat)
          )
        } else if (methode == "kmeans") {
          set.seed(42)
          km <- kmeans(X, centers = n_cl, nstart = 25)
          list(
            methode = "kmeans", km = km, clusters = km$cluster,
            data = d, grp = grp, n_cl = n_cl,
            tot_withinss = km$tot.withinss
          )
        } else if (methode == "lda") {
          suppressMessages({
            fit <- MASS::lda(x = X, grouping = grp)
            pred <- predict(fit, X)
          })
          list(
            methode = "lda", fit = fit, predicted = pred,
            data = d, grp = grp,
            precision = mean(pred$class == grp)
          )
        } else if (methode == "mds") {
          dist_mat <- dist(X, method = "euclidean")
          mds <- cmdscale(dist_mat, k = 2, eig = TRUE)
          list(methode = "mds", mds = mds, data = d, grp = grp,
               stress = sqrt(mds$GOF[1]))
        } else if (methode == "heatmap") {
          dist_mat <- dist(X, method = "euclidean")
          list(methode = "heatmap", data = X, dist_mat = dist_mat,
               clusters = cutree(hclust(dist_mat), k = n_cl))
        } else if (methode == "manova") {
          fit <- manova(X ~ grp)
          s <- summary(fit, test = "Wilks")
          list(methode = "manova", fit = fit, summary_manova = s,
               data = d, grp = grp)
        }
      }, error = function(e) list(erreur = conditionMessage(e)))
    })

    # ── Plot principal ────────────────────────────────────────────────────
    output$plot_principal <- shiny::renderPlot({
      r <- shiny::req(result())
      op <- graphics::par(mar = c(4, 4, 3, 1))
      on.exit(graphics::par(op), add = TRUE)

      if (r$methode %in% c("pca")) {
        pct <- round(100 * r$variance_expliquee, 1)
        plot(r$scores[, 1], r$scores[, 2],
             xlab = sprintf("PC1 (%.1f%%)", pct[1]),
             ylab = sprintf("PC2 (%.1f%%)", pct[2]),
             main = "ACP — Scores des individus (PC1 × PC2)",
             col = as.numeric(as.factor(r$grp)), pch = 16, cex = 1.2)
        graphics::legend("topright", legend = unique(r$grp),
                         col = seq_along(unique(r$grp)), pch = 16,
                         title = "Groupe")
        # Cercle de corrélations
        abline(h = 0, v = 0, lty = 2, col = "grey60")
      } else if (r$methode %in% c("cah", "kmeans")) {
        if (!is.null(r$km)) {
          plot(r$data[, 1], r$data[, 2], col = r$clusters, pch = 16,
               main = paste("K-means —", r$n_cl, "clusters"),
               xlab = names(r$data)[1], ylab = names(r$data)[2])
          graphics::points(r$km$centers[, 1], r$km$centers[, 2],
                           pch = 8, cex = 2, col = "red")
        } else {
          plot(r$hcl, main = "Dendrogramme CAH (Ward.D2)")
          graphics::rect.hclust(r$hcl, k = r$n_cl, border = 2:(r$n_cl + 1))
        }
      } else if (r$methode == "lda") {
        plot(r$predicted$x[, 1], r$predicted$x[, 2],
             col = as.numeric(r$grp), pch = 16,
             main = "LDA — Première dimension discriminante",
             xlab = "LD1", ylab = "LD2")
      } else if (r$methode == "mds") {
        plot(r$mds$points[, 1], r$mds$points[, 2],
             main = "MDS — Scaling multidimensionnel",
             xlab = "Dimension 1", ylab = "Dimension 2", pch = 16,
             col = as.numeric(as.factor(r$grp)))
      }
    })

    # ── Scree plot (PCA) ──
    output$plot_scree <- shiny::renderPlot({
      r <- shiny::req(result())
      if (r$methode != "pca") return()
      pct <- round(100 * r$variance_expliquee, 1)
      graphics::barplot(pct, main = "Variance expliquée par composante",
                        ylab = "% variance", names.arg = paste0("PC", seq_along(pct)),
                        col = "#087f74", border = NA)
    })

    # ── Loadings (PCA) ──
    output$plot_loadings <- shiny::renderPlot({
      r <- shiny::req(result())
      if (r$methode != "pca") return()
      rot <- r$loadings[, 1:2]
      op <- graphics::par(mar = c(4, 4, 3, 1))
      on.exit(graphics::par(op), add = TRUE)
      graphics::plot(rot[, 1], rot[, 2], type = "n",
                     xlab = "PC1", ylab = "PC2",
                     main = "Cercle des corrélations (loadings)")
      graphics::abline(h = 0, v = 0, lty = 2, col = "grey60")
      graphics::arrows(0, 0, rot[, 1] * 0.8, rot[, 2] * 0.8,
                       length = 0.1, col = "#b2182b")
      graphics::text(rot[, 1] * 0.9, rot[, 2] * 0.9,
                     labels = rownames(rot), cex = 0.8, col = "#173340")
    })

    output$table_loadings <- DT::renderDT({
      r <- shiny::req(result())
      if (r$methode != "pca") return(NULL)
      DT::datatable(round(r$loadings[, 1:min(5, ncol(r$loadings))], 3),
                    options = list(pageLength = 10, scrollX = TRUE))
    })

    output$table_clusters <- DT::renderDT({
      r <- shiny::req(result())
      if (!r$methode %in% c("cah", "kmeans")) return(NULL)
      DT::datatable(data.frame(Observation = names(r$clusters),
                               Cluster = r$clusters),
                    rownames = FALSE,
                    options = list(pageLength = 10))
    })

    output$plot_dendro <- shiny::renderPlot({
      r <- shiny::req(result())
      if (r$methode != "cah") return()
      plot(r$hcl, main = "Dendrogramme CAH (Ward.D2)", xlab = "", sub = "")
      graphics::rect.hclust(r$hcl, k = r$n_cl, border = 2:(r$n_cl + 1))
    })

    output$plot_lda <- shiny::renderPlot({
      r <- shiny::req(result())
      if (r$methode != "lda") return()
      plot(r$predicted$x[, 1], col = as.numeric(r$grp), pch = 16,
           main = "LDA", ylab = "LD1")
    })

    output$lda_summary <- shiny::renderPrint({
      r <- shiny::req(result())
      if (r$methode != "lda") return()
      print(r$fit)
      cat("\nPrécision de classification:", round(r$precision * 100, 1), "%\n")
    })

    output$plot_mds <- shiny::renderPlot({
      r <- shiny::req(result())
      if (r$methode != "mds") return()
      plot(r$mds$points, main = "MDS", xlab = "Dim 1", ylab = "Dim 2", pch = 16)
    })

    output$plot_heatmap <- shiny::renderPlot({
      r <- shiny::req(result())
      if (r$methode != "heatmap") return()
      graphics::heatmap(r$data, scale = "column",
                        main = "Heatmap + Dendrogramme",
                        cexRow = 0.4, cexCol = 0.6)
    })

    output$manova_output <- shiny::renderPrint({
      r <- shiny::req(result())
      if (r$methode != "manova") return()
      print(r$summary_manova)
    })

    # ── Exports ──
    output$dl_csv <- shiny::downloadHandler(
      filename = function() sprintf("multivariee_%s.csv",
        input$methode %||% "analyse"),
      content = function(file) {
        r <- shiny::req(result())
        if (r$methode == "pca") {
          utils::write.csv(as.data.frame(r$scores), file, row.names = TRUE)
        } else {
          utils::write.csv(data.frame(obs = seq_along(r$clusters),
                                      cluster = r$clusters), file, row.names = FALSE)
        }
      })
  })
}
