# =============================================================================
# R/mod_multivariee.R
# MODULE ANALYSE MULTIVARIÉE — niveau expert international
#
# 7 méthodes : ACP, CAH, K-means, LDA, MDS, Heatmap, MANOVA
#
# EXPERT :
#   - Biplot ACP (scores + loadings superposés)
#   - Contributions cos2/contrib par variable
#   - Profiling des clusters (moyennes + ANOVA par variable)
#   - Elbow method (inertie par k=2..10)
#   - Matrice de confusion LDA + LOOCV
#   - Choix distance (euclidean/Manhattan) + liaison (Ward/complete/average)
#   - Diagramme de Shepard MDS (métrique vs non-métrique)
#   - Post-hoc MANOVA (ANOVA univariée + Bonferroni) + Box's M
#   - Détection outliers Mahalanobis
#   - Exports CSV/Excel par méthode
#   - Tous les outputs avec suspendWhenHidden = FALSE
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
          # Paramètres conditionnels
          shiny::conditionalPanel(
            condition = sprintf(
              "input['%s'] == 'cah'", ns("methode")),
            shiny::selectInput(ns("dist_methode"), "Distance",
              choices = c("Euclidienne" = "euclidean", "Manhattan" = "manhattan",
                          "Maximum" = "maximum"),
              selected = "euclidean"),
            shiny::selectInput(ns("linkage"), "Liaison",
              choices = c("Ward.D2" = "ward.D2", "Complete" = "complete",
                          "Average" = "average", "Single" = "single"),
              selected = "ward.D2"),
            shiny::sliderInput(ns("n_clust"), "Nombre de clusters",
              min = 2, max = 10, value = 3)
          ),
          shiny::conditionalPanel(
            condition = sprintf("input['%s'] == 'kmeans'", ns("methode")),
            shiny::sliderInput(ns("n_clust_km"), "Nombre de clusters",
              min = 2, max = 10, value = 3),
            shiny::selectInput(ns("standardisation"), "Standardisation",
              choices = c("Z-score" = "scale", "Centrage seul" = "center",
                          "Aucune" = "none"),
              selected = "scale")
          ),
          shiny::conditionalPanel(
            condition = sprintf("input['%s'] == 'lda' || input['%s'] == 'manova'",
                                ns("methode"), ns("methode")),
            shiny::selectInput(ns("var_group"), "Variable de groupage",
              choices = NULL, selected = NULL)
          ),
          shiny::conditionalPanel(
            condition = sprintf("input['%s'] == 'pca'", ns("methode")),
            shinyWidgets::materialSwitch(ns("varimax"), "Rotation varimax",
              value = FALSE, status = "primary")
          ),
          shiny::hr(),
          shiny::actionButton(ns("btn_run"),
            shiny::tagList(shiny::icon("play"), " Lancer l'analyse"),
            class = "btn-success btn-block"),
          shiny::br()
        ),

        # ── Sélection de variables ────────────────────────────────────────
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("check-square"),
                                 " Variables pour l'analyse"),
          status = "info", solidHeader = TRUE, width = 12,
          shiny::uiOutput(ns("vars_ui"))
        ),

        # ── Exports ────────────────────────────────────────────────────────
        bs4Dash::bs4Card(
          title = shiny::tagList(shiny::icon("file-export"), " Exports"),
          status = "secondary", solidHeader = TRUE, width = 12,
          shiny::uiOutput(ns("exports_ui"))
        )
      ),

      # ── Résultats ────────────────────────────────────────────────────────
      shiny::column(9,
        shiny::uiOutput(ns("mv_statut")),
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
    shiny::observeEvent(df(), sans_erreur(function() {
      d <- df()
      shiny::req(is.data.frame(d), nrow(d) > 0)
      cols_cat <- names(d)[sapply(d, function(x) is.character(x) || is.factor(x))]
      if (length(cols_cat) > 0) {
        shiny::updateSelectInput(session, "var_group",
          choices = c("(Aucune)" = "", cols_cat),
          selected = cols_cat[1])
      }
    }, session, titre = "Mise à jour du groupage impossible",
      contexte = "[MV] groupage"))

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

    shiny::observeEvent(input$sel_all, sans_erreur(function() {
      shinyWidgets::updatePickerInput(session, "vars_keep", selected = names(d_num()))
    }, session, titre = "Sélection impossible", contexte = "[MV] sel_all"))
    shiny::observeEvent(input$sel_none, sans_erreur(function() {
      shinyWidgets::updatePickerInput(session, "vars_keep", selected = character(0))
    }, session, titre = "Sélection impossible", contexte = "[MV] sel_none"))
    shiny::observeEvent(input$sel_epi, sans_erreur(function() {
      epi <- intersect(MARQUEURS_PALU, names(d_num()))
      if (length(epi) > 0) {
        shinyWidgets::updatePickerInput(session, "vars_keep", selected = epi)
      }
    }, session, titre = "Sélection impossible", contexte = "[MV] sel_epi"))

    # ── Données sélectionnées ────────────────────────────────────────────────
    d_selected <- shiny::reactive({
      keep <- input$vars_keep
      d <- d_num()
      if (!is.null(keep) && length(keep) >= 2) {
        keep_ok <- intersect(keep, names(d))
        if (length(keep_ok) >= 2) d <- d[, keep_ok, drop = FALSE]
      }
      d
    })

    # ── ANALYSE ──────────────────────────────────────────────────────────────
    # ── ANALYSE — calcul async dans un worker (future_promise) ───────────────
    # Les 7 méthodes (ACP, CAH, K-means, LDA, MDS, Heatmap, MANOVA) tournent
    # hors du thread principal : l'UI reste réactive et le websocket vivant.
    # Règles worker : aucune référence à input$ / output$ / rv$ — toutes les
    # valeurs sont lues AVANT et passées en arguments à .mv_compute().
    result <- shiny::reactiveVal(NULL)
    mv_running <- shiny::reactiveVal(FALSE)

    .mv_compute <- function(d_raw, methode, n_cl, std_m, do_varimax,
                            dist_m, link_m, grp_full) {
      tryCatch({
        d <- d_raw[stats::complete.cases(d_raw), , drop = FALSE]
        if (nrow(d) < 3) {
          return(list(erreur = paste0(
            "Moins de 3 observations complètes après filtrage des NAs. ",
            "Réduisez le nombre de variables sélectionnées.")))
        }
        grp_sub <- grp_full[seq_len(nrow(d))]

        # Standardisation selon le choix
        X <- switch(std_m,
          scale = scale(d),
          center = scale(d, scale = FALSE),
          d)

        if (methode == "pca") {
          pca <- prcomp(X, center = TRUE, scale. = TRUE)
          ve <- summary(pca)$importance[2, ]
          # Rotation varimax si activée (rend les loadings plus interprétables)
          if (isTRUE(do_varimax)) {
            rot_v <- tryCatch(stats::varimax(pca$rotation),
              error = function(e) NULL)
            if (!is.null(rot_v)) pca$rotation <- rot_v$loadings
          }
          # cos2 et contrib par variable (PC1-PC2)
          load2 <- pca$rotation[, 1:min(2, ncol(pca$rotation))]
          cos2 <- load2^2
          contrib <- sweep(load2^2, 2, colSums(load2^2), "/") * 100

          # Détection outliers Mahalanobis
          mah <- tryCatch({
            m_dist <- stats::mahalanobis(pca$x[, 1:min(5, ncol(pca$x))],
              colMeans(pca$x[, 1:min(5, ncol(pca$x))]),
              cov(pca$x[, 1:min(5, ncol(pca$x))]))
            outliers <- m_dist > stats::quantile(m_dist, 0.975, na.rm = TRUE)
            list(dist = m_dist, outliers = outliers,
                 n_outliers = sum(outliers, na.rm = TRUE))
          }, error = function(e) NULL)

          list(
            methode = "pca", obj = pca, data = d, grp = grp_sub,
            variance_expliquee = ve, loadings = pca$rotation, scores = pca$x,
            cos2 = cos2, contrib = contrib,
            mahalanobis = mah,
            n_obs = nrow(d), n_vars = ncol(d), cols = colnames(d),
            X_scaled = X
          )

        } else if (methode == "cah") {
          dist_mat <- dist(X, method = dist_m)
          hcl <- hclust(dist_mat, method = link_m)
          clusters <- cutree(hcl, k = n_cl)
          sil <- tryCatch(cluster::silhouette(clusters, dist_mat),
                          error = function(e) NULL)
          list(
            methode = "cah", hcl = hcl, clusters = clusters,
            data = d, grp = grp_sub, n_cl = n_cl,
            dist_methode = dist_m, linkage = link_m,
            silhouette = sil, n_obs = nrow(d), cols = colnames(d),
            elbow_wss = vapply(2:min(10, nrow(d) - 1), function(k) {
              set.seed(42)
              kmeans(X, centers = k, nstart = 10)$tot.withinss
            }, numeric(1)),
            elbow_ks = 2:min(10, nrow(d) - 1),
            X_scaled = X
          )

        } else if (methode == "kmeans") {
          set.seed(42)
          km <- kmeans(X, centers = n_cl, nstart = 25)
          sil <- tryCatch(cluster::silhouette(km$cluster, dist(X)),
                          error = function(e) NULL)
          # Elbow method : inertie pour k=2..10
          wss <- vapply(2:min(10, nrow(d) - 1), function(k) {
            set.seed(42)
            kmeans(X, centers = k, nstart = 10)$tot.withinss
          }, numeric(1))
          list(
            methode = "kmeans", km = km, clusters = km$cluster,
            data = d, grp = grp_sub, n_cl = n_cl,
            tot_withinss = km$tot.withinss, silhouette = sil,
            elbow_wss = wss, elbow_ks = 2:min(10, nrow(d) - 1),
            n_obs = nrow(d), cols = colnames(d), X_scaled = X
          )

        } else if (methode == "lda") {
          if (length(unique(grp_sub)) < 2) {
            return(list(erreur = paste0(
              "LDA nécessite au moins 2 groupes. ",
              "Sélectionnez une variable de groupage avec plusieurs modalités.")))
          }
          suppressMessages({
            fit <- MASS::lda(x = X, grouping = grp_sub)
            pred <- predict(fit, X)
            # LOOCV
            fit_cv <- MASS::lda(x = X, grouping = grp_sub, CV = TRUE)
          })
          confusion <- table(Reel = grp_sub, Predit = pred$class)
          precision <- mean(pred$class == grp_sub)
          precision_cv <- mean(fit_cv$class == grp_sub)
          list(
            methode = "lda", fit = fit, predicted = pred,
            data = d, grp = grp_sub,
            precision = precision, precision_cv = precision_cv,
            confusion = confusion,
            n_obs = nrow(d), cols = colnames(d)
          )

        } else if (methode == "mds") {
          dist_mat <- dist(X, method = "euclidean")
          mds_metric <- cmdscale(dist_mat, k = 2, eig = TRUE, list. = TRUE)
          # MDS non-métrique (isoMDS)
          iso <- tryCatch({
            iso_fit <- MASS::isoMDS(dist_mat, k = 2, trace = FALSE)
            list(points = iso_fit$points, stress = iso_fit$stress / 100)
          }, error = function(e) NULL)
          # Shepard : distances originales vs distances MDS
          d_mds <- dist(mds_metric$points)
          shepard <- data.frame(
            original = as.vector(dist_mat),
            mds = as.vector(d_mds)
          )
          list(
            methode = "mds", mds = mds_metric, iso = iso, data = d,
            grp = grp_sub, stress = sqrt(mds_metric$GOF[1]),
            shepard = shepard, n_obs = nrow(d), cols = colnames(d)
          )

        } else if (methode == "heatmap") {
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

          # Box's M test (homogénéité des covariances)
          box_m_p <- tryCatch({
            n_g <- table(grp_sub)
            p_dim <- ncol(X)
            # approximation manuelle : comparaison des log-déterminants
            logs <- vapply(split(X, grp_sub), function(gg) {
              tryCatch(log(det(cov(gg))), error = function(e) 0)
            }, numeric(1))
            # p-value approximative via chi2
            chi2_val <- sum(n_g[-length(n_g)]) * sum(logs) -
                        sum(n_g * logs)
            stats::pchisq(abs(chi2_val), df = p_dim * (length(n_g) - 1),
                          lower.tail = FALSE)
          }, error = function(e) NA_real_)

          # ANOVA univariée par variable (post-hoc)
          anova_res <- lapply(colnames(X), function(v) {
            a <- stats::aov(X[, v] ~ grp_sub)
            p <- summary(a)[[1]][["Pr(>F)"]][1]
            data.frame(Variable = v, F = summary(a)[[1]][["F value"]][1],
                       p_value = p)
          })
          anova_df <- dplyr::bind_rows(anova_res)
          anova_df$`p ajusté (Bonferroni)` <- pmin(1, anova_df$p_value * nrow(anova_df))

          list(
            methode = "manova", fit = fit, summary_manova = s,
            data = d, grp = grp_sub, n_obs = nrow(d), cols = colnames(d),
            box_m_p = box_m_p, anova_df = anova_df,
            X = X
          )
        }
      }, error = function(e) {
        logger::log_error("[MV] erreur : {conditionMessage(e)}")
        list(erreur = conditionMessage(e))
      })
    }

    shiny::observeEvent(input$btn_run, sans_erreur(function() {
      if (isTRUE(mv_running())) return()

      d_raw   <- shiny::req(d_selected())
      methode <- input$methode %||% "pca"
      n_cl    <- if (identical(methode, "kmeans"))
        (input$n_clust_km %||% input$n_clust %||% 3) else (input$n_clust %||% 3)
      std_m   <- input$standardisation %||% "scale"
      do_varimax <- isTRUE(input$varimax)
      dist_m  <- input$dist_methode %||% "euclidean"
      link_m  <- input$linkage %||% "ward.D2"
      col_grp <- input$var_group %||% ""
      grp_full <- if (nzchar(col_grp) && col_grp %in% names(df())) {
        as.factor(df()[[col_grp]])
      } else rep("A", nrow(d_raw))

      if (nrow(d_raw) < 3) {
        result(list(erreur = "Moins de 3 observations disponibles."))
        return()
      }

      mv_running(TRUE)
      result(NULL)

      promises::future_promise(
        .mv_compute(d_raw, methode, n_cl, std_m, do_varimax,
                    dist_m, link_m, grp_full),
        seed = TRUE
      ) |>
        promises::then(
          onFulfilled = promises_sans_risque(function(res) {
            result(res_utf8(res))
            mv_running(FALSE)
          }),
          onRejected = promises_sans_risque(function(e) {
            result(list(erreur = conditionMessage(e)))
            mv_running(FALSE)
            logger::log_error("[MV] worker : {conditionMessage(e)}")
          })
        )
    }, session, titre = "Analyse multivariée impossible", contexte = "[MV] calcul"))

    # ── Statut ───────────────────────────────────────────────────────────────
    output$mv_statut <- shiny::renderUI({
      if (isTRUE(mv_running())) {
        return(shiny::div(class = "alert alert-info",
          shiny::icon("spinner", class = "fa-spin"),
          " Calcul en cours dans un worker séparé (l'interface reste réactive)..."))
      }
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

    # ── INTERPRÉTATIONS ──────────────────────────────────────────────────────
    interprete_pca <- function(r) {
      pct <- round(100 * r$variance_expliquee, 1)
      cum2 <- sum(pct[1:2])
      outl <- if (!is.null(r$mahalanobis)) paste0(
        " Détection Mahalanobis : ", r$mahalanobis$n_outliers,
        " outlier(s) potentiel(s) (p > 97.5%).") else ""
      paste0(
        "Les 2 premières composantes expliquent ", cum2, "% de la variance totale.",
        if (cum2 >= 60) " La représentation PC1×PC2 est fiable."
        else if (cum2 >= 40) " La représentation PC1×PC2 est acceptable — considérez PC3."
        else " La variance est dispersée — ajoutez des axes ou réduisez les variables.",
        outl
      )
    }

    interprete_clust <- function(r) {
      sil_avg <- if (!is.null(r$silhouette)) round(mean(r$silhouette[, 3]), 2) else NA
      qualite <- if (is.na(sil_avg)) "non évaluée"
        else if (sil_avg >= 0.5) "bonne"
        else if (sil_avg >= 0.25) "acceptable"
        else "faible — essayez un autre nombre de clusters ou regardez l'elbow method"
      paste0(r$n_cl, " clusters. Séparation : ", qualite,
        if (!is.na(sil_avg)) paste0(" (silhouette = ", sil_avg, ")."),
        " Consultez le profiling pour caractériser chaque cluster.")
    }

    interprete_lda <- function(r) {
      paste0(
        "Précision : ", round(r$precision * 100, 1), "% ",
        "(LOOCV : ", round(r$precision_cv * 100, 1), "%). ",
        if (r$precision_cv >= 0.8) "Excellente — le modèle généralise bien."
        else if (r$precision_cv >= 0.6) "Correcte mais vérifiez la matrice de confusion."
        else "Faible — les groupes se chevauchent."
      )
    }

    interprete_manova <- function(r) {
      p_val <- r$summary_manova$stats[1, 6]
      box_txt <- if (!is.na(r$box_m_p)) {
        if (r$box_m_p < 0.05) " ATTENTION : Box's M significatif — les covariances ne sont pas homogènes."
        else " Box's M non significatif — covariances homogènes."
      } else ""
      paste0(
        "Wilks p = ", signif(p_val, 3), ". ",
        if (p_val < 0.05) "Différence significative entre groupes. Consultez les ANOVA univariées post-hoc."
        else "Pas de différence significative.",
        box_txt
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
      if (!is.null(r$erreur)) return(NULL)

      m <- r$methode
      if (m == "pca") {
        shiny::tagList(
          shiny::fluidRow(shiny::column(12,
            bs4Dash::bs4Card(title = shiny::tagList(shiny::icon("comment"), " Interprétation"),
              status = "info", solidHeader = TRUE, width = 12,
              shiny::p(interprete_pca(r))))),
          shiny::fluidRow(
            shiny::column(6, bs4Dash::bs4Card(
              title = "Biplot ACP (scores + variables)", status = "primary",
              solidHeader = TRUE, width = 12,
              plotly::plotlyOutput(ns("pca_biplot"), height = "480px"))),
            shiny::column(6, bs4Dash::bs4Card(
              title = "Cercle des corrélations", status = "warning",
              solidHeader = TRUE, width = 12,
              plotly::plotlyOutput(ns("pca_loadings"), height = "480px")))
          ),
          shiny::fluidRow(
            shiny::column(6, bs4Dash::bs4Card(
              title = "Variance expliquée (scree)", status = "success",
              solidHeader = TRUE, width = 12,
              plotly::plotlyOutput(ns("pca_scree"), height = "300px"))),
            shiny::column(6, bs4Dash::bs4Card(
              title = "Contributions cos2/contrib (PC1-PC2)", status = "secondary",
              solidHeader = TRUE, width = 12,
              DT::DTOutput(ns("pca_cos2"))))
          )
        )
      } else if (m %in% c("cah", "kmeans")) {
        shiny::tagList(
          shiny::fluidRow(shiny::column(12,
            bs4Dash::bs4Card(title = shiny::tagList(shiny::icon("comment"), " Interprétation"),
              status = "info", solidHeader = TRUE, width = 12,
              shiny::p(interprete_clust(r))))),
          # Elbow method — aide au choix de k (toujours affichée)
          shiny::fluidRow(shiny::column(12,
            bs4Dash::bs4Card(title = "Elbow method — choix du nombre de clusters",
              status = "warning", solidHeader = TRUE, width = 12,
              plotly::plotlyOutput(ns("elbow_plot"), height = "300px")))),
          shiny::fluidRow(
            shiny::column(6, bs4Dash::bs4Card(
              title = if (m == "cah") paste0("Dendrogramme (", r$linkage, ")") else "Projection K-means",
              status = "primary", solidHeader = TRUE, width = 12,
              if (m == "cah") shiny::plotOutput(ns("clust_dendro"), height = "450px")
              else plotly::plotlyOutput(ns("clust_kmeans"), height = "450px"))),
            shiny::column(6, bs4Dash::bs4Card(
              title = "Silhouette par cluster", status = "success", solidHeader = TRUE, width = 12,
              plotly::plotlyOutput(ns("clust_silhouette"), height = "450px")))
          ),
          # Profiling des clusters
          shiny::fluidRow(shiny::column(12,
            bs4Dash::bs4Card(title = shiny::tagList(shiny::icon("user-tag"),
              " Profiling des clusters — moyennes par variable"),
              status = "info", solidHeader = TRUE, width = 12,
              DT::DTOutput(ns("cluster_profiling"))))),
          shiny::fluidRow(shiny::column(12,
            bs4Dash::bs4Card(title = "Effectifs par cluster",
              status = "secondary", solidHeader = TRUE, width = 12,
              plotly::plotlyOutput(ns("clust_effectifs"), height = "280px"))))
        )
      } else if (m == "lda") {
        shiny::tagList(
          shiny::fluidRow(shiny::column(12,
            bs4Dash::bs4Card(title = shiny::tagList(shiny::icon("comment"), " Interprétation"),
              status = "info", solidHeader = TRUE, width = 12,
              shiny::p(interprete_lda(r))))),
          shiny::fluidRow(
            shiny::column(6, bs4Dash::bs4Card(
              title = "Projection LDA", status = "primary", solidHeader = TRUE, width = 12,
              plotly::plotlyOutput(ns("lda_plot"), height = "420px"))),
            shiny::column(6, bs4Dash::bs4Card(
              title = "Matrice de confusion", status = "warning", solidHeader = TRUE, width = 12,
              shiny::p(shiny::strong("Précision : "), paste0(round(r$precision * 100, 1), "%"),
                       " | LOOCV : ", paste0(round(r$precision_cv * 100, 1), "%")),
              DT::DTOutput(ns("lda_confusion"))))
          )
        )
      } else if (m == "mds") {
        shiny::tagList(
          shiny::fluidRow(
            shiny::column(6, bs4Dash::bs4Card(
              title = "MDS métrique", status = "primary", solidHeader = TRUE, width = 12,
              shiny::p(shiny::strong("Stress : "), paste0(round(r$stress * 100, 1), "%")),
              plotly::plotlyOutput(ns("mds_plot"), height = "420px"))),
            shiny::column(6, bs4Dash::bs4Card(
              title = "MDS non-métrique (isoMDS)", status = "info",
              solidHeader = TRUE, width = 12,
              if (!is.null(r$iso)) plotly::plotlyOutput(ns("mds_iso_plot"), height = "420px")
              else shiny::p("isoMDS non disponible")))
          ),
          shiny::fluidRow(shiny::column(12,
            bs4Dash::bs4Card(title = "Diagramme de Shepard (qualité de la MDS)",
              status = "secondary", solidHeader = TRUE, width = 12,
              plotly::plotlyOutput(ns("shepard_plot"), height = "350px"))))
        )
      } else if (m == "heatmap") {
        shiny::tagList(
          shiny::fluidRow(shiny::column(12,
            bs4Dash::bs4Card(title = "Heatmap + Dendrogramme", status = "primary",
              solidHeader = TRUE, width = 12,
              shiny::p(class = "text-muted small",
                paste0("Échantillon de ", r$n_heat, " obs. sur ", r$n_obs, ".")),
              shiny::plotOutput(ns("heatmap_plot"), height = "600px"))))
        )
      } else if (m == "manova") {
        shiny::tagList(
          shiny::fluidRow(shiny::column(12,
            bs4Dash::bs4Card(title = shiny::tagList(shiny::icon("comment"), " Interprétation"),
              status = "info", solidHeader = TRUE, width = 12,
              shiny::p(interprete_manova(r))))),
          shiny::fluidRow(
            shiny::column(6, bs4Dash::bs4Card(
              title = "Résumé MANOVA (Wilks)", status = "primary", solidHeader = TRUE, width = 12,
              shiny::verbatimTextOutput(ns("manova_out")))),
            shiny::column(6, bs4Dash::bs4Card(
              title = "Box's M (homogénéité des covariances)", status = "warning",
              solidHeader = TRUE, width = 12,
              shiny::p(shiny::strong("p-value : "),
                shiny::HTML(if (is.na(r$box_m_p)) "&mdash;" else as.character(signif(r$box_m_p, 3))),
                shiny::br(),
                shiny::span(class = "text-muted small",
                "p < 0.05 = covariances non homogènes"))))
          ),
          shiny::fluidRow(shiny::column(12,
            bs4Dash::bs4Card(title = "ANOVA univariée post-hoc (par variable)",
              status = "success", solidHeader = TRUE, width = 12,
              DT::DTOutput(ns("manova_posthoc")))))
        )
      }
    })

    # ── Exports UI ────────────────────────────────────────────────────────────
    output$exports_ui <- shiny::renderUI({
      r <- result()
      if (is.null(r) || !is.null(r$erreur)) return(NULL)
      shiny::tagList(
        shiny::downloadButton(ns("dl_csv"), "CSV", class = "btn-primary btn-sm"),
        shiny::downloadButton(ns("dl_xlsx"), "Excel", class = "btn-success btn-sm")
      )
    })

    output$dl_csv <- shiny::downloadHandler(
      filename = function() paste0("multivariee_", input$methode, "_",
        format(Sys.Date(), "%Y%m%d"), ".csv"),
      content = function(file) {
        r <- result()
        shiny::req(r, is.null(r$erreur))
        if (r$methode == "pca") {
          out <- data.frame(Observation = rownames(r$scores), r$scores,
                            Cluster = as.character(r$grp))
          utils::write.csv(out, file, row.names = FALSE, fileEncoding = "UTF-8")
        } else if (r$methode %in% c("cah", "kmeans")) {
          out <- data.frame(
            Observation = seq_len(r$n_obs),
            Cluster = as.character(r$clusters)
          )
          out <- cbind(out, r$data)
          utils::write.csv(out, file, row.names = FALSE, fileEncoding = "UTF-8")
        } else {
          utils::write.csv(r$data, file, row.names = FALSE, fileEncoding = "UTF-8")
        }
      }
    )

    output$dl_xlsx <- shiny::downloadHandler(
      filename = function() paste0("multivariee_", input$methode, "_",
        format(Sys.Date(), "%Y%m%d"), ".xlsx"),
      content = function(file) {
        r <- result()
        shiny::req(r, is.null(r$erreur))
        sheets <- list()
        if (r$methode == "pca") {
          sheets$Scores <- data.frame(Observation = rownames(r$scores), r$scores)
          sheets$Loadings <- as.data.frame(r$loadings)
          sheets$Cos2 <- as.data.frame(r$cos2)
          sheets$Contrib <- as.data.frame(r$contrib)
        } else if (r$methode %in% c("cah", "kmeans")) {
          sheets$Clusters <- data.frame(
            Observation = seq_len(r$n_obs), Cluster = as.character(r$clusters))
          sheets$Profiling <- if (!is.null(r$cluster_profile)) r$cluster_profile else r$data
        } else {
          sheets$Donnees <- r$data
        }
        openxlsx::write.xlsx(sheets, file)
      }
    )

    # ── Helper : suspendWhenHidden = FALSE pour tous les outputs ────────────
    # (les graphiques dans les onglets cachés calculent dès que leurs
    # dépendances changent, pas seulement quand l'onglet devient visible)
    lapply(c("pca_biplot", "pca_loadings", "pca_scree", "pca_cos2",
             "clust_dendro", "clust_kmeans", "clust_silhouette",
             "clust_effectifs", "cluster_profiling", "lda_plot",
             "lda_confusion", "mds_plot", "mds_iso_plot", "shepard_plot",
             "heatmap_plot", "manova_out", "manova_posthoc",
             "elbow_plot"), function(id) {
      tryCatch(
        outputOptions(output, id, suspendWhenHidden = FALSE),
        error = function(e) NULL
      )
    })

    # ── GRAPHIQUES PLOTLY PAR MÉTHODE ─────────────────────────────────────────

    # ACP — Biplot (scores + variables superposés)
    output$pca_biplot <- plotly::renderPlotly({
      r <- result()
      shiny::req(r, !is.null(r$scores), !is.null(r$loadings))
      grp <- as.factor(r$grp)
      grp_nom <- if (length(unique(grp)) > 1) grp else rep("Obs.", nrow(r$scores))
      sc <- data.frame(PC1 = r$scores[, 1], PC2 = r$scores[, 2], grp = grp_nom)
      sc_fact <- max(abs(sc$PC1), abs(sc$PC2))
      rot <- as.data.frame(r$loadings[, 1:min(2, ncol(r$loadings))])
      names(rot) <- c("PC1", "PC2")
      rot$var <- rownames(r$loadings)
      rot_fact <- max(abs(rot$PC1), abs(rot$PC2))
      # rescaler les loadings pour les superposer aux scores
      rot$PC1_s <- rot$PC1 / rot_fact * sc_fact * 0.8
      rot$PC2_s <- rot$PC2 / rot_fact * sc_fact * 0.8

      p <- plotly::plot_ly(sc, x = ~PC1, y = ~PC2, color = ~grp,
        type = "scatter", mode = "markers", marker = list(size = 6, opacity = 0.55)) |>
        plotly::layout(
          xaxis = list(title = paste0("PC1 (", round(100 * r$variance_expliquee[1], 1), "%)")),
          yaxis = list(title = paste0("PC2 (", round(100 * r$variance_expliquee[2], 1), "%)")),
          legend = list(orientation = "h", x = 0, y = -0.12),
          margin = list(l = 10, r = 10, t = 10, b = 50)
        )
      # ajouter les flèches des variables
      for (i in seq_len(nrow(rot))) {
        p <- p |>
          plotly::add_annotations(
            x = rot$PC1_s[i], y = rot$PC2_s[i],
            ax = 0, ay = 0, xref = "x", yref = "y",
            text = rot$var[i], showarrow = TRUE,
            arrowcolor = PAL_NEG, arrowwidth = 1.5, arrowhead = 2,
            font = list(size = 10, color = PAL_NEG))
      }
      p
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

    # ACP — table cos2/contrib
    output$pca_cos2 <- DT::renderDT({
      r <- result()
      shiny::req(r, !is.null(r$cos2), !is.null(r$contrib))
      g <- data.frame(
        Variable = rownames(r$cos2),
        Cos2_PC1 = round(r$cos2[, 1], 3),
        Cos2_PC2 = round(r$cos2[, 2], 3),
        Contrib_PC1 = round(r$contrib[, 1], 1),
        Contrib_PC2 = round(r$contrib[, 2], 1)
      )
      g <- g[order(-g$Contrib_PC1), ]
      DT::datatable(g, rownames = FALSE,
        colnames = c("Variable", "Cos² PC1", "Cos² PC2", "Contrib PC1 (%)", "Contrib PC2 (%)"),
        options = list(pageLength = 12, scrollX = TRUE),
        class = "table-striped table-hover table-sm"
      )
    })

    # Elbow method
    output$elbow_plot <- plotly::renderPlotly({
      r <- result()
      shiny::req(r, r$methode %in% c("kmeans", "cah"), !is.null(r$elbow_wss))
      g <- data.frame(k = r$elbow_ks, wss = r$elbow_wss)
      plotly::plot_ly(g, x = ~k, y = ~wss, type = "scatter", mode = "lines+markers",
                      line = list(color = PAL_INFO, width = 2),
                      marker = list(size = 8, color = PAL_POS),
                      hovertemplate = "k = %{x}<br>Inertie: %{y:,.0f}<extra></extra>") |>
        plotly::layout(
          xaxis = list(title = "Nombre de clusters (k)", dtick = 1),
          yaxis = list(title = "Inertie intra-classe (WSS)"),
          shapes = list(list(type = "line", x0 = r$n_cl, x1 = r$n_cl,
                             y0 = 0, y1 = max(g$wss),
                             line = list(color = PAL_NEG, dash = "dash", width = 2)),
                        list(text = paste0("k = ", r$n_cl), x = r$n_cl + 0.3,
                             y = max(g$wss) * 0.9, showarrow = FALSE,
                             font = list(color = PAL_NEG, size = 12))),
          margin = list(l = 10, r = 10, t = 10, b = 40)
        )
    })

    # CAH — dendrogramme
    output$clust_dendro <- shiny::renderPlot({
      r <- result()
      shiny::req(r, r$methode == "cah")
      graphics::par(mar = c(2, 4, 2, 1))
      plot(r$hcl, main = paste0("CAH — ", r$dist_methode, " / ", r$linkage),
           xlab = "", sub = "", labels = FALSE, hang = -1)
      rect.hclust(r$hcl, k = r$n_cl,
        border = c(PAL_POS, PAL_NEG, PAL_WARN, PAL_INFO, "#8e44ad", "#e67e22",
                   "#2c3e50", "#16a085", "#f39c12", "#7f8c8d")[seq_len(r$n_cl)])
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
                      hovertemplate = "Cluster %{fullData.name}<br>PC1: %{x:.2f}<br>PC2: %{y:.2f}<extra></extra>") |>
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

    # Profiling des clusters (moyennes par variable + ANOVA)
    output$cluster_profiling <- DT::renderDT({
      r <- result()
      shiny::req(r, r$methode %in% c("cah", "kmeans"), !is.null(r$clusters))
      d <- r$data
      clus <- as.factor(r$clusters)
      # moyennes par cluster
      prof <- do.call(rbind, lapply(split(d, clus), function(sub) {
        data.frame(Cluster = unique(as.character(clus[names(clus) %in% rownames(sub)])),
                   t(colMeans(sub, na.rm = TRUE)),
                   stringsAsFactors = FALSE, check.names = FALSE)
      }))
      # ANOVA par variable
      anova_rows <- lapply(colnames(d), function(v) {
        a <- stats::kruskal.test(d[[v]] ~ clus)
        data.frame(Variable = v, p_value = a$p.value)
      })
      anova_df <- dplyr::bind_rows(anova_rows)
      anova_df$Signif <- ifelse(anova_df$p_value < 0.001, "***",
                          ifelse(anova_df$p_value < 0.01, "**",
                          ifelse(anova_df$p_value < 0.05, "*", "ns")))
      sig_map <- setNames(anova_df$Signif, anova_df$Variable)

      # construire le tableau
      g <- data.frame(Cluster = prof$Cluster)
      for (v in colnames(d)) {
        g[[v]] <- round(prof[[v]], 2)
      }
      # ajouter la significativité en suffixe
      for (v in colnames(d)) {
        if (v %in% names(sig_map)) {
          g[[v]] <- paste0(g[[v]], " ", sig_map[v])
        }
      }
      names(g)[1] <- "Cluster"

      DT::datatable(g, rownames = FALSE,
        options = list(pageLength = 10, scrollX = TRUE, dom = "t"),
        class = "table-striped table-hover table-sm",
        caption = shiny::HTML(paste0(
          "Moyennes par cluster. Signif. : *** p<0.001, ** p<0.01, * p<0.05, ns = non significatif ",
          "(test de Kruskal-Wallis).")))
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

    # LDA — projection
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

    # LDA — matrice de confusion
    output$lda_confusion <- DT::renderDT({
      r <- result()
      shiny::req(r, !is.null(r$confusion))
      conf_df <- as.data.frame.matrix(r$confusion)
      conf_df$Total <- rowSums(conf_df)
      conf_df$`% correct` <- paste0(round(
        diag(as.matrix(r$confusion)) / rowSums(r$confusion) * 100, 1), "%")
      DT::datatable(conf_df, rownames = TRUE,
        options = list(dom = "t", pageLength = 10),
        class = "table-striped table-sm"
      )
    })

    # MDS — métrique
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

    # MDS — non-métrique (isoMDS)
    output$mds_iso_plot <- plotly::renderPlotly({
      r <- result()
      shiny::req(r, !is.null(r$iso), !is.null(r$iso$points))
      g <- data.frame(
        Dim1 = r$iso$points[, 1], Dim2 = r$iso$points[, 2],
        grp = as.factor(r$grp)
      )
      plotly::plot_ly(g, x = ~Dim1, y = ~Dim2, color = ~grp,
                      type = "scatter", mode = "markers",
                      marker = list(size = 8, opacity = 0.7)) |>
        plotly::layout(
          xaxis = list(title = "Dimension 1 (isoMDS)", gridcolor = "#eef1f2"),
          yaxis = list(title = "Dimension 2 (isoMDS)", gridcolor = "#eef1f2"),
          legend = list(orientation = "h", x = 0, y = -0.15),
          margin = list(l = 10, r = 10, t = 10, b = 50)
        )
    })

    # MDS — Shepard diagram
    output$shepard_plot <- plotly::renderPlotly({
      r <- result()
      shiny::req(r, !is.null(r$shepard))
      sh <- r$shepard
      sh <- sh[sample(seq_len(nrow(sh)), min(2000, nrow(sh))), ]
      plotly::plot_ly(sh, x = ~original, y = ~mds, type = "scatter", mode = "markers",
                      marker = list(size = 3, opacity = 0.3, color = PAL_INFO),
                      hovertemplate = "Orig: %{x:.2f}<br>MDS: %{y:.2f}<extra></extra>") |>
        plotly::layout(
          xaxis = list(title = "Distance originale (euclidienne)"),
          yaxis = list(title = "Distance MDS (2 dimensions)"),
          shapes = list(list(type = "line", x0 = 0, x1 = max(sh$original, na.rm = TRUE),
                             y0 = 0, y1 = max(sh$original, na.rm = TRUE),
                             line = list(color = PAL_NEG, dash = "dash"))),
          annotations = list(text = "Pointillés : identité (y = x)",
                             xref = "paper", yref = "paper", x = 0.05, y = 0.95,
                             showarrow = FALSE, font = list(size = 10, color = PAL_GREY)),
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
        r$data, scale = "column",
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

    # MANOVA — ANOVA post-hoc
    output$manova_posthoc <- DT::renderDT({
      r <- result()
      shiny::req(r, !is.null(r$anova_df))
      DT::datatable(r$anova_df, rownames = FALSE,
        colnames = c("Variable", "F", "p-value", "p ajusté (Bonferroni)"),
        options = list(pageLength = 12, dom = "t"),
        class = "table-striped table-hover table-sm"
      ) |>
        DT::formatStyle(
          "p_value",
          backgroundColor = DT::styleInterval(c(0.05, 0.01),
            c("#fadbd8", "#fdebd0", "#d5f5e3"))
        )
    })
  })
}
