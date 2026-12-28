# =============================================================================
# R/dashboard_tab_diagnostic.R
# SOUS-VUE 3 — DIAGNOSTIC BIOLOGIQUE
#
# TDR : réalisés / positifs / négatifs / non réalisés ; microscopie (goutte
# épaisse) ; taux de positivité ; densité parasitaire ; espèces plasmodiales ;
# analyse croisée TDR × microscopie (2×2).
#
# NOTE MÉTHODOLOGIQUE : TDR et goutte épaisse sont deux tests du même jeu ;
# aucune méthode de référence indépendante n'étant définie, une matrice de
# confusion « vraie performance » n'est PAS calculée (éviter un faux gold
# standard). Le tableau croisé est présenté comme vérification de cohérence.
# =============================================================================

#' @export
dash_diagnostic_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::fluidRow(
    shiny::uiOutput(ns("kpi_diag")),
    shiny::column(6,
      bs4Dash::bs4Card(
        title = shiny::tagList(shiny::icon("vials"), " Résultats du TDR"),
        status = "primary", solidHeader = TRUE, width = 12,
        plotly::plotlyOutput(ns("tdr_plot"), height = "340px")
      )
    ),
    shiny::column(6,
      bs4Dash::bs4Card(
        title = shiny::tagList(shiny::icon("microscope"),
                               " Résultats de la microscopie (goutte épaisse)"),
        status = "success", solidHeader = TRUE, width = 12,
        plotly::plotlyOutput(ns("ge_plot"), height = "340px")
      )
    ),
    shiny::column(6,
      bs4Dash::bs4Card(
        title = shiny::tagList(shiny::icon("table-cells"),
                               " Croisement TDR × microscopie (cohérence)"),
        status = "secondary", solidHeader = TRUE, width = 12,
        DT::DTOutput(ns("croise"))
      )
    ),
    shiny::column(6,
      bs4Dash::bs4Card(
        title = shiny::tagList(shiny::icon("dna"), " Espèces plasmodiales"),
        status = "info", solidHeader = TRUE, width = 12,
        plotly::plotlyOutput(ns("especes"), height = "330px")
      )
    ),
    shiny::column(12,
      bs4Dash::bs4Card(
        title = shiny::tagList(shiny::icon("chart-area"),
                               " Distribution de la densité parasitaire (cas confirmés)"),
        status = "warning", solidHeader = TRUE, width = 12,
        shiny::fluidRow(
          shiny::column(4, shinyWidgets::pickerInput(
            ns("classes_densite"), "Classes (parasites/µL)",
            choices = c("OMS standard (200/2000/20000/200000)" = "oms",
                        "Quartiles automatiques" = "quartile",
                        "Log10" = "log"),
            selected = "oms"
          )),
          shiny::column(8,
            shiny::verbatimTextOutput(ns("stats_densite"), placeholder = FALSE)
          )
        ),
        plotly::plotlyOutput(ns("densite_plot"), height = "320px")
      )
    )
  )
}

#' @export
dash_diagnostic_server <- function(id, data) {
  shiny::moduleServer(id, function(input, output, session) {

    diag <- shiny::reactive({
      d <- data()
      shiny::req(is.data.frame(d), nrow(d) > 0)
      col_tdr <- dash_col(d, c("test_TDR", "tdr"))
      col_ge <- dash_col(d, c("goutte_epaisse", "goutte_epaisse_resultat"))
      col_esp <- dash_col(d, c("espece_plasmodium"))
      col_dens <- dash_col(d, c("densite_parasitaire_ul", "parasitemie_par_ul"))

      res <- list(d = d, col_tdr = col_tdr, col_ge = col_ge,
                  col_esp = col_esp, col_dens = col_dens)

      if (!is.null(col_tdr)) {
        v <- as.character(d[[col_tdr]])
        v[!is.na(v) & !nzchar(trimws(v))] <- NA
        p <- dash_positif(v)
        res$tdr_pos <- dash_somme(p)
        res$tdr_neg <- dash_somme(ifelse(is.na(p), NA, !p))
        res$tdr_realises <- dash_n_renseigne(v)
        res$tdr_non_realises <- sum(is.na(v))
        res$tdr_tpr <- if (!is.na(res$tdr_realises) && res$tdr_realises > 0 &&
                           !is.na(res$tdr_pos))
          round(100 * res$tdr_pos / res$tdr_realises, 1) else NA_real_
      }
      if (!is.null(col_ge)) {
        v <- as.character(d[[col_ge]])
        v[!is.na(v) & !nzchar(trimws(v))] <- NA
        p <- dash_positif(v)
        res$ge_pos <- dash_somme(p)
        res$ge_neg <- dash_somme(ifelse(is.na(p), NA, !p))
        res$ge_realises <- dash_n_renseigne(v)
        res$ge_tpr <- if (!is.na(res$ge_realises) && res$ge_realises > 0 &&
                          !is.na(res$ge_pos))
          round(100 * res$ge_pos / res$ge_realises, 1) else NA_real_
      }
      res
    })

    output$kpi_diag <- shiny::renderUI({
      r <- diag()
      shiny::fluidRow(
        shiny::column(3, dash_kpi_card(
          dash_fmt(if (is.null(r$tdr_realises)) NA else r$tdr_realises),
          "TDR réalisés", "vials", "primary",
          definition = "TDR avec un résultat renseigné (Positif ou Négatif)."
        )),
        shiny::column(3, dash_kpi_card(
          dash_fmt(if (is.null(r$tdr_pos)) NA else r$tdr_pos),
          "TDR positifs", "virus", "success",
          complement = if (!is.null(r$tdr_tpr) && !is.na(r$tdr_tpr))
            paste0("TPR ", r$tdr_tpr, "%") else NULL,
          definition = "Taux de positivité = TDR positifs / TDR réalisés."
        )),
        shiny::column(3, dash_kpi_card(
          dash_fmt(if (is.null(r$ge_realises)) NA else r$ge_realises),
          "Microscopies réalisées", "microscope", "info",
          definition = "Gouttes épaisses avec résultat renseigné."
        )),
        shiny::column(3, dash_kpi_card(
          dash_fmt(if (is.null(r$ge_pos)) NA else r$ge_pos),
          "Microscopies positives", "virus", "danger",
          complement = if (!is.null(r$ge_tpr) && !is.na(r$ge_tpr))
            paste0("TPR ", r$ge_tpr, "%") else NULL,
          definition = "Taux de positivité = GE positives / GE réalisées."
        ))
      )
    })

    output$tdr_plot <- plotly::renderPlotly({
      r <- diag()
      shiny::validate(shiny::need(
        !is.null(r$col_tdr),
        "Colonne de test TDR absente des données : répartition non calculable."
      ))
      shiny::validate(shiny::need(
        !is.na(r$tdr_realises) && r$tdr_realises > 0,
        "Aucun résultat TDR renseigné : répartition non calculable."
      ))
      g <- data.frame(
        Resultat = c("Positif", "Négatif", "Non réalisé"),
        n = c(r$tdr_pos, r$tdr_neg, r$tdr_non_realises %||% NA_integer_)
      )
      plotly::plot_ly(g, labels = ~Resultat, values = ~n, type = "pie",
                      hole = 0.5, textinfo = "label+value+percent",
                      marker = list(colors = c(PAL_POS, "#2c3e50", "#b0bec5"))) |>
        plotly::layout(showlegend = FALSE,
                       margin = list(l = 20, r = 20, t = 20, b = 20))
    })

    output$ge_plot <- plotly::renderPlotly({
      r <- diag()
      shiny::validate(shiny::need(
        !is.null(r$col_ge),
        "Colonne goutte épaisse absente des données : répartition non calculable."
      ))
      shiny::validate(shiny::need(
        !is.na(r$ge_realises) && r$ge_realises > 0,
        "Aucun résultat de goutte épaisse renseigné : répartition non calculable."
      ))
      g <- data.frame(
        Resultat = c("Positif", "Négatif"),
        n = c(r$ge_pos, r$ge_neg)
      )
      plotly::plot_ly(g, labels = ~Resultat, values = ~n, type = "pie",
                      hole = 0.5, textinfo = "label+value+percent",
                      marker = list(colors = c(PAL_POS, "#2c3e50"))) |>
        plotly::layout(showlegend = FALSE,
                       margin = list(l = 20, r = 20, t = 20, b = 20))
    })

    output$croise <- DT::renderDT({
      r <- diag()
      shiny::validate(shiny::need(
        !is.null(r$col_tdr) && !is.null(r$col_ge),
        "TDR et goutte épaisse requis pour le croisement."
      ))
      d <- r$d
      tdr_p <- dash_positif(d[[r$col_tdr]])
      ge_p  <- dash_positif(d[[r$col_ge]])
      # Croisement limité aux observations où LES DEUX résultats sont connus
      ok <- !is.na(tdr_p) & !is.na(ge_p)
      shiny::validate(shiny::need(
        any(ok),
        "Aucune observation avec TDR ET goutte épaisse renseignés : croisement non calculable."
      ))
      tdr <- tdr_p[ok]
      ge  <- ge_p[ok]
      denom <- sum(ok)
      n <- c(sum(tdr & ge), sum(tdr & !ge), sum(!tdr & ge), sum(!tdr & !ge))
      g <- data.frame(
        Croisement = c("TDR+ & GE+", "TDR+ & GE−",
                       "TDR− & GE+", "TDR− & GE−"),
        n = as.integer(n),
        Pct = round(100 * n / denom, 1)
      )
      DT::datatable(
        g, rownames = FALSE,
        colnames = c("Croisement", "Effectif", "%"),
        options = list(dom = "t", pageLength = 5),
        class = "table-striped table-sm"
      )
    })

    output$especes <- plotly::renderPlotly({
      r <- diag()
      shiny::validate(shiny::need(
        !is.null(r$col_esp),
        "Colonne espèce Plasmodium absente des données."
      ))
      d <- r$d
      esp <- trimws(as.character(d[[r$col_esp]]))
      esp <- esp[!is.na(esp) & nzchar(esp)]
      shiny::validate(shiny::need(
        length(esp) > 0,
        "Espèce Plasmodium non renseignée dans les données."
      ))
      g <- data.frame(esp = esp) |>
        dplyr::count(esp) |>
        dplyr::arrange(dplyr::desc(n))
      plotly::plot_ly(g, labels = ~esp, values = ~n, type = "pie",
                      hole = 0.45, textinfo = "label+percent") |>
        plotly::layout(showlegend = FALSE,
                       margin = list(l = 20, r = 20, t = 20, b = 20))
    })

    output$stats_densite <- shiny::renderPrint({
      r <- diag()
      if (is.null(r$col_dens) || !(r$col_dens %in% names(r$d))) {
        cat("Densité parasitaire non disponible dans les données.")
        return()
      }
      d <- r$d
      dens <- suppressWarnings(as.numeric(d[[r$col_dens]]))
      # densité renseignée uniquement pour les cas confirmés (positifs)
      pos <- dash_est_positif(d)
      dens <- dens[pos %in% TRUE & !is.na(dens)]
      if (length(dens) == 0) {
        cat("Aucune densité parasitaire renseignée pour les cas confirmés.")
        return()
      }
      cat("n =", length(dens),
          "| médiane =", round(stats::median(dens), 0),
          "| Q1 =", round(stats::quantile(dens, .25), 0),
          "| Q3 =", round(stats::quantile(dens, .75), 0),
          "| min =", round(min(dens), 0),
          "| max =", round(max(dens), 0), "parasites/µL\n")
    })

    output$densite_plot <- plotly::renderPlotly({
      r <- diag()
      shiny::req(r$col_dens, r$col_dens %in% names(r$d))
      d <- r$d
      dens <- suppressWarnings(as.numeric(d[[r$col_dens]]))
      pos <- dash_est_positif(d)
      dens <- dens[pos %in% TRUE & !is.na(dens)]
      shiny::validate(shiny::need(
        length(dens) > 0,
        "Aucune densité parasitaire renseignée pour les cas confirmés."
      ))

      mode_cl <- input$classes_densite %||% "oms"
      if (mode_cl == "log") {
        g <- data.frame(x = log10(pmax(dens, 1)))
        p <- plotly::plot_ly(g, x = ~x, type = "histogram",
                             marker = list(color = PAL_WARN))
        p <- p |> plotly::layout(
          xaxis = list(title = "log10(densité) — parasites/µL"),
          yaxis = list(title = "Cas confirmés"),
          margin = list(l = 10, r = 10, t = 10, b = 40))
        return(p)
      }
      if (mode_cl == "quartile") {
        b <- unique(stats::quantile(dens, probs = seq(0, 1, .25)))
        if (length(b) < 3) b <- c(0, max(dens))
        g <- data.frame(cl = cut(dens, breaks = b, include.lowest = TRUE,
                                 dig.lab = 4))
        xtitle <- "Quartiles"
      } else {
        g <- data.frame(cl = cut(dens, breaks = c(-Inf, 200, 2000, 20000, 200000, Inf),
                                 labels = c("≤ 200", "200–2 000", "2 000–20 000",
                                            "20 000–200 000", "> 200 000")))
        xtitle <- "Classes OMS (parasites/µL)"
      }
      g <- g |>
        tidyr::drop_na(cl) |>
        dplyr::count(cl)
      plotly::plot_ly(g, x = ~cl, y = ~n, type = "bar",
                      marker = list(color = PAL_DARK)) |>
        plotly::layout(
          xaxis = list(title = xtitle), yaxis = list(title = "Cas confirmés"),
          margin = list(l = 10, r = 10, t = 10, b = 60)
        )
    })
  })
}
