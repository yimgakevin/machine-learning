# =============================================================================
# R/dashboard_tab_qualite.R
# SOUS-VUE 8 — QUALITÉ DES DONNÉES
#
# Complétude par variable, matrice visuelle des manquants, doublons,
# incohérences (présentées comme anomalies à vérifier, pas comme erreurs
# certaines), complétude par structure sanitaire, évolution temporelle.
# =============================================================================

#' @export
dash_qualite_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::fluidRow(
    shiny::uiOutput(ns("kpi_qualite")),
    shiny::column(12,
      bs4Dash::bs4Card(
        title = shiny::tagList(shiny::icon("clipboard-check"),
                               " Complétude des variables clés"),
        status = "primary", solidHeader = TRUE, width = 12,
        plotly::plotlyOutput(ns("completude_plot"), height = "520px")
      )
    ),
    shiny::column(12,
      bs4Dash::bs4Card(
        title = shiny::tagList(shiny::icon("table-cells-large"),
                               " Matrice des données manquantes (échantillon de 200 lignes)"),
        status = "secondary", solidHeader = TRUE, width = 12,
        plotly::plotlyOutput(ns("matrice_manquants"), height = "420px")
      )
    ),
    shiny::column(6,
      bs4Dash::bs4Card(
        title = shiny::tagList(shiny::icon("copy"), " Doublons potentiels"),
        status = "warning", solidHeader = TRUE, width = 12,
        shiny::p(class = "text-muted small",
          "Doublons sur subject_id × date (anomalies à vérifier, pas des erreurs certaines)."),
        shiny::verbatimTextOutput(ns("doublons_txt"), placeholder = TRUE)
      )
    ),
    shiny::column(6,
      bs4Dash::bs4Card(
        title = shiny::tagList(shiny::icon("triangle-exclamation"),
                               " Incohérences détectées"),
        status = "danger", solidHeader = TRUE, width = 12,
        DT::DTOutput(ns("incoherences"))
      )
    ),
    shiny::column(12,
      bs4Dash::bs4Card(
        title = shiny::tagList(shiny::icon("ranking-star"),
                               " Complétude par district"),
        status = "success", solidHeader = TRUE, width = 12,
        DT::DTOutput(ns("completude_district"))
      )
    )
  )
}

#' @export
dash_qualite_server <- function(id, data) {
  shiny::moduleServer(id, function(input, output, session) {

    # variables clés épidémiologiques (jamais sur les 148 colonnes brutes)
    VARS_CLES <- c(
      date = "date", region_nom = "region_nom", district_nom = "district_nom",
      age = "age", sexe = "sexe", test_TDR = "test_TDR",
      goutte_epaisse = "goutte_epaisse", espece_plasmodium = "espece_plasmodium",
      densite_parasitaire_ul = "densite_parasitaire_ul",
      classification_oms = "classification_oms",
      hemoglobine_g_dl = "hemoglobine_g_dl",
      temperature_axillaire_c = "temperature_axillaire_c",
      evolution_clinique = "evolution_clinique",
      hospitalisation_paludisme = "hospitalisation_paludisme",
      traitement_recu = "traitement_recu",
      utilisation_MII = "utilisation_MII"
    )

    etat <- shiny::reactive({
      d <- data()
      shiny::req(is.data.frame(d), nrow(d) > 0)
      vars <- intersect(unname(VARS_CLES), names(d))
      list(d = d, vars = vars)
    })

    output$kpi_qualite <- shiny::renderUI({
      e <- etat()
      d <- e$d
      n_cells <- nrow(d) * length(e$vars)
      n_manq <- if (length(e$vars) > 0)
        as.integer(sum(is.na(d[, e$vars, drop = FALSE]))) else NA_integer_
      pct_manq <- if (!is.na(n_manq) && n_cells > 0)
        round(100 * n_manq / n_cells, 1) else NA_real_
      cols_dup <- intersect(c("subject_id", "date"), names(d))
      dups <- if (length(cols_dup) < 2) NA_integer_ else
        as.integer(sum(duplicated(d[, cols_dup, drop = FALSE]), na.rm = TRUE))
      shiny::fluidRow(
        shiny::column(3, dash_kpi_card(
          if (is.na(pct_manq)) "—" else paste0(pct_manq, "%"),
          "Complétude globale", "clipboard-check", "success",
          complement = if (length(e$vars) > 0)
            paste0(length(e$vars), " variables clés") else
            "Aucune variable clé reconnue",
          definition = "Valeurs renseignées / cellules attendues (variables clés uniquement)."
        )),
        shiny::column(3, dash_kpi_card(
          dash_fmt(n_manq), "Valeurs manquantes", "circle-xmark", "danger",
          definition = "Cellules vides dans les variables clés."
        )),
        shiny::column(3, dash_kpi_card(
          dash_fmt(dups), "Doublons potentiels", "copy", "warning",
          definition = "Doublons sur subject_id × date — anomalies à vérifier."
        )),
        shiny::column(3, dash_kpi_card(
          dash_fmt(nrow(d)), "Enregistrements évalués", "database", "info",
          definition = "Volume couvert par les contrôles de qualité."
        ))
      )
    })

    output$completude_plot <- plotly::renderPlotly({
      e <- etat()
      d <- e$d
      shiny::validate(shiny::need(
        length(e$vars) > 0,
        "Aucune variable clé reconnue dans les données : complétude non calculable."
      ))
      g <- data.frame(
        Variable = e$vars,
        Completude = vapply(e$vars, function(v) {
          round(100 * (1 - sum(is.na(d[[v]])) / nrow(d)), 1)
        }, numeric(1), USE.NAMES = FALSE)
      ) |>
        dplyr::arrange(Completude)
      couleur <- vapply(g$Completude, function(p) {
        if (p >= 95) PAL_POS else if (p >= 80) PAL_WARN else PAL_NEG
      }, character(1), USE.NAMES = FALSE)
      plotly::plot_ly(g, x = ~Completude, y = ~Variable, type = "bar",
                      orientation = "h",
                      marker = list(color = couleur),
                      text = ~paste0(Completude, "%"), textposition = "outside",
                      hovertemplate = "%{y}: %{x}%<extra></extra>") |>
        plotly::layout(
          xaxis = list(title = "Complétude (%)", range = c(0, 105)),
          yaxis = list(title = ""),
          margin = list(l = 10, r = 60, t = 10, b = 40)
        )
    })

    output$matrice_manquants <- plotly::renderPlotly({
      e <- etat()
      d <- e$d
      shiny::validate(shiny::need(
        length(e$vars) > 0,
        "Aucune variable clé reconnue dans les données : matrice non calculable."
      ))
      sample_rows <- head(seq_len(nrow(d)), 200)
      m <- as.data.frame(is.na(d[sample_rows, e$vars, drop = FALSE]))
      mat <- data.frame(
        ligne = rep(seq_along(sample_rows), times = length(e$vars)),
        variable = rep(e$vars, each = length(sample_rows)),
        manquant = unlist(lapply(m, function(v) as.integer(v))),
        stringsAsFactors = FALSE
      )
      plotly::plot_ly(
        mat, x = ~ligne, y = ~variable, z = ~manquant, type = "heatmap",
        colorscale = list(list(0, "#f4f6f7"), list(1, PAL_NEG)),
        showscale = FALSE, hovertemplate = "Ligne %{x} — %{y}<br>%{z == 1 ? 'Manquant' : 'Renseigné'}<extra></extra>"
      ) |>
        plotly::layout(
          xaxis = list(title = "Lignes (échantillon)"),
          yaxis = list(title = "", autorange = "reversed"),
          margin = list(l = 10, r = 10, t = 10, b = 40)
        )
    })

    output$doublons_txt <- shiny::renderPrint({
      e <- etat()
      d <- e$d
      cols_dup <- intersect(c("subject_id", "date"), names(d))
      if (length(cols_dup) < 2) {
        cat("subject_id ou date absent — contrôle des doublons limité.")
        return()
      }
      dup <- d[duplicated(d[, cols_dup]) | duplicated(d[, cols_dup], fromLast = TRUE), , drop = FALSE]
      cat("Doublons détectés (subject_id × date) :", nrow(dup), "\n")
      if (nrow(dup) > 0) {
        print(utils::head(dup[, cols_dup], 10))
      }
    })

    output$incoherences <- DT::renderDT({
      e <- etat()
      d <- e$d
      anomalies <- list()

      # incohérence âge ↔ grossesse (grossesse déclarée chez un homme)
      if (all(c("grossesse", "sexe") %in% names(d))) {
        g <- dash_oui(d$grossesse)
        sexe_m <- toupper(trimws(as.character(d$sexe))) == "M"
        cond <- ifelse(is.na(g) | is.na(d$sexe), NA, g & sexe_m)
        n <- dash_somme(cond)
        anomalies[[length(anomalies) + 1]] <- data.frame(
          Type = "Grossesse déclarée (homme)", Effectif = n)
      }
      # âge incompatible avec une grossesse (homme ou enfant)
      if (all(c("grossesse", "age") %in% names(d))) {
        g <- dash_oui(d$grossesse)
        age_num <- suppressWarnings(as.numeric(d$age))
        cond <- ifelse(is.na(g) | is.na(age_num), NA, g & age_num < 10)
        n2 <- dash_somme(cond)
        anomalies[[length(anomalies) + 1]] <- data.frame(
          Type = "Grossesse avec âge < 10 ans", Effectif = n2)
      }
      # espèce plasmodium renseignée sans test positif
      if ("espece_plasmodium" %in% names(d)) {
        pos <- dash_est_positif(d)
        esp <- as.character(d$espece_plasmodium)
        renseigne <- !is.na(esp) & nzchar(trimws(esp))
        n3 <- if (!any(renseigne) || all(is.na(pos))) NA_integer_ else
          as.integer(sum(renseigne & !is.na(pos) & !pos))
        anomalies[[length(anomalies) + 1]] <- data.frame(
          Type = "Espèce renseignée sans test positif", Effectif = n3)
      }
      # traitement antipaludique reçu sans test positif
      col_trt <- dash_col(d, c("traitement_recu"))
      if (!is.null(col_trt)) {
        pos2 <- dash_est_positif(d)
        trt <- tolower(trimws(as.character(d[[col_trt]])))
        act <- trt %in% c("artémether-luméfantrine", "asaq",
                          "artésunate_iv", "quinine_iv",
                          "dihydroartémisinine-pipéraquine")
        n4 <- if (is.na(dash_n_renseigne(d[[col_trt]])) || all(is.na(pos2)))
          NA_integer_ else as.integer(sum(act & !is.na(pos2) & !pos2))
        anomalies[[length(anomalies) + 1]] <- data.frame(
          Type = "Traitement antipaludique sans test positif", Effectif = n4)
      }
      # dates invalides (postérieures à aujourd'hui)
      if ("date" %in% names(d)) {
        dt <- suppressWarnings(as.Date(d$date))
        n5 <- dash_somme(ifelse(is.na(dt), NA, dt > Sys.Date()))
      } else n5 <- NA_integer_
      anomalies[[length(anomalies) + 1]] <- data.frame(
        Type = "Dates postérieures à aujourd'hui", Effectif = n5)

      g <- dplyr::bind_rows(anomalies)
      if (nrow(g) == 0) {
        g <- data.frame(Type = "Aucune anomalie évaluable", Effectif = NA_integer_)
      }
      g$Effectif <- ifelse(is.na(g$Effectif), "N/D", as.character(g$Effectif))
      DT::datatable(
        g, rownames = FALSE,
        colnames = c("Anomalie à vérifier", "Effectif"),
        options = list(dom = "t", pageLength = 8),
        class = "table-striped table-sm"
      )
    })

    output$completude_district <- DT::renderDT({
      e <- etat()
      d <- e$d
      col_d <- dash_col(d, c("district_nom", "district_sanitaire", "district"))
      shiny::validate(shiny::need(
        !is.null(col_d),
        "Aucune colonne de district : complétude par district non calculable."
      ))
      grp <- d[[col_d]]
      dists <- sort(unique(stats::na.omit(as.character(grp))))
      dists <- dists[nzchar(trimws(dists))]
      shiny::validate(shiny::need(
        length(dists) > 0,
        "Aucun district renseigné dans les données."
      ))
      moy <- vapply(dists, function(dd) {
        if (length(e$vars) == 0) return(NA_real_)
        idx <- as.character(grp) == dd
        round(mean(vapply(e$vars, function(v) {
          # complétude = 1 - proportion de manquants parmi les lignes du district
          round(100 * (1 - sum(is.na(d[idx, v])) / max(1, sum(idx))), 1)
        }, numeric(1)), na.rm = TRUE), 1)
      }, numeric(1))
      res <- data.frame(
        District = dists,
        CompletudeMoyenne = round(moy, 1)
      ) |> dplyr::arrange(CompletudeMoyenne)
      DT::datatable(
        res, rownames = FALSE,
        colnames = c("District", "Complétude moyenne (%)"),
        options = list(dom = "t", pageLength = 10),
        class = "table-striped table-sm"
      ) |>
        DT::formatStyle(
          "CompletudeMoyenne",
          backgroundColor = DT::styleInterval(c(80, 95),
            c("#fadbd8", "#fdebd0", "#d5f5e3"))
        )
    })
  })
}
