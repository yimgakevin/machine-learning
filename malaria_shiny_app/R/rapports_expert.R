# =============================================================================
# R/rapports_expert.R
# MOTEUR DE RAPPORTS EXPERT — niveau international
#
# - Interprétation épidémiologique automatique (data-driven, direction OMS)
# - Recommandations OMS dynamiques selon les valeurs observées
# - Tableaux flextable stylés (seuils OMS en couleurs)
# - Word (officer), PowerPoint (officer), HTML
# - Sections : synthèse, KPI, tendances, districts, alertes, qualité, INLA
# =============================================================================

#' Interprétation épidémiologique automatique (factuelle, sans conclusion médicale)
#'
#' Génère des constats basés uniquement sur les données et les seuils OMS.
#' @export
rapport_interpretation_auto <- function(kp, df, alertes, col_cas = "cas_confirmes",
                                        col_deces = "deces", col_tpr = "tpr",
                                        col_dist = "district_nom") {
  if (is.null(kp)) return(character(0))
  constats <- character(0)

  # TPR vs seuils OMS
  if (!is.null(kp$tpr) && !is.na(kp$tpr)) {
    if (kp$tpr > 35) {
      constats <- c(constats, paste0(
        "TPR moyen de ", kp$tpr, "% : au-dessus du seuil épidémique OMS (> 35%). ",
        "Transmission active élevée sur la période."))
    } else if (kp$tpr > 20) {
      constats <- c(constats, paste0(
        "TPR moyen de ", kp$tpr, "% : en zone de transmission modérée (20–35%)."))
    } else {
      constats <- c(constats, paste0(
        "TPR moyen de ", kp$tpr, "% : sous le seuil d'alerte OMS (< 20%)."))
    }
  }

  # Létalité
  if (!is.null(kp$cfr) && !is.na(kp$cfr)) {
    if (kp$cfr > 5) {
      constats <- c(constats, paste0(
        "Létalité de ", kp$cfr, "% : au-dessus du seuil critique (> 5%). ",
        "Vérifier l'accès aux soins et la prise en charge des cas graves."))
    } else if (kp$cfr > 1) {
      constats <- c(constats, paste0(
        "Létalité de ", kp$cfr, "% : à surveiller (seuil OMS < 1%)."))
    }
  }

  # Concentration géographique (top 3 districts)
  if (is.data.frame(df) && nrow(df) > 0 && col_dist %in% names(df) &&
      col_cas %in% names(df)) {
    top <- df |>
      dplyr::group_by(.data[[col_dist]]) |>
      dplyr::summarise(total = sum(.data[[col_cas]], na.rm = TRUE),
                       .groups = "drop") |>
      dplyr::arrange(dplyr::desc(total))
    n3 <- min(3, nrow(top))
    if (n3 > 0 && sum(top$total) > 0) {
      part <- round(100 * sum(head(top$total, n3)) / sum(top$total), 1)
      noms <- paste(head(top[[col_dist]], n3), collapse = ", ")
      constats <- c(constats, paste0(
        "Concentration géographique : ", noms, " concentrent ", part,
        "% des cas confirmés."))
    }
  }

  # Alertes
  if (!is.null(alertes) && nrow(alertes) > 0) {
    niv <- if ("niveau" %in% names(alertes)) {
      paste0(names(table(alertes$niveau)), " (",
             as.integer(table(alertes$niveau)), ")")
    } else NULL
    constats <- c(constats, paste0(
      nrow(alertes), " alerte(s) enregistrée(s)",
      if (!is.null(niv)) paste0(" [", niv, "]") else "", "."))
  }

  constats
}

#' Recommandations OMS dynamiques (selon les constats)
#' @export
recommandations_oms_dynamiques <- function(kp, df, alertes,
                                           col_cas = "cas_confirmes",
                                           col_tpr = "tpr",
                                           col_dist = "district_nom") {
  reco <- character(0)
  if (is.null(kp)) return(reco)

  if (isTRUE(kp$tpr > 35)) {
    reco <- c(reco, paste0(
      "Renforcer le diagnostic précoce (TDR/goutte épaisse) dans les districts ",
      "à forte positivité ; vérifier la disponibilité des ACT."))
  }
  if (isTRUE(kp$cfr > 5)) {
    reco <- c(reco, paste0(
      "Audit de la prise en charge des cas graves (référencement, disponibilité ",
      "de la artesunate injectable, délais de consultation)."))
  }
  if (is.data.frame(df) && col_cas %in% names(df) && col_dist %in% names(df)) {
    top <- df |>
      dplyr::group_by(.data[[col_dist]]) |>
      dplyr::summarise(total = sum(.data[[col_cas]], na.rm = TRUE),
                       .groups = "drop") |>
      dplyr::arrange(dplyr::desc(total)) |>
      head(3)
    if (nrow(top) > 0 && sum(top$total) > 0) {
      reco <- c(reco, paste0(
        "Cibler les interventions (MII/IRS/CPS) en priorité sur : ",
        paste(top[[col_dist]], collapse = ", "), "."))
    }
  }
  if (!is.null(alertes) && nrow(alertes) > 0) {
    reco <- c(reco, paste0(
      "Valider et documenter les ", nrow(alertes),
      " alerte(s) actives ; vérifier les stocks avant la haute transmission."))
  }
  reco <- c(reco, paste0(
    "Maintenir la qualité du système d'information : complétude et ",
    "rapidité de notification (DHIS2)."))
  reco
}

# Formatage sûr des KPI de rapport : une valeur absente s'affiche « N/D »
.rapport_fmt_n <- function(x) {
  if (is.null(x) || length(x) != 1 || is.na(x)) return("N/D")
  scales::comma(x)
}
.rapport_fmt_pct <- function(x) {
  if (is.null(x) || length(x) != 1 || is.na(x)) return("N/D")
  paste0(x, "%")
}

#' KPI table stylée pour Word (flextable avec couleurs OMS)
#' @export
flextable_kpi_expert <- function(kp) {
  t <- data.frame(
    Indicateur = c("Cas confirmés", "Décès", "Hospitalisés", "TPR moyen",
                   "Létalité (CFR)", "Districts touchés", "Alertes actives"),
    Valeur = c(.rapport_fmt_n(kp$cas), .rapport_fmt_n(kp$deces),
               .rapport_fmt_n(kp$hosp), .rapport_fmt_pct(kp$tpr),
               .rapport_fmt_pct(kp$cfr),
               if (is.null(kp$districts) || is.na(kp$districts)) "N/D" else as.character(kp$districts),
               if (is.null(kp$n_alertes) || is.na(kp$n_alertes)) "N/D" else as.character(kp$n_alertes)),
    stringsAsFactors = FALSE)
  ft <- flextable::flextable(t)
  ft <- flextable::color(ft, i = which(t$Indicateur == "TPR moyen" & isTRUE(kp$tpr > 35)),
                         color = "#b2182b", part = "body")
  ft |>
    flextable::bold(part = "header") |>
    flextable::bg(part = "header", bg = "#173340") |>
    flextable::color(part = "header", color = "#ffffff") |>
    flextable::autofit() |>
    flextable::fontsize(size = 10, part = "all")
}

#' Génère un rapport Word expert (officer) — structure internationale
#' @export
generer_word_expert <- function(file, d, al, kp, input, date_debut_fn, date_fin_fn,
                                inla_results = NULL) {
  dd  <- tryCatch(date_debut_fn(), error = function(e) Sys.Date() - 365)
  dff <- tryCatch(date_fin_fn(),   error = function(e) Sys.Date())
  periode_txt <- paste(format(dd, "%d/%m/%Y"), "—", format(dff, "%d/%m/%Y"))
  v_cas <- input$col_cas; v_dec <- input$col_deces
  v_tpr <- input$col_tpr; v_dist <- input$col_district

  doc <- officer::read_docx()

  # ── Page de couverture ──
  doc <- doc |>
    officer::body_add_par("", style = "Normal") |>
    officer::body_add_par(input$titre, style = "heading 1") |>
    officer::body_add_par(input$institution, style = "heading 2") |>
    officer::body_add_par(paste("Auteur :", input$auteur)) |>
    officer::body_add_par(paste("Période :", periode_txt)) |>
    officer::body_add_par(paste("Généré le :", format(Sys.time(),
                                                     "%d/%m/%Y %H:%M"))) |>
    officer::body_add_par("Malaria AI Decision System — DSAMID",
                          style = "Normal") |>
    officer::body_add_break()

  sec_n <- 0
  titre_sec <- function(txt) {
    sec_n <<- sec_n + 1
    officer::body_add_par(doc, paste0(sec_n, ". ", txt), style = "heading 2")
  }

  # ── Synthèse exécutive + interprétation automatique ──
  if ("resume" %in% input$sections) {
    doc <- titre_sec("Synthèse exécutive") |>
      officer::body_add_par(input$intro)
    if (!is.null(kp)) {
      kp_resume <- glue::glue(
        "Durant la période analysée, {.rapport_fmt_n(kp$cas)} cas confirmés ",
        "ont été notifiés dans ",
        "{if (is.null(kp$districts) || is.na(kp$districts)) 'N/D' else kp$districts} district(s), avec ",
        "{.rapport_fmt_n(kp$deces)} décès (létalité {.rapport_fmt_pct(kp$cfr)}) et un TPR ",
        "moyen de {.rapport_fmt_pct(kp$tpr)}. ",
        "{if (is.null(kp$n_alertes) || is.na(kp$n_alertes)) 'N/D' else kp$n_alertes} alerte(s) ont été émises.")
      doc <- doc |>
        officer::body_add_par(as.character(kp_resume))
      constats <- rapport_interpretation_auto(kp, d, al, v_cas, v_dec, v_tpr, v_dist)
      for (ct in constats) doc <- officer::body_add_par(doc, paste0("• ", ct))
    }
    doc <- officer::body_add_break(doc)
  }

  # ── KPI table stylée ──
  if ("kpi" %in% input$sections && !is.null(kp)) {
    doc <- titre_sec("Indicateurs clés (KPI)")
    doc <- flextable::body_add_flextable(doc, flextable_kpi_expert(kp))
    doc <- officer::body_add_par(doc, "")
  }

  # ── Top districts ──
  if ("districts" %in% input$sections && is.data.frame(d) && nrow(d) > 0 &&
      v_dist %in% names(d) && v_cas %in% names(d)) {
    doc <- titre_sec("Analyse par district (Top 10)")
    sum_safe <- function(x) {
      x <- suppressWarnings(as.numeric(x))
      if (length(x) == 0 || all(is.na(x))) return(NA_real_)
      sum(x, na.rm = TRUE)
    }
    top <- d |>
      dplyr::group_by(.data[[v_dist]]) |>
      dplyr::summarise(
        cas = sum_safe(.data[[v_cas]]),
        deces = if (v_dec %in% names(d)) sum_safe(.data[[v_dec]]) else NA_real_,
        .groups = "drop") |>
      dplyr::arrange(dplyr::desc(cas)) |>
      head(10)
    # Le libellé flextable cible la colonne renommée district_nom
    if (v_dist %in% names(top) && v_dist != "district_nom")
      names(top)[names(top) == v_dist] <- "district_nom"
    ft <- flextable::flextable(as.data.frame(top)) |>
      flextable::set_header_labels(district_nom = "District",
                                   cas = "Cas confirmés", deces = "Décès") |>
      flextable::colformat_double(digits = 0) |>
      flextable::bold(part = "header") |>
      flextable::bg(part = "header", bg = "#173340") |>
      flextable::color(part = "header", color = "#ffffff") |>
      flextable::autofit()
    doc <- flextable::body_add_flextable(doc, ft)
    doc <- officer::body_add_par(doc, "")
  }

  # ── Alertes (table) ──
  if ("alertes" %in% input$sections && is.data.frame(al) && nrow(al) > 0) {
    doc <- titre_sec("Alertes de la période")
    cols_a <- intersect(c("date_detection", "district_nom", "niveau",
                          "cas_semaine", "deces", "statut"), names(al))
    ft <- flextable::flextable(as.data.frame(al[, cols_a, drop = FALSE])) |>
      flextable::bold(part = "header") |>
      flextable::bg(part = "header", bg = "#7a2620") |>
      flextable::color(part = "header", color = "#ffffff") |>
      flextable::autofit()
    doc <- flextable::body_add_flextable(doc, ft)
    doc <- officer::body_add_par(doc, "")
  }

  # ── Recommandations OMS dynamiques ──
  if ("reco" %in% input$sections && !is.null(kp)) {
    doc <- titre_sec("Recommandations (alignées OMS/GTS)")
    for (r in recommandations_oms_dynamiques(kp, d, al, v_cas, v_tpr, v_dist)) {
      doc <- officer::body_add_par(doc, paste0("• ", r))
    }
    doc <- officer::body_add_par(doc, "")
  }

  # ── Annexe INLA si disponible ──
  if (!is.null(inla_results) && !is.null(inla_results$agg) &&
      nrow(inla_results$agg) > 0) {
    doc <- titre_sec("Annexe — Modélisation spatiale INLA")
    doc <- officer::body_add_par(doc, paste(
      "Risque relatif estimé par district (modèle", inla_results$type,
      "). Les RR avec IC crédibles 95% et P(RR>1) identifient les zones",
      "d'excès de risque statistiquement significatif."))
    ia <- inla_results$agg[, intersect(
      c("district_nom", "RR", "RR_inf", "RR_sup", "prob_exces"),
      names(inla_results$agg)), drop = FALSE]
    ft <- flextable::flextable(as.data.frame(ia)) |>
      flextable::set_header_labels(district_nom = "District", RR = "RR",
        RR_inf = "IC 2.5%", RR_sup = "IC 97.5%", prob_exces = "P(RR>1)") |>
      flextable::colformat_double(digits = 2) |>
      flextable::bold(part = "header") |>
      flextable::autofit()
    doc <- flextable::body_add_flextable(doc, ft)
  }

  # ── Pied de page : numérotation (résultat affecté au document) ──
  tryCatch({
    doc <- officer::body_add_par(doc, "")
    doc <- officer::body_add_fpar(doc,
      officer::fpar(
        officer::ftext("Page ", prop = officer::fp_text()),
        officer::run_word_field(" PAGE "),
        prop = officer::fp_text(font.size = 9)))
  }, error = function(e) NULL)

  print(doc, target = file)
  invisible(NULL)
}

#' Génère un rapport PowerPoint expert (officer)
#' @export
generer_pptx_expert <- function(file, d, al, kp, input, date_debut_fn,
                                date_fin_fn, inla_results = NULL) {
  dd  <- tryCatch(date_debut_fn(), error = function(e) Sys.Date() - 365)
  dff <- tryCatch(date_fin_fn(),   error = function(e) Sys.Date())
  secs <- input$sections %||% c("kpi", "reco")
  doc <- officer::read_pptx()

  doc <- officer::add_slide(doc, layout = "Title Slide", master = "Office Theme") |>
    officer::ph_with(input$titre %||% "Rapport de surveillance du paludisme",
      location = officer::ph_location_type(type = "ctrTitle")) |>
    officer::ph_with(paste(input$institution %||% "", "—", input$auteur %||% ""),
      location = officer::ph_location_type(type = "subTitle"))

  if ("kpi" %in% secs) {
    doc <- officer::add_slide(doc, layout = "Title and Content",
                              master = "Office Theme") |>
      officer::ph_with("Indicateurs clés",
        location = officer::ph_location_type(type = "title"))
    lignes_kpi <- if (!is.null(kp)) c(
      paste0("Cas confirmés : ", .rapport_fmt_n(kp$cas)),
      paste0("Décès : ", .rapport_fmt_n(kp$deces)),
      paste0("TPR moyen : ", .rapport_fmt_pct(kp$tpr)),
      paste0("Létalité (CFR) : ", .rapport_fmt_pct(kp$cfr)),
      paste0("Districts touchés : ",
             if (is.null(kp$districts) || is.na(kp$districts)) "N/D" else kp$districts),
      paste0("Alertes actives : ",
             if (is.null(kp$n_alertes) || is.na(kp$n_alertes)) "N/D" else kp$n_alertes)
    ) else "Aucune donnée disponible sur la période."
    doc <- officer::ph_with(doc, lignes_kpi,
      location = officer::ph_location_type(type = "body"))
  }

  if ("reco" %in% secs) {
    doc <- officer::add_slide(doc, layout = "Title and Content",
                              master = "Office Theme") |>
      officer::ph_with("Recommandations OMS",
        location = officer::ph_location_type(type = "title"))
    lignes_reco <- if (!is.null(kp)) {
      r <- recommandations_oms_dynamiques(kp, d, al,
        input$col_cas %||% "cas_confirmes", input$col_tpr %||% "tpr",
        input$col_district %||% "district_nom")
      if (length(r)) r else "Maintenir la surveillance et la qualité des données."
    } else "Aucune donnée disponible sur la période."
    doc <- officer::ph_with(doc, lignes_reco,
      location = officer::ph_location_type(type = "body"))
  }

  print(doc, target = file)
  invisible(NULL)
}
