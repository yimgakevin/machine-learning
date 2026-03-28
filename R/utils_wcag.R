# =============================================================================
# R/utils_wcag.R
# Audit d'accessibilité WCAG 2.1 — Contraste des couleurs
# Malaria AI Decision System — DSAMID Data Science & Analysis
#
# Références :
#   WCAG 2.1 §1.4.3 — Minimum Contrast (AA) : 4.5:1 texte normal, 3:1 grand texte
#   WCAG 2.1 §1.4.6 — Enhanced Contrast (AAA): 7:1 texte normal, 4.5:1 grand texte
#   WCAG 2.1 §1.4.11— Non-text Contrast (AA) : 3:1 composants UI/graphiques
#   "Grand texte" = >= 18pt (24px) ou >= 14pt (18.67px) + gras
# =============================================================================

# ── 1. Formules WCAG 2.1 ──────────────────────────────────────────────────────

#' Luminance relative d'une couleur hex (sRGB → linéaire, formule WCAG 2.1)
#' @param hex Couleur au format "#RRGGBB" ou "#RGB"
#' @return Luminance relative ∈ [0, 1]
wcag_luminance <- function(hex) {
  hex <- gsub("^#", "", trimws(hex))
  if (nchar(hex) == 3) {
    chars <- strsplit(hex, "")[[1]]
    hex   <- paste0(rep(chars, each = 2), collapse = "")
  }
  r <- strtoi(substr(hex, 1, 2), 16L) / 255
  g <- strtoi(substr(hex, 3, 4), 16L) / 255
  b <- strtoi(substr(hex, 5, 6), 16L) / 255

  # Linéarisation sRGB
  lin <- function(c) {
    if (c <= 0.04045) c / 12.92 else ((c + 0.055) / 1.055)^2.4
  }
  0.2126 * lin(r) + 0.7152 * lin(g) + 0.0722 * lin(b)
}

#' Rapport de contraste entre deux couleurs (WCAG 2.1, §1.4.3)
#' @param hex_fg Couleur de premier plan
#' @param hex_bg Couleur d'arrière-plan
#' @return Ratio ≥ 1 (1 = aucun contraste, 21 = noir/blanc)
wcag_contrast <- function(hex_fg, hex_bg) {
  l_fg <- wcag_luminance(hex_fg)
  l_bg <- wcag_luminance(hex_bg)
  (max(l_fg, l_bg) + 0.05) / (min(l_fg, l_bg) + 0.05)
}

#' Niveau de conformité WCAG selon le ratio et le type de contenu
#' @param ratio Ratio de contraste
#' @param type "normal" (4.5/7) | "large" (3/4.5) | "ui" (3/-)
#' @return "AAA" | "AA" | "AA Large" (si large seulement) | "FAIL"
wcag_level <- function(ratio, type = "normal") {
  switch(type,
    "normal" = {
      if (ratio >= 7.0)       "AAA"
      else if (ratio >= 4.5)  "AA"
      else if (ratio >= 3.0)  "AA Large\u00b9"   # passe pour grand texte
      else                    "FAIL"
    },
    "large"  = {
      if (ratio >= 4.5)       "AAA"
      else if (ratio >= 3.0)  "AA"
      else                    "FAIL"
    },
    "ui"     = {
      if (ratio >= 3.0)       "AA"
      else                    "FAIL"
    },
    "FAIL"
  )
}

#' Couleur de texte optimale (noir ou blanc) pour un fond donné
#' @param bg_hex Couleur de fond
#' @return "#000000" ou "#ffffff"
wcag_best_text <- function(bg_hex) {
  r_b <- wcag_contrast("#000000", bg_hex)
  r_w <- wcag_contrast("#ffffff", bg_hex)
  if (r_b >= r_w) "#000000" else "#ffffff"
}

#' Suggestion de couleur de fond accessible (assombrit ou éclaircit)
#' @param hex Couleur d'origine
#' @param fg Couleur du texte ("#000000" ou "#ffffff")
#' @param target_ratio Ratio cible (défaut 4.5 pour AA normal)
#' @return Hex de la couleur ajustée, ou hex d'origine si déjà conforme
wcag_fix_bg <- function(hex, fg = "#ffffff", target_ratio = 4.5) {
  if (wcag_contrast(fg, hex) >= target_ratio) return(hex)

  hex_clean <- gsub("^#", "", hex)
  r <- strtoi(substr(hex_clean, 1, 2), 16L)
  g <- strtoi(substr(hex_clean, 3, 4), 16L)
  b <- strtoi(substr(hex_clean, 5, 6), 16L)

  # Assombrir si texte blanc, éclaircir si texte noir
  step  <- if (fg == "#ffffff") -5L else 5L
  tries <- 0L
  while (wcag_contrast(fg, hex) < target_ratio && tries < 50L) {
    r <- max(0L, min(255L, r + step))
    g <- max(0L, min(255L, g + step))
    b <- max(0L, min(255L, b + step))
    hex <- sprintf("#%02X%02X%02X", r, g, b)
    tries <- tries + 1L
  }
  hex
}

# ── 2. Catalogue complet des couleurs de l'application ───────────────────────

#' Toutes les paires (bg, fg) de l'application avec leur contexte
#' @return data.frame(contexte, element, bg, fg, type_wcag, description)
wcag_catalogue <- function() {

  rbind(

    # ── bs4ValueBox / bs4Card status (Bootstrap 4 + bs4Dash) ─────────────
    # Le texte (valeur + sous-titre) est blanc dans bs4Dash
    # La valeur est grande (~24px bold) → type "large"
    # Le sous-titre est petit (~12px) → type "normal"
    data.frame(
      contexte    = c(
        "ValueBox — danger   (valeur bold)",
        "ValueBox — danger   (sous-titre small)",
        "ValueBox — success  (valeur bold)",
        "ValueBox — success  (sous-titre small)",
        "ValueBox — warning  (valeur bold)",
        "ValueBox — warning  (sous-titre small)",
        "ValueBox — info     (valeur bold)",
        "ValueBox — info     (sous-titre small)",
        "ValueBox — primary  (valeur bold)",
        "ValueBox — primary  (sous-titre small)"
      ),
      element     = "bs4ValueBox",
      bg          = c("#dc3545","#dc3545","#28a745","#28a745",
                      "#ffc107","#ffc107","#17a2b8","#17a2b8",
                      "#007bff","#007bff"),
      fg          = c("#ffffff","#ffffff","#ffffff","#ffffff",
                      "#212529","#212529","#ffffff","#ffffff",
                      "#ffffff","#ffffff"),
      type_wcag   = c("large","normal","large","normal",
                      "large","normal","large","normal",
                      "large","normal"),
      description = "Composants KPI du dashboard",
      stringsAsFactors = FALSE
    ),

    # ── Alertes Bootstrap 4 (renderUI dans plusieurs modules) ────────────
    data.frame(
      contexte    = c(
        "Alert — success  (bg + texte)",
        "Alert — warning  (bg + texte)",
        "Alert — danger   (bg + texte)",
        "Alert — info     (bg + texte)",
        "Alert — secondary(bg + texte)"
      ),
      element     = "alert",
      bg          = c("#d4edda","#fff3cd","#f8d7da","#d1ecf1","#e2e3e5"),
      fg          = c("#155724","#856404","#721c24","#0c5460","#383d41"),
      type_wcag   = "normal",
      description = "Notifications statut (modules forecast, predictions, import…)",
      stringsAsFactors = FALSE
    ),

    # ── DT formatStyle — métriques ML (mod_predictions.R) ────────────────
    data.frame(
      contexte    = c(
        "DT — catégorie Erreur absolue    (fond #fef9e7)",
        "DT — catégorie Erreur relative   (fond #fdf2f8)",
        "DT — catégorie Qualité ajustement(fond #eafaf1)",
        "DT — catégorie Direction         (fond #ebf5fb)",
        "DT — MAPE vert   (< 10 %)",
        "DT — MAPE jaune  (10-20 %)",
        "DT — MAPE rouge  (> 20 %)",
        "DT — MASE vert   (< 1)",
        "DT — MASE rouge  (>= 1)",
        "DT — DA vert     (> 60 %)",
        "DT — DA jaune    (50-60 %)",
        "DT — DA rouge    (< 50 %)",
        "DT — Cov80/95 vert  (dans la plage)",
        "DT — Cov80/95 jaune (hors plage)"
      ),
      element     = "DT formatStyle",
      bg          = c(
        "#fef9e7","#fdf2f8","#eafaf1","#ebf5fb",
        "#d4edda","#fff3cd","#f8d7da",
        "#d4edda","#f8d7da",
        "#d4edda","#fff3cd","#f8d7da",
        "#d4edda","#fff3cd"
      ),
      fg          = "#212529",   # Bootstrap body text par défaut
      type_wcag   = "normal",
      description = "Tableaux de métriques ML et backtesting (DT)",
      stringsAsFactors = FALSE
    ),

    # ── Badges et icônes colorés (renderUI) ──────────────────────────────
    data.frame(
      contexte    = c(
        "Badge ROC — AUC excellent (alert-success solid)",
        "Badge ROC — AUC moyen    (alert-warning  solid)",
        "Badge ROC — AUC faible   (alert-danger   solid)",
        "Badge Ljung-Box — OK     (text-success)",
        "Badge Ljung-Box — WARN   (text-danger)",
        "Badge Shapiro    — OK    (text-success)"
      ),
      element     = "badge / renderUI",
      bg          = c("#28a745","#ffc107","#dc3545",
                      "#ffffff","#ffffff","#ffffff"),
      fg          = c("#ffffff","#212529","#ffffff",
                      "#28a745","#dc3545","#28a745"),
      type_wcag   = c("normal","normal","normal",
                      "normal","normal","normal"),
      description = "Badges interprétation ROC, diagnostics résidus",
      stringsAsFactors = FALSE
    ),

    # ── Classes Bootstrap text-* sur fond blanc ───────────────────────────
    data.frame(
      contexte    = c(
        "text-success  (#28a745) sur fond blanc",
        "text-danger   (#dc3545) sur fond blanc",
        "text-warning  (#ffc107) sur fond blanc",
        "text-info     (#17a2b8) sur fond blanc",
        "text-muted    (#6c757d) sur fond blanc",
        "text-primary  (#007bff) sur fond blanc"
      ),
      element     = "Bootstrap text-*",
      bg          = "#ffffff",
      fg          = c("#28a745","#dc3545","#ffc107",
                      "#17a2b8","#6c757d","#007bff"),
      type_wcag   = "normal",
      description = "Classes utilitaires Bootstrap sur fond de carte blanc",
      stringsAsFactors = FALSE
    ),

    # ── Couleurs Plotly / ggplot2 hardcodées ──────────────────────────────
    data.frame(
      contexte    = c(
        "Plotly — #2c3e50 (bleu-gris foncé) sur blanc",
        "Plotly — #27ae60 (vert)            sur blanc",
        "Plotly — #e74c3c (rouge)           sur blanc",
        "Plotly — #3498db (bleu)            sur blanc",
        "Plotly — #8e44ad (violet)          sur blanc",
        "Plotly — #f39c12 (orange)          sur blanc",
        "Plotly — #7f8c8d (gris)            sur blanc"
      ),
      element     = "Plotly / ggplot2",
      bg          = "#ffffff",
      fg          = c("#2c3e50","#27ae60","#e74c3c",
                      "#3498db","#8e44ad","#f39c12","#7f8c8d"),
      type_wcag   = "ui",    # lignes/points → composants graphiques (seuil 3:1)
      description = "Couleurs de lignes et points dans les graphiques interactifs",
      stringsAsFactors = FALSE
    ),

    # ── Palette OMS (nouvelle) sur fond blanc ────────────────────────────
    data.frame(
      contexte    = c(
        "OMS — #D9EAD3 (vert très pâle)   sur fond blanc",
        "OMS — #76AC4D (vert)             sur fond blanc",
        "OMS — #FFBF00 (ambre)            sur fond blanc",
        "OMS — #FF7F00 (orange)           sur fond blanc",
        "OMS — #C0392B (rouge bordeaux)   sur fond blanc"
      ),
      element     = "Palette OMS (carte)",
      bg          = "#ffffff",
      fg          = c("#D9EAD3","#76AC4D","#FFBF00","#FF7F00","#C0392B"),
      type_wcag   = "ui",
      description = "Couleurs de la palette OMS paludisme sur fond de carte",
      stringsAsFactors = FALSE
    )
  )
}

# ── 3. Fonction principale d'audit ────────────────────────────────────────────

#' Audit WCAG complet sur toutes les couleurs de l'application
#' @param catalogue data.frame produit par wcag_catalogue() ou custom
#' @return data.frame enrichi avec ratio, niveau, conforme, suggestion_bg
wcag_audit <- function(catalogue = wcag_catalogue()) {
  n <- nrow(catalogue)

  catalogue$ratio   <- mapply(wcag_contrast, catalogue$fg, catalogue$bg)
  catalogue$niveau  <- mapply(wcag_level, catalogue$ratio, catalogue$type_wcag)
  catalogue$conforme <- catalogue$niveau != "FAIL"

  # Suggestion de fond corrigé pour les échecs
  catalogue$suggestion_bg <- vapply(seq_len(n), function(i) {
    if (catalogue$conforme[i]) return(NA_character_)
    target <- switch(catalogue$type_wcag[i],
      "normal" = 4.5, "large" = 3.0, "ui" = 3.0, 4.5
    )
    tryCatch(
      wcag_fix_bg(catalogue$bg[i], catalogue$fg[i], target),
      error = function(e) NA_character_
    )
  }, character(1))

  catalogue$ratio_fmt <- sprintf("%.2f\u202f:\u202f1", catalogue$ratio)
  catalogue
}

# ── 4. Résumé texte pour la console ──────────────────────────────────────────

#' Affiche un résumé de l'audit dans la console
#' @param audit data.frame produit par wcag_audit()
wcag_summary <- function(audit = wcag_audit()) {
  n_total  <- nrow(audit)
  n_ok     <- sum(audit$conforme)
  n_fail   <- n_total - n_ok
  n_aaa    <- sum(audit$niveau == "AAA")
  n_aa     <- sum(audit$niveau %in% c("AA", "AA Large\u00b9"))

  cat("\n====== Audit WCAG 2.1 — Malaria AI Decision System ======\n")
  cat(sprintf("  %d paires auditées\n", n_total))
  cat(sprintf("  \u2705 Conformes  : %d  (AAA: %d | AA: %d)\n", n_ok, n_aaa, n_aa))
  cat(sprintf("  \u274c Échecs WCAG : %d\n", n_fail))

  if (n_fail > 0) {
    cat("\n  Combinaisons non conformes :\n")
    fails <- audit[!audit$conforme, c("contexte", "bg", "fg", "ratio_fmt", "suggestion_bg")]
    for (i in seq_len(nrow(fails))) {
      cat(sprintf("    [%s] bg=%s fg=%s ratio=%s → fix bg=%s\n",
                  fails$contexte[i], fails$bg[i], fails$fg[i],
                  fails$ratio_fmt[i],
                  ifelse(is.na(fails$suggestion_bg[i]), "N/A", fails$suggestion_bg[i])))
    }
  }
  invisible(audit)
}
