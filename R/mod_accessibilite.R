# =============================================================================
# R/mod_accessibilite.R
# Module Accessibilité (WCAG 2.1) — réglages visuels appliqués en direct et
# contraste réel mesuré sur les couleurs de l'application.
# Malaria AI Decision System
# =============================================================================

#' UI du module Accessibilité
#' @param id Namespace Shiny
#' @export
mod_accessibilite_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::tags$svg(
      style = "display:none;height:0;width:0",
      `aria-hidden` = "true", focusable = "false",
      shiny::tags$filter(
        id = "daltonisme-def", colorInterpolationFilters = "sRGB",
        shiny::tags$feColorMatrix(
          type = "matrix",
          values = "0.367 0.729 -0.096 0 0  0.280 0.672 0.048 0 0  -0.028 0.127 0.901 0 0  0 0 0 1 0"
        )
      )
    ),

    shiny::fluidRow(
      shiny::column(
        12,
        bs4Dash::bs4Card(
          title = shiny::tagList(
            shiny::icon("universal-access"),
            " Paramètres d'Accessibilité"
          ),
          status = "info", solidHeader = TRUE, width = 12,
          shiny::fluidRow(
            shiny::column(
              4,
              shiny::p(shiny::strong("Optimisation Visuelle")),
              shinyWidgets::materialSwitch(
                ns("high_contrast"), "Mode Contraste Élevé",
                value = FALSE, status = "primary"
              ),
              shinyWidgets::materialSwitch(
                ns("daltonisme"), "Mode Daltonisme (Deutéranopie)",
                value = FALSE, status = "success"
              ),
              shiny::sliderInput(
                ns("font_size"), "Taille de la police (%)",
                min = 80, max = 150, value = 100, step = 5
              )
            ),
            shiny::column(
              4,
              shiny::p(shiny::strong("Assistance à la Navigation")),
              shinyWidgets::materialSwitch(
                ns("liens_soulignes"), "Souligner les liens",
                value = FALSE, status = "warning"
              ),
              shinyWidgets::materialSwitch(
                ns("sans_animation"), "Désactiver les animations",
                value = FALSE, status = "danger"
              ),
              shiny::p(class = "text-muted small",
                "Les réglages ci-contre s'appliquent immédiatement à toute ",
                "l'application et sont conservés pendant la session.")
            ),
            shiny::column(
              4,
              shiny::p(shiny::strong("Rapport de Conformité")),
              shiny::p(class = "text-muted small",
                "Contraste mesuré en direct sur les couleurs courantes ",
                "(seuil WCAG AA texte normal : 4,5:1)."),
              shiny::uiOutput(ns("wcag_status"))
            )
          )
        )
      )
    )
  )
}

# =============================================================================
# Mesure de contraste WCAG (luminance relative, ratio fg/bg)
# =============================================================================

.a11y_luminance <- function(hex) {
  v <- grDevices::col2rgb(hex)[, 1] / 255
  v <- ifelse(v <= 0.03928, v / 12.92, ((v + 0.055) / 1.055)^2.4)
  sum(v * c(0.2126, 0.7152, 0.0722))
}

#' Ratio de contraste WCAG entre deux couleurs hexadécimales
#' @export
a11y_ratio_contraste <- function(fg, bg) {
  l1 <- .a11y_luminance(fg)
  l2 <- .a11y_luminance(bg)
  (max(l1, l2) + 0.05) / (min(l1, l2) + 0.05)
}

#' Paires texte/fond réellement utilisées par l'application
#' @export
a11y_paires_couleurs <- function() {
  list(
    list(nom = "Texte courant",     fg = "#212529", bg = "#ffffff"),
    list(nom = "Texte secondaire",  fg = "#6c757d", bg = "#ffffff"),
    list(nom = "Bouton primaire",   fg = "#ffffff", bg = "#007bff"),
    list(nom = "Succès",            fg = "#ffffff", bg = "#28a745"),
    list(nom = "Danger",            fg = "#ffffff", bg = "#dc3545"),
    list(nom = "En-tête sombre",    fg = "#ffffff", bg = "#173340")
  )
}

# =============================================================================
# SERVEUR
# =============================================================================

#' Serveur du module Accessibilité
#' @param id Namespace
#' @param rv_global État global de session (persistance des réglages)
#' @export
mod_accessibilite_server <- function(id, rv_global = NULL) {
  shiny::moduleServer(id, function(input, output, session) {

    # JS tolérant : aucun widget ne doit planter si shinyjs/le DOM n'est pas prêt
    a11y_js <- function(code) {
      tryCatch(shinyjs::runjs(code), error = function(e) NULL)
    }
    bool_js <- function(x) if (isTRUE(x)) "true" else "false"

    enregistrer_prefs <- function() {
      if (is.null(rv_global)) return(invisible(NULL))
      tryCatch({
        rv_global$a11y_prefs <- list(
          high_contrast  = isTRUE(input$high_contrast),
          daltonisme     = isTRUE(input$daltonisme),
          font_size      = input$font_size %||% 100,
          liens_soulignes = isTRUE(input$liens_soulignes),
          sans_animation = isTRUE(input$sans_animation)
        )
      }, error = function(e) NULL)
      invisible(NULL)
    }

    # Restauration des réglages de session (reconnexion automatique)
    prefs0 <- if (!is.null(rv_global))
      tryCatch(rv_global$a11y_prefs, error = function(e) NULL) else NULL
    if (!is.null(prefs0)) {
      session$onFlushed(function() {
        shinyWidgets::updateMaterialSwitch(session, "high_contrast",
                                           value = isTRUE(prefs0$high_contrast))
        shinyWidgets::updateMaterialSwitch(session, "daltonisme",
                                           value = isTRUE(prefs0$daltonisme))
        shinyWidgets::updateMaterialSwitch(session, "liens_soulignes",
                                           value = isTRUE(prefs0$liens_soulignes))
        shinyWidgets::updateMaterialSwitch(session, "sans_animation",
                                           value = isTRUE(prefs0$sans_animation))
        shiny::updateSliderInput(session, "font_size",
                                 value = prefs0$font_size %||% 100)
      }, once = TRUE)
    }

    appliquer_filtres_a11y <- function() {
      filtres <- paste(c(
        if (isTRUE(input$high_contrast)) "contrast(1.35) saturate(1.15)",
        if (isTRUE(input$daltonisme)) "url(#daltonisme-def)"
      ), collapse = " ")
      a11y_js(sprintf(
        "var w=document.querySelector('.content-wrapper'); if(w){w.style.filter='%s';}",
        filtres))
      enregistrer_prefs()
    }
    shiny::observeEvent(input$high_contrast, appliquer_filtres_a11y())
    shiny::observeEvent(input$daltonisme, appliquer_filtres_a11y())

    shiny::observeEvent(input$font_size, {
      a11y_js(sprintf(
        "var w=document.querySelector('.content-wrapper'); if(w){w.style.fontSize='%s%%';}",
        input$font_size %||% 100))
      enregistrer_prefs()
    })

    # Style injecté dans <head> : couvre aussi les liens créés après coup
    appliquer_style <- function(id_style, actif, css) {
      a11y_js(sprintf(
        paste0(
          "var s=document.getElementById('%s');",
          "if(%s){ if(!s){ s=document.createElement('style'); s.id='%s';",
          " s.textContent=\"%s\"; document.head.appendChild(s);} }",
          "else if(s){ s.remove(); }"),
        id_style, bool_js(actif), id_style, css))
    }

    shiny::observeEvent(input$liens_soulignes, {
      appliquer_style("a11y-liens-style", input$liens_soulignes,
        "a{text-decoration:underline!important}")
      enregistrer_prefs()
    })

    shiny::observeEvent(input$sans_animation, {
      appliquer_style("a11y-noanim-style", input$sans_animation,
        "*{animation:none!important;transition:none!important}")
      enregistrer_prefs()
    })

    # ── Rapport de conformité mesuré sur la palette réelle ──────────────────
    output$wcag_status <- shiny::renderUI({
      paires <- a11y_paires_couleurs()
      lignes <- lapply(paires, function(p) {
        ratio <- a11y_ratio_contraste(p$fg, p$bg)
        ok <- ratio >= 4.5
        shiny::tags$tr(
          shiny::tags$td(p$nom),
          shiny::tags$td(sprintf("%.2f:1", ratio)),
          shiny::tags$td(
            shiny::span(
              if (ok) "Réussi" else "Insuffisant",
              class = paste0("badge ", if (ok) "bg-success" else "bg-danger")
            )
          )
        )
      })
      n_ok <- sum(vapply(paires, function(p)
        a11y_ratio_contraste(p$fg, p$bg) >= 4.5, logical(1)))
      badge_global <- if (n_ok == length(paires)) {
        shiny::span("AA (texte normal) atteint", class = "badge bg-success")
      } else {
        shiny::span(
          sprintf("AA partiel : %d/%d paires ≥ 4,5:1", n_ok, length(paires)),
          class = "badge bg-warning text-dark")
      }
      shiny::tagList(
        shiny::p("Niveau mesuré : ", badge_global),
        shiny::tags$table(
          class = "table table-sm table-striped",
          shiny::tags$thead(shiny::tags$tr(
            shiny::tags$th("Paire"), shiny::tags$th("Ratio"),
            shiny::tags$th("Seuil 4,5:1"))),
          shiny::tags$tbody(lignes)
        ),
        shiny::p(class = "text-muted small",
          "Mesure sur les couples texte/fond courants de l'interface ",
          "(AdminLTE/Bootstrap et en-têtes de rapports).")
      )
    })
  })
}
