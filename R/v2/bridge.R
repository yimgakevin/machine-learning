# =============================================================================
# R/v2/bridge.R
# Briques d'interface de la présentation v2.
#
# Elles remplacent les composants bs4Dash (AdminLTE) dans le code des modules.
# Elles acceptent les MÊMES arguments que les fonctions d'origine : le code des
# interfaces est réutilisé tel quel, seuls les noms de fonctions changent (voir
# ui_source.R). Les arguments sans équivalent ici (status, solidHeader,
# gradient, elevation…) sont ignorés.
# =============================================================================

# Largeur en douzièmes → classes de colonne. En dessous de la largeur md,
# chaque élément occupe toute la ligne.
.v2_colonnes <- function(width) {
  if (is.null(width) || !is.numeric(width) || length(width) != 1L ||
      is.na(width) || width >= 12) {
    return("col-12")
  }
  paste0("col-12 col-md-", max(1L, as.integer(width)))
}

# Les arguments non nommés sont le contenu ; les arguments nommés inconnus
# (status, solidHeader…) sont écartés.
.v2_contenu <- function(dots) {
  noms <- names(dots)
  if (is.null(noms)) return(dots)
  dots[!nzchar(noms)]
}

# Vrai si l'arbre contient une autre carte v2 : la carte englobante prend
# alors un fond gris pour que les cartes imbriquées ressortent.
.v2_a_carte_interne <- function(x) {
  if (inherits(x, "shiny.tag")) {
    classes <- paste(x$attribs$class %||% "")
    if (identical(x$name, "div") && grepl("\\bv2-card\\b", classes)) {
      return(TRUE)
    }
    return(any(vapply(x$children, .v2_a_carte_interne, logical(1))))
  }
  if (is.list(x)) {
    return(any(vapply(x, .v2_a_carte_interne, logical(1))))
  }
  FALSE
}

#' Carte — remplace bs4Dash::bs4Card
v2_card <- function(..., title = NULL, width = 6, id = NULL,
                    collapsible = FALSE, collapsed = FALSE, footer = NULL) {
  dots <- list(...)
  classes <- c(
    "v2-card",
    if (is.null(title)) "v2-card--sans-titre",
    if (isTRUE(collapsed)) "is-collapsed",
    if (.v2_a_carte_interne(dots)) "v2-card--inset"
  )
  entete <- if (!is.null(title) || isTRUE(collapsible)) {
    shiny::tags$div(
      class = "v2-card-header",
      shiny::tags$div(class = "v2-card-title", title),
      if (isTRUE(collapsible)) {
        shiny::tags$button(
          type = "button", class = "v2-card-toggle",
          `aria-label` = "Replier la carte",
          shiny::icon(if (isTRUE(collapsed)) "plus" else "minus")
        )
      }
    )
  }
  # Chaque élément du contenu devient un argument à part entière
  corps <- do.call(
    shiny::tags$div,
    c(list(class = "v2-card-body"), .v2_contenu(dots))
  )
  shiny::tags$div(
    class = .v2_colonnes(width), id = id,
    shiny::tags$div(
      class = paste(classes, collapse = " "),
      entete,
      corps,
      if (!is.null(footer)) shiny::tags$div(class = "v2-card-footer", footer)
    )
  )
}

#' Carte à onglets — remplace bs4Dash::bs4TabCard et bs4Dash::tabBox
#' Le contenu est la liste des tabPanel() du module, transmise telle quelle
#' à shiny::tabsetPanel : l'identifiant du groupe d'onglets est conservé.
v2_tab_card <- function(..., id = NULL, title = NULL, width = 6,
                        selected = NULL, footer = NULL) {
  # Un tabPanel par argument : c'est ce qu'attend shiny::tabsetPanel
  onglets <- do.call(
    shiny::tabsetPanel,
    c(list(id = id, selected = selected, type = "pills"), .v2_contenu(list(...)))
  )
  # AdminLTE posait l'identifiant <id>_box sur le conteneur de la carte :
  # certains serveurs peuvent le cibler avec shinyjs, on le conserve.
  v2_card(
    title = title, width = width, footer = footer,
    id = if (is.null(id)) NULL else paste0(id, "_box"),
    onglets
  )
}

#' Emplacement d'une tuile calculée côté serveur — remplace
#' bs4Dash::bs4ValueBoxOutput
v2_value_box_output <- function(outputId, width = 4) {
  shiny::tags$div(
    class = paste(.v2_colonnes(width), "v2-valuebox-slot"),
    shiny::uiOutput(outputId)
  )
}

#' Emplacement d'indicateurs calculés côté serveur (kpi_box(), .info-box…).
#' Une sortie peut contenir une ou plusieurs tuiles : la présentation les
#' répartit (voir shiny_v2.css). Aucune classe de colonne ici : l'emplacement
#' peut être un enfant de .row (une sortie par colonne) ou le corps d'une carte.
v2_kpi_slot <- function(id) {
  shiny::tags$div(class = "v2-kpi-slot", shiny::uiOutput(id))
}

#' Tuile statique — remplace bs4Dash::bs4ValueBox et bs4Dash::bs4InfoBox
.v2_tuile <- function(valeur, libelle, icon = NULL, color = "primary",
                      width = 4, href = NULL) {
  corps <- list(
    shiny::tags$div(class = "v2-tuile-valeur", valeur),
    shiny::tags$div(class = "v2-tuile-libelle", libelle),
    if (!is.null(icon)) shiny::tags$div(class = "v2-tuile-icone", icon)
  )
  interne <- shiny::tags$div(
    class = "v2-tuile", `data-couleur` = color %||% "primary", corps
  )
  shiny::tags$div(
    class = .v2_colonnes(width),
    if (is.null(href)) interne else shiny::tags$a(href = href, interne)
  )
}

v2_value_box <- function(value, subtitle, icon = NULL, color = "primary",
                         width = 4, href = NULL, ...) {
  .v2_tuile(value, subtitle, icon, color, width, href)
}

v2_info_box <- function(title, value, icon = NULL, color = "primary",
                        width = 4, href = NULL, ...) {
  .v2_tuile(value, title, icon, color, width, href)
}

#' Encadré d'information — remplace bs4Dash::bs4Callout
v2_callout <- function(..., title = NULL, status = "info", width = 6) {
  shiny::tags$div(
    class = .v2_colonnes(width),
    shiny::tags$div(
      class = paste("callout", paste0("callout-", status %||% "info")),
      if (!is.null(title)) shiny::tags$div(class = "callout-titre", title),
      ...
    )
  )
}
