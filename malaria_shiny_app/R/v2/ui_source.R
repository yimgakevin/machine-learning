# =============================================================================
# R/v2/ui_source.R
# Réutilise le code des interfaces de modules TEL QUEL, en remplaçant
# seulement les composants bs4Dash par leurs équivalents v2 (bridge.R).
#
# Pourquoi : les fonctions mod_*_ui() sont la source de vérité des
# identifiants d'entrées/sorties que lisent les serveurs. Les réutiliser au
# lieu de les recopier interdit toute divergence entre la présentation v2 et
# le code de calcul.
#
# Comment : à la première utilisation, le texte de la fonction est extrait du
# fichier du module, les noms de composants sont substitués, et le résultat
# est évalué dans un environnement dédié (.v2_env). Aucun fichier existant
# n'est modifié.
# =============================================================================

.v2_env <- new.env(parent = globalenv())
.v2_index <- NULL

# Correspondances composant bs4Dash → brique v2
.v2_substitutions <- c(
  "bs4Dash::bs4Card"           = "v2_card",
  "bs4Dash::bs4TabCard"        = "v2_tab_card",
  "bs4Dash::tabBox"            = "v2_tab_card",
  "bs4Dash::bs4ValueBox"       = "v2_value_box",
  "bs4Dash::bs4ValueBoxOutput" = "v2_value_box_output",
  "bs4Dash::bs4InfoBox"        = "v2_info_box",
  "bs4Dash::bs4Callout"        = "v2_callout"
)

# Emplacements d'indicateurs (kpi_box() côté serveur) → une tuile par KPI
.v2_kpi_motif         <- 'shiny::uiOutput\\(ns\\("(kpi_[A-Za-z0-9_]+)"\\)\\)'
.v2_kpi_remplacement  <- 'v2_kpi_slot(ns("\\1"))'

# Table « nom de fonction → fichier » des fonctions définies à la racine de R/
.v2_index_fonctions <- function() {
  if (!is.null(.v2_index)) return(.v2_index)
  fichiers <- list.files("R", pattern = "\\.R$", full.names = TRUE)
  noms <- lapply(fichiers, function(chemin) {
    lignes <- readLines(chemin, warn = FALSE, encoding = "UTF-8")
    sub("\\s*<-.*$", "", grep("^[[:alnum:]_.]+ <- function", lignes, value = TRUE))
  })
  .v2_index <<- stats::setNames(rep(fichiers, lengths(noms)), unlist(noms))
  .v2_index
}

# Texte d'une fonction d'interface : de sa définition à l'accolade fermante
# située seule en début de ligne.
.v2_source_fonction <- function(nom) {
  index <- .v2_index_fonctions()
  chemin <- index[[nom]]
  if (is.null(chemin)) {
    stop("Interface ", nom, " introuvable dans R/", call. = FALSE)
  }
  lignes <- readLines(chemin, warn = FALSE, encoding = "UTF-8")
  debut <- grep(paste0("^", nom, " <- function\\s*[(]"), lignes)
  if (length(debut) != 1L) {
    stop("Définition de ", nom, " ambiguë dans ", chemin, call. = FALSE)
  }
  fermeture <- which(grepl("^[}][ \t\r]*$", lignes[debut:length(lignes)]))
  if (length(fermeture) == 0L) {
    stop("Fin de ", nom, " introuvable dans ", chemin, call. = FALSE)
  }
  lignes[debut:(debut + fermeture[1] - 1L)]
}

.v2_compiler <- function(nom) {
  texte <- .v2_source_fonction(nom)
  for (ancien in names(.v2_substitutions)) {
    texte <- gsub(paste0(ancien, "\\s*(?=[(])"), .v2_substitutions[[ancien]],
                  texte, perl = TRUE)
  }
  texte <- gsub(.v2_kpi_motif, .v2_kpi_remplacement, texte, perl = TRUE)
  fonction <- eval(parse(text = texte, keep.source = FALSE), envir = .v2_env)
  # Remplace le relais éventuellement déposé par v2_enregistrer_interfaces()
  assign(nom, fonction, envir = .v2_env)
  fonction
}

#' Interface v2 d'un module : la fonction mod_*_ui() d'origine, servie avec
#' les briques v2
#' @param nom Nom de la fonction d'interface (ex. "mod_tes_ui")
v2_interface <- function(nom, ...) {
  fonction <- if (exists(nom, envir = .v2_env, inherits = FALSE)) {
    get(nom, envir = .v2_env, inherits = FALSE)
  } else {
    NULL
  }
  # Tant qu'elle n'a pas été compilée, l'entrée est un simple relais
  if (is.null(fonction) || isTRUE(attr(fonction, "v2_relais"))) {
    fonction <- .v2_compiler(nom)
  }
  fonction(...)
}

# Les interfaces compilées s'appellent entre elles via .v2_env : une interface
# qui contient celle d'un sous-module obtient donc aussi sa version v2.
v2_enregistrer_interfaces <- function() {
  noms <- grep("^mod_[A-Za-z0-9_]+_ui$", ls(globalenv()), value = TRUE)
  for (nom in noms) {
    if (!exists(nom, envir = .v2_env, inherits = FALSE)) {
      local({
        nom_local <- nom
        relais <- function(...) v2_interface(nom_local, ...)
        attr(relais, "v2_relais") <- TRUE
        assign(nom_local, relais, envir = .v2_env)
      })
    }
  }
  invisible(noms)
}

# Identifiants (attributs id) présents dans un arbre de balises. Les volets
# d'onglets reçoivent un identifiant tiré au hasard (tab-4120-1) dans les deux
# présentations : ils ne signent rien et sont écartés de la comparaison.
.v2_ids <- function(x) {
  ids <- character(0)
  parcourir <- function(e) {
    if (inherits(e, "shiny.tag")) {
      id <- e$attribs$id %||% NULL
      if (!is.null(id)) ids <<- c(ids, as.character(id))
      for (enfant in e$children) parcourir(enfant)
    } else if (is.list(e)) {
      for (enfant in e) parcourir(enfant)
    }
  }
  parcourir(x)
  sort(unique(ids[!grepl("^tab-[0-9]+-[0-9]+$", ids)]))
}

#' Vérifie qu'une interface compilée expose exactement les mêmes identifiants
#' que l'originale (les serveurs lisent ces identifiants).
#' @return TRUE si identiques, FALSE en cas d'écart, NA si l'originale n'a pas
#'   pu être construite
v2_verifier_interface <- function(nom, id = "verification") {
  originale <- tryCatch(
    get(nom, envir = globalenv())(id),
    error = function(e) {
      logger::log_warn("[v2] {nom} : interface d'origine non constructible — {conditionMessage(e)}")
      NULL
    }
  )
  if (is.null(originale)) return(NA)
  ids_original <- .v2_ids(originale)
  v2 <- tryCatch(
    v2_interface(nom, id),
    error = function(e) {
      logger::log_error("[v2] {nom} : interface v2 non constructible — {conditionMessage(e)}")
      NULL
    }
  )
  if (is.null(v2)) return(FALSE)
  ids_v2 <- .v2_ids(v2)
  if (setequal(ids_original, ids_v2)) return(TRUE)
  logger::log_warn("[v2] {nom} : identifiants différents de l'original — manquants : {paste(setdiff(ids_original, ids_v2), collapse = ', ')} ; en plus : {paste(setdiff(ids_v2, ids_original), collapse = ', ')}")
  FALSE
}
