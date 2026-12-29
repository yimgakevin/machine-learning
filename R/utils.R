# =============================================================================
# R/utils.R
# Fonctions utilitaires générales
# Malaria AI Decision System
# =============================================================================

#' Opérateur de coalescence NULL
#'
#' @param x Valeur principale
#' @param y Valeur de remplacement si x est NULL
#' @return x si non-NULL, sinon y
#' @export
`%||%` <- function(x, y) {
  if (is.null(x)) y else x
}

# ── Shim plotly::add_ribbons ─────────────────────────────────────────────────
# plotly 4.12 a retiré le formel `y` de add_ribbons : tout appel passant
# `y = c(haut, rev(bas))` échoue (« argument 3 matches multiple formal
# arguments » car `y` préfixe ymin ET ymax). On remplace add_ribbons dans le
# namespace plotly par une version tolérante qui accepte les deux formes
# (y= ou ymin=/ymax=) — les appels de l'application restent inchangés.
#
# Le shim doit être idempotent : Shiny charge R/ automatiquement (loadSupport)
# puis app.R source à nouveau R/utils.R. Sans garde, la seconde exécution
# capture le shim précédent comme « original » et add_ribbons s'appelle
# récursivement jusqu'à « évaluations trop profondément imbriquées ».
# `orig` est capturé une seule fois dans l'environnement local du shim.
if (!isTRUE(getOption("malaria.add_ribbons_shim_installed"))) {
  local({
    orig <- plotly::add_ribbons
    shim <- function(p, x = NULL, y = NULL, ymin = NULL, ymax = NULL, ...) {
      if (!is.null(y) && (is.null(ymin) || is.null(ymax))) {
        n2 <- length(y) %/% 2
        if (n2 < 1L) return(p)
        ymax_v <- y[seq_len(n2)]
        ymin_v <- rev(y[(n2 + 1L):length(y)])
        return(orig(p, x = x, ymin = ymin_v, ymax = ymax_v, ...))
      }
      orig(p, x = x, ymin = ymin, ymax = ymax, ...)
    }
    tryCatch({
      assignInNamespace("add_ribbons", shim, ns = "plotly")
      options(malaria.add_ribbons_shim_installed = TRUE)
    }, error = function(e) {
      logger::log_warn("Shim add_ribbons non appliqué : {e$message}")
    })
  })
}


#' Calcule la tendance récente des cas
#'
#' Compare les 7 derniers jours aux 7 jours précédents.
#'
#' @param df Tibble de cas avec colonne date
#' @return Liste avec label, couleur et variation
#' @export
calculer_tendance_recente <- function(df) {
  if (is.null(df) || nrow(df) == 0) {
    return(list(label = "N/A", couleur = "#7f8c8d", variation = NA))
  }
  
  dt <- suppressWarnings(as.Date(df$date))
  if (!"cas_confirmes" %in% names(df) || all(is.na(dt))) {
    return(list(label = "N/A", couleur = "#7f8c8d", variation = NA))
  }
  date_max <- max(dt, na.rm = TRUE)
  
  cas_7j <- df |>
    dplyr::filter(dt >= date_max - 7) |>
    dplyr::summarise(n = if (all(is.na(cas_confirmes))) NA_real_
                     else sum(cas_confirmes, na.rm = TRUE)) |>
    dplyr::pull(n)
  
  prev <- df[!is.na(dt) & dt >= date_max - 14 & dt < date_max - 7, , drop = FALSE]
  if (nrow(prev) == 0) {
    # Aucune observation sur la période précédente : série nouvelle (pas de
    # tendance calculable, variation NA).
    return(list(label = "Nouvelle donnée", couleur = "#2980b9", variation = NA))
  }
  cas_7j_precedent <- if (all(is.na(prev$cas_confirmes))) NA_real_
                     else sum(prev$cas_confirmes, na.rm = TRUE)
  
  if (is.na(cas_7j) || is.na(cas_7j_precedent)) {
    return(list(label = "N/A", couleur = "#7f8c8d", variation = NA))
  }
  if (cas_7j_precedent == 0) {
    return(list(label = "Nouvelle donnée", couleur = "#2980b9", variation = NA))
  }
  
  variation <- (cas_7j - cas_7j_precedent) / cas_7j_precedent * 100
  
  if (variation > 20) {
    list(
      label = paste0("↗ En hausse (+", round(variation, 1), "%)"),
      couleur = "#c0392b",
      variation = variation
    )
  } else if (variation < -20) {
    list(
      label = paste0("↘ En baisse (", round(variation, 1), "%)"),
      couleur = "#1C9950",
      variation = variation
    )
  } else {
    list(
      label = "→ Stable",
      couleur = "#7f8c8d",
      variation = variation
    )
  }
}


#' KPIs vides pour l'initialisation
#'
#' @return Liste de KPIs avec des valeurs par défaut
#' @export
kpis_vides <- function() {
  # Aucune donnée : NA explicite (jamais des zéros présentés comme réels)
  list(
    total_cas = NA_integer_,
    total_testes = NA_integer_,
    total_deces = NA_integer_,
    total_guerisons = NA_integer_,
    total_hospitalises = NA_integer_,
    tpr_moyen = NA_real_,
    pop_couverte = NA_real_,
    n_districts = NA_integer_,
    incidence_moy = NA_real_
  )
}


#' Formate un nombre avec séparateurs de milliers
#'
#' @param x Nombre
#' @param suffix Suffixe optionnel
#' @return Chaîne formatée
#' @export
fmt_nombre <- function(x, suffix = "") {
  if (is.na(x) || is.null(x)) return("N/A")
  paste0(scales::comma(x), suffix)
}


#' Formate un pourcentage
#'
#' @param x Valeur entre 0 et 1
#' @param digits Nombre de décimales
#' @return Chaîne formatée avec %
#' @export
fmt_pourcent <- function(x, digits = 1) {
  if (is.na(x) || is.null(x)) return("N/A")
  paste0(round(x * 100, digits), "%")
}


#' Détermine la couleur selon le TPR
#'
#' @param tpr Taux de positivité (0-1)
#' @return Code couleur hexadécimal
#' @export
couleur_tpr <- function(tpr) {
  if (is.na(tpr)) return("#95a5a6")
  if (tpr > 0.30) return("#c0392b")      # Critique
  if (tpr > 0.15) return("#e67e22")      # Élevé
  if (tpr > 0.05) return("#f1c40f")      # Modéré
  return("#1C9950")                       # Faible
}


#' Détermine la couleur selon le niveau de risque
#'
#' @param niveau Niveau de risque (faible, modéré, élevé, critique)
#' @return Code couleur hexadécimal
#' @export
couleur_risque <- function(niveau) {
  switch(tolower(niveau),
    "critique" = "#c0392b",
    "élevé" = "#e67e22",
    "modéré" = "#3498db",
    "faible" = "#1C9950",
    "#95a5a6"
  )
}


#' Agrège les données selon la granularité demandée
#'
#' @param df Tibble de cas
#' @param granularite "day", "week", "month", "year"
#' @return Tibble agrégé
#' @export
agreger_donnees <- function(df, granularite = "month") {
  if (is.null(df) || nrow(df) == 0) {
    return(tibble::tibble())
  }
  
  if (!granularite %in% c("day", "week", "month", "year")) {
    granularite <- "month"
  }
  # Calcul vectorise hors mutate : equivalent de l'ancien case_when a
  # conditions scalaires (deprecie dans dplyr 1.2, et source d'avertissements)
  periode <- switch(
    granularite,
    day = as.character(df$date),
    week = as.character(lubridate::floor_date(df$date, "week")),
    month = format(df$date, "%Y-%m"),
    year = format(df$date, "%Y")
  )

  df |>
    dplyr::mutate(periode = periode) |>
    dplyr::group_by(periode) |>
    dplyr::summarise(
      cas_confirmes = sum(cas_confirmes, na.rm = TRUE),
      cas_testes = sum(cas_testes, na.rm = TRUE),
      deces = sum(deces, na.rm = TRUE),
      guerisons = sum(guerisons, na.rm = TRUE),
      tpr = mean(tpr, na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::arrange(periode)
}


#' Calcule les statistiques descriptives d'une variable
#'
#' @param x Vecteur numérique
#' @return Liste de statistiques
#' @export
stats_desc <- function(x) {
  if (length(x) == 0 || all(is.na(x))) {
    return(list(
      n = 0, moyenne = NA, mediane = NA, ecart_type = NA,
      min = NA, max = NA, q25 = NA, q75 = NA
    ))
  }
  
  list(
    n = length(na.omit(x)),
    moyenne = mean(x, na.rm = TRUE),
    mediane = median(x, na.rm = TRUE),
    ecart_type = sd(x, na.rm = TRUE),
    min = min(x, na.rm = TRUE),
    max = max(x, na.rm = TRUE),
    q25 = quantile(x, 0.25, na.rm = TRUE),
    q75 = quantile(x, 0.75, na.rm = TRUE)
  )
}


#' Test de normalité de Shapiro-Wilk (avec gestion des grands échantillons)
#'
#' @param x Vecteur numérique
#' @return Liste avec statistique, p-value et interprétation
#' @export
test_normalite <- function(x) {
  x_clean <- na.omit(x)
  
  if (length(x_clean) < 3) {
    return(list(statistique = NA, p_value = NA, normal = NA, message = "Échantillon trop petit"))
  }
  
  # Shapiro-Wilk limité à 5000 observations
  if (length(x_clean) > 5000) {
    x_clean <- sample(x_clean, 5000)
    message <- "Test sur sous-échantillon (n=5000)"
  } else {
    message <- NULL
  }
  
  test <- shapiro.test(x_clean)
  
  list(
    statistique = test$statistic,
    p_value = test$p.value,
    normal = test$p.value > 0.05,
    message = message
  )
}


#' Crée une palette de couleurs pour les cartes
#'
#' @param n Nombre de couleurs
#' @param type Type de palette ("sequential", "diverging", "qualitative")
#' @return Vecteur de couleurs
#' @export
palette_carte <- function(n = 5, type = "sequential") {
  if (type == "sequential") {
    RColorBrewer::brewer.pal(min(n, 9), "YlOrRd")
  } else if (type == "diverging") {
    RColorBrewer::brewer.pal(min(n, 11), "RdYlGn")
  } else {
    RColorBrewer::brewer.pal(min(n, 12), "Set3")
  }
}


#' Génère un rapport textuel de synthèse
#'
#' @param df Tibble de cas
#' @param alertes Tibble d'alertes
#' @return Chaîne de texte formatée
#' @export
generer_synthese_texte <- function(df, alertes) {
  if (is.null(df) || nrow(df) == 0) {
    return("Aucune donnée disponible pour la période sélectionnée.")
  }
  
  somme_col <- function(nm) {
    if (!nm %in% names(df)) return(NA_real_)
    x <- suppressWarnings(as.numeric(df[[nm]]))
    if (length(x) == 0 || all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
  }
  moy_col <- function(nm) {
    if (!nm %in% names(df)) return(NA_real_)
    x <- suppressWarnings(as.numeric(df[[nm]]))
    if (length(x) == 0 || all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
  }
  k <- list(
    total_cas = somme_col("cas_confirmes"),
    total_deces = somme_col("deces"),
    tpr_moyen = moy_col("tpr"),
    n_districts = if ("district_id" %in% names(df))
      dplyr::n_distinct(df$district_id) else NA_integer_
  )
  
  n_alertes <- if (!is.null(alertes)) nrow(alertes) else 0L
  districts_txt <- if (is.na(k$n_districts)) "un nombre indéterminé de" else
    as.character(k$n_districts)
  alerte_txt <- if (n_alertes > 0) {
    paste(n_alertes, "districts sont actuellement en alerte.")
  } else {
    "Aucun district en alerte."
  }
  
  glue::glue(
    "Sur la période analysée, {fmt_nombre(k$total_cas)} cas de paludisme ont été confirmés ",
    "dans {districts_txt} districts, avec un taux de positivité moyen de {fmt_pourcent(k$tpr_moyen)}. ",
    "{fmt_nombre(k$total_deces)} décès ont été enregistrés. ",
    "{alerte_txt}"
  )
}


#' Exporte un dataframe vers Excel avec mise en forme
#'
#' @param df Dataframe à exporter
#' @param file Chemin du fichier de sortie
#' @param sheet_name Nom de la feuille
#' @export
exporter_excel <- function(df, file, sheet_name = "Données") {
  wb <- openxlsx::createWorkbook()
  openxlsx::addWorksheet(wb, sheet_name)
  openxlsx::writeData(wb, sheet_name, df)
  
  # Style d'en-tête
  header_style <- openxlsx::createStyle(
    fontColour = "#ffffff",
    fgFill = "#c0392b",
    halign = "center",
    textDecoration = "bold"
  )
  openxlsx::addStyle(wb, sheet_name, header_style, rows = 1, cols = 1:ncol(df))
  
  # Ajuster les largeurs
  openxlsx::setColWidths(wb, sheet_name, cols = 1:ncol(df), widths = "auto")
  
  openxlsx::saveWorkbook(wb, file, overwrite = TRUE)
  logger::log_info("Export Excel : {file}")
}


#' Crée un résumé exécutif automatique
#'
#' @param df Tibble de cas
#' @param date_debut Date de début de la période
#' @param date_fin Date de fin de la période
#' @return Objet HTML pour shiny
#' @export
resume_executif <- function(df, date_debut, date_fin) {
  if (is.null(df) || nrow(df) == 0) {
    return(shiny::p("Aucune donnée disponible."))
  }
  
  # Calculs — NA si colonne absente ou entièrement vide (jamais 0 inventé)
  somme_col <- function(nm) {
    if (!nm %in% names(df)) return(NA_real_)
    x <- suppressWarnings(as.numeric(df[[nm]]))
    if (length(x) == 0 || all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
  }
  moy_col <- function(nm) {
    if (!nm %in% names(df)) return(NA_real_)
    x <- suppressWarnings(as.numeric(df[[nm]]))
    if (length(x) == 0 || all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
  }
  total_cas <- somme_col("cas_confirmes")
  total_deces <- somme_col("deces")
  tpr <- moy_col("tpr")
  cfr <- if (!is.na(total_cas) && total_cas > 0 && !is.na(total_deces))
    total_deces / total_cas else NA_real_
  n_districts <- if ("district_id" %in% names(df))
    dplyr::n_distinct(df$district_id) else NA_integer_
  
  # Top 3 districts
  col_d <- if ("district_nom" %in% names(df)) "district_nom"
           else if ("district_id" %in% names(df)) "district_id" else NA_character_
  top_districts <- if (!is.na(col_d)) {
    df |>
      dplyr::group_by(.dist = .data[[col_d]]) |>
      dplyr::summarise(
        cas = if (all(is.na(cas_confirmes))) NA_real_
              else sum(cas_confirmes, na.rm = TRUE),
        .groups = "drop") |>
      dplyr::filter(!is.na(cas)) |>
      dplyr::arrange(dplyr::desc(cas)) |>
      dplyr::slice_head(n = 3)
  } else NULL
  
  shiny::tagList(
    shiny::h4("Résumé exécutif"),
    shiny::p(
      shiny::strong("Période : "),
      format(date_debut, "%d/%m/%Y"), " - ", format(date_fin, "%d/%m/%Y")
    ),
    shiny::tags$ul(
      shiny::tags$li(fmt_nombre(total_cas), " cas confirmés"),
      shiny::tags$li(fmt_nombre(total_deces), " décès (CFR : ", fmt_pourcent(cfr), ")"),
      shiny::tags$li("TPR moyen : ", fmt_pourcent(tpr)),
      shiny::tags$li(if (is.na(n_districts)) "N/D" else n_districts,
                     " districts concernés")
    ),
    shiny::p(shiny::strong("Districts les plus touchés :")),
    if (!is.null(top_districts) && nrow(top_districts) > 0)
      shiny::tags$ol(
        lapply(seq_len(nrow(top_districts)), function(i) {
          shiny::tags$li(
            top_districts$.dist[i], 
            " (", fmt_nombre(top_districts$cas[i]), " cas)"
          )
        })
      ) else shiny::p(class = "text-muted",
                      "Aucune valeur de cas confirmés renseignée par district.")
  )
}


#' Fonction d'aide pour obtenir le chemin système de l'app
#'
#' @param ... Chemins à ajouter
#' @return Chemin complet
#' @export
app_sys <- function(...) {
  system.file(..., package = "malariaAISystem")
}

#' Sanitizer UTF-8 pour les résultats renvoyés par les workers future
#'
#' Les chaînes produites dans un worker (future_promise) peuvent arriver
#' avec un encodage corrompu sous Windows (locale) — sans sanitization,
#' la sérialisation vers le navigateur échoue avec
# « input string 1 is invalid UTF-8 ». Applique enc2utf8 récursivement.
#'
#' @param x Objet R quelconque (character, data.frame, list)
#' @return Le même objet avec toutes les chaînes en UTF-8 valide
#' @export
res_utf8 <- function(x) {
  if (is.character(x)) {
    enc2utf8(x)
  } else if (is.data.frame(x)) {
    for (nm in names(x)) {
      if (is.character(x[[nm]])) x[[nm]] <- enc2utf8(x[[nm]])
    }
    rn <- tryCatch(rownames(x), error = function(e) NULL)
    if (!is.null(rn)) rownames(x) <- enc2utf8(rn)
    x
  } else if (is.list(x)) {
    if (!is.null(names(x))) names(x) <- enc2utf8(names(x))
    lapply(x, res_utf8)
  } else x
}

#' Enveloppe un callback de promise pour capturer toute erreur
#'
#' Une erreur non interceptée dans un callback promises::then() (onFulfilled /
#' onRejected) n'est PAS gérée par le système d'erreurs des observers Shiny :
#' elle remonte comme rejet de promise non traité et FERME LA SESSION
#' (websocket fermé, code 1000). Ce wrapper capture et journalise.
#'
#' @param f Fonction callback (reçoit le résultat de la promise)
#' @return Fonction équivalente avec capture d'erreur intégrée
#' @export
promises_sans_risque <- function(f) {
  force(f)
  function(...) {
    tryCatch(f(...), error = function(e) {
      logger::log_error("[PROMISE] callback : {conditionMessage(e)}")
      invisible(NULL)
    })
  }
}

#' Lance un calcul asynchrone dans un environnement isolé
#'
#' `promises::future_promise()` s'appuie sur `future::resolved()` qui interroge
#' les connexions PSOCK via `base::socketSelect()` : sur Windows, chaque
#' interrogation bloque le thread principal ~200 ms, ce qui fige l'interface
#' Shiny pendant toute la durée d'un calcul (les autres onglets ne répondent
#' plus). Ce wrapper résout les globales dans `envir`, les place dans un petit
#' environnement isolé (parent `baseenv()`) et exécute le calcul dans un daemon
#' `mirai`, dont la résolution de promesse est non bloquante.
#' Les fonctions définies dans un environnement local sont clonées pour pointer
#' vers cet environnement isolé (leurs variables libres y sont déjà résolues).
#'
#' @param expr Expression à évaluer (capturée si `substitute = TRUE`)
#' @param envir Environnement de résolution des globales
#' @param ... Réservé pour compatibilité (ignoré)
#' @param substitute Capturer `expr` (NSE)
#' @param queue Réservé pour compatibilité (ignoré)
#' @param seed Utiliser une graine aléatoire fixée dans le worker
#' @param packages Packages supplémentaires à charger dans le worker
#' @return Objet promise
#' @export
future_promise_isole <- function(expr = NULL, envir = parent.frame(), ...,
                                 substitute = TRUE,
                                 queue = NULL,
                                 seed = FALSE, packages = NULL) {
  if (substitute) expr <- substitute(expr)

  # Résolution rapide des globales : `method = "ordered"` évite le parcours
  # DFS de codetools (plusieurs secondes sur les gros pipelines), et
  # `mustExist = FALSE` ignore les noms de colonnes du data masking dplyr.
  # Seules les valeurs trouvées hors base/packages sont transférées.
  resolution <- tryCatch({
    g <- globals::globalsOf(
      expr, envir = envir, substitute = FALSE,
      method = "ordered", mustExist = FALSE,
      recursive = TRUE, unlist = TRUE, locals = TRUE,
      dotdotdot = "return"
    )
    w <- attr(g, "where")
    garder <- vapply(seq_along(g), function(i) {
      e <- w[[i]]
      if (is.null(e) || identical(e, baseenv()) || identical(e, emptyenv())) {
        return(FALSE)
      }
      if (isNamespace(e)) return(FALSE)
      !startsWith(environmentName(e), "package:")
    }, logical(1))
    pkgs_w <- vapply(w, function(e) {
      if (is.null(e)) return("")
      nm <- environmentName(e)
      if (startsWith(nm, "package:")) sub("^package:", "", nm) else ""
    }, character(1))
    noms_g <- names(g)[garder]
    vals_g <- lapply(which(garder), function(i) g[[i]])
    names(vals_g) <- noms_g
    list(globals = vals_g, packages = unique(pkgs_w[nzchar(pkgs_w)]))
  }, error = function(e) NULL)

  if (is.null(resolution)) {
    # Repli robuste (expression exotique) : résolution standard future.
    gp <- future::getGlobalsAndPackages(expr, envir = envir)
    vals_g <- lapply(seq_along(gp$globals), function(i) gp$globals[[i]])
    names(vals_g) <- names(gp$globals)
    resolution <- list(globals = vals_g, packages = gp$packages)
  }

  globs <- resolution$globals
  # Parent = globalenv() : au worker, cet environnement pointe vers le
  # globalenv du worker dont la search path contient les packages chargés
  # par mirai (library()) — indispensable pour les fonctions de utils/stats.
  iso <- new.env(parent = globalenv())
  noms <- names(globs)
  for (i in seq_along(noms)) {
    val <- globs[[i]]
    if (is.function(val)) {
      e <- environment(val)
      if (!is.null(e) &&
          !identical(e, baseenv()) && !identical(e, emptyenv()) &&
          !isNamespace(e)) {
        # Clone : la fonction pointe vers l'environnement isolé au lieu de
        # l'environnement du module ou du globalenv (sinon les helpers
        # appelés dans le worker ne seraient pas résolus : globalenv du
        # worker vide, ou module sérialisé en entier).
        f_clone <- val
        environment(f_clone) <- iso
        val <- f_clone
      }
    }
    assign(noms[i], val, envir = iso)
  }
  pkgs <- unique(c(resolution$packages, packages))

  # Les daemons sont normalement démarrés par run_app() ; démarrage paresseux
  # de secours pour les tests ou appels hors application.
  if (!mirai::daemons_set()) {
    mirai::daemons(2L)
  }

  seed_val <- if (isTRUE(seed)) sample.int(.Machine$integer.max, 1L) else NULL

  m <- mirai::mirai(
    {
      if (!is.null(seed_val)) set.seed(seed_val)
      if (length(pkgs_load) > 0L) {
        for (pkg_nm in pkgs_load) {
          suppressPackageStartupMessages(
            suppressWarnings(library(pkg_nm, character.only = TRUE))
          )
        }
      }
      (function() eval(expr_call, envir = iso_env))()
    },
    expr_call = expr,
    iso_env = iso,
    pkgs_load = pkgs,
    seed_val = seed_val
  )
  promises::as.promise(m)
}


#' Cartouche KPI universelle — signature identique à bs4ValueBox
#'
#' Remplace bs4ValueBox dont les valeurs ne sont pas délivrées au client
#' après un re-rendu (constat navigateur : sortie vide malgré un calcul
#' correct côté serveur). Passer les MÊMES arguments ne change rien d'autre.
#'
#' @param value Valeur affichée (nombre ou chaîne)
#' @param subtitle Libellé du KPI
#' @param icon Objet shiny::icon(...)
#' @param color Couleur bs4 : primary, danger, warning, success, info
#' @param width Ignoré (layout géré par les colonnes)
#' @return Tag HTML autonome
#' @export
kpi_box <- function(value, subtitle,
                    icon = shiny::icon("chart-line"),
                    color = "primary", width = NULL, href = NULL) {
  col <- switch(color %||% "primary",
    danger = "danger", warning = "warning", success = "success",
    info = "info", "primary")
  val_txt <- if (is.null(value) || length(value) == 0 || all(is.na(value))) {
    "N/D"
  } else {
    paste(value, collapse = ", ")
  }
  contenu <- shiny::div(
    class = paste0("alert alert-", col, " d-flex align-items-center"),
    style = "padding: .6rem .8rem; margin-bottom: .5rem;",
    icon,
    shiny::div(
      shiny::span(class = "h5 mb-0 d-block", shiny::strong(val_txt)),
      shiny::tags$small(class = "text-muted", subtitle)
    )
  )
  if (!is.null(href)) shiny::tags$a(href = href, contenu) else contenu
}

# ── Compteurs d'observabilité (sessions, erreurs interceptées, workers) ──
# Alimentés par sans_erreur() et les handlers async ; lus par l'onglet Admin.
.compteurs_app <- new.env(parent = emptyenv())

compteur_incrementer <- function(nom, delta = 1L) {
  courant <- .compteurs_app[[nom]] %||% 0L
  .compteurs_app[[nom]] <- courant + as.integer(delta)
  invisible(.compteurs_app[[nom]])
}

compteur_erreur <- function(contexte = "erreur") {
  compteur_incrementer("erreurs")
  compteur_incrementer(paste0("err_", contexte))
  invisible(NULL)
}

compteurs_snapshot <- function() {
  as.list(.compteurs_app)
}

# ── Journal de sécurité en mémoire (processus, non persisté) ────────────────
# Alimenté par journaliser_securite() (connexions, refus, créations…) et lu
# par l'onglet Admin. Aucune écriture en base : mémoire du processus
# uniquement, comme les compteurs ci-dessus (plafond 200 événements).
.journal_securite_app <- new.env(parent = emptyenv())
.journal_securite_app$evenements <- list()

journal_securite_ajouter <- function(utilisateur, action, details = "",
                                     niveau = "INFO") {
  ev <- list(
    horodatage = Sys.time(),
    utilisateur = as.character(utilisateur %||% "?")[1],
    action = as.character(action %||% "")[1],
    details = as.character(details %||% "")[1],
    niveau = as.character(niveau %||% "INFO")[1]
  )
  lst <- c(.journal_securite_app$evenements, list(ev))
  if (length(lst) > 200) lst <- utils::tail(lst, 200)
  .journal_securite_app$evenements <- lst
  invisible(ev)
}

# Les libellés accentués sont posés en chaînes : identifiants ASCII uniquement.
journal_securite_snapshot <- function() {
  vide <- data.frame(
    Horodatage = as.POSIXct(character(0)), Utilisateur = character(0),
    Action = character(0), "Détails" = character(0), Niveau = character(0),
    stringsAsFactors = FALSE, check.names = FALSE)
  lst <- .journal_securite_app$evenements %||% list()
  if (!length(lst)) return(vide)
  do.call(rbind, lapply(lst, function(e) data.frame(
    Horodatage = e$horodatage, Utilisateur = e$utilisateur,
    Action = e$action, "Détails" = e$details, Niveau = e$niveau,
    stringsAsFactors = FALSE, check.names = FALSE)))
}

#' Vérifie côté serveur que le rôle courant autorise un module (et un droit)
#'
#' Le masquage de la sidebar n'est que cosmétique : les serveurs sont montés
#' pour toutes les sessions. Les handlers sensibles (import en base, console R,
#' agent IA, admin) doivent donc revérifier le droit ici.
#' @param rv_global État global de l'application
#' @param module_id Identifiant du module (sidebar)
#' @param flag Droit requis dans `user$permissions` (ex. "can_import"), ou NULL
#' @return TRUE si le module (et le droit) sont autorisés pour le rôle courant
#' @export
verifier_droits <- function(rv_global, module_id, flag = NULL) {
  user <- tryCatch(rv_global$user, error = function(e) NULL)
  if (is.null(user)) return(FALSE)
  mods <- user$permissions$modules %||% character(0)
  if (!module_id %in% mods) return(FALSE)
  if (!is.null(flag)) return(isTRUE(user$permissions[[flag]]))
  TRUE
}

# ── Cookie de mémorisation HttpOnly (endpoint compagnon httpuv) ───────────
# Le jeton de reconnexion est posé par le serveur (Set-Cookie HttpOnly via
# un petit endpoint POST intercepte avant le handler Shiny), jamais en JS :
# illisible par le JS, envoyé automatiquement par le navigateur, et relu
# côté serveur dans l'en-tête Cookie de la session (cookie_depuis_requete).
cookie_depuis_requete <- function(req, nom) {
  hdr <- tryCatch(req$HTTP_COOKIE %||% "", error = function(e) "")
  if (!nzchar(hdr)) return(NULL)
  motif <- paste0("(?:^|;\\s*)", nom, "=([^;]+)")
  m <- regmatches(hdr, regexpr(motif, hdr))
  if (!length(m) || !nzchar(m)) return(NULL)
  sub(".*=", "", m)
}

cookie_endpoint <- function(req, nom_cookie) {
  raw <- ""
  inp <- req$rook.input
  if (!is.null(inp)) {
    raw <- tryCatch(paste(inp$read_lines(), collapse = "\n"),
                    error = function(e) "")
  }
  # Repli query string : le mode runApp("app.R") rejette les POST avant le
  # handler (400 httpuv générique) alors que les GET passent.
  if (!nzchar(raw)) raw <- req$QUERY_STRING %||% ""
  parametre <- function(nm) {
    m <- regmatches(raw, regexpr(paste0("(?:^|[?&])", nm, "=([^&]*)"), raw))
    if (!length(m) || !nzchar(m)) return("")
    utils::URLdecode(sub("^[^=]*=", "", m))
  }
  token <- parametre("token")
  maxage <- suppressWarnings(as.integer(parametre("maxage")))
  if (is.na(maxage) || maxage < 0L) maxage <- 0L
  if (maxage > 0L && !grepl("^[A-Za-z0-9_\\-]{16,128}$", token)) {
    return(list(status = 400L,
                headers = list("Content-Type" = "text/plain"),
                body = "jeton invalide"))
  }
  scheme <- tolower(req$rook.url_scheme %||% req$HTTP_X_FORWARDED_PROTO %||% "http")
  secure <- if (identical(scheme, "https")) "; Secure" else ""
  hdr <- sprintf("%s=%s; Path=/; Max-Age=%d; SameSite=Lax%s; HttpOnly",
                 nom_cookie, token, maxage, secure)
  list(status = 204L,
       headers = list("Set-Cookie" = hdr, "Content-Length" = "0"),
       body = "")
}

#' Enveloppe le handler HTTP d'une shinyApp pour servir l'endpoint cookie
#' @param app Objet shinyApp
#' @param nom_cookie Nom du cookie de mémorisation
#' @export
wrap_cookie_app <- function(app, nom_cookie) {
  handler_orig <- app$httpHandler
  if (!is.function(handler_orig)) return(app)
  app$httpHandler <- function(req) {
    if (identical(req$PATH_INFO, "/__mala_remember")) {
      return(tryCatch(
        cookie_endpoint(req, nom_cookie),
        error = function(e) list(status = 400L,
                                 headers = list("Content-Type" = "text/plain"),
                                 body = "requête invalide")))
    }
    handler_orig(req)
  }
  app
}

# ── Composants design partagés (patron commun des modules) ────────────────
#' Carte de module standard
#' @param title Titre de la carte
#' @param status Couleur bs4 du bandeau
#' @param solidHeader Bandeau plein ou non
#' @param width Largeur (12 = pleine colonne)
#' @param ... Arguments transmis à bs4Dash::bs4Card()
#' @export
carte_module <- function(title, status = "primary", solidHeader = TRUE,
                         width = 12, ...) {
  bs4Dash::bs4Card(title = title, status = status,
                   solidHeader = solidHeader, width = width, ...)
}

#' Bloc « Lecture » : interprétation factuelle sous un résultat
#' @param ... Contenu textuel (ou tags)
#' @export
bloc_lecture <- function(...) {
  shiny::div(class = "alert alert-info mt-2",
             shiny::strong("Lecture : "), ...)
}

#' Placeholder avant premier calcul
#' @param message Message affiché
#' @export
placeholder_resultat <- function(
  message = "Lancez le calcul avec les paramètres ci-dessus.") {
  shiny::div(class = "alert alert-info",
             shiny::icon("calculator"), " ", message)
}

#' Exécute une action en isolant l'erreur qu'elle pourrait lever
#'
#' Lancée par Rscript (session non interactive), l'application ferme la
#' session Shiny dès qu'une erreur ressort d'un observateur : Shiny ferme le
#' websocket, la page se recharge et l'utilisateur perd son contexte. Les
#' gestionnaires d'événements passent donc par ici — une erreur est
#' journalisée et signalée à l'utilisateur, pas propagée.
#'
#' @param action Fonction sans argument
#' @param session Session Shiny (message à l'utilisateur ; NULL pour ne faire
#'   que journaliser)
#' @param titre Titre du message en cas d'erreur
#' @param message Texte à afficher en cas d'erreur (par défaut, le message de
#'   l'erreur ; donner un texte neutre quand il ne doit rien révéler)
#' @param contexte Préfixe du message de journal
#' @return Le résultat de `action()`, ou NULL en cas d'erreur
#' @export
sans_erreur <- function(action, session = NULL, titre = "Opération impossible",
                        message = NULL, contexte = "erreur") {
  # `req()` et `validate()` signalent une condition « silencieuse » que Shiny
  # sait rendre lui-même dans l'interface. On la capture sans la traiter, puis
  # on la relance HORS du tryCatch : un `stop(e)` dans un gestionnaire serait
  # rattrapé par le gestionnaire `error` du même bloc et deviendrait une
  # alerte d'erreur au lieu d'un simple message de validation.
  resultat <- tryCatch(
    list(valeur = action()),
    shiny.silent.error = function(e) list(silencieuse = e),
    error = function(e) {
      compteur_erreur(contexte)
      logger::log_error("{contexte} : {conditionMessage(e)}")
      if (!is.null(session)) {
        texte <- message %||% paste0(
          "L'opération n'a pas abouti : ", conditionMessage(e))
        tryCatch(
          shinyWidgets::sendSweetAlert(session, title = titre, text = texte,
                                       type = "error"),
          error = function(e2) NULL
        )
      }
      list(valeur = NULL)
    }
  )
  if (!is.null(resultat$silencieuse)) stop(resultat$silencieuse)
  # Un observateur Shiny qui retourne une promesse maintient la session
  # « occupée » (busyCount) jusqu'à sa résolution : `flushOutput()` est alors
  # bloqué et AUCUNE sortie (y compris l'UI déjà prête) n'est envoyée au
  # client pendant toute la durée du calcul asynchrone. Les observateurs
  # retournent toujours NULL ; le résultat async est consommé par le `.then()`.
  if (promises::is.promise(resultat$valeur)) return(invisible(NULL))
  resultat$valeur
}


# =============================================================================
# Échappement HTML pour valeurs dynamiques insérées dans du HTML brut
# =============================================================================
# Utilisé pour les popups/légendes Leaflet et les cartes KPI : toute valeur
# issue des données importées, d'un champ de saisie ou d'un paramètre doit
# être échappée avant concaténation dans du HTML (protection XSS stockée).
# Une chaîne vide remplace NULL et NA.

#' Échappe une ou plusieurs valeurs pour insertion dans du HTML brut
#' @param x Vecteur (caractère, numérique, facteur...)
#' @return Vecteur caractère échappé
#' @noRd
echapper_html <- function(x) {
  if (is.null(x) || length(x) == 0L) return("")
  x <- as.character(x)
  x[is.na(x)] <- ""
  as.character(htmltools::htmlEscape(x))
}

# =============================================================================
# Garde-fou d'exécution de code R (console R et code généré par l'agent IA)
# =============================================================================
# R n'offre pas de bac à sable en mémoire : un environnement dont le parent
# est baseenv() laisse malgré tout accessibles system(), unlink(), source(),
# globalenv(), et l'opérateur :: permet d'atteindre n'importe quel package
# installé. On combine donc quatre couches :
#   1. un contrôle statique de l'AST avant exécution (.verifier_code_r) :
#      fonctions interdites, packages non autorisés, opérateur ::: refusé ;
#   2. des fonctions leurres dans l'environnement d'exécution ;
#   3. une library()/require() restreinte aux packages autorisés, qui expose
#      leurs exports dans l'environnement sans toucher à la search path ;
#   4. un cat() restreint qui refuse d'écrire dans un fichier.

.R_PACKAGES_AUTORISES <- c(
  "base", "stats", "utils", "grDevices", "graphics",
  "dplyr", "tidyr", "ggplot2", "stringr", "forcats", "lubridate",
  "purrr", "tibble", "readr", "scales", "MASS", "zoo", "survival",
  "forecast", "data.table", "classInt", "RColorBrewer"
)

.R_FONCTIONS_INTERDITES <- c(
  # Processus / interaction système
  "system", "system2", "shell", "shell.exec", "pipe", "fifo",
  "quit", "q", "browseURL", "browseEnv", "browseVignettes", "help.start",
  "install.packages", "update.packages", "download.packages",
  "file.choose", "choose.files", "choose.dir",
  # Accès disque / lecture-écriture de fichiers
  "file", "file.access", "file.exists", "file.info", "file.show",
  "file.remove", "file.create", "file.rename", "file.copy", "file.append",
  "file.symlink", "file.link", "file.truncate", "files", "list.files",
  "list.dirs", "dir", "dir.create", "setwd", "Sys.glob", "Sys.setFileTime",
  "Sys.chmod", "Sys.umask", "normalizePath", "path.expand", "shortPathName",
  "unlink", "gzfile", "bzfile", "xzfile", "unzip", "untar", "zip", "tar",
  "readRenviron", "scan", "readLines", "read.csv", "read.csv2",
  "read.delim", "read.delim2", "read.DIF", "read.table", "read.fwf",
  "read.fortran", "readBin", "readChar", "readClipboard", "writeClipboard",
  "readRDS", "load", "save", "save.image", "savehistory", "loadhistory",
  "loadRconsole", "write", "writeLines", "write.table", "write.csv",
  "write.csv2", "writeBin", "writeChar", "sink", "capture.output",
  "dput", "dump", "sourceCpp",
  # Packages exposés : lecture/écriture de fichiers (readr, data.table,
  # utils, stats, MASS, zoo, ggplot2)
  "download.file", "url.show", "curlGetHeaders", "make.socket",
  "close.socket", "read.socket", "write.socket", "socketConnection",
  "socketAccept", "serverSocket",
  "read_csv", "read_csv_chunked", "read_csv2", "read_csv2_chunked",
  "read_delim", "read_delim_chunked", "read_file", "read_file_raw",
  "read_fwf", "read_lines", "read_lines_chunked", "read_lines_raw",
  "read_lines_raw_chunked", "read_log", "read_rds", "read_table",
  "read_tsv", "read_tsv_chunked", "read_builtin", "readr_example",
  "datasource", "write_csv", "write_csv2", "write_delim", "write_file",
  "write_excel_csv", "write_excel_csv2", "write_lines", "write_rds",
  "write_tsv", "fread", "fwrite", "ggsave", "write.matrix",
  "write.ftable", "read.ftable", "read.zoo", "write.zoo",
  "read.csv.zoo", "read.csv2.zoo", "read.delim.zoo", "read.delim2.zoo",
  "read.table.zoo",
  # Écriture ou évaluation indirecte via utils (Sweave, prompts, squelettes)
  "package.skeleton", "prompt", "promptPackage", "promptImport",
  "promptData", "promptClass", "promptMethods", "Sweave", "Stangle",
  "RweaveLatex", "Rtangle", "RweaveEvalWithOpt", "RweaveLatexWritedoc",
  "RtangleWritedoc", "edit", "fix", "page",
  # Périphériques graphiques (écriture de fichiers PNG/PDF/SVG...)
  "png", "jpeg", "jpg", "tiff", "bmp", "svg", "pdf", "postscript",
  "cairo_pdf", "cairo_ps", "xfig", "pictex", "wmf", "emf", "win.metafile",
  "savePlot", "dev.off", "dev.new", "dev.copy", "dev.copy2pdf",
  "dev.copy2eps", "dev.print", "dev.set", "dev2bitmap", "bitmap",
  "embedFonts", "X11", "x11", "quartz", "quartz.save", "windows",
  "win.graph",
  # Réflexion / évaluation / namespaces
  "source", "sys.source", "eval", "evalq", "eval.parent", "parse",
  "str2lang", "str2expression", "get", "get0", "mget", "getFromNamespace",
  "getNamespace", "asNamespace", "loadNamespace", "attachNamespace",
  "requireNamespace", "do.call", "match.fun", "call", "as.call", "exec",
  "auto_browse", "dyn.load", "getNativeSymbolInfo", "getLoadedDLLs",
  "getDLLRegisteredRoutines",
  "globalenv", "baseenv", "emptyenv", "parent.env", "topenv",
  "sys.frames", "sys.calls", "sys.function", "sys.parent", "sys.parents",
  "parent.frame", "environment", "attach", "detach", "as.environment",
  ".Internal", ".Primitive", ".Call", ".C", ".External", ".External2",
  "trace", "untrace", "debug", "debugonce", "browser",
  # Bases de données (dplyr exposé)
  "dbConnect", "dbDisconnect", "dbSendQuery", "dbGetQuery", "dbExecute",
  "dbWriteTable", "dbReadTable", "dbRemoveTable", "dbCreateTable",
  "dbAppendTable", "dbSendStatement", "dbListTables", "dbExistsTable",
  "db_save_query", "db_write_table",
  # Environnement / secrets
  "Sys.getenv", "Sys.setenv", "Sys.unsetenv"
)

#' Installe des leurres pour les fonctions interdites dans un environnement
#' @noRd
.bloquer_fonctions_env <- function(env) {
  for (nom in .R_FONCTIONS_INTERDITES) {
    local({
      n <- nom
      assign(n, function(...) {
        stop("Fonction non autorisée dans cet environnement : ", n,
             call. = FALSE)
      }, envir = env)
    })
  }
  invisible(env)
}

#' Expose les exports d'un package autorisé dans un environnement sandbox
#' (sans les fonctions interdites)
#' @noRd
.exposer_exports_sandbox <- function(env, pkg) {
  pkg <- as.character(pkg)[1]
  if (is.na(pkg) || !nzchar(pkg) || !pkg %in% .R_PACKAGES_AUTORISES) {
    stop("Package non autorisé dans cet environnement : ", pkg, call. = FALSE)
  }
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop("Package non installé : ", pkg, call. = FALSE)
  }
  ns_pkg <- asNamespace(pkg)
  for (fn in getNamespaceExports(ns_pkg)) {
    if (fn %in% .R_FONCTIONS_INTERDITES) next
    if (!exists(fn, envir = env, inherits = FALSE)) {
      assign(fn, get(fn, envir = ns_pkg), envir = env)
    }
  }
  invisible(pkg)
}

#' Remplace library()/require() dans un sandbox par une version qui expose
#' les exports dans `env` au lieu de modifier la search path globale
#' @noRd
.installer_bibliotheque_sandbox <- function(env) {
  assign("library", function(package, ..., character.only = FALSE) {
    expr <- substitute(package)
    pkg <- if (isTRUE(character.only)) as.character(eval(expr, parent.frame()))
           else if (is.character(expr)) expr else deparse(expr)
    .exposer_exports_sandbox(env, pkg)
    invisible(pkg)
  }, envir = env)
  assign("require", function(package, ..., character.only = FALSE) {
    expr <- substitute(package)
    pkg <- if (isTRUE(character.only)) as.character(eval(expr, parent.frame()))
           else if (is.character(expr)) expr else deparse(expr)
    tryCatch({
      .exposer_exports_sandbox(env, pkg)
      TRUE
    }, error = function(e) FALSE)
  }, envir = env)
  invisible(env)
}

#' Prépare un environnement d'exécution R restreint
#' @noRd
.preparer_env_sandbox <- function(env) {
  .bloquer_fonctions_env(env)
  .installer_bibliotheque_sandbox(env)
  # cat() : sortie console autorisée, écriture dans un fichier refusée
  cat_sur <- base::cat
  assign("cat", function(..., file = "", sep = " ", fill = FALSE,
                         labels = NULL, append = FALSE) {
    if (!identical(file, "")) {
      stop("Écriture dans un fichier non autorisée dans cet environnement.",
           call. = FALSE)
    }
    cat_sur(..., sep = sep, fill = fill, labels = labels)
  }, envir = env)
  invisible(env)
}

#' Contrôle statique du code R avant exécution
#'
#' Analyse l'arbre syntaxique et retourne le nom de la première fonction
#' interdite, du premier package non autorisé ou du premier accès `:::`
#' rencontré (ou NULL si le code est acceptable). Un code qui ne se parse pas
#' retourne NULL : l'erreur de syntaxe sera signalée à l'exécution.
#' Les noms de colonnes (`donnees$source`, `file = ...` en argument nommé,
#' `filter(source == "x")`) ne sont pas confondus avec des appels de
#' fonctions.
#'
#' @param code Code R (character)
#' @return Nom de l'élément interdit, ou NULL
#' @noRd
.verifier_code_r <- function(code) {
  if (is.null(code) || !is.character(code) || !nzchar(trimws(code))) {
    return(NULL)
  }
  expr <- tryCatch(parse(text = code), error = function(e) NULL)
  if (is.null(expr)) return(NULL)

  interdits <- .R_FONCTIONS_INTERDITES
  pkgs_ok <- .R_PACKAGES_AUTORISES
  ordre_sup <- c(
    "lapply", "sapply", "vapply", "mapply", "Map", "Filter", "Find",
    "Position", "Reduce", "apply", "tapply", "rapply", "eapply",
    "outer", "Vectorize", "Negate", "integrate"
  )

  verifier_qualifie <- function(q, op) {
    if (length(q) < 3L) return(NULL)
    pkg <- tryCatch(as.character(q[[2]]), error = function(e) "")
    cible <- tryCatch(as.character(q[[3]]), error = function(e) "")
    if (length(pkg) != 1L) pkg <- ""
    if (length(cible) != 1L) cible <- ""
    # Accès aux internes d'un package : toujours refusé
    if (identical(op, ":::")) return(paste0(pkg, ":::", cible))
    # Seuls les packages d'analyse explicitement autorisés sont accessibles
    if (!nzchar(pkg) || !pkg %in% pkgs_ok) return(paste0(pkg, "::", cible))
    if (cible %in% interdits) return(paste0(pkg, "::", cible))
    if (pkg == "base" && cible %in% c("library", "require")) {
      return(paste0("base::", cible))
    }
    NULL
  }

  chercher <- function(x) {
    if (is.null(x)) return(NULL)
    if (is.expression(x)) {
      for (i in seq_along(x)) {
        r <- chercher(x[[i]])
        if (!is.null(r)) return(r)
      }
      return(NULL)
    }
    if (!is.call(x)) return(NULL)
    f <- x[[1]]
    if (is.symbol(f)) {
      nom <- as.character(f)
      if (nom %in% c("::", ":::")) {
        r <- verifier_qualifie(x, nom)
        if (!is.null(r)) return(r)
      } else {
        if (nom %in% interdits) return(nom)
        # Parenthèses autour d'un symbole interdit : (system)("x")
        if (nom == "(" && length(x) >= 2L && is.symbol(x[[2]]) &&
            as.character(x[[2]]) %in% interdits) {
          return(as.character(x[[2]]))
        }
        # Alias direct : f <- system ; la RHS base::system est vue en récursion
        if (nom %in% c("<-", "=", "<<-") && length(x) >= 3L &&
            is.symbol(x[[3]]) && as.character(x[[3]]) %in% interdits) {
          return(as.character(x[[3]]))
        }
        # Fonctions d'ordre supérieur : lapply(x, system)
        if (nom %in% ordre_sup) {
          for (i in seq_along(x)[-1L]) {
            if (is.symbol(x[[i]]) && as.character(x[[i]]) %in% interdits) {
              return(paste0(nom, "(", as.character(x[[i]]), ")"))
            }
          }
        }
        # library()/require() avec un package littéral non autorisé
        if (nom %in% c("library", "require") && length(x) >= 2L) {
          arg <- x[[2]]
          pkg <- if (is.character(arg)) arg[1]
                 else if (is.symbol(arg)) as.character(arg) else NULL
          if (!is.null(pkg) && nzchar(pkg) && !pkg %in% pkgs_ok) {
            return(paste0(nom, "(", pkg, ")"))
          }
        }
      }
    } else if (is.call(f)) {
      # Appel qualifié : base::f(...), pkg::f(...), ou (f)(...)
      if (is.symbol(f[[1]]) && as.character(f[[1]]) %in% c("::", ":::")) {
        r <- verifier_qualifie(f, as.character(f[[1]]))
        if (!is.null(r)) return(r)
      }
    }
    for (i in seq_along(x)) {
      el <- x[[i]]
      if (is.language(el)) {
        r <- chercher(el)
        if (!is.null(r)) return(r)
      }
    }
    NULL
  }
  chercher(expr)
}

# =============================================================================
# Rôles et permissions (source unique de vérité)
# =============================================================================
# utilisée par R/auth_server.Rfrag (connexion, reconnexion automatique) et
# testée dans tests/testthat/test-auth-db.R. Un rôle inconnu ou absent ne
# produit jamais `permissions = NULL` : il retombe sur les droits lecture
# seule, comme « viewer » (observateur) et « standard » (inscription libre).

.permissions_par_role <- function() {
  tous_les_modules <- c(
    "dashboard", "tendances", "stats", "tests", "regression",
    "cartes", "carte_interactive", "carte_statique", "hotspots",
    "profil_regional",
    "predictions", "ml_predictions", "risque", "anomalies",
    "survie", "cox", "climat", "simulation",
    "epidemio", "forecast", "ts_forecast", "indicateurs_oms",
    "tes", "tes_kpis",
    "alertes", "notifications",
    "import", "qualite", "dhis2_export", "rapports",
    "admin", "agent_ia", "manipulation_r",
    "cas_temoin", "longitudinales", "transversales", "accessibilite", "multivariee"
  )
  droits_complets <- list(
    modules = tous_les_modules,
    can_export = TRUE, can_import = TRUE,
    can_delete = TRUE, can_manage_users = TRUE
  )
  # Rôles lecture seule : « standard » (inscription libre) et « viewer »
  # (observateur), conformément aux libellés de l'interface.
  modules_lecture <- c("import", "dashboard", "tendances", "stats",
                       "carte_interactive", "profil_regional", "rapports",
                       "notifications", "accessibilite")
  droits_lecture <- list(
    modules = modules_lecture,
    can_export = FALSE, can_import = FALSE,
    can_delete = FALSE, can_manage_users = FALSE
  )
  list(
    admin      = droits_complets,
    analyste   = droits_complets,
    supervisor = droits_complets,
    viewer     = droits_lecture,
    standard   = droits_lecture
  )
}

#' Normalise le rôle d'un utilisateur (inconnu -> standard, lecture seule)
#' @export
role_effectif <- function(role) {
  roles <- names(.permissions_par_role())
  if (is.null(role) || length(role) != 1L || is.na(role) || !nzchar(role)) {
    "standard"
  } else {
    role <- as.character(role)
    if (!role %in% roles) {
      logger::log_warn(
        "Rôle inconnu en base : droits lecture seule appliqués")
      "standard"
    } else {
      role
    }
  }
}

#' Droits effectifs d'un rôle
#' @export
droits_pour_role <- function(role) {
  perms <- .permissions_par_role()
  role <- role_effectif(role)
  droits <- perms[[role]]
  if (is.null(droits)) droits <- perms$standard
  droits
}
