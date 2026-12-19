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
# (y= ou ymin=/ymax=) — les 14 sites d'appel de l'application restent inchangés.
.add_ribbons_orig <- plotly::add_ribbons
add_ribbons_shim <- function(p, x = NULL, y = NULL, ymin = NULL, ymax = NULL, ...) {
  if (!is.null(y) && (is.null(ymin) || is.null(ymax))) {
    n2 <- length(y) %/% 2
    if (n2 < 1L) return(p)
    ymax_v <- y[seq_len(n2)]
    ymin_v <- rev(y[(n2 + 1L):length(y)])
    return(.add_ribbons_orig(p, x = x, ymin = ymin_v, ymax = ymax_v, ...))
  }
  .add_ribbons_orig(p, x = x, ymin = ymin, ymax = ymax, ...)
}
tryCatch(
  assignInNamespace("add_ribbons", add_ribbons_shim, ns = "plotly"),
  error = function(e) logger::log_warn("Shim add_ribbons non appliqué : {e$message}")
)


#' Calcule la tendance récente des cas
#'
#' Compare les 7 derniers jours aux 7 jours précédents.
#'
#' @param df Tibble de cas avec colonne date
#' @return Liste avec label, couleur et variation
#' @export
calculer_tendance_recente <- function(df) {
  if (is.null(df) || nrow(df) == 0) {
    return(list(label = "N/A", couleur = "#7f8c8d", variation = 0))
  }
  
  date_max <- max(df$date, na.rm = TRUE)
  
  cas_7j <- df |>
    dplyr::filter(date >= date_max - 7) |>
    dplyr::summarise(n = sum(cas_confirmes, na.rm = TRUE)) |>
    dplyr::pull(n)
  
  cas_7j_precedent <- df |>
    dplyr::filter(date >= date_max - 14, date < date_max - 7) |>
    dplyr::summarise(n = sum(cas_confirmes, na.rm = TRUE)) |>
    dplyr::pull(n)
  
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
  list(
    total_cas = 0,
    total_testes = 0,
    total_deces = 0,
    total_guerisons = 0,
    total_hospitalises = 0,
    tpr_moyen = 0,
    pop_couverte = 0,
    n_districts = 0,
    incidence_moy = 0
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
  
  df |>
    dplyr::mutate(
      periode = dplyr::case_when(
        granularite == "day" ~ as.character(date),
        granularite == "week" ~ as.character(lubridate::floor_date(date, "week")),
        granularite == "month" ~ format(date, "%Y-%m"),
        granularite == "year" ~ format(date, "%Y"),
        TRUE ~ format(date, "%Y-%m")
      )
    ) |>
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
  
  k <- df |>
    dplyr::summarise(
      total_cas = sum(cas_confirmes, na.rm = TRUE),
      total_deces = sum(deces, na.rm = TRUE),
      tpr_moyen = mean(tpr, na.rm = TRUE),
      n_districts = dplyr::n_distinct(district_id)
    )
  
  n_alertes <- if (!is.null(alertes)) nrow(alertes) else 0
  
  glue::glue(
    "Sur la période analysée, {fmt_nombre(k$total_cas)} cas de paludisme ont été confirmés ",
    "dans {k$n_districts} districts, avec un taux de positivité moyen de {fmt_pourcent(k$tpr_moyen)}. ",
    "{fmt_nombre(k$total_deces)} décès ont été enregistrés. ",
    "{ifelse(n_alertes > 0, paste(n_alertes, 'districts sont actuellement en alerte.'), 'Aucun district en alerte.')}"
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
  
  # Calculs
  total_cas <- sum(df$cas_confirmes, na.rm = TRUE)
  total_deces <- sum(df$deces, na.rm = TRUE)
  tpr <- mean(df$tpr, na.rm = TRUE)
  cfr <- if (total_cas > 0) total_deces / total_cas else 0
  n_districts <- dplyr::n_distinct(df$district_id)
  
  # Top 3 districts
  top_districts <- df |>
    dplyr::group_by(district_nom = district_nom %||% district_id) |>
    dplyr::summarise(cas = sum(cas_confirmes, na.rm = TRUE), .groups = "drop") |>
    dplyr::arrange(dplyr::desc(cas)) |>
    dplyr::slice_head(n = 3)
  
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
      shiny::tags$li(n_districts, " districts concernés")
    ),
    shiny::p(shiny::strong("Districts les plus touchés :")),
    shiny::tags$ol(
      lapply(seq_len(nrow(top_districts)), function(i) {
        shiny::tags$li(
          top_districts$district_nom[i], 
          " (", fmt_nombre(top_districts$cas[i]), " cas)"
        )
      })
    )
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
  resultat$valeur
}

