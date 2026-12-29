# =============================================================================
# R/i18n.R
# Couche d'internationalisation (i18n) — Malaria AI Decision System
#
# Principe :
#   - Les clés du dictionnaire sont les chaînes françaises d'origine.
#   - i18n_tr() traduit côté serveur (messages, alertes).
#   - La sidebar est traduite côté client (JS) via i18n_menu_js() : changer de
#     langue ne reconstruit pas l'UI (coûteux) mais échange les libellés.
#   - La langue choisie sur l'écran de connexion est stockée dans
#     rv_global$lang ("fr" par défaut) et propagée aux modules.
# =============================================================================

# ── Dictionnaire anglais (clés = libellés français) ─────────────────────────
I18N_EN <- c(
  # Menu latéral (valeurs = data-value des items)
  "menu.import"            = "Import",
  "menu.dashboard"         = "Dashboard",
  "menu.manipulation_r"    = "R Console",
  "menu.analyses"          = "Analytics",
  "menu.tendances"         = "Trends",
  "menu.stats"             = "Statistics",
  "menu.regression"        = "Regression",
  "menu.tests"             = "Tests",
  "menu.cartographie"      = "Mapping",
  "menu.carte_interactive" = "Interactive map",
  "menu.carte_statique"    = "Static map",
  "menu.profil_regional"   = "Regional profile",
  "menu.hotspots"          = "Hotspots",
  "menu.agent_ia"          = "AI Assistant",
  "menu.predictions"       = "Predictions",
  "menu.ml_predictions"    = "Dynamic ML",
  "menu.risque"            = "Risk",
  "menu.anomalies"         = "Anomalies",
  "menu.avance"            = "Advanced",
  "menu.survie"            = "Survival",
  "menu.cox"               = "Cox",
  "menu.climat"            = "Climate",
  "menu.simulation"        = "Simulation",
  "menu.epidemiologie"     = "Epidemiology",
  "menu.epidemio"          = "Rt",
  "menu.forecast"          = "Forecast",
  "menu.ts_forecast"       = "TS Forecast",
  "menu.indicateurs_oms"   = "WHO",
  "menu.etudes"            = "Studies",
  "menu.tes"               = "TES",
  "menu.tes_kpis"          = "Advanced KPIs",
  "menu.cas_temoin"        = "Case-Control",
  "menu.longitudinales"    = "Longitudinal",
  "menu.transversales"     = "Cross-sectional",
  "menu.alertes"           = "Alerts",
  "menu.notifications"     = "Notifications",
  "menu.donnees"           = "Data",
  "menu.qualite"           = "Quality",
  "menu.audit"             = "Audit",
  "menu.dhis2_export"      = "DHIS2",
  "menu.rapports"          = "Reports",
  "menu.accessibilite"     = "Accessibility",
  "menu.admin"             = "Admin",

  # Écran de connexion
  "login.espace"           = "SECURE AREA",
  "login.bienvenue"        = "Welcome back",
  "login.sous_titre"       = "Sign in to access your surveillance workspace.",
  "login.identifiant"      = "Username",
  "login.ph_identifiant"   = "Enter your username",
  "login.mot_de_passe"     = "Password",
  "login.ph_mdp"           = "Enter your password",
  "login.souvenir"         = "Remember me",
  "login.oublie"           = "Forgot password?",
  "login.connecter"        = "Sign in",
  "login.pas_acces"        = "No account yet?",
  "login.demander"         = "Request access",
  "login.comptes"          = "Demo accounts",
  "login.securise"         = "Encrypted sign-in and logged access",
  "login.echec"            = "Sign-in failed",
  "login.identifiant_ko"   = "Incorrect username. Attempt",
  "login.trop"             = "Too many attempts",
  "login.verrouille"       = "Account locked (15 min)",
  "login.verrou_title"     = "Account temporarily locked",
  "login.ressayez"         = "Try again in",
  "login.minutes"          = "minutes",

  # Bandeau et commun
  "commun.connecte"        = "Signed in:",
  "commun.deconnexion"     = "Sign out",
  "commun.langue"          = "Language"
)

# ── Libellés français des clés codées (langue de référence) ─────────────────
I18N_FR <- c(
  "commun.connecte"   = "Connecté :",
  "commun.deconnexion" = "Déconnexion",
  "commun.langue"     = "Langue",
  "login.espace"      = "ESPACE SECURISE",
  "login.bienvenue"   = "Bon retour",
  "login.echec"       = "Échec de connexion",
  "login.trop"        = "Trop de tentatives",
  "login.identifiant_ko" = "Identifiant incorrect. Tentative",
  "login.verrouille"  = "Compte verrouillé (15 min)"
)

#' Traduit une chaîne vers la langue cible
#'
#' @param texte Clé de traduction (ex: "commun.connecte") ou chaîne française
#' @param lang Code langue ("fr", "en")
#' @return Chaîne traduite, ou le libellé français si pas de traduction
#' @export
i18n_tr <- function(texte, lang = "fr") {
  safe_lookup <- function(dico, cle) {
    tryCatch({
      if (is.null(dico) || !is.character(dico) || is.null(cle) ||
          is.na(cle) || !cle %in% names(dico)) return(NULL)
      unname(dico[cle])
    }, error = function(e) NULL)
  }
  if (is.null(lang) || is.na(lang) || !is.character(lang) || length(lang) != 1) lang <- "fr"
  if (identical(lang, "fr")) {
    fr <- safe_lookup(I18N_FR, texte)
    return(if (is.null(fr)) texte else fr)
  }
  trad <- if (identical(lang, "en")) safe_lookup(I18N_EN, texte) else NULL
  if (is.null(trad) || !is.character(trad)) {
    fr <- safe_lookup(I18N_FR, texte)
    return(if (is.null(fr)) texte else fr)
  }
  trad
}

#' Génère l'objet JS contenant le dictionnaire de traduction
#'
#' Sert à injecter le dictionnaire dans le client (traduction de la sidebar
#' sans reconstruction de l'UI).
#' @return Chaîne JSON : { "en": { clé: traduction, ... } }
#' @export
i18n_json <- function() {
  jsonlite::toJSON(
    list(en = as.list(I18N_EN)),
    auto_unbox = TRUE, use_names = TRUE
  )
}

#' Libellés de langue proposés sur l'écran de connexion
#' @return Vecteur nommé (valeur = code langue)
i18n_choix_langues <- function() {
  c("Français" = "fr", "English" = "en")
}

#' Envoie le dictionnaire DOM complet au client
#'
#'
#' Utilisé par www/i18n_dom.js : traduit TOUS les nœuds texte de l'interface
#' (cards, boutons, labels, onglets, tableaux, alertes...) et pas seulement
#' la sidebar. Idempotent — peut être envoyé plusieurs fois par session.
#' @param session Session Shiny
#' @param lang Code langue ("fr" ou "en")
#' @export
i18n_dom_envoyer <- function(session, lang = "fr") {
  lang <- if (identical(lang, "en")) "en" else "fr"
  dict <- if (exists("I18N_DOM_FR_EN") && !is.null(I18N_DOM_FR_EN)) {
    # Même libellé français dans plusieurs fichiers du dictionnaire : une
    # seule entrée (la sérialisation JSON renomme sinon les doublons en « .1 »)
    as.list(I18N_DOM_FR_EN[!duplicated(names(I18N_DOM_FR_EN))])
  } else {
    logger::log_warn("i18n : I18N_DOM_FR_EN introuvable — traduction DOM limitée")
    list()
  }
  session$sendCustomMessage("malaria-i18n-dom", list(lang = lang, dict = dict))
}

# ── Traductions embarquées dans un écran ─────────────────────────────────────
# L'écran de connexion embarque ses propres traductions : le sélecteur de
# langue agit alors immédiatement, sans attendre le dictionnaire complet du
# serveur — au premier affichage de l'application, celui-ci peut mettre près
# d'une minute à arriver, et le sélecteur paraissait inerte.

#' Normalise une chaîne comme le fait www/i18n_dom.js
#' @param x Chaîne(s) à normaliser (espaces, apostrophes typographiques)
#' @return Chaîne(s) normalisée(s)
#' @export
i18n_norm <- function(x) {
  # PCRE obligatoire : le moteur par défaut (TRE), en locale non UTF-8, lit
  # les caractères multi-octets d'une classe octet par octet (« s » y était
  # reconnu comme une espace insécable).
  x <- gsub("[\\s\u00a0\u202f\u2009]+", " ", enc2utf8(as.character(x)),
            perl = TRUE)
  x <- trimws(x)
  gsub("[\u2019\u2018`\u00b4]", "'", x, perl = TRUE)
}

#' Textes visibles portés par une interface
#'
#' Parcourt les balises htmltools et relève les chaînes telles qu'elles
#' apparaissent dans la page (texte, espaces réservés, infobulles). Les
#' morceaux de texte voisins sont accolés comme le fait le navigateur (ils
#' forment un seul nœud texte).
#'
#' @param x Interface (balise ou liste de balises htmltools)
#' @return Vecteur de chaînes normalisées, uniques
#' @export
i18n_textes_ui <- function(x) {
  textes <- character(0)
  accumuler <- function(morceaux) {
    morceaux <- unlist(morceaux, use.names = FALSE)
    morceaux <- morceaux[!is.na(morceaux) & !grepl("<", morceaux, fixed = TRUE)]
    if (length(morceaux) == 0L) return(invisible(NULL))
    textes <<- c(textes, i18n_norm(morceaux),
                 i18n_norm(paste(morceaux, collapse = "")))
    invisible(NULL)
  }
  # Les morceaux de texte voisins d'une même séquence (enfants d'une balise
  # ou éléments d'une liste de balises) sont accolés comme le fait le
  # navigateur : ils forment un seul nœud texte.
  parcourir_enfants <- function(enfants) {
    voisins <- list()
    vider <- function() {
      if (length(voisins) > 0L) accumuler(voisins)
      voisins <<- list()
      invisible(NULL)
    }
    for (enfant in enfants) {
      if (is.character(enfant)) {
        voisins <- c(voisins, list(enfant))
      } else {
        vider()
        parcourir(enfant)
      }
    }
    vider()
    invisible(NULL)
  }
  parcourir <- function(y) {
    if (is.null(y)) return(invisible(NULL))
    if (inherits(y, "shiny.tag")) {
      attributs <- unlist(y$attribs[c("placeholder", "title", "label")],
                          use.names = FALSE)
      if (length(attributs) > 0L) {
        textes <<- c(textes, i18n_norm(as.character(attributs)))
      }
      parcourir_enfants(y$children)
    } else if (is.list(y)) {
      # Les listes de balises (shiny.tag.list : libellés des boutons, paires
      # de pages) sont des listes comme les autres
      parcourir_enfants(y)
    } else if (is.character(y)) {
      parcourir_enfants(list(y))
    }
    invisible(NULL)
  }
  parcourir(x)
  unique(textes)
}

#' Dictionnaire FR → EN réduit aux textes d'une interface
#'
#' @param ui Interface (balise ou liste de balises htmltools)
#' @param dico Dictionnaire nommé (par défaut `I18N_DOM_FR_EN`)
#' @return Liste nommée (libellé français = traduction anglaise)
#' @export
i18n_dictionnaire_ui <- function(ui, dico = NULL) {
  if (is.null(dico)) {
    if (!exists("I18N_DOM_FR_EN")) return(list())
    dico <- get("I18N_DOM_FR_EN")
  }
  dico    <- dico[!duplicated(names(dico))]
  garder  <- i18n_norm(names(dico)) %in% i18n_textes_ui(ui)
  as.list(dico[garder])
}

#' Script embarquant les traductions d'une interface dans la page
#'
#' Lu par www/i18n_dom.js à l'affichage : `malaI18n.load()` charge ce
#' dictionnaire et applique aussitôt la langue mémorisée.
#'
#' @param ui Interface (balise ou liste de balises htmltools)
#' @return Script HTML (chaîne vide si rien à embarquer)
#' @export
i18n_script_dictionnaire_ui <- function(ui) {
  dico <- i18n_dictionnaire_ui(ui)
  if (length(dico) == 0L) return("")
  json <- as.character(jsonlite::toJSON(dico, auto_unbox = TRUE))
  # Séparateurs de ligne invalides dans un littéral JavaScript, et balise
  # fermante ne devant pas apparaître dans un <script>
  json <- gsub("[\u2028\u2029]", " ", json)
  json <- gsub("</", "<\\\\/", json, perl = TRUE)
  shiny::HTML(paste0(
    "(function(){var d=", json, ";",
    "if(window.malaI18n&&d){window.malaI18n.load(d);",
    "var l=null;try{l=localStorage.getItem('mala_lang');}catch(e){}",
    "if(l==='en'){window.malaI18n.apply('en');}}})();"
  ))
}
