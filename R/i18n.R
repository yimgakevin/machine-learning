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
    as.list(I18N_DOM_FR_EN)
  } else {
    logger::log_warn("i18n : I18N_DOM_FR_EN introuvable — traduction DOM limitée")
    list()
  }
  session$sendCustomMessage("malaria-i18n-dom", list(lang = lang, dict = dict))
}
