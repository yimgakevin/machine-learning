# mod_authentification.R
# Module Authentification & Gestion des Rôles


#' UI du module Authentification
#' @param id Namespace Shiny
#' @export
mod_authentification_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::div(
      id = ns("login_page"),
      class = "login-page",
      style = "
        background: linear-gradient(135deg, #1a5276 0%, #2c3e50 100%);
        min-height: 100vh;
        display: flex;
        align-items: center;
        justify-content: center;
      ",

      shiny::div(
        class = "login-box",
        style = "
          background: white;
          padding: 40px;
          border-radius: 15px;
          box-shadow: 0 20px 60px rgba(0,0,0,0.3);
          width: 100%;
          max-width: 450px;
        ",

        shiny::div(
          style = "text-align: center; margin-bottom: 30px;",
          shiny::icon("shield", style = "font-size: 60px; color: #c0392b;"),
          shiny::h2("Malaria AI Decision System",
                    style = "color: #2c3e50; margin-top: 15px;"),
          shiny::p("Système décisionnel IA",
                   style = "color: #7f8c8d;")
        ),

        shiny::textInput(
          ns("username"),
          shiny::tagList(shiny::icon("user"), " Nom d'utilisateur"),
          placeholder = "Entrez votre identifiant"
        ),

        shiny::passwordInput(
          ns("password"),
          shiny::tagList(shiny::icon("lock"), " Mot de passe"),
          placeholder = "Entrez votre mot de passe"
        ),

        shiny::div(
          style = "margin-bottom: 20px;",
          shinyWidgets::materialSwitch(
            ns("remember_me"), "Se souvenir de moi",
            value = FALSE, status = "primary"
          )
        ),

        shiny::actionButton(
          ns("btn_login"),
          shiny::tagList(shiny::icon("right-to-bracket"), " Connexion"),
          class = "btn btn-primary btn-lg btn-block",
          style = "background: #c0392b; border: none;"
        ),

        shiny::hr(),

        shiny::div(
          style = "text-align: center;",
          shiny::actionLink(
            ns("link_forgot"),
            shiny::tagList(shiny::icon("key"), " Mot de passe oublié ?")
          ),
          shiny::br(),
          shiny::actionLink(
            ns("link_register"),
            shiny::tagList(shiny::icon("user-plus"), " Demander un accès")
          )
        ),

        shiny::div(
          style = "margin-top: 30px; padding: 15px;
                   background: #ecf0f1; border-radius: 8px;",
          shiny::p(
            shiny::icon("info-circle"), " ",
            shiny::strong("Comptes de démonstration :"),
            shiny::br(),
            "admin / admin123 (Administrateur)",
            shiny::br(),
            "analyste / analyste123 (Analyste)",
            shiny::br(),
            "viewer / viewer123 (Lecture seule)"
          )
        )
      )
    ),

    shiny::uiOutput(ns("main_app_ui"))
  )
}

# Modern login experience. This definition intentionally replaces the legacy
# UI above while preserving the module IDs consumed by the server.
mod_authentification_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::div(
      id = ns("login_page"), class = "login-page",
      shiny::div(class = "login-orb login-orb-one"),
      shiny::div(class = "login-orb login-orb-two"),
      shiny::div(
        class = "login-shell",
        shiny::tags$section(
          class = "login-hero",
          shiny::div(class = "login-brand-mark", shiny::icon("shield-heart")),
          shiny::p(class = "login-eyebrow", "DSAMID / SANTE PUBLIQUE"),
          shiny::h1("Une veille epidemiologique plus rapide, plus sure."),
          shiny::p(
            class = "login-hero-copy",
            "Analysez, anticipez et coordonnez la reponse au paludisme depuis une plateforme securisee."
          ),
          shiny::div(
            class = "login-feature-list",
            shiny::div(shiny::icon("circle-check"), shiny::span("Donnees et analyses centralisees")),
            shiny::div(shiny::icon("circle-check"), shiny::span("Acces securise par profil utilisateur")),
            shiny::div(shiny::icon("circle-check"), shiny::span("Aide a la decision en temps reel"))
          ),
          shiny::p(class = "login-hero-footer", "Malaria AI Decision System")
        ),
        shiny::tags$section(
          class = "login-panel-wrap",
          shiny::div(
            class = "login-panel",
            shiny::div(
              class = "login-panel-heading",
              shiny::p(class = "login-kicker", "ESPACE SECURISE"),
              shiny::h2("Bon retour"),
              shiny::p("Connectez-vous pour acceder a votre espace de surveillance.")
            ),
            shiny::div(
              class = "login-fields",
              shiny::selectInput(
                ns("lang"), i18n_tr("commun.langue", "fr"),
                choices = i18n_choix_langues(),
                selected = "fr", width = "100%"
              ),
              shiny::textInput(ns("username"), "Identifiant", placeholder = "Saisissez votre identifiant"),
              shiny::passwordInput(ns("password"), "Mot de passe", placeholder = "Saisissez votre mot de passe")
            ),
            shiny::div(
              class = "login-options",
              shinyWidgets::materialSwitch(ns("remember_me"), "Se souvenir de moi", value = FALSE, status = "primary"),
              shiny::actionLink(ns("link_forgot"), "Mot de passe oublie ?")
            ),
            shiny::actionButton(
              ns("btn_login"), shiny::tagList("Se connecter", shiny::icon("arrow-right")),
              class = "login-submit"
            ),
            shiny::p(
              class = "login-access-request", "Vous n'avez pas encore d'acces ? ",
              shiny::actionLink(ns("link_register"), "Demander un acces")
            ),
            shiny::tags$details(
              class = "login-demo",
              shiny::tags$summary(shiny::icon("circle-info"), " Comptes de demonstration"),
              shiny::tags$div(
                class = "login-demo-content",
                shiny::tags$code("admin / admin123"),
                shiny::tags$code("analyste / analyste123"),
                shiny::tags$code("viewer / viewer123")
              )
            ),
            shiny::p(class = "login-security-note", shiny::icon("lock"), " Connexion chiffree et acces journalise")
          )
        )
      )
    ),

    # ── PAGE D'INSCRIPTION (landing de rang mondial) ─────────────────────────
    shiny::div(
      id = ns("register_page"),
      class = "login-page reg-page",
      style = "display: none;",
      shiny::div(class = "login-orb login-orb-one"),
      shiny::div(class = "login-orb login-orb-two"),
      shiny::div(
        class = "login-shell reg-shell",
        # ── Colonne gauche : pitch produit ──
        shiny::tags$section(
          class = "login-hero",
          shiny::div(class = "login-brand-mark", shiny::icon("shield-heart")),
          shiny::p(class = "login-eyebrow", "DSAMID / SANTE PUBLIQUE"),
          shiny::h1("Rejoignez la plateforme de veille paludisme."),
          shiny::p(class = "login-hero-copy",
            "Créez votre accès en moins d'une minute : surveillance en temps réel, ",
            "analyses expertes et aide à la décision, dans un espace sécurisé."),
          shiny::div(class = "login-feature-list",
            shiny::div(shiny::icon("gauge"), shiny::span("Tableaux de bord temps réel et KPIs personnalisables")),
            shiny::div(shiny::icon("chart-line"), shiny::span("Prévisions INLA, XGBoost et séries temporelles")),
            shiny::div(shiny::icon("map"), shiny::span("Cartographie GADM et hotspots spatiaux")),
            shiny::div(shiny::icon("lock"), shiny::span("Données chiffrées, accès journalisé, conformité"))
          ),
          shiny::div(class = "reg-badges",
            shiny::span(class = "reg-badge", shiny::icon("hospital"), "OMS-aligned"),
            shiny::span(class = "reg-badge", shiny::icon("shield-halved"), "Chiffrement"),
            shiny::span(class = "reg-badge", shiny::icon("bolt"), "Prêt en 1 min")
          ),
          shiny::p(class = "login-hero-footer", "Malaria AI Decision System")
        ),
        # ── Colonne droite : formulaire ──
        shiny::tags$section(
          class = "login-panel-wrap",
          shiny::div(
            class = "login-panel",
            shiny::div(class = "login-panel-heading",
              shiny::p(class = "login-kicker", "CREATION DE COMPTE"),
              shiny::h2("Créer votre accès"),
              shiny::p("Rôle attribué : observateur (lecture). Un administrateur peut élever vos droits.")
            ),
            shiny::div(class = "reg-form",
              shiny::textInput(ns("reg_nom"), "Nom complet",
                               placeholder = "Ex. Dr Amina Nkosi"),
              shiny::textInput(ns("reg_org"), "Organisation (optionnel)",
                               placeholder = "Ex. PNLP / OMS / Université"),
              shiny::textInput(ns("reg_email"), "E-mail professionnel",
                               placeholder = "prenom.nom@institution.org"),
              # Honeypot anti-bot : champ invisible que les robots remplissent
              shiny::textInput(ns("reg_hp"), NULL),
              shiny::textInput(ns("reg_identifiant"), "Identifiant",
                               placeholder = "3 caractères min. — lettres, chiffres, . - _"),
              shiny::passwordInput(ns("reg_mdp"), "Mot de passe",
                                   placeholder = "8 caractères min. — lettres et chiffres"),
              shiny::passwordInput(ns("reg_mdp2"), "Confirmer le mot de passe",
                                   placeholder = "Ressaisissez le mot de passe"),
              shiny::div(class = "reg-consent",
                shiny::checkboxInput(ns("reg_cgu"),
                  "J'accepte que mes accès soient journalisés (audit de sécurité).",
                  value = TRUE)
              ),
              shiny::actionButton(ns("btn_register"),
                shiny::tagList("Créer mon compte", shiny::icon("user-plus")),
                class = "login-submit"),
              shiny::p(class = "login-access-request",
                "Déjà inscrit ? ",
                shiny::actionLink(ns("btn_back_login"), "Se connecter"))
            ),
            shiny::p(class = "login-security-note", shiny::icon("lock"), " Connexion chiffree et acces journalise")
          )
        )
      )
    ),


    shiny::uiOutput(ns("main_app_ui"))
  )
}

# =============================================================================
# SERVEUR
# =============================================================================

#' Serveur du module Authentification
#' @param id Namespace
#' @param rv_global ReactiveValues global
#' @param con Connexion DuckDB
#' @export
mod_authentification_server <- function(id, rv_global, con = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    username <- password <- actif <- NULL

    # ── Base utilisateurs ────────────────────────────────────────────────────
    users_db <- data.frame(
      username = c("admin", "analyste", "viewer", "supervisor"),
      password = c(
        digest::digest("admin123",      algo = "sha256"),
        digest::digest("analyste123",   algo = "sha256"),
        digest::digest("viewer123",     algo = "sha256"),
        digest::digest("supervisor123", algo = "sha256")
      ),
      role = c("admin", "analyste", "viewer", "supervisor"),
      nom_complet = c(
        "Administrateur",
        "Analyste Épidémiologiste",
        "Observateur",
        "Superviseur Régional"
      ),
      region = c("Toutes", "Nord", "Sud", "Est"),
      actif = TRUE,
      stringsAsFactors = FALSE
    )

    # ── Mémorisation : jeton « Se souvenir de moi » ────────────────────────
    remember_token <- shiny::reactiveVal(NULL)
    auto_logue <- shiny::reactiveVal(FALSE)

    # Le navigateur renvoie le cookie au démarrage de session
    shiny::observeEvent(input$remember_token, {
      tok <- input$remember_token
      if (isTRUE(auto_logue()) || !is.null(rv_global$user) || is.null(tok)) return()
      u <- tryCatch(valider_token_souvenir(con, tok), error = function(e) NULL)
      if (is.null(u) || nrow(u) == 0) return()
      # Garde : un rôle inconnu ferait planter permissions[[u$role]]
      if (is.null(u$role) || !u$role %in% names(permissions)) return()
      auto_logue(TRUE)
      remember_token(tok)
      rv_global$user <- list(
        username     = u$username,
        role         = u$role,
        nom_complet  = u$nom_complet,
        region       = u$region,
        permissions  = permissions[[u$role]],
        connexion_time = Sys.time()
      )
      rv_global$lang <- input$lang %||% "fr"
      # i18n DOM : appliquer la langue mémorisée dès la reconnexion
      lapply(c(1200, 3000, 6000), function(ms) {
        shinyjs::delay(ms, {
          tryCatch(i18n_dom_envoyer(session, rv_global$lang %||% "fr"),
                   error = function(e) NULL)
        })
      })
      logger::log_info("Reconnexion automatique: {u$username} (jeton valide)")
      journaliser_securite(con, u$username, "reconnexion_automatique", "jeton souvenir")
      shinyjs::hide("login_page")
    }, ignoreInit = TRUE)

    # ── i18n DOM : traduction en direct dès le changement de langue ─────────
    # Sur l'écran de connexion : sélectionner « English » traduit immédiatement
    # toute la page (et le reste de l'application après connexion).
    shiny::observeEvent(input$lang, {
      shiny::req(input$lang %in% c("fr", "en"))
      tryCatch(i18n_dom_envoyer(session, input$lang),
               error = function(e) NULL)
    }, ignoreInit = TRUE)

    # ── Bascule Connexion ↔ Inscription ────────────────────────────────────
    shiny::observeEvent(input$link_register, {
      shinyjs::hide("login_page")
      shinyjs::show("register_page")
    })
    shiny::observeEvent(input$btn_back_login, {
      shinyjs::hide("register_page")
      shinyjs::show("login_page")
    })

    # ── Création de compte (page d'inscription) ───────────────────────────
    # Honeypot + limite : max 3 inscriptions par session (anti-abus)
    nb_inscriptions <- shiny::reactiveVal(0L)

    shiny::observeEvent(input$btn_register, {
      # Anti-bot : le champ caché ne doit jamais être rempli
      if (nzchar(input$reg_hp %||% "")) {
        # Réponse neutre : ne rien créer, ne rien révéler
        shinyWidgets::sendSweetAlert(session, "Inscription enregistrée",
          "Vous recevrez un e-mail de confirmation.", type = "success")
        return()
      }
      if (nb_inscriptions() >= 3) {
        shinyWidgets::sendSweetAlert(session, "Limite atteinte",
          "Trop d'inscriptions depuis cette session. Rechargez la page.",
          type = "warning")
        return()
      }
      nom  <- trimws(input$reg_nom %||% "")
      org  <- trimws(input$reg_org %||% "")
      mail <- trimws(input$reg_email %||% "")
      ident<- trimws(input$reg_identifiant %||% "")
      m1   <- input$reg_mdp %||% ""
      m2   <- input$reg_mdp2 %||% ""

      if (nchar(nom) < 3) {
        shinyWidgets::sendSweetAlert(session, "Nom requis",
          "Indiquez votre nom complet (3 caractères minimum).", type = "warning")
        return()
      }
      if (is.null(mail) || !grepl("^[^@[:space:]]+@[^@[:space:]]+[.][a-zA-Z]{2,}$", mail)) {
        shinyWidgets::sendSweetAlert(session, "E-mail invalide",
          "Vérifiez votre adresse e-mail professionnelle.", type = "warning")
        return()
      }
      if (is.null(input$reg_mdp) || nchar(m1) < 8) {
        shinyWidgets::sendSweetAlert(session, "Mot de passe trop faible",
          "8 caractères minimum, avec au moins une lettre et un chiffre.",
          type = "warning")
        return()
      }
      if (!identical(m1, m2)) {
        shinyWidgets::sendSweetAlert(session, "Confirmation",
          "Les deux mots de passe ne correspondent pas.", type = "warning")
        return()
      }
      if (!isTRUE(input$reg_cgu)) {
        shinyWidgets::sendSweetAlert(session, "Journalisation",
          "Vous devez accepter la journalisation des accès.", type = "warning")
        return()
      }

      res <- creer_utilisateur(con, ident, mail, m1, nom, org)
      if (isTRUE(res$ok)) {
        nb_inscriptions(nb_inscriptions() + 1L)
        journaliser_securite(con, ident, "inscription", paste("email:", mail))
        shinyWidgets::sendSweetAlert(session, "Compte créé 🎉",
          paste("Bienvenue", nom, "! Votre identifiant «", ident,
                "» est actif en lecture seule. Connectez-vous maintenant."),
          type = "success", html = TRUE)
        shiny::updateTextInput(session, "username", value = ident)
        shinyjs::hide("register_page")
        shinyjs::show("login_page")
      } else {
        shinyWidgets::sendSweetAlert(session, "Inscription refusée",
          res$message, type = "error")
      }
    })

    # Permissions universelles : tous les rôles ont accès à tous les modules
    tous_les_modules <- c(
      "dashboard", "tendances", "stats", "tests", "regression",
      "cartes", "carte_interactive", "carte_statique", "hotspots",
      "predictions", "ml_predictions", "risque", "anomalies",
      "survie", "cox", "climat", "simulation",
      "epidemio", "forecast", "ts_forecast", "indicateurs_oms",
      "tes", "tes_kpis",
      "alertes", "notifications",
      "import", "qualite", "audit", "dhis2_export", "rapports",
      "admin", "agent_ia", "manipulation_r",
      "cas_temoin", "longitudinales", "transversales", "accessibilite", "multivariee"
    )
    droits_complets <- list(
      modules = tous_les_modules,
      can_export = TRUE, can_import = TRUE,
      can_delete = TRUE, can_manage_users = TRUE
    )
    # Rôle « standard » : compte créé via la page d'inscription (lecture seule)
    modules_lecture <- c("import", "dashboard", "tendances", "stats",
                         "carte_interactive", "rapports", "notifications",
                         "accessibilite")
    droits_lecture <- list(
      modules = modules_lecture,
      can_export = FALSE, can_import = FALSE,
      can_delete = FALSE, can_manage_users = FALSE
    )
    permissions <- list(
      admin      = droits_complets,
      analyste   = droits_complets,
      viewer     = droits_complets,
      supervisor = droits_complets,
      standard   = droits_lecture
    )

    # ── Anti-bruteforce ──────────────────────────────────────────────────────
    login_attempts <- shiny::reactiveVal(0)
    locked_until   <- shiny::reactiveVal(NULL)

    # ── Connexion ────────────────────────────────────────────────────────────
    shiny::observeEvent(input$btn_login, {
      logger::log_info("LOGIN_CLICKED username={input$username} password_present={!is.null(input$password) && nzchar(input$password)}")
      if (!is.null(locked_until()) && Sys.time() < locked_until()) {
        shinyWidgets::sendSweetAlert(
          session,
          title = "Compte temporairement verrouillé",
          text  = paste(
            "Réessayez dans",
            round(difftime(locked_until(), Sys.time(), units = "mins")),
            "minutes"
          ),
          type = "error"
        )
        return()
      }

      # Hachage salé vérifié en base (source unique : table utilisateurs)
      user_match <- tryCatch(
        verifier_utilisateur_db(con, input$username, input$password),
        error = function(e) {
          data.frame(username = character(0), role = character(0),
                     nom_complet = character(0), region = character(0))
        })

      if (nrow(user_match) == 1) {
        login_attempts(0)
        locked_until(NULL)

        rv_global$user <- list(
          username     = user_match$username,
          role         = user_match$role,
          nom_complet  = user_match$nom_complet,
          region       = user_match$region,
          permissions  = permissions[[user_match$role]],
          connexion_time = Sys.time()
        )
        logger::log_info(
          "Connexion réussie: {user_match$username} ({user_match$role})"
        )
        # Langue choisie sur l'écran de connexion (i18n)
        rv_global$lang <- input$lang %||% "fr"

        # shinyjs namespacera automatiquement l'id dans un module server :
        # passer ns("login_page") produirait "auth-auth-login_page".
        shinyjs::hide("login_page")

        # Traduire la sidebar côté client une fois qu'elle est rendue
        # (plusieurs tentatives : le rendu du main_app_ui est asynchrone)
        lapply(c(1200, 3000, 6000), function(ms) {
          shinyjs::delay(ms, {
            session$sendCustomMessage(
              "malaria-i18n",
              list(lang = rv_global$lang %||% "fr", dict = i18n_json())
            )
          })
        })
        # Traduction DOM complète (cards, boutons, labels, onglets...) —
        # envoyée une seule fois : le MutationObserver côté client traduit
        # tout le contenu ajouté ensuite.
        i18n_dom_envoyer(session, rv_global$lang %||% "fr")

        # ── Mémorisation (« Se souvenir de moi ») ──
        # Un jeton de session est posé à CHAQUE connexion réussie (24 h) :
        # il permet la reconnexion transparente après une coupure websocket
        # (recovery automatique côté client). La case « Se souvenir de moi »
        # prolonge la durée à 30 jours.
        tok_duree <- if (isTRUE(input$remember_me)) 30L else 1L
        tok <- creer_token_souvenir(con, user_match$username, jours = tok_duree)
        if (!is.null(tok)) {
          remember_token(tok)
          cookie_max <- if (isTRUE(input$remember_me)) 2592000 else 86400
          shinyjs::runjs(sprintf(
            "document.cookie = 'mala_remember=%s; path=/; max-age=%d; SameSite=Lax';",
            tok, cookie_max))
        }

        # ── Audit de sécurité ──
        journaliser_securite(con, user_match$username,
                             "connexion_reussie", "connexion par formulaire")

        # Quand le client signale que l'UI est liée (input$ui_rendered,
        # envoyé par le JS après le rendu du main_app_ui), invalider les
        # données pour que tous les pickers reçoivent leurs choix.
        # Chaque ui_rendered (le client envoie 2 signaux : 1.5 s et 8 s
        # après chaque rendu du squelette) déclenche une re-délivrance :
        # sans cela, les outputs dont les dépendances n'ont pas changé
        # restent VIDES dans le DOM reconstruit (constat navigateur).
        # Le client est borné à 2 envois — pas de tempête.
        shiny::observeEvent(input$ui_rendered, {
          trigger_refresh(trigger_refresh() + 1L)
        }, ignoreInit = TRUE)

        # Les serveurs de modules démarrent avec l'application, mais leur UI
        # n'est rendue qu'ici, après connexion. Les update*Input envoyés au
        # démarrage (choix des pickers alimentés par la base) sont perdus si
        # les inputs n'existent pas encore. On invalide les données pour que
        # tous les modules renvoient leurs mises à jour ; un second bump
        # retardé sert de filet si le rendu HTML n'était pas terminé.
        trigger_refresh(trigger_refresh() + 1L)
        # NOTE : les re-invalidations échelonnées (15s/35s/60s) ont été
        # retirées — elles re-invalidaient df() en boucle, annulant les
        # entraînements ML et tuant le websocket. Le calcul à la demande
        # (visited_tabs) remplace ce mécanisme.
      } else {
        attempts <- login_attempts() + 1
        login_attempts(attempts)
        lang <- input$lang %||% "fr"
        if (attempts >= 5) {
          locked_until(Sys.time() + 15 * 60)
          shinyWidgets::sendSweetAlert(
            session,
            title = i18n_tr("login.trop", lang),
            text  = paste(i18n_tr("login.verrouille", lang)),
            type = "error"
          )
        } else {
          shinyWidgets::sendSweetAlert(
            session,
            title = i18n_tr("login.echec", lang),
            text  = paste(
              i18n_tr("login.identifiant_ko", lang),
              attempts, "/ 5"
            ),
            type  = "error"
          )
        }
        logger::log_warn(
          "Échec connexion: {input$username} (tentative {attempts})"
        )
        journaliser_securite(con, input$username %||% "(vide)",
                             "connexion_echouee",
                             paste("tentative", attempts, "/ 5"))
      }
    })

    # ── Déconnexion ──────────────────────────────────────────────────────────
    shiny::observeEvent(input$btn_logout, {
      if (!is.null(remember_token())) {
        revoquer_token_souvenir(con, remember_token())
        remember_token(NULL)
        shinyjs::runjs("document.cookie = 'mala_remember=; path=/; max-age=0; SameSite=Lax';")
      }
      journaliser_securite(con, rv_global$user$username %||% "?", "deconnexion")
      rv_global$user <- NULL
      auto_logue(FALSE)
      shinyjs::show("login_page")
      logger::log_info("Déconnexion utilisateur")
    })

    # ── Réinitialisation du Treeview AdminLTE ────────────────────────────────
    shiny::observeEvent(rv_global$user, {
      shiny::req(rv_global$user)
      shinyjs::delay(1000, {
        session$sendCustomMessage("reinitAdminLTESidebar", list(delay = 0L))
      })
      shinyjs::delay(2500, {
        session$sendCustomMessage("reinitAdminLTESidebar", list(delay = 0L))
      })
    }, ignoreNULL = TRUE, ignoreInit = TRUE)

    # =====================================================================
    # NAVIGATION : Observer pour gérer le changement d'onglet manuellement
    # Corrige le problème de tabItems invisibles avec renderUI dynamique
    # =====================================================================
    # Source secondaire de l'onglet actif : le JS envoie auth-active_tab_js
    # (déduit du DOM) via setInputValue — le binding bs4Dash de la sidebar
    # ne délivre pas input$sidebar_menu de façon fiable.
    shiny::observeEvent(input$active_tab_js, {
      tab_id <- input$active_tab_js
      if (!is.character(tab_id) || !nzchar(tab_id)) return()
      if (identical(tab_id, rv_global$active_tab)) return()
      rv_global$active_tab <- tab_id
      rv_global$visited_tabs <- unique(c(rv_global$visited_tabs, tab_id))
    }, ignoreInit = TRUE)

    shiny::observeEvent(input$sidebar_menu, {
      shiny::req(input$sidebar_menu)
      # Force bs4Dash à activer le bon tabItem via JavaScript
      tab_id <- input$sidebar_menu
      # Tracker l'onglet actif et les onglets visités (calcul à la demande)
      rv_global$active_tab <- tab_id
      rv_global$visited_tabs <- unique(c(rv_global$visited_tabs, tab_id))
      shinyjs::runjs(sprintf("
        // Désactiver tous les tab-pane
        $('.tab-pane').removeClass('active show');
        // Activer le tab-pane correspondant
        var target = $('[data-value=\"%s\"].tab-pane, #shiny-tab-%s');
        target.addClass('active show');
        // Trigger resize pour les graphiques
        $(window).trigger('resize');
      ", tab_id, tab_id))
    }, ignoreInit = TRUE)

    # =====================================================================
    # UI PRINCIPALE — rendue dynamiquement après login
    # =====================================================================

    output$main_app_ui <- shiny::renderUI({
      shiny::req(rv_global$user)

      user  <- rv_global$user
      perms <- user$permissions
      mods  <- perms$modules

      .render_main_app(user, perms, mods, ns)
    })
    outputOptions(output, "main_app_ui", suspendWhenHidden = FALSE)

    # ── Construction de l'UI principale (extraite pour lisibilité) ──────────
    # Chaque menuItem utilise .list = Filter(Negate(is.null), ...) : un dot
    # NULL ou manquant (virgule finale, condition FALSE) fait planter
    # bs4Dash::menuItem avec « argument manquant » en session Shiny réelle.
    .render_main_app <- function(user, perms, mods, ns) {
      bs4Dash::dashboardPage(
        title = "Malaria AI Decision System",

        # ── HEADER ──────────────────────────────────────────────────────────
        header = bs4Dash::dashboardHeader(
          title = bs4Dash::dashboardBrand(
            title = "Malaria AI", color = "danger",
            image = "https://adminlte.io/themes/v3/dist/img/AdminLTELogo.png"
          ),
          shiny::div(
            class = "dropdown",
            shiny::tags$a(
              class = "nav-link dropdown-toggle",
              `data-toggle` = "dropdown", href = "#",
              shiny::icon("circle-user"), user$nom_complet,
              shiny::tags$span(class = "badge badge-danger", user$role)
            ),
            shiny::tags$div(
              class = "dropdown-menu dropdown-menu-right",
              shiny::tags$a(
                class = "dropdown-item", href = "#",
                shiny::icon("user"), " Profil"
              ),
              shiny::tags$a(
                class = "dropdown-item", href = "#",
                shiny::icon("cog"), " Paramètres"
              ),
              shiny::tags$div(class = "dropdown-divider"),
              shiny::actionLink(
                ns("btn_logout"),
                class = "dropdown-item text-danger",
                shiny::icon("right-from-bracket"), " Déconnexion"
              )
            )
          )
        ),

        # ── SIDEBAR ────────────────────────────────────────────────────────
        sidebar = bs4Dash::dashboardSidebar(
          skin = "light",
          bs4Dash::sidebarMenu(
            id = ns("sidebar_menu"),

            # ── Import ─────────────────────────────────────────────────────
            bs4Dash::menuItem(
              "Import", tabName = "import",
              icon = shiny::icon("file-import"), selected = TRUE
            ),

            # ── Dashboard ──────────────────────────────────────────────────
            if ("dashboard" %in% mods) bs4Dash::menuItem(
              "Dashboard", tabName = "dashboard",
              icon = shiny::icon("gauge")
            ),

            # ── Manipulation R (nouveau) ───────────────────────────────────
            if ("manipulation_r" %in% mods) bs4Dash::menuItem(
              "Console R", tabName = "manipulation_r",
              icon = shiny::icon("code")
            ),

            # ── Analyses ───────────────────────────────────────────────────
            bs4Dash::menuItem(
              "Analyses", icon = shiny::icon("chart-line"),
              .list = Filter(Negate(is.null), list(
                if ("tendances" %in% mods) bs4Dash::menuSubItem(
                  "Tendances", tabName = "tendances"
                ),
                if ("stats" %in% mods) bs4Dash::menuSubItem(
                  "Statistiques", tabName = "stats"
                ),
                if ("regression" %in% mods) bs4Dash::menuSubItem(
                  "Régression", tabName = "regression",
                  icon = shiny::icon("calculator")
                ),
                if ("tests" %in% mods) bs4Dash::menuSubItem(
                  "Tests", tabName = "tests"
                ),
                if ("multivariee" %in% mods) bs4Dash::menuSubItem(
                  "Multivariée", tabName = "multivariee"
                )
              ))
            ),

            # ── Cartographie ───────────────────────────────────────────────
            # NOTE : .list = Filter(...) élimine les NULL — un dot NULL ou
            # manquant fait planter bs4Dash::menuItem (« argument manquant »)
            bs4Dash::menuItem(
              "Cartographie", icon = shiny::icon("map"),
              .list = Filter(Negate(is.null), list(
                if ("carte_interactive" %in% mods) bs4Dash::menuSubItem(
                  "Interactive", tabName = "carte_interactive"
                ),
                if ("carte_statique" %in% mods) bs4Dash::menuSubItem(
                  "Statique", tabName = "carte_statique"
                ),
                if ("hotspots" %in% mods) bs4Dash::menuSubItem(
                  "Hotspots", tabName = "hotspots"
                ),
                if ("carte_interactive" %in% mods) bs4Dash::menuSubItem(
                  "Modélisation spatiale (INLA)", tabName = "carto_inla"
                ),
                if ("carte_interactive" %in% mods) bs4Dash::menuSubItem(
                  "Decisionnel", tabName = "map_decisionnel"
                )
              ))
            ),

            # ── IA & Prédictions ───────────────────────────────────────────
            if (any(c("predictions", "agent_ia", "ml_predictions") %in% mods))
              bs4Dash::menuItem(
                "IA & Prédictions", icon = shiny::icon("brain"),
                .list = Filter(Negate(is.null), list(
                  if ("agent_ia" %in% mods) bs4Dash::menuSubItem(
                    "Assistant Chat", tabName = "agent_ia"
                  ),
                  if ("predictions" %in% mods) bs4Dash::menuSubItem(
                    "Prédictions", tabName = "predictions"
                  ),
                  if ("ml_predictions" %in% mods) bs4Dash::menuSubItem(
                    "ML Dynamique", tabName = "ml_predictions"
                  ),
                  if ("risque" %in% mods) bs4Dash::menuSubItem(
                    "Risque", tabName = "risque"
                  ),
                  if ("anomalies" %in% mods) bs4Dash::menuSubItem(
                    "Anomalies", tabName = "anomalies"
                  )
                ))
              ),

            # ── Avancé (Survie, Cox, Climat, Simulation) ───────────────────
            if (any(c("survie", "cox", "climat", "simulation") %in% mods))
              bs4Dash::menuItem(
                "Avancé", icon = shiny::icon("microscope"),
                .list = Filter(Negate(is.null), list(
                  if ("survie" %in% mods) bs4Dash::menuSubItem(
                    "Survie", tabName = "survie"
                  ),
                  if ("cox" %in% mods) bs4Dash::menuSubItem(
                    "Cox", tabName = "cox"
                  ),
                  if ("climat" %in% mods) bs4Dash::menuSubItem(
                    "Climat", tabName = "climat"
                  ),
                  if ("simulation" %in% mods) bs4Dash::menuSubItem(
                    "Simulation", tabName = "simulation"
                  )
                ))
              ),

            # ── Épidémiologie ──────────────────────────────────────────────
            if (any(c("epidemio", "forecast", "ts_forecast",
                       "indicateurs_oms") %in% mods))
              bs4Dash::menuItem(
                "Épidémiologie", icon = shiny::icon("disease"),
                .list = Filter(Negate(is.null), list(
                  if ("epidemio" %in% mods) bs4Dash::menuSubItem(
                    "Rt", tabName = "epidemio"
                  ),
                  if ("forecast" %in% mods) bs4Dash::menuSubItem(
                    "Forecast", tabName = "forecast"
                  ),
                  if ("ts_forecast" %in% mods) bs4Dash::menuSubItem(
                    "TS Forecast", tabName = "ts_forecast"
                  ),
                  if ("indicateurs_oms" %in% mods) bs4Dash::menuSubItem(
                    "OMS", tabName = "indicateurs_oms"
                  )
                ))
              ),

            # ── Études (TES) ──────────────────────────────────────────────
            if (any(c("tes", "tes_kpis", "cas_temoin",
                       "longitudinales", "transversales") %in% mods))
              bs4Dash::menuItem(
                "Études", icon = shiny::icon("pills"),
                .list = Filter(Negate(is.null), list(
                  if ("tes" %in% mods) bs4Dash::menuSubItem(
                    "TES", tabName = "tes"
                  ),
                  if ("tes_kpis" %in% mods) bs4Dash::menuSubItem(
                    "KPIs Avancés", tabName = "tes_kpis"
                  ),
                  if ("cas_temoin" %in% mods) bs4Dash::menuSubItem(
                    "Cas-Témoin", tabName = "cas_temoin"
                  ),
                  if ("longitudinales" %in% mods) bs4Dash::menuSubItem(
                    "Longitudinales", tabName = "longitudinales"
                  ),
                  if ("transversales" %in% mods) bs4Dash::menuSubItem(
                    "Transversales", tabName = "transversales"
                  )
                ))
              ),

            # ── Alertes & Notifications ────────────────────────────────────
            if ("alertes" %in% mods) bs4Dash::menuItem(
              "Alertes", tabName = "alertes",
              icon = shiny::icon("exclamation-triangle"),
              badgeLabel = "!", badgeColor = "danger"
            ),

            if ("notifications" %in% mods) bs4Dash::menuItem(
              "Notifications", tabName = "notifications",
              icon = shiny::icon("bell")
            ),

            # ── Données ───────────────────────────────────────────────────
            bs4Dash::menuItem(
              "Données", icon = shiny::icon("database"),
              .list = Filter(Negate(is.null), list(
                if ("qualite" %in% mods) bs4Dash::menuSubItem(
                  "Qualité", tabName = "qualite"
                ),
                if ("audit" %in% mods) bs4Dash::menuSubItem(
                  "Audit", tabName = "audit"
                ),
                if ("dhis2_export" %in% mods) bs4Dash::menuSubItem(
                  "DHIS2", tabName = "dhis2_export"
                )
              ))
            ),

            # ── Rapports ──────────────────────────────────────────────────
            if ("rapports" %in% mods) bs4Dash::menuItem(
              "Rapports", tabName = "rapports",
              icon = shiny::icon("file-lines")
            ),

            # ── Accessibilité ─────────────────────────────────────────────
            if ("accessibilite" %in% mods) bs4Dash::menuItem(
              "Accessibilité", tabName = "accessibilite",
              icon = shiny::icon("universal-access")
            ),

            # ── Admin ─────────────────────────────────────────────────────
            if ("admin" %in% mods) bs4Dash::menuItem(
              "Admin", tabName = "admin", icon = shiny::icon("gears")
            )
          )
        ),

        # ── BODY ──────────────────────────────────────────────────────────
        body = bs4Dash::dashboardBody(
          # CSS pour forcer l'affichage correct des tabItems
          shiny::tags$head(shiny::tags$style(shiny::HTML("
            .content-wrapper .tab-pane { display: none; }
            .content-wrapper .tab-pane.active { display: block; }
          "))),

          shiny::div(
            class = "alert alert-info alert-dismissible fade show",
            shiny::icon("info-circle"), " ",
            shiny::strong(
              i18n_tr("commun.connecte", shiny::isolate(rv_global$lang %||% "fr"))
            ),
            user$nom_complet,
            " (", shiny::span(class = "badge badge-primary", user$role), ")",
            shiny::tags$button(
              type = "button", class = "close",
              `data-dismiss` = "alert", shiny::HTML("&times;")
            )
          ),

          bs4Dash::tabItems(

            # ── Import ─────────────────────────────────────────────────────
            bs4Dash::tabItem(
              tabName = "import", mod_import_ui(ns("import"))
            ),

            # ── Dashboard ──────────────────────────────────────────────────
            bs4Dash::tabItem(
              tabName = "dashboard", mod_dashboard_ui(ns("dashboard"))
            ),

            # ── Console R (nouveau) ────────────────────────────────────────
            bs4Dash::tabItem(
              tabName = "manipulation_r",
              mod_manipulation_r_ui(ns("manipulation_r"))
            ),

            # ── Analyses ───────────────────────────────────────────────────
            bs4Dash::tabItem(
              tabName = "tendances", mod_tendances_ui(ns("tendances"))
            ),
            bs4Dash::tabItem(
              tabName = "stats", mod_stats_descriptives_ui(ns("stats"))
            ),
            bs4Dash::tabItem(
              tabName = "regression",
              mod_regression_expert_ui(ns("regression"))
            ),
            bs4Dash::tabItem(
              tabName = "tests", mod_tests_statistiques_ui(ns("tests"))
            ),

            # ── Cartographie ───────────────────────────────────────────────
            bs4Dash::tabItem(
              tabName = "carte_interactive",
              mod_carte_interactive_ui(ns("carte_interactive"))
            ),
            bs4Dash::tabItem(
              tabName = "carte_statique",
              mod_carte_statique_ui(ns("carte_statique"))
            ),
            bs4Dash::tabItem(
              tabName = "hotspots", mod_hotspots_ui(ns("hotspots"))
            ),
            bs4Dash::tabItem(
              tabName = "carto_inla", mod_carto_inla_ui(ns("carto_inla"))
            ),
            bs4Dash::tabItem(
              tabName = "multivariee",
              mod_multivariee_ui(ns("multivariee"))
            ),
            bs4Dash::tabItem(
              tabName = "map_decisionnel",
              mod_map_decisionnel_ui(ns("map_decisionnel"))
            ),

            # ── IA & Prédictions ───────────────────────────────────────────
            bs4Dash::tabItem(
              tabName = "agent_ia", mod_agent_ia_ui(ns("agent_ia"))
            ),
            bs4Dash::tabItem(
              tabName = "predictions", mod_predictions_ui(ns("predictions"))
            ),
            bs4Dash::tabItem(
              tabName = "ml_predictions",
              mod_ml_predictions_ui(ns("ml_predictions"))
            ),
            bs4Dash::tabItem(
              tabName = "risque", mod_risque_ui(ns("risque"))
            ),
            bs4Dash::tabItem(
              tabName = "anomalies", mod_anomalies_ui(ns("anomalies"))
            ),

            # ── Avancé ─────────────────────────────────────────────────────
            bs4Dash::tabItem(
              tabName = "survie", mod_survie_ui(ns("survie"))
            ),
            bs4Dash::tabItem(
              tabName = "cox", mod_cox_ui(ns("cox"))
            ),
            bs4Dash::tabItem(
              tabName = "climat", mod_climat_ui(ns("climat"))
            ),
            bs4Dash::tabItem(
              tabName = "simulation", mod_simulation_ui(ns("simulation"))
            ),

            # ── Épidémiologie ──────────────────────────────────────────────
            bs4Dash::tabItem(
              tabName = "epidemio", mod_epidemio_ui(ns("epidemio"))
            ),
            bs4Dash::tabItem(
              tabName = "forecast", mod_forecast_ui(ns("forecast"))
            ),
            bs4Dash::tabItem(
              tabName = "ts_forecast",
              mod_ts_forecast_ui(ns("ts_forecast"))
            ),
            bs4Dash::tabItem(
              tabName = "indicateurs_oms",
              mod_indicateurs_oms_ui(ns("indicateurs_oms"))
            ),

            # ── Études ─────────────────────────────────────────────────────
            bs4Dash::tabItem(
              tabName = "tes", mod_tes_ui(ns("tes"))
            ),
            bs4Dash::tabItem(
              tabName = "tes_kpis",
              mod_tes_kpis_avances_ui(ns("tes_kpis"))
            ),
            bs4Dash::tabItem(
              tabName = "cas_temoin", mod_cas_temoin_ui(ns("cas_temoin"))
            ),
            bs4Dash::tabItem(
              tabName = "longitudinales",
              mod_longitudinales_ui(ns("longitudinales"))
            ),
            bs4Dash::tabItem(
              tabName = "transversales",
              mod_transversales_ui(ns("transversales"))
            ),

            # ── Alertes & Notifications ────────────────────────────────────
            bs4Dash::tabItem(
              tabName = "alertes", mod_alertes_ui(ns("alertes"))
            ),
            bs4Dash::tabItem(
              tabName = "notifications",
              mod_notifications_ui(ns("notifications"))
            ),

            # ── Données ────────────────────────────────────────────────────
            bs4Dash::tabItem(
              tabName = "qualite", mod_qualite_ui(ns("qualite"))
            ),
            bs4Dash::tabItem(
              tabName = "audit", mod_audit_ui(ns("audit"))
            ),
            bs4Dash::tabItem(
              tabName = "dhis2_export",
              mod_dhis2_export_ui(ns("dhis2_export"))
            ),

            # ── Rapports ──────────────────────────────────────────────────
            bs4Dash::tabItem(
              tabName = "rapports", mod_rapports_ui(ns("rapports"))
            ),

            # ── Accessibilité ─────────────────────────────────────────────
            bs4Dash::tabItem(
              tabName = "accessibilite",
              mod_accessibilite_ui(ns("accessibilite"))
            ),

            # ── Admin ─────────────────────────────────────────────────────
            bs4Dash::tabItem(
              tabName = "admin", mod_admin_ui(ns("admin"))
            )
          )
        )
      )
    }  # fin .render_main_app

    # ── Données réactives partagées ──────────────────────────────────────────
    trigger_refresh <- shiny::reactiveVal(0L)
    date_debut_r <- shiny::reactive(rv_global$date_debut) |>
      shiny::debounce(400L)
    date_fin_r <- shiny::reactive(rv_global$date_fin) |>
      shiny::debounce(400L)

    df <- shiny::reactive({
      trigger_refresh()
      if (is.null(con) || !DBI::dbIsValid(con)) return(tibble::tibble())
      tryCatch(
        requeter_cas(con, date_debut_r(), date_fin_r()),
        error = function(e) {
          logger::log_warn(e$message)
          tibble::tibble()
        }
      )
    })

    df_individuel <- shiny::reactive({
      trigger_refresh()
      if (is.null(con) || !DBI::dbIsValid(con)) return(tibble::tibble())
      tryCatch(
        # Limite interactive : au-delà, la sérialisation vers le navigateur
        # et les recalculs rendent l'application inutilisable. Les analyses
        # portent sur les observations les plus récentes.
        requeter_cas_individuels(con, date_debut_r(), date_fin_r(), limite = 30000L),
        error = function(e) {
          logger::log_warn(e$message)
          tibble::tibble()
        }
      )
    })

    alertes <- shiny::reactive({
      trigger_refresh()
      if (is.null(con) || !DBI::dbIsValid(con)) return(tibble::tibble())
      tryCatch(
        requeter_alertes(con, date_debut_r(), date_fin_r()),
        error = function(e) tibble::tibble()
      )
    })

    shiny::observe({
      df()
      waiter::waiter_hide()
    })

    # ── Reactive metadata pour les modules dynamiques ────────────────────────
    metadata_r <- shiny::reactive({
      d <- df_individuel()
      if (nrow(d) == 0) d <- df()
      if (nrow(d) == 0) return(list(nrow = 0, ncol = 0, names = character(0)))
      # Structure complète du profileur : le composant de sélection de
      # variables (ML Dynamique) attend noms_variables, variables_numeriques,
      # variables_categorielles, variables_binaires... — construits ici à
      # partir du profil par variable.
      prof <- tryCatch(profiler_dataset(d), error = function(e) NULL)
      if (is.null(prof) || is.null(prof$variables)) {
        return(list(nrow = nrow(d), ncol = ncol(d), names = names(d),
                    types = sapply(d, function(x) class(x)[1])))
      }
      vars <- names(prof$variables)
      type_de <- vapply(prof$variables, function(v)
        v$type[1] %||% "inconnu", character(1))
      prof$noms_variables <- vars
      prof$variables_numeriques <- vars[type_de == "numerique"]
      prof$variables_categorielles <- vars[type_de == "categoriel"]
      prof$variables_binaires <- vars[type_de == "binaire"]
      prof$variables_date <- vars[type_de == "date"]
      prof$variables_identifiant <- vars[type_de == "identifiant"]
      prof
    })

    # ── Appels des modules serveur ───────────────────────────────────────────

    # Import
    mod_import_server("import", con = con, on_import = function() {
      trigger_refresh(trigger_refresh() + 1L)
    })

    # Dashboard
    mod_dashboard_server(
      "dashboard",
      df = shiny::reactive({
        if (nrow(df_individuel()) > 0) df_individuel() else df()
      }),
      alertes = alertes, rv_global = rv_global, con = con
    )

    # Console R (nouveau)
    mod_manipulation_r_server(
      "manipulation_r",
      df = shiny::reactive({
        if (nrow(df_individuel()) > 0) df_individuel() else df()
      })
    )

    # Analyses
    mod_tendances_server(
      "tendances", df = df,
      granularite = shiny::reactive(rv_global$granularite)
    )
    mod_stats_descriptives_server(
      "stats", df = df, df_individuel = df_individuel
    )
    mod_tests_statistiques_server("tests", df = df)
    mod_regression_expert_server("regression", df = df_individuel)

    # Cartographie
    # Les modules de cartographie utilisent les POINTS individuels (la
    # jointure spatiale point-dans-polygone a besoin de coordonnées par
    # observation ; l'agrégat mensuel n'a pas de coordonnées fiables)
    df_carto <- shiny::reactive({
      if (nrow(df_individuel()) > 0) df_individuel() else df()
    })
    mod_carte_interactive_server("carte_interactive", df = df_carto, con = con,
                                 rv_global = rv_global)
    mod_carte_statique_server("carte_statique", df = df_carto, con = con,
                              rv_global = rv_global)
    mod_hotspots_server("hotspots", df = df_carto, con = con)
    mod_carto_inla_server("carto_inla", df = df, con = con, rv_global = rv_global)
    mod_multivariee_server("multivariee", df = df_carto)
    mod_map_decisionnel_server("map_decisionnel", df = df, rv_global = rv_global)

    # IA & Prédictions
    mod_agent_ia_server("agent_ia", r_data = df)
    mod_predictions_server("predictions", df = df)
    mod_ml_predictions_server(
      "ml_predictions",
      data_r = shiny::reactive({
        if (nrow(df_individuel()) > 0) df_individuel() else df()
      }),
      metadata_r = metadata_r
    )
    mod_risque_server("risque", df = df)
    mod_anomalies_server("anomalies", df = df)

    # Avancé
    mod_survie_server("survie", df = df, df_individuel = df_individuel)
    mod_cox_server("cox", df = df, df_individuel = df_individuel)
    mod_climat_server(
      "climat", con = con, date_debut = date_debut_r, date_fin = date_fin_r
    )
    mod_simulation_server("simulation", df = df, con = con)

    # Épidémiologie
    mod_epidemio_server("epidemio", df = df, rv_global = rv_global)
    mod_forecast_server("forecast", df = df, rv_global = rv_global)
    mod_ts_forecast_server(
    "ts_forecast",
    data_r = shiny::reactive({
    if (nrow(df_individuel()) > 0) df_individuel() else df()
    }),
    metadata_r = metadata_r,
    rv_global = rv_global
    )
    mod_indicateurs_oms_server(
    "indicateurs_oms", df = df, rv_global = rv_global
    )

    # Études
    mod_tes_server("tes", df = df, con = con)
    mod_tes_kpis_avances_server(
      "tes_kpis",
      reactive_data = shiny::reactive({
        if (nrow(df_individuel()) > 0) df_individuel() else df()
      })
    )
    mod_cas_temoin_server("cas_temoin", df = df, con = con)
    mod_longitudinales_server("longitudinales", df = df)
    mod_transversales_server("transversales", df = df)

    # Alertes & Notifications
    mod_alertes_server(
      "alertes", alertes = alertes, df = df, rv_global = rv_global
    )
    mod_notifications_server(
      "notifications", df = df, alertes = alertes, con = con
    )

    # Données
    mod_qualite_server("qualite", con = con, df = df)
    mod_audit_server("audit", con = con)
    mod_dhis2_export_server("dhis2_export", df = df)

    # Rapports
    mod_rapports_server(
      "rapports", df = df, alertes = alertes,
      date_debut = date_debut_r, date_fin = date_fin_r
    , rv_global = rv_global)

    # Accessibilité
    mod_accessibilite_server("accessibilite")

    # Admin
    mod_admin_server("admin", rv_global = rv_global, con = con)

    invisible(NULL)
  })
}
