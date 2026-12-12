# =============================================================================
# R/v2/auth.R
# Connexion, inscription, jeton « se souvenir de moi » et déconnexion de la
# présentation v2.
#
# Reprend la logique de R/auth_server.R : mêmes fonctions de db_utils.R,
# mêmes règles de verrouillage et de journalisation. Deux différences :
#   - la coquille de l'application est déjà dans la page : on se contente de
#     la rendre visible après la connexion (plus d'interface injectée) ;
#   - l'utilisateur courant est exposé par une valeur réactive `user()`, pour
#     que les données ne soient chargées qu'une fois connecté.
# =============================================================================

# Droits par rôle — identiques à R/auth_server.R
.v2_droits_complets <- list(
  modules = c(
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
  ),
  can_export = TRUE, can_import = TRUE,
  can_delete = TRUE, can_manage_users = TRUE
)
# Rôle « standard » : compte créé via la page d'inscription (lecture seule)
.v2_droits_lecture <- list(
  modules = c("import", "dashboard", "tendances", "stats",
              "carte_interactive", "rapports", "notifications",
              "accessibilite"),
  can_export = FALSE, can_import = FALSE,
  can_delete = FALSE, can_manage_users = FALSE
)
.v2_droits <- list(
  admin = .v2_droits_complets,
  analyste = .v2_droits_complets,
  viewer = .v2_droits_complets,
  supervisor = .v2_droits_complets,
  standard = .v2_droits_lecture
)

# Nom du cookie « se souvenir de moi » (le même est lu par v2_js, dans shell.R)
.v2_cookie_souvenir <- "mala_remember_v2"

#' Serveur de connexion de la présentation v2
#' @return Liste contenant `user`, valeur réactive donnant l'utilisateur
#'   connecté (NULL sinon)
v2_auth_server <- function(id, rv_global, con = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    user <- shiny::reactive(rv_global$user)
    auto_logue <- shiny::reactiveVal(FALSE)
    nb_inscriptions <- shiny::reactiveVal(0L)
    remember_token <- shiny::reactiveVal(NULL)

    montrer_coquille <- function(vrai) {
      session$sendCustomMessage("v2-shell", list(show = vrai))
    }

    connecter <- function(info, evenement, detail) {
      rv_global$user <- list(
        username = info$username,
        role = info$role,
        nom_complet = info$nom_complet,
        region = info$region,
        permissions = .v2_droits[[info$role]],
        connexion_time = Sys.time()
      )
      rv_global$lang <- input$lang %||% "fr"
      shinyjs::hide("login_page")
      # Modules accessibles à ce rôle : le menu n'en montre que ceux-là
      # (mêmes règles que le menu de l'application actuelle)
      session$sendCustomMessage("v2-droits", list(
        modules = rv_global$user$permissions$modules %||% character(0)
      ))
      montrer_coquille(TRUE)
      tryCatch(i18n_dom_envoyer(session, rv_global$lang),
               error = function(e) NULL)
      logger::log_info("Connexion réussie: {info$username} ({info$role})")
      journaliser_securite(con, info$username, evenement, detail)
    }

    # ── Fiche utilisateur (barre supérieure) ───────────────────────────────
    output$utilisateur <- shiny::renderUI({
      u <- shiny::req(user())
      parties <- strsplit(trimws(u$nom_complet %||% u$username), "\\s+")[[1]]
      initiales <- toupper(paste(substr(parties, 1, 1), collapse = ""))
      shiny::tagList(
        shiny::tags$span(class = "v2-avatar", initiales),
        shiny::tags$span(class = "v2-utilisateur-nom", u$nom_complet),
        shiny::tags$span(class = "v2-utilisateur-role", u$role)
      )
    })

    # ── Reconnexion par jeton mémorisé ─────────────────────────────────────
    # Le navigateur renvoie le jeton dès l'ouverture de la session. Si celle-ci
    # est lente à s'initialiser (première d'un processus : ouverture de la
    # base, montage des modules), ces envois arrivent avant que l'observateur
    # soit créé et deviennent sa valeur initiale. L'observateur ci-dessous
    # s'exécute donc aussi à sa création, avec la valeur déjà présente.
    tenter_reconnexion <- function() {
      tok <- input$remember_token
      if (isTRUE(auto_logue()) || !is.null(rv_global$user) || is.null(tok)) {
        return(invisible(NULL))
      }
      u <- tryCatch(valider_token_souvenir(con, tok), error = function(e) NULL)
      if (is.null(u) || nrow(u) == 0) return(invisible(NULL))
      if (is.null(u$role) || !u$role %in% names(.v2_droits)) {
        return(invisible(NULL))
      }
      auto_logue(TRUE)
      remember_token(tok)
      connecter(u, "reconnexion_automatique", "jeton souvenir")
      invisible(NULL)
    }
    # Sans ignoreInit ni ignoreNULL : exécution à la création (jeton déjà reçu
    # ou NULL, auquel cas il ne se passe rien), puis à chaque nouvel envoi.
    # Ces lectures doivent rester dans un contexte réactif : hors observateur,
    # input$remember_token est une erreur.
    shiny::observeEvent(input$remember_token, sans_erreur(function() tenter_reconnexion(),
                        contexte = "[V2-AUTH] jeton souvenir"), ignoreNULL = FALSE)

    # ── Langue ─────────────────────────────────────────────────────────────
    shiny::observeEvent(input$lang, sans_erreur(function() {
      shiny::req(input$lang %in% c("fr", "en"))
      tryCatch(i18n_dom_envoyer(session, input$lang), error = function(e) NULL)
    }, contexte = "[V2-AUTH] langue"), ignoreInit = TRUE)

    # ── Bascule Connexion ↔ Inscription ────────────────────────────────────
    shiny::observeEvent(input$link_register, sans_erreur(function() {
      shinyjs::hide("login_page")
      shinyjs::show("register_page")
    }, contexte = "[V2-AUTH] bascule inscription"))
    shiny::observeEvent(input$btn_back_login, sans_erreur(function() {
      shinyjs::hide("register_page")
      shinyjs::show("login_page")
    }, contexte = "[V2-AUTH] retour login"))

    # ── Création de compte ─────────────────────────────────────────────────
    shiny::observeEvent(input$btn_register, sans_erreur(function() {
      # Anti-bot : le champ caché ne doit jamais être rempli
      if (nzchar(input$reg_hp %||% "")) {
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
      nom   <- trimws(input$reg_nom %||% "")
      mail  <- trimws(input$reg_email %||% "")
      ident <- trimws(input$reg_identifiant %||% "")
      m1    <- input$reg_mdp %||% ""
      m2    <- input$reg_mdp2 %||% ""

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

      res <- creer_utilisateur(con, ident, mail, m1, nom,
                               trimws(input$reg_org %||% ""))
      if (isTRUE(res$ok)) {
        nb_inscriptions(nb_inscriptions() + 1L)
        journaliser_securite(con, ident, "inscription", paste("email:", mail))
        shinyWidgets::sendSweetAlert(session, "Compte créé",
          paste("Bienvenue", nom, "! Votre identifiant «", ident,
                "» est actif en lecture seule. Connectez-vous maintenant."),
          type = "success")
        shiny::updateTextInput(session, "username", value = ident)
        shinyjs::hide("register_page")
        shinyjs::show("login_page")
      } else {
        shinyWidgets::sendSweetAlert(session, "Inscription refusée",
          res$message, type = "error")
      }
    }, session, titre = "Inscription impossible", contexte = "[V2-AUTH] inscription"))

    # ── Connexion ──────────────────────────────────────────────────────────
    # Le compteur d'échecs est conservé en base, par compte (mêmes fonctions
    # et mêmes règles que l'application actuelle) : un rechargement de page ou
    # une autre session ne l'efface pas.
    shiny::observeEvent(input$btn_login, sans_erreur(function() {
      lang <- input$lang %||% "fr"

      # Compte verrouillé : le mot de passe n'est même pas examiné
      reste <- duree_verrouillage_restante(con, input$username)
      if (reste > 0) {
        shinyWidgets::sendSweetAlert(
          session,
          title = "Compte temporairement verrouillé",
          text = paste("Réessayez dans", reste,
                       if (reste > 1) "minutes" else "minute"),
          type = "error"
        )
        return()
      }

      user_match <- tryCatch(
        verifier_utilisateur_db(con, input$username, input$password),
        error = function(e) {
          data.frame(username = character(0), role = character(0),
                     nom_complet = character(0), region = character(0))
        })

      if (nrow(user_match) == 1) {
        reinitialiser_echecs_connexion(con, user_match$username)
        connecter(user_match, "connexion_reussie", "connexion par formulaire")

        # Un jeton est posé à chaque connexion réussie (24 h) : il permet la
        # reconnexion transparente après une coupure. « Se souvenir de moi »
        # prolonge la durée à 30 jours. Le cookie porte un nom propre au
        # pilote (les cookies ne sont pas isolés par port).
        duree <- if (isTRUE(input$remember_me)) 30L else 1L
        tok <- creer_token_souvenir(con, user_match$username, jours = duree)
        if (!is.null(tok)) {
          remember_token(tok)
          duree_cookie <- if (isTRUE(input$remember_me)) 2592000 else 86400
          shinyjs::runjs(sprintf(
            "document.cookie = '%s=%s; path=/; max-age=%d; SameSite=Lax' + (location.protocol === 'https:' ? '; Secure' : '');",
            .v2_cookie_souvenir, tok, duree_cookie))
        }
      } else {
        echec    <- enregistrer_echec_connexion(con, input$username)
        attempts <- echec$n_echecs
        if (!is.na(echec$verrouille_jusqu)) {
          shinyWidgets::sendSweetAlert(
            session,
            title = i18n_tr("login.trop", lang),
            text = paste(i18n_tr("login.verrouille", lang)),
            type = "error"
          )
        } else {
          shinyWidgets::sendSweetAlert(
            session,
            title = i18n_tr("login.echec", lang),
            text = paste(i18n_tr("login.identifiant_ko", lang), attempts, "/ 5"),
            type = "error"
          )
        }
        logger::log_warn(
          "Échec connexion: {input$username} (tentative {attempts})")
        journaliser_securite(con, input$username %||% "(vide)",
                             "connexion_echouee",
                             paste("tentative", attempts, "/ 5"))
      }
    }, session, titre = "Connexion impossible", contexte = "[V2-AUTH] login"))

    # ── Déconnexion ────────────────────────────────────────────────────────
    shiny::observeEvent(input$btn_logout, sans_erreur(function() {
      if (!is.null(remember_token())) {
        revoquer_token_souvenir(con, remember_token())
        remember_token(NULL)
        shinyjs::runjs(sprintf(
          "document.cookie = '%s=; path=/; max-age=0; SameSite=Lax' + (location.protocol === 'https:' ? '; Secure' : '');",
          .v2_cookie_souvenir))
      }
      journaliser_securite(con, rv_global$user$username %||% "?", "deconnexion")
      montrer_coquille(FALSE)
      rv_global$user <- NULL
      auto_logue(FALSE)
      shinyjs::show("login_page")
      logger::log_info("Déconnexion utilisateur")
    }, session, titre = "Déconnexion impossible", contexte = "[V2-AUTH] logout"))

    list(user = user)
  })
}
