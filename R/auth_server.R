# =============================================================================
# R/auth_server.R
# Observers d'authentification — login, inscription, tokens, sécurité
# SOURCÉ avec local=TRUE DANS mod_authentification_server (hérite du scope)
# Nécessite : input, output, session, ns, rv_global, con,
#             remember_token, auto_logue, login_attempts, locked_until
# =============================================================================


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
        # Délivrance du dashboard via shinyjs::html (custom message toujours
        # fiable) au lieu de renderUI dont les valeurs >500 Ko ne sont pas
        # appliquées par le client (constat trace websocket + DOM vide).
        shinyjs::delay(500, {
          tryCatch({
            ui_html <- .render_main_app(
              rv_global$user, rv_global$user$permissions,
              rv_global$user$permissions$modules, ns)
            shinyjs::html("main_app_ui", as.character(ui_html))
          }, error = function(e) {
            logger::log_error("[UI] inject dashboard : {e$message}")
          })
        })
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
        # Délivrance du dashboard via shinyjs::html (custom message toujours
        # fiable) au lieu de renderUI dont les valeurs >500 Ko ne sont pas
        # appliquées par le client (constat trace websocket + DOM vide).
        shinyjs::delay(500, {
          tryCatch({
            ui_html <- .render_main_app(
              rv_global$user, rv_global$user$permissions,
              rv_global$user$permissions$modules, ns)
            shinyjs::html("main_app_ui", as.character(ui_html))
          }, error = function(e) {
            logger::log_error("[UI] inject dashboard : {e$message}")
          })
        })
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
        # Délivrance du dashboard via shinyjs::html (custom message toujours
        # fiable) au lieu de renderUI dont les valeurs >500 Ko ne sont pas
        # appliquées par le client (constat trace websocket + DOM vide).
        shinyjs::delay(500, {
          tryCatch({
            ui_html <- .render_main_app(
              rv_global$user, rv_global$user$permissions,
              rv_global$user$permissions$modules, ns)
            shinyjs::html("main_app_ui", as.character(ui_html))
          }, error = function(e) {
            logger::log_error("[UI] inject dashboard : {e$message}")
          })
        })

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

      tryCatch(
        .render_main_app(user, perms, mods, ns),
        error = function(e) {
          logger::log_error("[UI] .render_main_app ERREUR : {conditionMessage(e)}")
          logger::log_error(paste0("[UI] traceback : ",
            paste(utils::capture.output(traceback(1)), collapse = "
")))
          shiny::div(class = "alert alert-danger",
            shiny::icon("bug"),
            paste("Erreur du dashboard :", conditionMessage(e)))
        }
      )
    })
    outputOptions(output, "main_app_ui", suspendWhenHidden = FALSE)
