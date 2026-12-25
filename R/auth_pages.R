# =============================================================================
# R/auth_pages.R
# Pages de connexion et d'inscription — UI pure (aucune logique serveur)
# =============================================================================

mod_authentification_ui <- function(id) {
  ns <- shiny::NS(id)

  pages <- list(
    # ── PAGE DE CONNEXION ────────────────────────────────────────────────────
    shiny::div(
      id = ns("login_page"), class = "login-page",
      shiny::div(class = "login-orb login-orb-one"),
      shiny::div(class = "login-orb login-orb-two"),
      shiny::div(
        class = "login-shell",
        shiny::tags$section(
          class = "login-hero",
          shiny::div(class = "login-brand-mark", shiny::icon("shield-heart")),
          shiny::p(class = "login-eyebrow", "DSAMID / SANTÉ PUBLIQUE"),
          shiny::h1("Une veille épidémiologique plus rapide, plus sûre."),
          shiny::p(
            class = "login-hero-copy",
            "Analysez, anticipez et coordonnez la réponse au paludisme depuis une plateforme sécurisée."
          ),
          shiny::div(
            class = "login-feature-list",
            shiny::div(shiny::icon("circle-check"), shiny::span("Données et analyses centralisées")),
            shiny::div(shiny::icon("circle-check"), shiny::span("Accès sécurisé par profil utilisateur")),
            shiny::div(shiny::icon("circle-check"), shiny::span("Aide à la décision en temps réel"))
          ),
          shiny::p(class = "login-hero-footer", "Malaria AI Decision System")
        ),
        shiny::tags$section(
          class = "login-panel-wrap",
          shiny::div(
            class = "login-panel",
            shiny::div(
              class = "login-panel-heading",
              shiny::p(class = "login-kicker", "ESPACE SÉCURISÉ"),
              shiny::h2("Bon retour"),
              shiny::p("Connectez-vous pour accéder à votre espace de surveillance.")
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
              shiny::actionLink(ns("link_forgot"), "Mot de passe oublié ?")
            ),
            shiny::actionButton(
              ns("btn_login"), shiny::tagList("Se connecter", shiny::icon("arrow-right")),
              class = "login-submit"
            ),
            shiny::p(
              class = "login-access-request", "Vous n'avez pas encore d'accès ? ",
              shiny::actionLink(ns("link_register"), "Demander un accès")
            ),
            shiny::tags$details(
              class = "login-demo",
              shiny::tags$summary(shiny::icon("circle-info"), " Comptes de démonstration"),
              shiny::tags$div(
                class = "login-demo-content",
                shiny::tags$code("admin / admin123"),
                shiny::tags$code("analyste / analyste123"),
                shiny::tags$code("viewer / viewer123 (Lecture seule)")
              )
            ),
            shiny::p(class = "login-security-note", shiny::icon("lock"), " Connexion chiffrée et accès journalisé")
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
          shiny::p(class = "login-eyebrow", "DSAMID / SANTÉ PUBLIQUE"),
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
            shiny::p(class = "login-security-note", shiny::icon("lock"), " Connexion chiffrée et accès journalisé")
          )
        )
      )
    )
  )

  # Traductions des deux écrans embarquées dans la page : le sélecteur de
  # langue agit dès le changement, sans attendre le dictionnaire complet
  # envoyé par le serveur (lors du premier affichage de l'application, celui-ci
  # peut mettre près d'une minute à arriver).
  dictionnaire <- shiny::tags$script(
    i18n_script_dictionnaire_ui(pages)
  )

  shiny::tagList(
    pages[[1]], pages[[2]], dictionnaire,
    shiny::uiOutput(ns("main_app_ui"))
  )
}
