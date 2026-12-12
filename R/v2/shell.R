# =============================================================================
# R/v2/shell.R
# Coquille de la présentation v2 : barre latérale, barre supérieure, vues.
#
# Contrairement à l'application actuelle, la coquille est dans la page dès le
# chargement et simplement masquée jusqu'à la connexion. Plus rien n'est
# injecté après l'authentification.
# =============================================================================

#' Coquille de l'application
#' @param ns_auth Namespace du module de connexion (bouton de déconnexion,
#'   fiche utilisateur)
v2_coquille_ui <- function(ns_auth) {
  montes <- vapply(.v2_pilote, function(m) m$id, character(1))
  premier <- montes[1]

  # Droits régissant un élément de menu (par défaut : son propre module ;
  # NULL = toujours visible)
  droit_de <- function(item) {
    d <- item$droit %||% item$id
    if (is.null(d)) NULL else paste(d, collapse = " ")
  }

  # Tout élément du menu part masqué (classe v2-est-interdit) : le serveur
  # annonce les modules autorisés à la connexion, seuls ceux-ci apparaissent.
  # Les classes nav-link / nav-sidebar et l'attribut data-value reprennent
  # celles de la barre latérale actuelle : le tour guidé du module d'aide
  # (R/mod_aide.R) trouve ainsi ses cibles sans modification.
  menu <- lapply(.v2_menu, function(groupe) {
    items <- lapply(groupe$items, function(item) {
      monte <- item$id %in% montes
      classes <- c(
        "v2-nav-item", "nav-link", "v2-est-interdit",
        if (!monte) "v2-nav-item--inactive",
        if (identical(item$id, premier)) "is-active"
      )
      shiny::tags$a(
        href = if (monte) "#",
        class = paste(classes, collapse = " "),
        `data-view` = if (monte) item$id,
        `data-value` = item$id,
        `data-module` = droit_de(item),
        `aria-disabled` = if (!monte) "true",
        shiny::icon(item$icone, class = "v2-nav-icone"),
        shiny::tags$span(item$libelle)
      )
    })
    shiny::tagList(
      shiny::tags$div(
        class = "v2-nav-groupe v2-est-interdit",
        `data-si` = if (is.null(groupe$si)) NULL else paste(groupe$si, collapse = " "),
        groupe$groupe
      ),
      items
    )
  })

  vues <- lapply(.v2_pilote, function(m) {
    classes <- c("v2-view", if (identical(m$id, premier)) "is-active")
    shiny::tags$section(
      id = paste0("v2-vue-", m$id),
      class = paste(classes, collapse = " "),
      `data-view` = m$id,
      shiny::tags$header(
        class = "v2-view-header",
        shiny::tags$div(
          shiny::tags$h1(m$titre),
          shiny::tags$p(m$description)
        )
      ),
      shiny::uiOutput(paste0("v2_vue_", m$id))
    )
  })

  # Affichée quand aucun module monté n'est accessible au profil connecté
  vide <- shiny::tags$section(
    id = "v2-vue-vide", class = "v2-view v2-vide", `data-view` = "",
    shiny::tags$div(
      class = "callout callout-info",
      shiny::tags$div(class = "callout-titre", "Aucun module accessible"),
      "Votre profil ne donne accès à aucun des modules montés dans cette ",
      "interface. Les modules auxquels vous avez droit restent disponibles ",
      "dans l'application actuelle."
    )
  )

  shiny::tags$div(
    id = "app_shell", class = "v2-shell",
    shiny::tags$aside(
      class = "v2-sidebar", role = "navigation",
      `aria-label` = "Navigation principale",
      shiny::tags$div(
        class = "v2-marque",
        shiny::tags$div(class = "v2-marque-logo", shiny::icon("shield-heart")),
        shiny::tags$div(
          shiny::tags$div(class = "v2-marque-titre", "Malaria AI"),
          shiny::tags$div(class = "v2-marque-sous", "Decision System")
        )
      ),
      shiny::tags$nav(class = "v2-nav nav-sidebar", menu),
      shiny::tags$div(
        class = "v2-sidebar-footer",
        shiny::tags$span(class = "v2-puce", "Interface v2"),
        shiny::tags$div("Pilote — modules en cours de migration")
      )
    ),
    shiny::tags$div(
      class = "v2-main",
      shiny::tags$header(
        class = "v2-topbar",
        shiny::tags$div(
          class = "v2-topbar-contexte",
          shiny::tags$div(class = "v2-topbar-contexte-titre", "Surveillance du paludisme"),
          shiny::tags$div(class = "v2-topbar-contexte-sous", "Analyse et aide à la décision")
        ),
        shiny::tags$div(
          class = "v2-topbar-utilisateur",
          shiny::uiOutput(ns_auth("utilisateur")),
          shiny::actionButton(
            ns_auth("btn_logout"), shiny::icon("right-from-bracket"),
            class = "v2-btn-deconnexion", title = "Se déconnecter"
          )
        )
      ),
      shiny::tags$main(class = "v2-content", vide, vues)
    ),
    # Bouton d'aide flottant (guide + tour guidé), comme dans l'application
    # actuelle : module existant, monté sans modification
    mod_aide_ui("aide")
  )
}

#' Scripts de la coquille : navigation entre vues, droits d'accès au menu,
#' repli des cartes, affichage de la coquille après connexion, renvoi du jeton
#' « se souvenir de moi », signal de présence, reprise de session.
#'
#' Les événements shiny:* sont déclenchés par jQuery (shiny.js) : ils ne
#' passent pas par addEventListener, qui ne les reçoit jamais.
v2_js <- function() {
  shiny::tags$script(shiny::HTML("
    (function() {
      'use strict';

      // ── Navigation entre vues ────────────────────────────────────────
      function activerVue(view) {
        var items = document.querySelectorAll('.v2-nav-item[data-view]');
        var vues = document.querySelectorAll('.v2-view:not(.v2-vide)');
        for (var i = 0; i < items.length; i++) {
          items[i].classList.toggle('is-active', items[i].getAttribute('data-view') === view);
        }
        for (var j = 0; j < vues.length; j++) {
          vues[j].classList.toggle('is-active', vues[j].getAttribute('data-view') === view);
        }
        // Sans module accessible : message à la place d'une vue
        var vide = document.querySelector('.v2-view.v2-vide');
        if (vide) vide.classList.toggle('is-active', !view);
        var contenu = document.querySelector('.v2-content');
        if (contenu) contenu.scrollTop = 0;
        notifierVisibilite(document.querySelector('.v2-view.is-active') || contenu, !!view);
        // La vue active survit à un rechargement de la page (reprise de
        // session) : on la mémorise pour la durée de l'onglet.
        try {
          if (view) sessionStorage.setItem('v2_vue', view);
          else sessionStorage.removeItem('v2_vue');
        } catch (e) {}
        if (!view) return;
        // Les sorties d'une vue masquée sont suspendues par Shiny : le
        // redimensionnement les réveille, et redimensionne les graphiques.
        window.dispatchEvent(new Event('resize'));
        if (window.Shiny && Shiny.setInputValue) {
          Shiny.setInputValue('v2_view', view, { priority: 'event' });
        }
      }
      // Vue mémorisée, si elle correspond à un module monté et autorisé
      function vueMemorisee() {
        var sauve = null;
        try { sauve = sessionStorage.getItem('v2_vue'); } catch (e) {}
        var items = document.querySelectorAll('.v2-nav-item[data-view]');
        for (var i = 0; i < items.length; i++) {
          if (items[i].getAttribute('data-view') === sauve &&
              !items[i].classList.contains('v2-est-interdit')) return sauve;
        }
        return null;
      }

      // ── Droits d'accès : éléments du menu visibles selon le rôle ─────
      // Tout part masqué (classe posée côté serveur). Le serveur annonce les
      // modules autorisés à la connexion (message « v2-droits ») : seuls
      // ceux-ci apparaissent, comme dans le menu de l'application actuelle.
      function appliquerDroits(modules) {
        var autorise = function(liste) {
          var ids = (liste || '').split(/[ ]+/);
          for (var i = 0; i < ids.length; i++) {
            if (modules.indexOf(ids[i]) >= 0) return true;
          }
          return false;
        };
        var items = document.querySelectorAll('.v2-nav-item');
        for (var i = 0; i < items.length; i++) {
          var toujours = !items[i].hasAttribute('data-module');
          items[i].classList.toggle('v2-est-interdit',
            !(toujours || autorise(items[i].getAttribute('data-module'))));
        }
        // Libellés de groupe : condition propre, sinon visibles dès qu'un
        // élément du groupe l'est
        var enfants = document.querySelector('.v2-nav').children;
        for (var j = 0; j < enfants.length; j++) {
          var g = enfants[j];
          if (!g.classList.contains('v2-nav-groupe')) continue;
          var visible = g.hasAttribute('data-si') ? autorise(g.getAttribute('data-si')) : false;
          if (!g.hasAttribute('data-si')) {
            for (var k = j + 1; k < enfants.length &&
                 !enfants[k].classList.contains('v2-nav-groupe'); k++) {
              if (!enfants[k].classList.contains('v2-est-interdit')) visible = true;
            }
          }
          g.classList.toggle('v2-est-interdit', !visible);
        }
      }

      // ── Sorties devenues visibles ou masquées ─────────────────────────
      // Shiny ne recalcule pas une sortie tant que son élément est masqué
      // (sortie « suspendue »), et il ne révise cet état qu'à l'ouverture
      // d'un onglet ou d'une boîte Bootstrap. Une vue affichée par simple
      // changement de classe resterait donc vide (« en calcul ») tant que
      // l'utilisateur n'a pas cliqué un onglet du module. On lui signale le
      // changement par l'événement qu'il écoute lui-même à cette occasion.
      function notifierVisibilite(el, montre) {
        if (el && window.jQuery) {
          $(el).trigger(montre ? 'shown.sendOutputHiddenState'
                               : 'hidden.sendOutputHiddenState');
        }
      }

      // Repli d'une carte : les cartes v2 et les cartes AdminLTE rendues par
      // le serveur (dont le bouton dépend des scripts d'AdminLTE, absents ici)
      function replierCarte(carte, bouton) {
        carte.classList.toggle('is-collapsed');
        var icone = bouton.querySelector('i');
        if (icone) icone.className = carte.classList.contains('is-collapsed') ? 'fa fa-plus' : 'fa fa-minus';
        notifierVisibilite(carte, !carte.classList.contains('is-collapsed'));
        window.dispatchEvent(new Event('resize'));
      }

      document.addEventListener('click', function(ev) {
        var item = ev.target.closest('.v2-nav-item[data-view]');
        if (item) { ev.preventDefault(); activerVue(item.getAttribute('data-view')); return; }
        var bouton = ev.target.closest('.v2-card-toggle, [data-card-widget=\"collapse\"]');
        if (bouton) {
          ev.preventDefault();
          var carte = bouton.closest('.v2-card, .card');
          if (carte) replierCarte(carte, bouton);
        }
      });

      // ── Coquille visible après la connexion ──────────────────────────
      if (window.Shiny && Shiny.addCustomMessageHandler) {
        Shiny.addCustomMessageHandler('v2-droits', function(msg) {
          appliquerDroits(msg.modules || []);
        });
        Shiny.addCustomMessageHandler('v2-shell', function(msg) {
          document.body.classList.toggle('v2-is-logged', !!msg.show);
          if (msg.show) {
            var cible = vueMemorisee();
            var premier = document.querySelector('.v2-nav-item[data-view]:not(.v2-est-interdit)');
            if (!cible && premier) cible = premier.getAttribute('data-view');
            activerVue(cible);
          } else {
            // Déconnexion : le menu se referme jusqu'à la connexion suivante
            appliquerDroits([]);
            activerVue(null);
          }
        });
      }

      // ── Mémorisation : renvoyer le jeton du cookie au serveur ────────
      // Le cookie porte un nom propre au pilote : les cookies ne sont pas
      // isolés par port, un jeton de l'application actuelle (autre base)
      // arrivait sinon ici à chaque rechargement.
      function lireCookie(nom) {
        var parts = document.cookie.split('; ');
        for (var i = 0; i < parts.length; i++) {
          if (parts[i].indexOf(nom + '=') === 0) {
            return parts[i].substring(nom.length + 1);
          }
        }
        return null;
      }
      // Dès que la session est prête, et une seconde fois au cas où le
      // serveur ne la serait pas encore
      function envoyerJeton() {
        var tok = lireCookie('mala_remember_v3');
        if (tok && window.Shiny && Shiny.setInputValue) {
          Shiny.setInputValue('auth-remember_token', tok, { priority: 'event' });
        }
      }
      $(document).on('shiny:sessioninitialized', envoyerJeton);
      $(document).on('shiny:connected', function() {
        tentatives = 0;
        setTimeout(envoyerJeton, 500);
        setTimeout(envoyerJeton, 3000);
        // Session lente à démarrer (première d'un processus) : dernier essai
        setTimeout(envoyerJeton, 8000);
      });

      // ── Reprise de session ───────────────────────────────────────────
      // Le websocket peut être coupé (certains navigateurs embarqués le
      // ferment après une minute sans échange, mise en veille…). Shiny
      // affiche alors son voile sans chercher à se reconnecter. Comme dans
      // R/app_ui.R, on recharge la page (5 fois au plus) : le jeton souvenir
      // relogue l'utilisateur et la vue active est restaurée. On ne recharge
      // que si le serveur répond encore.
      var tentatives = 0;
      function annoncer(texte) {
        var voile = document.getElementById('shiny-disconnected-overlay');
        if (!voile) return;
        var encart = voile.querySelector('.v2-reconnexion');
        if (!encart) {
          encart = document.createElement('div');
          encart.className = 'v2-reconnexion';
          voile.appendChild(encart);
        }
        encart.textContent = texte;
      }
      function tenterReprise() {
        if (tentatives > 5) {
          annoncer('La connexion avec le serveur a été perdue. Rechargez la page pour vous reconnecter.');
          return;
        }
        fetch(location.pathname, { cache: 'no-store' })
          .then(function(reponse) {
            if (reponse.ok) { location.reload(); return; }
            annoncer('Le serveur ne répond plus. Relancez l’application, puis rechargez la page.');
          })
          .catch(function() {
            annoncer('Le serveur ne répond plus. Relancez l’application, puis rechargez la page.');
          });
      }
      $(document).on('shiny:disconnected', function() {
        tentatives++;
        // Le voile de Shiny est ajouté après le déclenchement de l'événement
        setTimeout(function() { annoncer('Connexion interrompue — reconnexion en cours…'); }, 0);
        setTimeout(tenterReprise, 4000);
      });

      // ── Signal de présence (toutes les 15 s) ─────────────────────────
      // Sans échange régulier, la session peut être fermée après quelques
      // minutes d'inactivité ; le serveur répond par un message vide.
      setInterval(function() {
        if (document.body.classList.contains('v2-is-logged') &&
            window.Shiny && Shiny.setInputValue) {
          Shiny.setInputValue('keepalive_ts', Date.now(), { priority: 'event' });
        }
      }, 15000);
      if (window.Shiny && Shiny.addCustomMessageHandler) {
        Shiny.addCustomMessageHandler('malaria-keepalive', function(msg) {});
      }
    })();
  "))
}
