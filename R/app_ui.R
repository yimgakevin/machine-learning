# =============================================================================
# R/app_ui.R
# Interface utilisateur racine de l'application
# Malaria AI Decision System
# =============================================================================

#' UI racine de l'application
#'
#' @param request Objet de requête Shiny (pour bookmarking)
#' @return tagList de l'interface
#' @export
app_ui <- function(request) {
  shiny::tagList(
    # Activation de shinyjs + waiter + rintrojs
    shinyjs::useShinyjs(),
    waiter::useWaiter(),
    rintrojs::introjsUI(),
    waiter::waiterShowOnLoad(
      html  = shiny::tagList(
        waiter::spin_loaders(12, color = "#ffffff"),
        shiny::br(),
        shiny::p(
          # waiterShowOnLoad insère le HTML dans une chaîne JS délimitée par
          # des apostrophes : ne jamais utiliser d'apostrophe droite ici.
          "Chargement de l\u2019application…",
          style = "color:#fff; font-size:15px; margin-top:10px;"
        )
      ),
      color = "#2c3e50"
    ),

    # CSS global + drag-and-drop
    shiny::tags$head(
      shiny::tags$title("Malaria AI Decision System"),
      # Favicon embarqué (data URI) : évite un 404 /favicon.ico à chaque chargement.
      shiny::tags$link(
        rel = "icon", type = "image/svg+xml",
        href = "data:image/svg+xml,%3Csvg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 32 32'%3E%3Crect width='32' height='32' rx='8' fill='%23087f74'/%3E%3Ctext x='16' y='23' font-size='19' font-weight='700' text-anchor='middle' fill='white' font-family='Arial'%3EM%3C/text%3E%3C/svg%3E"
      ),
      shiny::tags$script(shiny::HTML(
        "document.documentElement.setAttribute('lang', 'fr');"
      )),
      shiny::tags$style(shiny::HTML("
        body { font-family: 'Segoe UI', Tahoma, Geneva, Verdana, sans-serif; }
        .login-page {
          position: fixed; inset: 0; z-index: 9999; overflow: auto;
          background: #071d2b;
          color: #f7fbfc;
          font-family: Inter, ui-sans-serif, system-ui, -apple-system, BlinkMacSystemFont, 'Segoe UI', sans-serif;
        }
        .login-page *, .login-page *::before, .login-page *::after { box-sizing: border-box; }
        .login-shell {
          position: relative; z-index: 1; min-height: 100%; width: min(1180px, 100%);
          margin: 0 auto; padding: 32px; display: grid; grid-template-columns: 1.15fr .85fr;
          align-items: center; gap: clamp(48px, 9vw, 140px);
        }
        .login-orb { position: fixed; border-radius: 999px; filter: blur(2px); pointer-events: none; }
        .login-orb-one { width: 44vw; height: 44vw; top: -22vw; left: -13vw; background: rgba(9, 190, 166, .18); }
        .login-orb-two { width: 36vw; height: 36vw; right: -15vw; bottom: -18vw; background: rgba(248, 180, 76, .15); }
        .login-hero { max-width: 570px; padding: 30px 0; }
        .login-brand-mark {
          width: 58px; height: 58px; display: grid; place-items: center; margin-bottom: 28px;
          border: 1px solid rgba(255,255,255,.3); border-radius: 18px; background: rgba(255,255,255,.1);
          box-shadow: 0 12px 32px rgba(0,0,0,.16); color: #55e0c6; font-size: 28px;
        }
        .login-eyebrow, .login-kicker { color: #76e8d2; font-size: 11px; font-weight: 800; letter-spacing: .15em; margin: 0 0 13px; }
        .login-hero h1 { max-width: 580px; margin: 0; color: #fff; font-size: clamp(34px, 4.2vw, 60px); line-height: 1.08; letter-spacing: -.045em; font-weight: 750; }
        .login-hero-copy { max-width: 480px; margin: 22px 0 30px; color: #b9ccd4; font-size: 17px; line-height: 1.65; }
        .login-feature-list { display: grid; gap: 13px; color: #dbe8eb; font-size: 14px; }
        .login-feature-list > div { display: flex; align-items: center; gap: 10px; }
        .login-feature-list i { color: #55e0c6; }
        .login-hero-footer { margin: 48px 0 0; color: #7f9ba5; font-size: 13px; font-weight: 600; }
        .login-panel-wrap { width: 100%; }
        .login-panel {
          width: min(100%, 440px); margin-left: auto; padding: clamp(28px, 4vw, 48px);
          color: #1c2c36; background: rgba(255,255,255,.98); border: 1px solid rgba(255,255,255,.65);
          border-radius: 24px; box-shadow: 0 24px 70px rgba(0, 0, 0, .28);
        }
        .login-panel-heading { margin-bottom: 28px; }
        .login-panel-heading h2 { margin: 0 0 8px; color: #102a3a; font-size: 30px; letter-spacing: -.035em; font-weight: 750; }
        .login-panel-heading p:last-child { margin: 0; color: #627782; font-size: 14px; line-height: 1.5; }
        .login-panel .login-kicker { color: #087f74; }
        .login-fields .form-group { margin-bottom: 19px; }
        .login-fields .shiny-input-container { width: 100%; max-width: 100%; }
        .login-fields .control-label { display: block; margin-bottom: 8px; color: #27414f; font-size: 13px; font-weight: 700; }
        .login-fields .form-control {
          display: block; width: 100%; height: 50px; padding: 0.75rem 1rem;
          border: 1px solid #d6e0e4; border-radius: 11px; box-shadow: none;
          background: #fff; color: #163443; font-size: 15px; line-height: 1.4;
          transition: border-color .2s, box-shadow .2s;
        }
        .login-fields .form-control::placeholder { color: #98aab2; }
        .login-fields .form-control:focus { border-color: #079587; box-shadow: 0 0 0 4px rgba(7,149,135,.13); }
        .login-options { display: flex; align-items: center; justify-content: space-between; gap: 12px; margin: 3px 0 24px; }
        .login-options .material-switch { margin: 0; color: #59707c; font-size: 13px; }
        .login-options a, .login-access-request a { color: #087f74; font-size: 13px; font-weight: 700; text-decoration: none; }
        .login-options a:hover, .login-access-request a:hover { color: #045f58; text-decoration: underline; }
        .login-submit.btn {
          width: 100%; height: 52px; border: 0; border-radius: 11px; background: #087f74; color: #fff;
          font-size: 15px; font-weight: 750; box-shadow: 0 10px 20px rgba(8,127,116,.22); transition: transform .2s, background .2s;
        }
        .login-submit.btn:hover, .login-submit.btn:focus { background: #056b62; color: #fff; transform: translateY(-1px); }
        .login-submit i { margin-left: 9px; }
        .login-access-request { margin: 22px 0 0; color: #647882; text-align: center; font-size: 13px; }
        .login-demo { margin-top: 27px; padding-top: 18px; border-top: 1px solid #e4ebed; color: #60757e; font-size: 12px; }
        .login-demo summary { cursor: pointer; color: #4c636d; font-weight: 700; }
        .login-demo summary::marker { color: #087f74; }
        .login-demo-content { display: grid; gap: 7px; margin-top: 12px; }
        .login-demo code { display: inline-block; width: fit-content; padding: 4px 7px; border-radius: 5px; background: #f1f5f5; color: #35515d; font-size: 11px; }
        .login-security-note { margin: 21px 0 0; color: #91a1a7; text-align: center; font-size: 11px; }
        .login-security-note i { color: #087f74; }
        @media (max-width: 820px) {
          .login-shell { min-height: auto; grid-template-columns: 1fr; gap: 8px; padding: 28px 22px; }
          .login-hero { max-width: 540px; padding: 16px 0 18px; }
          .login-brand-mark { width: 48px; height: 48px; margin-bottom: 19px; border-radius: 15px; font-size: 22px; }
          .login-hero h1 { font-size: clamp(31px, 9vw, 46px); }
          .login-hero-copy, .login-feature-list { display: none; }
          .login-hero-footer { margin-top: 17px; }
          .login-panel { margin: 0 auto; }
          .login-orb-one { width: 70vw; height: 70vw; top: -35vw; left: -30vw; }
          .login-orb-two { width: 60vw; height: 60vw; }
        }
        @media (max-width: 420px) {
          .login-shell { padding: 18px 14px; }
          .login-panel { padding: 27px 22px; border-radius: 19px; }
          .login-options { align-items: flex-start; flex-direction: column; }
        }
        /* Application shell: shared visual system for every authenticated page */
        .wrapper, .content-wrapper { background: #f4f7f8; }
        .wrapper { min-height: 100vh; }
        .content-wrapper { min-height: calc(100vh - 57px); padding-bottom: 32px; }
        .content-header { padding: 28px 28px 10px; }
        .content { padding: 12px 28px 28px; }
        .content-header h1, .content h1, .content h2, .content h3 {
          color: #173340; font-weight: 750; letter-spacing: -.025em;
        }
        .main-header.navbar {
          min-height: 58px; border-bottom: 1px solid #e4ecee; background: rgba(255,255,255,.96) !important;
          box-shadow: 0 2px 12px rgba(20,53,65,.04);
        }
        .main-header .nav-link { color: #48616b !important; font-weight: 600; }
        .main-sidebar { background: #092b37 !important; box-shadow: 4px 0 20px rgba(10,42,54,.10); }
        .brand-link { height: 58px; display: flex; align-items: center; border-bottom: 1px solid rgba(255,255,255,.10) !important; }
        .brand-link .brand-text { color: #fff; font-weight: 750 !important; letter-spacing: -.02em; }
        .sidebar { padding: 14px 10px; }
        .nav-sidebar .nav-header { margin: 18px 10px 7px; color: #8eabb3; font-size: 10px; font-weight: 800; letter-spacing: .12em; }
        .nav-sidebar .nav-link { margin: 3px 0; padding: 10px 12px; border-radius: 9px; color: #c7d6da !important; font-size: 14px; }
        .nav-sidebar .nav-link:hover { background: rgba(92,222,198,.12); color: #fff !important; }
        .nav-sidebar .nav-link.active { background: #087f74 !important; box-shadow: 0 7px 16px rgba(0,0,0,.16); color: #fff !important; }
        .nav-sidebar .nav-link .nav-icon { color: #73ddcc !important; }
        .nav-sidebar .nav-treeview { padding-left: 8px; }
        .card, .bs4-card {
          border: 1px solid #e2eaed; border-radius: 14px; box-shadow: 0 5px 18px rgba(24,57,68,.055);
          overflow: hidden;
        }
        .card-header { padding: 15px 19px; border-bottom: 1px solid #e8eff1; background: #fff; }
        .card-title { color: #203e4b; font-size: 15px; font-weight: 750; }
        .card-body { padding: 20px; }
        .card.card-outline { border-top-width: 3px; }
        .card-header.bg-primary, .card-header.bg-info, .card-header.bg-success, .card-header.bg-dark {
          border: 0; background: linear-gradient(115deg, #087f74, #0b9d8e) !important; color: #fff;
        }
        .card-header.bg-info { background: linear-gradient(115deg, #126b8b, #2097b6) !important; }
        .card-header.bg-success { background: linear-gradient(115deg, #08755e, #15a47f) !important; }
        .card-header.bg-dark { background: linear-gradient(115deg, #193c4a, #285566) !important; }
        .card-header[class*='bg-'] .card-title, .card-header[class*='bg-'] .btn-tool { color: #fff !important; }
        .small-box, .info-box {
          border-radius: 14px; overflow: hidden; box-shadow: 0 5px 18px rgba(24,57,68,.075); transition: transform .2s, box-shadow .2s;
        }
        .small-box:hover, .info-box:hover { transform: translateY(-2px); box-shadow: 0 12px 26px rgba(24,57,68,.12); }
        .small-box .inner { padding: 18px; }
        .small-box h3, .info-box-number { font-weight: 800; letter-spacing: -.025em; }
        .small-box .icon > i { font-size: 64px; opacity: .18; top: 14px; }
        .btn { border-radius: 8px; font-weight: 700; box-shadow: none; transition: transform .16s, box-shadow .16s; }
        .btn:hover { transform: translateY(-1px); box-shadow: 0 5px 12px rgba(18,58,70,.14); }
        .btn-primary, .btn-success { border-color: #087f74; background: #087f74; }
        .btn-primary:hover, .btn-primary:focus, .btn-success:hover, .btn-success:focus { border-color: #056b62; background: #056b62; }
        .btn-info { border-color: #167b9c; background: #167b9c; }
        .btn-outline-primary { color: #087f74; border-color: #087f74; }
        .btn-outline-primary:hover { background: #087f74; }
        .form-control, .selectize-input, .bootstrap-select .dropdown-toggle {
          min-height: 40px; border: 1px solid #d7e2e5 !important; border-radius: 8px !important;
          color: #26434e; background: #fff; box-shadow: none !important;
        }
        .form-control:focus, .selectize-input.focus, .bootstrap-select.show .dropdown-toggle {
          border-color: #079587 !important; box-shadow: 0 0 0 3px rgba(7,149,135,.13) !important;
        }
        label, .control-label { color: #385561; font-size: 13px; font-weight: 700; }
        .selectize-dropdown, .dropdown-menu { border: 1px solid #dce7e9; border-radius: 9px; box-shadow: 0 12px 26px rgba(19,53,65,.14); }
        .nav-tabs { gap: 5px; border-bottom: 1px solid #dce6e9; }
        .nav-tabs .nav-link { border: 0; border-radius: 8px 8px 0 0; color: #607983; font-weight: 700; }
        .nav-tabs .nav-link.active { border-bottom: 3px solid #087f74; background: #edf9f7; color: #086b62; }
        .table { color: #28434e; font-size: 13px; }
        .table thead th { border-bottom: 1px solid #d9e5e8; background: #f2f7f8; color: #49636d; font-size: 11px; font-weight: 800; letter-spacing: .045em; text-transform: uppercase; }
        .table td, .table th { padding: 12px 14px; border-top-color: #edf2f3; vertical-align: middle; }
        .dataTables_wrapper .dataTables_filter input, .dataTables_wrapper .dataTables_length select { border: 1px solid #d7e2e5; border-radius: 7px; padding: 5px 8px; }
        .dataTables_wrapper .dataTables_paginate .paginate_button.current { border: 0 !important; border-radius: 6px; background: #087f74 !important; color: #fff !important; }
        .alert { border: 0; border-radius: 10px; font-weight: 600; }
        .modal-content { overflow: hidden; border: 0; border-radius: 15px; box-shadow: 0 20px 60px rgba(15,46,58,.24); }
        .modal-header { border-bottom: 1px solid #e6eef0; background: #f8fbfb; }
        .modal-footer { border-top: 1px solid #e6eef0; }
        .irs--shiny .irs-bar, .irs--shiny .irs-handle { border-color: #087f74; background: #087f74; }
        .shiny-notification { border-radius: 10px; box-shadow: 0 10px 30px rgba(15,46,58,.18); }
        @media (max-width: 767.98px) {
          .content-header { padding: 18px 16px 6px; }
          .content { padding: 10px 16px 22px; }
          .card-body { padding: 16px; }
          .card-header { padding: 13px 16px; }
          .small-box .inner { padding: 15px; }
          .small-box h3 { font-size: 24px; }
          .table-responsive, .dataTables_wrapper { overflow-x: auto; -webkit-overflow-scrolling: touch; }
          .dataTables_wrapper .dataTables_filter, .dataTables_wrapper .dataTables_length { float: none; margin: 10px 0; text-align: left; }
          .btn { min-height: 38px; }
          .selectize-input, .bootstrap-select .dropdown-toggle, .form-control { min-height: 44px; }
        }
        #db-banner {
          display: none; position: fixed; bottom: 0; left: 0; right: 0;
          background: #c0392b; color: #fff; text-align: center;
          padding: 10px; z-index: 9998; font-weight: 600;
        }

        /* Zone drag-and-drop : mise en forme du fileInput */
        .shiny-input-container:has(input[type='file']) {
          display: flex; justify-content: center;
        }
        /* Effet hover sur la zone de dépôt */
        .drop-zone-hover {
          border-color: #2ecc71 !important;
          background:
            linear-gradient(135deg, #eafaf1 0%, #d5f5e3 100%) !important;
        }
        /* S'assurer que les sous-menus ouverts sont visibles */
        .nav-sidebar .menu-open > .nav-treeview {
          display: block !important;
        }
        /* Fix pour tab-pane dans le renderUI dynamique */
        .content-wrapper .tab-pane {
          display: none !important;
        }
        .content-wrapper .tab-pane.active {
          display: block !important;
        }
      ")),

      # Design system moderne : la pile de polices CSS utilise "Inter" si elle
      # est installée localement, sinon ui-sans-serif / Segoe UI. Aucun appel
      # réseau externe (Google Fonts retiré) : l'application reste utilisable
      # hors ligne et aucun ERR_BLOCKED_BY_ORB n'est généré.
      # Inline (et non via www/) : le dossier www n'est pas servi par tous les
      # modes de lancement (runApp sur objet shinyApp). includeCSS embarque le
      # contenu au moment de la construction de l'UI.
      # Design system Tailwind 4 (frontend/shiny.css → npm run build:shiny) :
      # tokens de marque + utilities scannées depuis les sources R + reskin
      # AdminLTE. Remplace modern_theme.css.
      shiny::includeCSS("www/tailwind_shiny.css"),

      # Moteur i18n : traduction DOM complète FR<->EN (chargé avant le
      # binding Shiny pour enregistrer le handler custom à temps)
      shiny::includeScript("www/i18n_dom.js"),

      # ── Réinitialisation du Treeview + Tab switching fix ─────────────────
      shiny::tags$script(shiny::HTML("
        // Shiny ne détecte un changement de visibilité des sorties que sur
        // les événements Bootstrap (shown/hidden.bs.tab, shown.bs.collapse).
        // La navigation latérale étant gérée manuellement ci-dessous, on
        // déclenche « shown.bs.tab » après chaque affichage de pane pour que
        // Shiny réveille les sorties suspendues du pane (sinon elles restent
        // vides). Ne pas utiliser d'apostrophe droite dans ce script.
        function notifyTabShown(pane) {
          if (!pane || !window.jQuery) return;
          var el = pane.jquery ? pane : jQuery(pane);
          el.trigger('shown.bs.tab');
        }

        // ── Garde-fou Leaflet : ne jamais re-rendre un widget masqué ────────
        // Le binding leaflet 2.2.3 recrée la carte à chaque renderValue. Si
        // le conteneur est caché (onglet inactif), doRenderValue diffère
        // l'initialisation (layerManager non créé) alors qu'un timer de
        // 100 ms (layeradd/layerremove du rendu précédent) appelle
        // map.layerManager.getVisibleGroups() → TypeError. On mémorise la
        // dernière valeur reçue et on ne l'applique qu'une fois visible.
        (function() {
          if (!window.Shiny || !Shiny.outputBindings ||
              Shiny.outputBindings.__leafletGuard) return;
          var origRegister = Shiny.outputBindings.register;
          if (typeof origRegister !== 'function') return;
          var pending = [];
          function visible(el) {
            return !!(el && el.isConnected && el.offsetWidth > 0 &&
                      el.offsetHeight > 0);
          }
          function flush(el) {
            if (!el || !el.__leafletPending) return;
            if (!el.isConnected) {
              delete el.__leafletPending;
              delete el.__leafletRender;
              return;
            }
            if (!visible(el)) return;
            var data = el.__leafletPending;
            var fn = el.__leafletRender;
            delete el.__leafletPending;
            delete el.__leafletRender;
            if (fn) {
              try { fn(data); } catch (e) {}
            }
          }
          function flushAll() {
            for (var i = pending.length - 1; i >= 0; i--) {
              var el = pending[i];
              if (!el.isConnected || !el.__leafletPending) {
                pending.splice(i, 1);
                continue;
              }
              if (visible(el)) {
                pending.splice(i, 1);
                flush(el);
              }
            }
          }
          if (window.jQuery) {
            jQuery(document).on(
              'shown.bs.tab shown.bs.collapse shown.htmlwidgets',
              function() { setTimeout(flushAll, 20); });
          }
          window.addEventListener('resize', function() {
            setTimeout(flushAll, 60);
          });
          setInterval(flushAll, 300);
          Shiny.outputBindings.register = function(binding, name) {
            if (name === 'leaflet' && binding &&
                typeof binding.renderValue === 'function' &&
                !binding.__leafletGuarded) {
              var origRender = binding.renderValue;
              binding.renderValue = function(el, data) {
                if (data && data.x !== null &&
                    (el.offsetWidth === 0 || el.offsetHeight === 0)) {
                  el.__leafletPending = data;
                  el.__leafletRender = function(d) {
                    return origRender.call(binding, el, d);
                  };
                  if (pending.indexOf(el) < 0) pending.push(el);
                  return;
                }
                delete el.__leafletPending;
                delete el.__leafletRender;
                return origRender.call(binding, el, data);
              };
              binding.__leafletGuarded = true;
            }
            return origRegister.call(this, binding, name);
          };
          Shiny.outputBindings.__leafletGuard = true;
        })();

        // ── Plotly : retirer le logo Plotly des barres d'outils ─────────────
        // Chaque modebar Plotly embarque un SVG « plotly-logomark » contenant
        // <g id=\"symbol\"> : plusieurs graphiques sur la même page dupliquent
        // donc cet id (DOM invalide, sélecteurs #symbol ambigus). Le logo
        // n'est d'aucune utilité ici : on le retire dès son insertion.
        (function() {
          function removeLogos(root) {
            if (!root || root.nodeType !== 1) return;
            if (root.classList && root.classList.contains('modebar-btn--logo')) {
              root.remove();
              return;
            }
            var list = root.querySelectorAll ? root.querySelectorAll('.modebar-btn--logo') : [];
            for (var i = 0; i < list.length; i++) {
              try { list[i].remove(); } catch (e) {}
            }
          }
          if (window.MutationObserver && document.documentElement) {
            var mo = new MutationObserver(function(muts) {
              for (var i = 0; i < muts.length; i++) {
                var added = muts[i].addedNodes;
                for (var j = 0; j < added.length; j++) {
                  if (added[j].nodeType === 1) removeLogos(added[j]);
                }
              }
            });
            mo.observe(document.documentElement, { childList: true, subtree: true });
          }
          removeLogos(document.body);
        })();

        // Active un onglet de premier niveau (panes shiny-tab-*) et
        // synchronise l'etat actif de la sidebar. Utilise au demarrage
        // (bs4Dash ne pose pas la classe active lors d'un rendu renderUI)
        // et par la navigation laterale.
        function activateTopTab(tabName) {
          if (!tabName) return null;
          document.querySelectorAll(
            '.content-wrapper .tab-pane[id^=shiny-tab-]'
          ).forEach(function(pp) {
            pp.classList.remove('active', 'show');
          });
          var t = document.getElementById('shiny-tab-' + tabName);
          if (!t) return null;
          t.classList.add('active', 'show');
          document.querySelectorAll(
            '.main-sidebar li a[data-value]'
          ).forEach(function(a) {
            a.classList.toggle('active',
              a.getAttribute('data-value') === tabName);
          });
          notifyTabShown(t);
          if (window.Shiny && Shiny.setInputValue) {
            window.__lastTabSent = tabName;
            Shiny.setInputValue('auth-active_tab_js', tabName,
                                { priority: 'event' });
          }
          setTimeout(function() {
            if (window.Plotly) {
              jQuery(t).find('.js-plotly-plot').each(function() {
                try { Plotly.Plots.resize(this); } catch (e) {}
              });
            }
          }, 200);
          return t;
        }

        function ensureInitialTab() {
          if (!document.querySelector(
                '.content-wrapper .tab-pane[id^=shiny-tab-].active')) {
            activateTopTab('import');
          }
        }

        // ── Fonction de réinitialisation du treeview sidebar ──────────────
        function reinitSidebarTree() {
          var items = document.querySelectorAll(
            '.nav-sidebar .nav-item.has-treeview'
          );
          if (items.length === 0) return false;

          items.forEach(function(item) {
            var link = item.querySelector(':scope > .nav-link');
            if (!link || link.getAttribute('data-tree-ok') === '1') return;
            link.setAttribute('data-tree-ok', '1');

            link.addEventListener('click', function(e) {
              e.preventDefault();
              e.stopPropagation();

              var isOpen = item.classList.contains('menu-open');

              var parent = item.parentElement;
              if (parent) {
                parent.querySelectorAll(
                  ':scope > .nav-item.has-treeview.menu-open'
                ).forEach(function(sib) {
                  if (sib !== item) {
                    sib.classList.remove('menu-open');
                    var subSib = sib.querySelector('.nav-treeview');
                    if (subSib) subSib.style.display = 'none';
                  }
                });
              }

              item.classList.toggle('menu-open', !isOpen);
              var sub = item.querySelector('.nav-treeview');
              if (sub) sub.style.display = isOpen ? 'none' : 'block';
            });
          });
          return true;
        }

        // ── Fix pour le tab switching dans renderUI dynamique ─────────────
        // Les clics de la sidebar sont désormais gérés par un unique
        // gestionnaire délégué (.main-sidebar li a[data-value]) qui appelle
        // activateTopTab() : bascule du pane, synchronisation de la classe
        // active de la sidebar, notifyTabShown() (réveil des sorties
        // suspendues), envoi de auth-active_tab_js et resize ciblé Plotly.
        // Les anciens gestionnaires click.fixTabs / click.fixSubTabs
        // faisaient doublon (double shown.bs.tab, double resize) ; la
        // fonction est conservée comme point d'extension sans effet.
        function fixTabSwitching() {
          return true;
        }

        // ── Écouter shiny:value pour détecter le rendu du dashboard ───────
        $(document).on('shiny:value', function(event) {
          var targetId = (event.target && event.target.id) ?
            event.target.id : '';
          if (targetId.indexOf('main_app_ui') === -1) return;

          [0, 100, 300, 900, 2500].forEach(function(delay) {
            setTimeout(function() {
              reinitSidebarTree();
              fixTabSwitching();
              ensureInitialTab();
            }, delay);
          });
          // Traduction i18n une fois la sidebar rendue
          [800, 2500, 5000].forEach(function(delay) {
            setTimeout(applyI18n, delay);
          });
        });

        // ── Garde-fou : custom message handler ──────────────────────────
        Shiny.addCustomMessageHandler('reinitAdminLTESidebar', function(msg) {
          var delay = (msg && msg.delay) ? msg.delay : 0;
          setTimeout(function() {
            reinitSidebarTree();
            fixTabSwitching();
          }, delay);
        });

        // ── Mémorisation : renvoyer le jeton du cookie au serveur ────────
        function lireCookie(nom) {
          var parts = document.cookie.split('; ');
          for (var i = 0; i < parts.length; i++) {
            if (parts[i].indexOf(nom + '=') === 0) {
              return parts[i].substring(nom.length + 1);
            }
          }
          return null;
        }
        // Dès que Shiny est prêt (et une fois de plus après quelques secondes,
        // au cas où la session démarre après le premier envoi)
        function envoyerJeton() {
          var tok = lireCookie('mala_remember_sess');
          if (tok && typeof Shiny.setInputValue === 'function') {
            Shiny.setInputValue('auth-remember_token', tok, { priority: 'event' });
          }
        }
        $(document).on('shiny:sessioninitialized', envoyerJeton);
        $(document).on('shiny:connected', function() {
          setTimeout(envoyerJeton, 500);
          setTimeout(envoyerJeton, 3000);
        });

        // ── Keep-alive websocket ─────────────────────────────────────────
        // Certains navigateurs embarqués coupent les websockets inactifs
        // après ~60 s. Un ping régulier maintient la connexion vivante
        // pendant les entraînements ML longs (future_promise en worker).
        setInterval(function() {
          if (window.Shiny && Shiny.shinyapp && Shiny.shinyapp.$socket &&
              Shiny.setInputValue) {
            Shiny.setInputValue('keepalive_ts', Date.now(), { priority: 'event' });
            // Onglet actif : le binding bs4Dash de la sidebar ne délivre pas
            // input$sidebar_menu de façon fiable — on le déduit du DOM et
            // on l'envoie par le canal qui fonctionne (setInputValue).
            var pane = document.querySelector(
              '.content-wrapper .tab-pane[id^=shiny-tab-].active');
            var tabId = (pane && pane.id.indexOf('shiny-tab-') === 0)
              ? pane.id.replace('shiny-tab-', '') : null;
            if (tabId && window.__lastTabSent !== tabId) {
              window.__lastTabSent = tabId;
              Shiny.setInputValue('auth-active_tab_js', tabId,
                                  { priority: 'event' });
            }
          }
        }, 5000);

        // Réception de l'écho serveur : tout message entrant réarme le
        // watchdog de session de shiny.js (fermeture silencieuse sinon).
        Shiny.addCustomMessageHandler('malaria-keepalive', function(msg) { });

        // ── Navigation déterministe ──────────────────────────────────────
        // Le binding bs4Dash de la sidebar ne délivre pas input$sidebar_menu
        // et l'activation des panes est capricieuse. On gère nous-mêmes :
        // clic → bascule immédiate du pane + envoi de l'onglet au serveur
        // (visited_tabs → calcul à la demande instantané).
        $(document).on('click', '.main-sidebar li a[data-value]', function() {
          var tv = $(this).attr('data-value');
          if (!tv) return;
          window.__lastTabClicked = tv;
          activateTopTab(tv);
        });

        // NOTE : l'ancien mécanisme « healOutputs » (appels manuels à
        // Shiny.renderContent toutes les 5 s et 400 ms après chaque
        // shiny:value) a été supprimé. En Shiny 1.13, HtmlOutputBinding
        // passe par renderContentAsync qui délie puis attend le chargement
        // des dépendances avant d'insérer le HTML : le heal, déclenché
        // pendant cette attente, réinsérait le contenu en parallèle et
        // provoquait des doubles bindings (« Duplicate input/output IDs »)
        // ainsi que des rendus multiples de toute l'UI.

        // ── Recovery automatique de session ──────────────────────────────
        // Les tempêtes de messages du démarrage (rendu UI complet, rendus
        // plotly initiaux) peuvent couper le websocket. shiny.js affiche
        // l'overlay « Déconnecté » et tente quelques reconnexions ; sans
        // succès il abandonne. On recharge la page automatiquement
        // (5 tentatives max) : le jeton souvenir (posé à chaque connexion)
        // relogue l'utilisateur sans action manuelle.
        var __recoTries = 0;
        $(document).on('shiny:connected', function() { __recoTries = 0; });
        $(document).on('shiny:disconnected', function() {
          __recoTries++;
          if (__recoTries <= 5) {
            setTimeout(function() { location.reload(); }, 4000);
          }
        });

        // ── i18n : traduction côté client de la sidebar ──────────────────
        // Le serveur envoie {lang, dict} ; on stocke l'état et on applique
        // dès que la sidebar existe (après le rendu du main_app_ui).
        var __i18nState = null;
        Shiny.addCustomMessageHandler('malaria-i18n', function(msg) {
          __i18nState = msg;
          applyI18n();
        });

        function applyI18n() {
          if (!__i18nState || !__i18nState.lang || __i18nState.lang === 'fr') return;
          var dict = __i18nState.dict || {};
          var dico = dict[__i18nState.lang] || {};

          function trad(cleFr) {
            if (cleFr === undefined || cleFr === null) return null;
            var t = dico[cleFr];
            return (typeof t === 'string' && t.length) ? t : null;
          }

          // 1. Items de menu : <a data-value='...'><i/><p>Label</p></a>
          var cleParDataValue = {
            'import': 'menu.import', 'dashboard': 'menu.dashboard',
            'manipulation_r': 'menu.manipulation_r', 'tendances': 'menu.tendances',
            'stats': 'menu.stats', 'regression': 'menu.regression',
            'tests': 'menu.tests', 'carte_interactive': 'menu.carte_interactive',
            'carte_statique': 'menu.carte_statique', 'profil_regional': 'menu.profil_regional',
            'hotspots': 'menu.hotspots',
            'agent_ia': 'menu.agent_ia', 'predictions': 'menu.predictions',
            'ml_predictions': 'menu.ml_predictions', 'risque': 'menu.risque',
            'anomalies': 'menu.anomalies', 'survie': 'menu.survie',
            'cox': 'menu.cox', 'climat': 'menu.climat',
            'simulation': 'menu.simulation', 'epidemio': 'menu.epidemio',
            'forecast': 'menu.forecast', 'ts_forecast': 'menu.ts_forecast',
            'indicateurs_oms': 'menu.indicateurs_oms', 'tes': 'menu.tes',
            'tes_kpis': 'menu.tes_kpis', 'cas_temoin': 'menu.cas_temoin',
            'longitudinales': 'menu.longitudinales', 'transversales': 'menu.transversales',
            'alertes': 'menu.alertes', 'notifications': 'menu.notifications',
            'qualite': 'menu.qualite', 'audit': 'menu.audit',
            'dhis2_export': 'menu.dhis2_export', 'rapports': 'menu.rapports',
            'accessibilite': 'menu.accessibilite', 'admin': 'menu.admin'
          };
          Object.keys(cleParDataValue).forEach(function(dv) {
            var t = trad(cleParDataValue[dv]);
            if (!t) return;
            // Les data-value sont des identifiants simples : sélecteur sans
            // guillemets pour rester compatible avec la chaîne R englobante.
            document.querySelectorAll(
              '.nav-sidebar .nav-link[data-value=' + dv + '] p'
            ).forEach(function(p) { p.textContent = t; });
          });

          // 2. En-têtes de groupes : <li class='nav-header'>Analyses</li>
          var headers = { 'menu.analyses': 'Analyses', 'menu.cartographie': 'Cartographie',
            'menu.epidemiologie': 'Épidémiologie', 'menu.avance': 'Avancé',
            'menu.etudes': 'Études', 'menu.donnees': 'Données' };
          document.querySelectorAll('.nav-sidebar .nav-header').forEach(function(h) {
            var courant = h.textContent.trim();
            Object.keys(headers).forEach(function(cle) {
              if (courant === headers[cle]) {
                var t = trad(cle);
                if (t) h.textContent = t;
              }
            });
          });

          // 3. Items parents de groupes (sans data-value) : correspondance
          //    par libellé courant, remplacement par la traduction.
          var parentsFR = { 'Analyses': 'menu.analyses', 'Cartographie': 'menu.cartographie',
            'Avancé': 'menu.avance', 'Épidémiologie': 'menu.epidemiologie',
            'Études': 'menu.etudes', 'Données': 'menu.donnees' };
          document.querySelectorAll('.nav-sidebar .nav-link:not([data-value]) p').forEach(function(p) {
            var cle = parentsFR[p.textContent.trim()];
            if (cle) {
              var t = trad(cle);
              if (t) p.textContent = t;
            }
          });
        }
      "))
    ),

    # Bannière connexion DB perdue
    shiny::tags$div(
      id = "db-banner",
      shiny::icon("database"), " ",
      "Connexion perdue — veuillez relancer l'application."
    ),

    # Module d'authentification (contient toute l'application après login)
    mod_authentification_ui("auth"),

    # Bouton d'aide flottant — visible sur toutes les pages
    mod_aide_ui("aide")
  )
}
