// =============================================================================
// www/i18n_dom.js
// MOTEUR DE TRADUCTION DOM — couvre tous les nœuds texte de l'application
//
// Principe :
//   - Le dictionnaire arrive de deux façons : embarqué dans la page par
//     malaI18n.load(dictionnaire) — écran de connexion, traduction immédiate,
//     sans attendre le serveur — ou envoyé par le serveur via le message Shiny
//     "malaria-i18n-dom" (dictionnaire complet).
//   - Un MutationObserver traduit tout nouveau contenu ajouté au DOM
//   - Chaque nœud texte est normalisé (trim + collapse espaces) puis recherché
//     dans le dictionnaire ; si trouvé → remplacé
//   - Le texte d'ORIGINE de chaque nœud est mémorisé : on traduit toujours à
//     partir de l'origine, jamais à partir d'une traduction. Un aller-retour
//     FR → EN → FR restitue donc le texte exact de départ.
//   - La langue est mémorisée dans localStorage (mala_lang)
//   - Idempotent : ré-exécutions sans effet de bord
// =============================================================================

(function() {
  "use strict";

  var _lang = null;
  var _dict = null;        // FR -> EN
  var _reverseDict = null; // EN -> FR (libellé français d'origine)
  var _observer = null;
  var _processing = false;
  var _timer = null;
  // Mémoires des textes d'origine : nœud texte -> { src, der } (der = dernier
  // texte écrit par le moteur), élément -> { <attribut>, <attribut>_der }
  var _memoireTexte = typeof WeakMap !== "undefined" ? new WeakMap() : null;
  var _memoireAttr  = typeof WeakMap !== "undefined" ? new WeakMap() : null;

  function norm(text) {
    // espaces + apostrophes typographiques (') unifiés vers l'apostrophe ASCII
    return String(text)
      .replace(/\s+/g, " ").trim()
      .replace(/[\u2019\u2018\u0060\u00B4]/g, "'");
  }

  // Traduction d'un texte dans la langue courante ; null si le dictionnaire
  // n'a pas d'entrée ou si la traduction est le texte lui-même.
  function lookup(text) {
    if (!text || text.length < 2) return null;
    var n = norm(text);
    if (n.length < 2) return null;
    var t = null;
    if (_lang === "en" && _dict) t = _dict[n];
    else if (_lang === "fr" && _reverseDict) t = _reverseDict[n];
    if (!t || t === text) return null;
    return t;
  }

  // Fallback préfixe : le nœud texte commence par une clé du dictionnaire
  // (les nœuds HTML fusionnent souvent plusieurs segments, ex. « Nom ( »).
  // On remplace la clé par sa traduction et on conserve le suffixe.
  var _missCache = {};

  function lookupPrefix(n) {
    if (_missCache[n] !== undefined) return _missCache[n];
    var res = lookupPrefixLongest(n, 4);
    if (res === null) _missCache[n] = false;
    return res;
  }

  // Plus longue clé préfixe de n, de longueur >= minLen, suivie d'une
  // frontière de mot (espace ou ponctuation).
  function lookupPrefixLongest(n, minLen) {
    var res = null;
    var dict = (_lang === "en") ? _dict : _reverseDict;
    if (!dict || n.length < minLen) return null;
    for (var key in dict) {
      // key.length == n.length autorisé : correspondance exacte du reste
      if (key.length < minLen || key.length > n.length) continue;
      if (n.lastIndexOf(key, 0) === 0) {
        var ch = n.charAt(key.length);
        // ch === "" : la clé couvre tout le reste (correspondance exacte)
        if (ch === "" || /[\s(,;:.!?)/-]/.test(ch)) {
          if (res === null || key.length > res.key.length) {
            res = { key: key, tr: dict[key] };
          }
        }
      }
    }
    return res;
  }

  // Écrit une traduction en conservant les espaces de bord de l'origine
  // (« Se connecter » suivi d'une icône).
  function ecrireTexte(node, memoire, src, trad) {
    var cible = src.match(/^\s*/)[0] + trad + src.match(/\s*$/)[0];
    if (node.textContent !== cible) node.textContent = cible;
    memoire.der = cible;
  }

  function translateTextNode(node) {
    if (!node || node.nodeType !== 3) return;
    var actuel = node.textContent;

    // Mémoire de l'origine : première rencontre, ou texte posé par
    // l'application lui-même (ni l'origine ni notre dernière traduction).
    var memoire = _memoireTexte ? _memoireTexte.get(node) : null;
    if (!memoire || (actuel !== memoire.src && actuel !== memoire.der)) {
      memoire = { src: actuel, der: null };
      if (_memoireTexte) _memoireTexte.set(node, memoire);
    }
    var src = memoire.src;

    var t = lookup(src);
    if (t) { ecrireTexte(node, memoire, src, t); return; }

    // fallback préfixe itératif (EN uniquement) : traduit le plus long
    // préfixe connu, puis continue sur le reste (paragraphes composés de
    // plusieurs segments traduits séparément). Clés < 12 caractères
    // ignorées pour éviter les faux positifs (« Année » → « Year en »).
    if (_lang === "en" && _dict) {
      var n = norm(src);
      if (n.length > 20) {
        var out = "", rest = n, changed = false, guard = 0;
        while (rest.length >= 2 && guard++ < 8) {
          // segment restant identique à une clé : traduction directe
          if (_dict[rest] !== undefined) {
            out += _dict[rest];
            rest = "";
            changed = true;
            break;
          }
          var hit = lookupPrefixLongest(rest, 12);
          if (!hit) break;
          out += hit.tr;
          rest = rest.slice(hit.key.length);
          changed = true;
          // séparer l'espace initial pour permettre l'enchaînement
          var m = rest.match(/^\s+/);
          if (m) { out += " "; rest = rest.slice(m[0].length); }
        }
        if (changed) {
          if (actuel !== out + rest) node.textContent = out + rest;
          memoire.der = out + rest;
          return;
        }
      } else if (_missCache[n] === undefined) {
        var hit2 = lookupPrefix(n);
        if (hit2 && hit2.tr !== hit2.key) {
          var rest2 = n.slice(hit2.key.length);
          if (!/[A-Za-z\u00C0-\u024F]/.test(rest2)) {
            var cible2 = hit2.tr + rest2;
            if (actuel !== cible2) node.textContent = cible2;
            memoire.der = cible2;
            return;
          }
        }
      }
    }

    // Aucune traduction dans cette langue : le texte d'origine doit être affiché
    if (actuel !== src) { node.textContent = src; memoire.der = src; }
  }

  function skipNode(node) {
    var p = node.parentElement;
    if (!p) return true;
    var tag = p.tagName;
    return tag === "SCRIPT" || tag === "STYLE" ||
           tag === "TEXTAREA" || tag === "NOSCRIPT" ||
           (tag === "INPUT" && p.type === "hidden");
  }

  // Même logique que les nœuds texte, pour un attribut (espaces réservés,
  // infobulles). Un attribut posé ou changé par l'application devient la
  // nouvelle origine.
  function traduireAttribut(el, nom, lire, ecrire) {
    var actuel = lire(el);
    if (!actuel) return;
    var memoire = _memoireAttr ? _memoireAttr.get(el) : null;
    if (!memoire) {
      memoire = {};
      if (_memoireAttr) _memoireAttr.set(el, memoire);
    }
    if (memoire[nom] === undefined ||
        (actuel !== memoire[nom] && actuel !== memoire[nom + "_der"])) {
      memoire[nom] = actuel;
    }
    var cible = lookup(memoire[nom]) || memoire[nom];
    if (actuel !== cible) ecrire(el, cible);
    memoire[nom + "_der"] = cible;
  }

  function traduireListe(elements, nom, lire, ecrire) {
    for (var i = 0; i < elements.length; i++) {
      var el = elements[i];
      if (el.tagName === "SCRIPT" || el.tagName === "STYLE") continue;
      traduireAttribut(el, nom, lire, ecrire);
    }
  }

  function translateElement(root) {
    if (!root || _processing || !_lang) return;
    _processing = true;
    try {
      // Text nodes
      var walker = document.createTreeWalker(root, NodeFilter.SHOW_TEXT, null, false);
      var nodes = [];
      var n;
      while ((n = walker.nextNode())) { if (!skipNode(n)) nodes.push(n); }
      for (var i = 0; i < nodes.length; i++) translateTextNode(nodes[i]);

      // Placeholders
      traduireListe(root.querySelectorAll("input[placeholder], textarea[placeholder]"),
        "placeholder",
        function (el) { return el.placeholder; },
        function (el, v) { el.placeholder = v; });

      // Title attributes
      traduireListe(root.querySelectorAll("[title]"), "title",
        function (el) { return el.getAttribute("title"); },
        function (el, v) { el.setAttribute("title", v); });

      // data-original-title (tooltips Bootstrap)
      traduireListe(root.querySelectorAll("[data-original-title]"), "data-original-title",
        function (el) { return el.getAttribute("data-original-title"); },
        function (el, v) { el.setAttribute("data-original-title", v); });
    } catch (e) {
      // silencieux — la traduction ne doit jamais casser l'app
    } finally {
      _processing = false;
    }
  }

  function scheduleScan() {
    if (_timer) clearTimeout(_timer);
    _timer = setTimeout(function() { translateElement(document.body); }, 150);
  }

  function startObserver() {
    if (_observer) return;
    _observer = new MutationObserver(function(muts) {
      if (_processing) return;
      for (var i = 0; i < muts.length; i++) {
        if (muts[i].type === "childList" &&
            (muts[i].addedNodes.length > 0 || muts[i].type === "characterData")) {
          scheduleScan();
          return;
        }
      }
    });
    _observer.observe(document.body, { childList: true, subtree: true });
    window.addEventListener("resize", scheduleScan);
  }

  function loadDictionary(dict) {
    _dict = {};
    _reverseDict = {};
    var raw = dict || {};
    for (var key in raw) {
      // Normaliser les clés : les chaînes du code R ont parfois des espaces
      // initiales/finales que le rendu HTML fusionne de toute façon.
      var k = norm(key), v = raw[key], vn = norm(v);
      if (!k || !vn) continue;
      if (vn !== k) {
        // Même libellé français dans plusieurs fichiers du dictionnaire : la
        // première entrée l'emporte, pour qu'un aller-retour EN → FR rende
        // toujours le même texte.
        if (_dict[k] === undefined) _dict[k] = vn;
        if (_reverseDict[vn] === undefined) _reverseDict[vn] = k;
      }
    }
    _missCache = {};
  }

  function applyLanguage(lang) {
    _lang = lang;
    _missCache = {};
    try { localStorage.setItem("mala_lang", lang); } catch (e) {}
    scheduleScan();
    setTimeout(scheduleScan, 800);
    setTimeout(scheduleScan, 2500);
  }

  // Sélecteur de langue (select …-lang, id préfixé par l'espace de noms du
  // module de connexion) : la langue choisie est appliquée dès le changement
  // dès qu'un dictionnaire est chargé. Le dictionnaire complet du serveur,
  // lui, peut mettre près d'une minute à arriver au démarrage de
  // l'application : sans cela, le sélecteur paraît inerte.
  $(document).on("change", "select[id$='-lang']", function() {
    if (_dict && this.value) applyLanguage(this.value);
  });

  function langueMemoire() {
    try { return localStorage.getItem("mala_lang"); } catch (e) { return null; }
  }

  window.malaI18n = {
    load: loadDictionary,
    apply: applyLanguage,
    scan: function() { translateElement(document.body); },
    getLang: function() { return _lang; }
  };

  // Handler Shiny : dictionnaire + langue envoyés par le serveur.
  // Enregistrement défensif : si Shiny n'est pas encore chargé, on attend
  // l'événement shiny:connected.
  function registerHandler() {
    Shiny.addCustomMessageHandler("malaria-i18n-dom", function(msg) {
      if (!msg || !msg.dict) return;
      loadDictionary(msg.dict);
      applyLanguage(msg.lang || "fr");
      startObserver();
    });
  }
  if (typeof Shiny !== "undefined" && Shiny.addCustomMessageHandler) {
    registerHandler();
  } else {
    $(document).on("shiny:connected", registerHandler);
  }

  // Traduire aussi après chaque re-render UI majeur
  $(document).on("shiny:value", function(event) {
    if (!_lang) return;
    setTimeout(scheduleScan, 300);
  });

  // Langue mémorisée d'une visite précédente : le sélecteur de l'écran de
  // connexion repart du français (valeur initiale envoyée par R). On le
  // remet sur la langue mémorisée, ce qui aligne aussi le serveur
  // (input$lang) : la langue de la session est celle affichée.
  function poserLangue(lang) {
    var sel = document.querySelector("select[id$='-lang']");
    if (!sel || sel.value === lang) return;
    if (sel.selectize) sel.selectize.setValue(lang);
    else { sel.value = lang; $(sel).trigger("change"); }
  }
  $(document).on("shiny:sessioninitialized", function() {
    if (langueMemoire() !== "en") return;
    [0, 500, 2000].forEach(function(ms) {
      setTimeout(function() { poserLangue("en"); }, ms);
    });
  });

  // Au chargement : si une langue mémorisée est EN, demander le dictionnaire
  $(document).ready(function() {
    var saved = langueMemoire();
    if (saved === "en") {
      // Le serveur répondra avec le message malaria-i18n-dom
      setTimeout(function() {
        if (typeof Shiny !== "undefined" && Shiny.setInputValue) {
          Shiny.setInputValue("need_i18n_dict", true, { priority: "event" });
        }
      }, 500);
    }
  });
})();
