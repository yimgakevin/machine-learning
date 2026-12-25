// =============================================================================
// www/i18n_dom.js
// MOTEUR DE TRADUCTION DOM — couvre tous les nœuds texte de l'application
//
// Principe :
//   - Le dictionnaire arrive de deux façons : embarqué dans la page par
//     malaI18n.load(dictionnaire) — écran de connexion, traduction immédiate,
//     sans attendre le serveur — ou envoyé par le serveur via le message Shiny
//     "malaria-i18n-dom" (dictionnaire complet).
//   - En français (langue par défaut, contenu déjà en français côté R), AUCUN
//     parcours du DOM : seuls les nœuds effectivement traduits lors d'un
//     passage en anglais sont restaurés (revert ciblé).
//   - En anglais, un MutationObserver ne traduit que les sous-arbres AJOUTÉS
//     (jamais tout document.body) et un scan complet n'a lieu qu'au moment
//     du changement de langue / de l'arrivée du dictionnaire.
//   - Chaque nœud texte est normalisé (trim + collapse espaces) puis recherché
//     dans le dictionnaire ; si trouvé → remplacé.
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
  var _keysByFirst = null; // EN : première lettre -> clés triées par longueur décroissante
  var _observer = null;
  var _processing = false;
  var _timer = null;
  var _pendingRoots = [];
  // Mémoires des textes d'origine : nœud texte -> { src, der } (der = dernier
  // texte écrit par le moteur), élément -> { <attribut>, <attribut>_der }
  var _memoireTexte = typeof WeakMap !== "undefined" ? new WeakMap() : null;
  var _memoireAttr  = typeof WeakMap !== "undefined" ? new WeakMap() : null;
  // Nœuds/attributs réellement modifiés par le moteur (retour FR ciblé)
  var _touchedText = typeof Set !== "undefined" ? new Set() : null;
  var _touchedTextList = [];
  var _touchedAttrs = [];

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

  // Fallback préfixe : le nœud texte commence par une clé du dictionnaire.
  var _missCache = {};
  var _prefixCache = {};
  var _paragraphCache = {};

  function lookupPrefixLongest(n, minLen) {
    if (!_keysByFirst || !n) return null;
    var keys = _keysByFirst[n.charAt(0)];
    if (!keys) return null;
    for (var i = 0; i < keys.length; i++) {
      var key = keys[i];
      if (key.length < minLen) break; // tri décroissant : les suivantes sont plus courtes
      if (key.length > n.length) continue;
      if (n.lastIndexOf(key, 0) === 0) {
        var ch = n.charAt(key.length);
        if (ch === "" || /[\s(,;:.!?)/-]/.test(ch)) {
          return { key: key, tr: _dict[key] };
        }
      }
    }
    return null;
  }

  function lookupPrefix(n) {
    if (_missCache[n] !== undefined) return _missCache[n];
    var res = lookupPrefixLongest(n, 4);
    if (res === null) { _missCache[n] = false; return false; }
    return res;
  }

  // Traduction itérative d'un paragraphe composé de plusieurs segments
  // (anglais uniquement), mémoïsée par texte normalisé.
  function translateParagraphe(n) {
    if (_paragraphCache[n] !== undefined) return _paragraphCache[n];
    var out = "", rest = n, changed = false, guard = 0;
    while (rest.length >= 2 && guard++ < 8) {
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
      var m = rest.match(/^\s+/);
      if (m) { out += " "; rest = rest.slice(m[0].length); }
    }
    var res = changed ? (out + rest) : false;
    _paragraphCache[n] = res;
    return res;
  }

  function recordTouched(node) {
    if (_touchedTextList.length > 40000) return;
    if (_touchedText) {
      if (_touchedText.has(node)) return;
      _touchedText.add(node);
    } else {
      if (_touchedTextList.indexOf(node) !== -1) return;
    }
    _touchedTextList.push(node);
  }

  // Écrit une traduction en conservant les espaces de bord de l'origine.
  function ecrireTexte(node, memoire, src, trad) {
    var cible = src.match(/^\s*/)[0] + trad + src.match(/\s*$/)[0];
    if (node.textContent !== cible) {
      node.textContent = cible;
      memoire.der = cible;
      recordTouched(node);
    } else {
      memoire.der = cible;
    }
  }

  function translateTextNode(node) {
    if (!node || node.nodeType !== 3) return;
    var actuel = node.textContent;
    if (!actuel || !/\S/.test(actuel)) return;

    // Mémoire de l'origine : première rencontre, ou texte posé par
    // l'application lui-même (ni l'origine ni notre dernière traduction).
    var memoire = _memoireTexte ? _memoireTexte.get(node) : null;
    if (!memoire || (actuel !== memoire.src && actuel !== memoire.der)) {
      memoire = { src: actuel, der: null };
      if (_memoireTexte) _memoireTexte.set(node, memoire);
    }
    var src = memoire.src;

    if (_lang === "fr") {
      // Retour en français : restaurer l'origine si le nœud avait été traduit.
      if (actuel !== src) {
        node.textContent = src;
        memoire.der = src;
      }
      return;
    }
    if (_lang !== "en" || !_dict) return;

    var t = lookup(src);
    if (t) { ecrireTexte(node, memoire, src, t); return; }

    // Fallback préfixe (EN uniquement), borné aux textes courts/moyens.
    var n = norm(src);
    if (n.length >= 4 && n.length <= 320) {
      if (n.length > 20) {
        var seg = translateParagraphe(n);
        if (seg) {
          var cibleSeg = src.match(/^\s*/)[0] + seg + src.match(/\s*$/)[0];
          if (actuel !== cibleSeg) {
            node.textContent = cibleSeg;
            memoire.der = cibleSeg;
            recordTouched(node);
          } else {
            memoire.der = cibleSeg;
          }
          return;
        }
      } else {
        var hit2 = lookupPrefix(n);
        if (hit2 && hit2.tr !== hit2.key) {
          var rest2 = n.slice(hit2.key.length);
          if (!/[A-Za-z\u00C0-\u024F]/.test(rest2)) {
            var cible2 = hit2.tr + rest2;
            if (actuel !== cible2) {
              node.textContent = cible2;
              memoire.der = cible2;
              recordTouched(node);
            } else {
              memoire.der = cible2;
            }
            return;
          }
        }
      }
    }

    // Aucune traduction dans cette langue : afficher le texte d'origine.
    if (actuel !== src) {
      node.textContent = src;
      memoire.der = src;
    }
  }

  function skipNode(node) {
    var p = node.parentElement;
    if (!p) return true;
    var tag = p.tagName;
    return tag === "SCRIPT" || tag === "STYLE" ||
           tag === "TEXTAREA" || tag === "NOSCRIPT" ||
           (tag === "INPUT" && p.type === "hidden");
  }

  // Même logique que les nœuds texte, pour un attribut (placeholders, titres).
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
    var cible;
    if (_lang === "fr") {
      cible = memoire[nom];
    } else {
      cible = lookup(memoire[nom]) || memoire[nom];
    }
    if (actuel !== cible) {
      ecrire(el, cible);
      memoire[nom + "_der"] = cible;
      if (cible !== memoire[nom] && !memoire[nom + "_touche"]) {
        memoire[nom + "_touche"] = true;
        _touchedAttrs.push({ el: el, nom: nom, ecrire: ecrire });
      }
    } else {
      memoire[nom + "_der"] = cible;
    }
  }

  function traduireListe(elements, nom, lire, ecrire) {
    for (var i = 0; i < elements.length; i++) {
      var el = elements[i];
      if (el.tagName === "SCRIPT" || el.tagName === "STYLE") continue;
      traduireAttribut(el, nom, lire, ecrire);
    }
  }

  function translateRoot(root) {
    if (!root || !_lang) return;
    if (root.nodeType === 3) {
      if (!skipNode(root)) translateTextNode(root);
      return;
    }
    if (root.nodeType !== 1 && root.nodeType !== 9 && root.nodeType !== 11) return;
    try {
      var walker = document.createTreeWalker(root, NodeFilter.SHOW_TEXT, null, false);
      var n;
      while ((n = walker.nextNode())) {
        if (!skipNode(n)) translateTextNode(n);
      }
      if (root.querySelectorAll) {
        traduireListe(root.querySelectorAll("input[placeholder], textarea[placeholder]"),
          "placeholder",
          function (el) { return el.placeholder; },
          function (el, v) { el.placeholder = v; });
        traduireListe(root.querySelectorAll("[title]"), "title",
          function (el) { return el.getAttribute("title"); },
          function (el, v) { el.setAttribute("title", v); });
        traduireListe(root.querySelectorAll("[data-original-title]"), "data-original-title",
          function (el) { return el.getAttribute("data-original-title"); },
          function (el, v) { el.setAttribute("data-original-title", v); });
      }
    } catch (e) {
      // silencieux — la traduction ne doit jamais casser l'app
    }
  }

  // Retour ciblé au français : uniquement les nœuds/attributs traduits.
  function revertTranslated() {
    if (_touchedTextList.length > 0) {
      for (var i = 0; i < _touchedTextList.length; i++) {
        translateTextNode(_touchedTextList[i]);
      }
      if (_touchedText) _touchedText.clear();
      _touchedTextList = [];
    }
    if (_touchedAttrs.length > 0) {
      for (var j = 0; j < _touchedAttrs.length; j++) {
        var rec = _touchedAttrs[j];
        try {
          var memoire = _memoireAttr ? _memoireAttr.get(rec.el) : null;
          if (memoire && memoire[rec.nom] !== undefined) {
            rec.ecrire(rec.el, memoire[rec.nom]);
            memoire[rec.nom + "_der"] = memoire[rec.nom];
            memoire[rec.nom + "_touche"] = false;
          }
        } catch (e) {}
      }
      _touchedAttrs = [];
    }
  }

  function flushPending() {
    _timer = null;
    if (_processing || !_lang) return;
    if (!_pendingRoots.length) return;
    var roots = _pendingRoots;
    _pendingRoots = [];
    _processing = true;
    if (_observer) { try { _observer.disconnect(); } catch (e) {} }
    try {
      for (var i = 0; i < roots.length; i++) {
        var r = roots[i];
        if (r === document.body || (r && r.isConnected !== false)) {
          translateRoot(r);
        }
      }
    } finally {
      _processing = false;
      if (_observer && _lang === "en") {
        try { _observer.observe(document.body, { childList: true, subtree: true, characterData: true }); } catch (e) {}
      }
    }
  }

  function scheduleRoots(roots) {
    if (!_lang) return;
    for (var i = 0; i < roots.length && _pendingRoots.length < 500; i++) {
      if (roots[i]) _pendingRoots.push(roots[i]);
    }
    if (!_pendingRoots.length) return;
    if (_timer) clearTimeout(_timer);
    _timer = setTimeout(flushPending, 120);
  }

  function scheduleFullScan() {
    if (!_lang) return;
    _pendingRoots = [document.body];
    if (_timer) clearTimeout(_timer);
    _timer = setTimeout(flushPending, 0);
  }

  function startObserver() {
    if (_observer) return;
    _observer = new MutationObserver(function(muts) {
      if (_processing) return;
      var roots = [];
      for (var i = 0; i < muts.length; i++) {
        var m = muts[i];
        if (m.type === "childList" && m.addedNodes && m.addedNodes.length > 0) {
          for (var k = 0; k < m.addedNodes.length; k++) roots.push(m.addedNodes[k]);
        } else if (m.type === "characterData") {
          roots.push(m.target);
        }
      }
      if (roots.length) scheduleRoots(roots);
    });
    try {
      _observer.observe(document.body, { childList: true, subtree: true, characterData: true });
    } catch (e) {}
  }

  function stopObserver() {
    if (!_observer) return;
    try { _observer.disconnect(); } catch (e) {}
    _observer = null;
  }

  function loadDictionary(dict) {
    _dict = {};
    _reverseDict = {};
    var raw = dict || {};
    for (var key in raw) {
      var k = norm(key), v = raw[key], vn = norm(v);
      if (!k || !vn) continue;
      if (vn !== k) {
        if (_dict[k] === undefined) _dict[k] = vn;
        if (_reverseDict[vn] === undefined) _reverseDict[vn] = k;
      }
    }
    _keysByFirst = {};
    var ks = Object.keys(_dict);
    for (var i = 0; i < ks.length; i++) {
      var kk = ks[i];
      if (kk.length < 4) continue;
      var ch = kk.charAt(0);
      if (!_keysByFirst[ch]) _keysByFirst[ch] = [];
      _keysByFirst[ch].push(kk);
    }
    for (var c in _keysByFirst) {
      _keysByFirst[c].sort(function(a, b) { return b.length - a.length; });
    }
    _missCache = {};
    _prefixCache = {};
    _paragraphCache = {};
  }

  function applyLanguage(lang) {
    lang = (lang === "en") ? "en" : "fr";
    var prev = _lang;
    _lang = lang;
    _missCache = {};
    _prefixCache = {};
    _paragraphCache = {};
    try { localStorage.setItem("mala_lang", lang); } catch (e) {}
    if (lang === "fr") {
      if (_timer) { clearTimeout(_timer); _timer = null; }
      _pendingRoots = [];
      stopObserver();
      revertTranslated();
    } else {
      startObserver();
      // Scan complet uniquement lors du passage en anglais (ou arrivée /
      // mise à jour du dictionnaire) ; ensuite le MutationObserver suffit.
      scheduleFullScan();
    }
  }

  // Sélecteur de langue (select …-lang, id préfixé par l'espace de noms du
  // module de connexion) : la langue choisie est appliquée dès le changement.
  $(document).on("change", "select[id$='-lang']", function() {
    if (_dict && this.value) applyLanguage(this.value);
  });

  function langueMemoire() {
    try { return localStorage.getItem("mala_lang"); } catch (e) { return null; }
  }

  window.malaI18n = {
    load: loadDictionary,
    apply: applyLanguage,
    scan: function() { if (_lang === "en") scheduleFullScan(); },
    getLang: function() { return _lang; }
  };

  // Handler Shiny : dictionnaire + langue envoyés par le serveur.
  function registerHandler() {
    Shiny.addCustomMessageHandler("malaria-i18n-dom", function(msg) {
      if (!msg || !msg.dict) return;
      loadDictionary(msg.dict);
      applyLanguage(msg.lang || "fr");
    });
  }
  if (typeof Shiny !== "undefined" && Shiny.addCustomMessageHandler) {
    registerHandler();
  } else {
    $(document).on("shiny:connected", registerHandler);
  }

  // Langue mémorisée d'une visite précédente : le sélecteur de l'écran de
  // connexion repart du français (valeur initiale envoyée par R). On le
  // remet sur la langue mémorisée, ce qui aligne aussi le serveur.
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
      setTimeout(function() {
        if (typeof Shiny !== "undefined" && Shiny.setInputValue) {
          Shiny.setInputValue("need_i18n_dict", true, { priority: "event" });
        }
      }, 500);
    }
  });
})();
