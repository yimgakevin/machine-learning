// =============================================================================
// www/i18n_dom.js
// MOTEUR DE TRADUCTION DOM — couvre tous les nœuds texte de l'application
//
// Principe :
//   - Le serveur envoie le dictionnaire via le message Shiny "malaria-i18n-dom"
//   - Un MutationObserver traduit tout nouveau contenu ajouté au DOM
//   - Chaque nœud texte est normalisé (trim + collapse espaces) puis recherché
//     dans le dictionnaire ; si trouvé → remplacé
//   - La langue est mémorisée dans localStorage (mala_lang)
//   - Idempotent : ré-exécutions sans effet de bord
// =============================================================================

(function() {
  "use strict";

  var _lang = null;
  var _dict = null;        // FR -> EN
  var _reverseDict = null; // EN -> FR
  var _observer = null;
  var _processing = false;
  var _timer = null;

  function norm(text) {
    // espaces + apostrophes typographiques (') unifiés vers l'apostrophe ASCII
    return String(text)
      .replace(/\s+/g, " ").trim()
      .replace(/[\u2019\u2018\u0060\u00B4]/g, "'");
  }

  function lookup(text) {
    if (!text || text.length < 2) return null;
    var n = norm(text);
    if (n.length < 2) return null;
    if (_lang === "en" && _dict) return _dict[n];
    if (_lang === "fr" && _reverseDict) return _reverseDict[n];
    return null;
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

  function translateTextNode(node) {
    if (!node || node.nodeType !== 3) return;
    var raw = node.textContent;
    var t = lookup(raw);
    if (t && t !== raw) { node.textContent = t; return; }
    // fallback préfixe itératif (EN uniquement) : traduit le plus long
    // préfixe connu, puis continue sur le reste (paragraphes composés de
    // plusieurs segments traduits séparément). Clés < 12 caractères
    // ignorées pour éviter les faux positifs (« Année » → « Year en »).
    if (_lang === "en" && _dict) {
      var n = norm(raw);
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
        if (changed) node.textContent = out + rest;
      } else if (_missCache[n] === undefined) {
        var hit2 = lookupPrefix(n);
        if (hit2 && hit2.tr !== hit2.key) {
          var rest2 = n.slice(hit2.key.length);
          if (!/[A-Za-z\u00C0-\u024F]/.test(rest2)) {
            node.textContent = hit2.tr + rest2;
          }
        }
      }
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
      var inputs = root.querySelectorAll("input[placeholder], textarea[placeholder]");
      for (var a = 0; a < inputs.length; a++) {
        var ph = lookup(inputs[a].placeholder);
        if (ph) inputs[a].placeholder = ph;
      }

      // Title attributes
      var titled = root.querySelectorAll("[title]");
      for (var b = 0; b < titled.length; b++) {
        var el = titled[b];
        if (el.tagName === "SCRIPT" || el.tagName === "STYLE") continue;
        var tr = lookup(el.getAttribute("title"));
        if (tr) el.setAttribute("title", tr);
      }

      // data-original-title (tooltips Bootstrap)
      var tt = root.querySelectorAll("[data-original-title]");
      for (var c = 0; c < tt.length; c++) {
        var tr2 = lookup(tt[c].getAttribute("data-original-title"));
        if (tr2) tt[c].setAttribute("data-original-title", tr2);
      }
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
        _dict[k] = vn;
        _reverseDict[vn] = k;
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

  // Au chargement : si une langue mémorisée est EN, demander le dictionnaire
  $(document).ready(function() {
    var saved = null;
    try { saved = localStorage.getItem("mala_lang"); } catch (e) {}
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
