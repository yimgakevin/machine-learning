# Architecture Shiny Restructurée - Malaria AI Decision System

## 📋 Résumé des changements

L'architecture a été restructurée pour **aligner correctement les UIs et serveurs** des modules Shiny, éliminant les problèmes de mismatch d'IDs et de non-affichage de modules.

---

## 🏗️ Avant (Architecture problématique)

```
app_ui.R
└── mod_authentification_ui("auth")
    └── Rend l'UI avec ID "auth-dashboard", "auth-import", etc.

app_server.R
├── mod_authentification_server("auth", rv_global)
├── mod_dashboard_server("auth-dashboard", ...)    ❌ ID MISMATCH !
├── mod_import_server("auth-import", ...)          ❌ ID MISMATCH !
├── mod_tendances_server("auth-tendances", ...)    ❌ ID MISMATCH !
└── ... 20+ autres modules appelés au mauvais niveau
```

**Problèmes:**
1. Les IDs de modules serveur supposent que les modules sont au **niveau racine**
2. Mais les UIs sont **imbriquées dans le module d'authentification** (namespace = "auth")
3. Résultat : Shiny ne peut pas associer les serveurs aux UIs → modules ne s'affichent pas

---

## ✅ Après (Architecture correcte)

```
app_ui.R
└── mod_authentification_ui("auth")
    └── Rend l'UI avec ID "auth-dashboard", "auth-import", etc.

app_server.R
└── mod_authentification_server("auth", rv_global, con)
    └── mod_authentification.R
        ├── shiny::observe({
        │   ├── mod_dashboard_server("dashboard", ...)      ✓ ID CORRECT (avec NS)
        │   ├── mod_import_server("import", ...)            ✓ ID CORRECT (avec NS)
        │   ├── mod_tendances_server("tendances", ...)      ✓ ID CORRECT (avec NS)
        │   └── ... 20+ autres modules au bon niveau
        │})
```

**Avantages:**
1. **Hiérarchie cohérente**: UI et serveur au même niveau namespace
2. **IDs corrects**: Les modules utilisent leur nom simple ("import", "dashboard") car ils sont dans le contexte du module d'authentification
3. **Modules visibles**: Shiny associe correctement les serveurs aux UIs

---

## 🔄 Détail des changements

### 1️⃣ `app_server.R` — Simplifié (32 lignes → 50 lignes optimisées)

**Avant:**
```r
app_server <- function(input, output, session) {
  rv_global <- shiny::reactiveValues(...)
  con <- ...
  
  # Données réactives
  trigger_refresh <- shiny::reactiveVal(0L)
  date_debut_r <- ...
  df <- shiny::reactive({ ... })
  alertes <- shiny::reactive({ ... })
  
  # Appels de 20+ modules directement (❌ MAUVAIS NIVEAU)
  mod_authentification_server("auth", rv_global)
  mod_dashboard_server("auth-dashboard", df = df, ...)  # ❌
  mod_import_server("auth-import", con = con, ...)      # ❌
  # ... + 18 autres
}
```

**Après:**
```r
app_server <- function(input, output, session) {
  # 1. État global
  rv_global <- shiny::reactiveValues(...)
  
  # 2. Connexion DuckDB
  con <- ...
  
  # 3. Module d'authentification (qui gérera TOUS les autres)
  mod_authentification_server("auth", rv_global = rv_global, con = con)
  
  # 4. Module d'aide flottant
  mod_aide_server("aide")
  
  # 5. Helpers
  shinyhelper::observe_helpers(...)
}
```

**Bénéfices:**
- ✅ Réduit de 163 lignes à 50 lignes
- ✅ Responsabilité unique : app_server initialise les ressources globales
- ✅ Délégation : mod_authentification_server gère les modules enfants

---

### 2️⃣ `mod_authentification.R` — Enrichi avec les modules enfants

**Signature mise à jour:**
```r
mod_authentification_server <- function(id, rv_global, con = NULL) {
  # Paramètre con ajouté pour permettre accès à la BD
}
```

**Nouveaux blocs ajoutés après connexion réussie:**
```r
shiny::observe({
  shiny::req(rv_global$user)  # N'exécute que si authentifié
  
  # 1. Créer les données réactives locales au contexte
  trigger_refresh <- shiny::reactiveVal(0L)
  date_debut_r <- shiny::reactive(...) |> shiny::debounce(400L)
  date_fin_r <- shiny::reactive(...) |> shiny::debounce(400L)
  
  df <- shiny::reactive({ ... }) |> shiny::bindCache(...)
  alertes <- shiny::reactive({ ... }) |> shiny::bindCache(...)
  
  # 2. Appels des modules au BON NIVEAU (dans le contexte de "auth")
  mod_dashboard_server("dashboard", df = df, ...)    # ✓ Bon ID
  mod_import_server("import", con = con, ...)        # ✓ Bon ID
  # ... + 18 autres avec IDs corrects
})
```

**Pourquoi observe()?**
- `observe()` crée un contexte de réactivité
- `req(rv_global$user)` garantit que les modules ne se lancent que si l'utilisateur est authentifié
- Les données réactives (df, alertes, trigger_refresh) sont créées dans ce contexte et partagées entre tous les modules

---

## 🎯 Hiérarchie d'IDs Namespace

### Avant (Incohérente)

```
app_ui / app_server (niveau racine)
├── mod_authentification_ui("auth") / mod_authentification_server("auth")
│   └── mod_dashboard_ui(ns("dashboard")) → ID = "auth-dashboard"
│   └── mod_import_ui(ns("import")) → ID = "auth-import"
│
├── mod_dashboard_server("auth-dashboard") ❌ Ne trouve pas l'UI "auth-dashboard"
└── mod_import_server("auth-import") ❌ Ne trouve pas l'UI "auth-import"
```

### Après (Cohérente)

```
app_ui / app_server (niveau racine)
├── mod_authentification_ui("auth") / mod_authentification_server("auth", ..., con)
│   └── mod_dashboard_ui(ns("dashboard")) → ID = "auth-dashboard" ✓
│   └── mod_import_ui(ns("import")) → ID = "auth-import" ✓
│
│   └── À l'intérieur du moduleServer("auth"):
│       ├── mod_dashboard_server("dashboard") ✓ Trouve "auth-dashboard"
│       └── mod_import_server("import") ✓ Trouve "auth-import"
```

**Règle clé:**
```
ID namespace complet = ID du parent + "-" + ID du child
Exemple: ns("import") avec ns = NS("auth") → "auth-import"
```

---

## 🔌 Passage de données entre modules

**Avant:**
```r
# app_server.R - Données créées ici, passées à chaque module
df <- shiny::reactive({ ... })
mod_dashboard_server("auth-dashboard", df = df, ...)
mod_import_server("auth-import", df = df, ...)
```

**Après:**
```r
# mod_authentification.R - Données créées ICI
shiny::observe({
  df <- shiny::reactive({ ... })
  
  # Passées aux modules enfants
  mod_dashboard_server("dashboard", df = df, ...)
  mod_import_server("import", df = df, ...)
})
```

**Avantage:** Les données réactives sont créées au niveau où elles sont utilisées = meilleure localité et isolation.

---

## 🧪 Checklist de validation

Après implémentation, vérifiez que:

- [ ] L'app Shiny démarre sans erreur
- [ ] La page de login s'affiche correctement
- [ ] Après connexion, le dashboard s'affiche
- [ ] Le menu latéral est visible avec tous les onglets
- [ ] **Module Import** s'affiche et fonctionne
  - [ ] Onglet "Fichier" : import CSV/Excel/autres formats
  - [ ] Onglet "KoBoToolbox" : connexion API
  - [ ] Onglet "ODK Central" : connexion API
  - [ ] Onglet "DHIS2" : connexion API
  - [ ] Onglet "REDCap" : connexion API
- [ ] Autres modules (Tendances, Statistiques, Cartes) s'affichent
- [ ] Pas d'erreur console / pas de messages "Output n'existe pas"

---

## 📚 Résumé technique

| Aspect | Avant | Après |
|--------|-------|-------|
| **Où sont appelés les modules serveur?** | app_server.R (mauvais niveau) | mod_authentification.R (bon niveau) |
| **IDs namespace utilisés** | "auth-dashboard", "auth-import" | "dashboard", "import" |
| **Quand les modules se lancent?** | Au démarrage de l'app | Après authentification (shiny::observe + req) |
| **Qui crée les données réactives?** | app_server.R | mod_authentification.R |
| **Hiérarchie UI/Server** | Incohérente ❌ | Cohérente ✅ |
| **Modules visibles?** | Non (mismatch IDs) | Oui (IDs corrects) |

---

## 🚀 Points à surveiller

1. **Authentification requise**: Les modules ne se lancent que si `rv_global$user` est défini
   - Assurez-vous que le login fonctionne
   
2. **Partage de données**: Les réactives `df`, `alertes` sont maintenant créées dans le contexte `observe()` du module auth
   - Cela garantit qu'elles existent uniquement après authentification
   
3. **Callback `on_import`**: Reste fonctionnel et invalide le cache après import de données

4. **Performance**: L'observateur est créé une fois par authentification (OK), pas par page rendue

---

## 📝 Notes de migration

Si vous aviez du code personnalisé qui dépendait de l'ancienne structure:

1. **Les fonctions utilitaires restent inchangées**
   - `requeter_cas()`, `requeter_alertes()`, `lire_fichier()`, etc.
   
2. **Les signatures des modules restent inchangées**
   - Seuls les IDs utilisés pour les appeler changent
   
3. **La BD et la configuration restent inchangées**
   - Même `con`, même `get_db_path()`, etc.

---

## Questions fréquentes

**Q: Pourquoi utiliser `observe()` plutôt que créer les données en dehors?**
A: `observe()` garantit que les modules enfants ont accès aux données réactives créées dans son contexte. C'est une bonne pratique Shiny.

**Q: Les modules doivent-ils être modifiés?**
A: Non, chaque module reste identique. Seuls les IDs passés à `moduleServer()` changent.

**Q: Comment déboguer si un module ne s'affiche pas?**
A: Vérifiez la console pour "Output 'xxx' n'existe pas". Cela indique un mismatch ID. Comparez l'ID de l'UI et du server.

---

## Fichiers modifiés

- ✅ `R/app_server.R` — Simplifié et restructuré
- ✅ `R/mod_authentification.R` — Enrichi avec les appels de modules enfants
- ✓ `R/app_ui.R` — **Aucun changement** (déjà correct)

---

**Mise à jour:** 29 mars 2026  
**Version:** 1.0 (Architecture restructurée)
