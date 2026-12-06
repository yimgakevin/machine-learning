# Architecture — NutriAnalyse Pro v2

## Avant / après

| Élément | Avant | Après |
|---|---|---|
| `app_v2_final.R` | **15 754 lignes** | **49 lignes** (orchestrateur) |
| UI | 1 bloc `dashboardPage` de ~3 030 lignes | `app_parts/ui/` : coquille + 23 modules `mod_*.R` |
| Serveur | 1 fonction de ~11 750 lignes | 20 fichiers dans `app_parts/server/` + modules |
| Onglets UI inline | 23 | 0 (tous convertis en modules namespacés) |

Le code n'a **pas** été réécrit : chaque fichier contient une tranche exacte de
l'ancien monolithe. Le comportement est identique, ce qui a été vérifié par
parse, chargement complet, session serveur mock et démarrage HTTP réel.

## Arborescence

```
app.R                      # point d'entrée unique
app_v2_final.R             # orchestrateur interne : setup + ui + server
app_parts/
├── 00_setup.R             # options, packages, source() des modules métier
├── 01_css.R               # CSS global
├── ui/
│   ├── ui.R               # dashboardPage(ui_header(), ui_sidebar(), ui_body())
│   ├── ui_header.R
│   ├── ui_sidebar.R
│   └── ui_body.R          # login, chatbot, tabItems(mod_*_ui("<nom>"))
└── server/                # 20 fichiers server_<domaine>.R
    └── README.md          # description de chaque fichier
mod_*.R                   # 23 modules Shiny (UI + serveur namespacés)
```

Quelques ponts racine restent volontairement dans `app_parts/server/` :
`server_import.R` (store `raw_data`/`mapped_data`/`df_f`), `server_accueil.R`
(`event_data` plotly + `update*()` des filtres `f_*`) et
`server_zscore_setup.R` (réactif `zs_data` partagé).

## Niveau expert des modules

Un socle partagé, `mod_expert_helpers.R`, fournit les briques communes :

| Brique | Fonctions |
|---|---|
| IC & design | `survey_design()` et `survey_prev()` (`utils.R`) comme socle unique ; `expert_wilson()` (délègue à `wilson_bounds()`), `expert_design()`, `expert_prev()`, `expert_prev_by()`, `expert_rate()`, `expert_rate_by()` délèguent à ce socle |
| Qualité | `expert_quality()`, `expert_num_summary()`, `expert_uni_table()` |
| Inférence | `expert_strat_test()`, `expert_effect_sizes()`, `expert_multi_tests()`, `expert_adjust_p()` |
| Clustering | `expert_ari()`, `expert_bootstrap_stability()` |
| Exports | `expert_exports_ui()`, `expert_export_server()` (CSV concaténé + classeur xlsx), `expert_mask_small()` (diffusion des petits effectifs) |

Modules remontés au niveau expert :

| Module | Ajouts |
|---|---|
| `anemie` | IC Wilson/design, stratification, qualité, exports |
| `paludisme` | IC sur LLIN/TDR, ratio LLIN/personne, strates, qualité, exports |
| `wash` | Indicateurs JMP recodés, IC/design, strates, qualité, exports |
| `menage` | Indicateurs binaires (femme cheffe, part alimentaire, protection), IC/design, strates, qualité, exports |
| `mortalite` | Taux CMR/U5MR avec IC Poisson ou `svyratio`, tests quasi-Poisson, strates, qualité, exports |
| `handicap` | Prévalences globales et par domaine, IC/design, strates, qualité, exports |
| `uni` | IC moyenne/proportions, pondération, normalité, valeurs extrêmes, export |
| `biv` | Tailles d'effet (V de Cramér, d de Cohen, r/ρ), tests multiples BH, export |
| `clust` | Stabilité bootstrap (ARI), comparaison K-means/CAH/DBSCAN, qualité, export |
| `oms` | Mode design-based, DEFF, diagnostics de codage, exports |

`mod_explor.R` complète ce socle : statistiques numériques corrigées
(moyenne et IC 95%, médiane, mode, dispersion, normalité) et statistiques
catégorielles avec IC Wilson par modalité, dans des fonctions pures testées.

Les modules déjà experts (`zscore`, `prevalence`, `qualite`, `rdim`,
`secu_alim`, `iycf`, `infer`, `descoms`) sont inchangés.

## Vérifications experts

```bash
Rscript tools/check_expert_modules.R   # 10 modules experts en isolation
```

Le script source l'application une fois, injecte un jeu synthétique de 120
lignes et exécute les nouveaux onglets (IC, strates, qualité, exports).

## Gestion des erreurs d'analyse

Les moteurs (`module_*.R`, `measures.R`, `module_epidemio.R`) interceptent
volontairement les erreurs de calcul pour renvoyer une valeur de repli (`NULL`,
`NA`, table vide) au lieu d'interrompre une session Shiny. Chaque interception
est journalisée par `nutri_log_error()` (socle `utils.R`) :

- entrée horodatée `time`, `level`, `context` (`fichier:fonction`), `message` ;
- journal en mémoire borné à 100 entrées, accessible par `nutri_errors(n)` ;
- stockage dans `session$userData$nutri_error_log` lorsqu'une session Shiny
  existe, sinon dans `NUTRI_ERROR_LOG` (scripts, tests, batch) : deux
  utilisateurs ne partagent jamais leur journal ;
- handler prêt à l'emploi `nutri_fallback(context, value)` pour les replis
  constants ;
- sortie fichier optionnelle via `NUTRIANALYSE_LOG_FILE`.

Les moteurs d'analyse et les modules utilisateur sont instrumentés à chaque
`tryCatch` : **467 handlers dans 50 fichiers**, du prédictif et de la réduction
de dimension jusqu'à la cartographie, la survie, les prévalences, l'IYCF, la
sécurité alimentaire, l'épidémiologie, l'expert descriptif/inférentiel, les
rapports et l'import. Le test `test-logging_coverage.R` parcourt l'arbre
syntaxique de ces fichiers et échoue dès qu'un `tryCatch` intercepte une erreur
sans appeler `nutri_log_error()` ou `nutri_fallback()` ; la dette de
journalisation ne peut donc pas réapparaître silencieusement.

`server_core.R` expose `output$nutri_error_banner`, qui interroge le journal
toutes les 3 secondes et affiche les trois dernières erreurs dans l'interface.
Le bandeau est masquable (`nutri_clear_errors()`). Les tests `test-error_log.R`
vérifient l'enregistrement, l'ordre, la borne, le repli et l'isolation entre
deux sessions Shiny.

## Sécurité des connecteurs et audit persistant

Trois helpers racine portent le durcissement du Lot 2 :

| Fichier | Rôle |
|---|---|
| `connector_guard.R` | `nutri_redact_secrets()` masque mots de passe, jetons, clés Google et identifiants d'URL ; `connector_normalize_url()` impose HTTPS (sauf `localhost`) ; `sql_strip_literals()`, `sql_statements()` et `sql_guard()` classent les requêtes et signalent les écritures destructrices ; `connector_audit()` journalise sans jamais faire échouer le connecteur |
| `audit_store.R` | `audit_append()`, `audit_read()`, `audit_tail()` et `audit_verify()` gèrent un journal JSON Lines append-only ; chaque entrée contient `prev_hash` et `hash` (SHA-256), ce qui rend toute altération détectable |
| `geocode_client.R` | `geocode_nominatim()` interroge OpenStreetMap avec cache RDS, limite de débit et transport injectable pour les tests ; aucune requête sans activation explicite |

Le journal persistant est écrit par défaut dans `logs/audit.jsonl`
(`NUTRIANALYSE_AUDIT_FILE` pour le surcharger) ; le cache de géocodage dans
`cache/geocode_cache.rds` (`NUTRIANALYSE_GEOCODE_CACHE`). Les deux dossiers sont
ignorés par Git. `mod_database_sql.R` est en lecture seule par défaut et
demande une confirmation pour toute écriture ; `mod_dhis2.R`,
`mod_odk_central.R`, `mod_redcap.R` et `mod_advanced_geolocation.R` transmettent
leurs événements au même journal via `audit_log = add_audit_entry`.

## Performances

Mesures locales (R 4.5.2, 78 packages) :

| Mesure | Temps |
|---|---|
| Chargement complet de l'app | 18,4 s |
| UI Accueil / Z-scores | 0,05 s / 0,21 s |
| Calcul Z-scores (500 / 2 000 lignes) | 0,05 s / 0,07 s |
| IC Wilson, 6 indicateurs, n = 5 000 | 0,12 s |
| IC design-based (cluster + poids), n = 5 000 | 0,68 s |
| Tests multiples BH, 11 variables, n = 5 000 | 0,20 s |
| Stabilité bootstrap (B = 30), n = 5 000 | 0,92 s |

`Rscript tools/benchmark_expert.R` reproduit les quatre dernières lignes.

## Comment ça fonctionne

### UI
Chaque ancien `tabItem(...)` est devenu un module namespacé :

```r
# mod_accueil.R
mod_accueil_ui <- function(id) {
  ns <- shiny::NS(id)
  tabItem(tabName = "accueil", ...)   # tabName reste global (lien du menu)
}
```

`ui_body.R` appelle simplement :

```r
tabItems(
  mod_accueil_ui("accueil"),
  mod_import_ui("import"),
  ...
)
```

### Serveur
`app_v2_final.R` contient :

```r
server <- function(input, output, session) {
  source("app_parts/server/server_core.R", local = TRUE)     # réactifs racine
  source("app_parts/server/server_import.R", local = TRUE)   # store + df_f
  ...
  source("app_parts/server/server_zscore_setup.R", local = TRUE)  # zs_data + module
}
```

`app.R` est le seul point d'entrée exécutable : il source ce fichier puis
construit `shiny::shinyApp(ui = ui, server = server)`. `app_v2_final.R` ne doit
jamais appeler `shinyApp()` lui-même ; `test-architecture.R` verrouille cette
règle.

`local = TRUE` est essentiel : chaque fichier est évalué **dans** l'environnement
de `server()`. Les réactifs racine (`df_f`, `map_cols`, `lang`, `mapped_data`,
`audit_log_rv`, `filter_context`, `selected_geo`, `zs_data`…) sont ensuite
passés explicitement aux modules (`mod_<nom>_server(id, ...)`). C'est ce qui
permet de découper 527 `output$` et 76 observers sans réécrire une seule
reactive.

Le module Accueil reconstruit ses trois réactifs (`crosstab_data`,
`dv_map_data`, `rapport_data`) à partir des helpers purs de
`mod_accueil_helpers.R` ; `selected_geo` lui est passé par
`server_accueil.R`, car le sélecteur de pays reste un réactif racine.

### Pourquoi pas un dossier `R/` ?
Shiny source automatiquement le dossier `R/` d'une application au démarrage.
Nos fichiers `app_parts/server/*.R` ont besoin du scope de `server()` et ne
doivent **jamais** être chargés globalement. Le nom `app_parts/` évite ce piège.

## Vérifications

```bash
Rscript tools/check_app.R      # setup + construction de l'UI + serveur défini
Rscript tools/check_server.R   # exécution de server() en session mock
Rscript tools/run_tests.R      # suite testthat (174 tests)
Rscript tools/check_all_modules.R  # les 39 check_mod en isolation
Rscript tools/launch_test.R    # démarrage HTTP réel (port 8765)
```

Résultats obtenus après le découpage :

- `PARSE OK` sur l'ensemble des fichiers R de l'application ;
- `CHECK_OK` : 78 packages, UI construite, serveur défini ;
- `CHECK_SERVER_OK` : les 20 fichiers serveur se sourcent et s'enregistrent ;
- `HTTP_OK` : l'application répond sur `http://127.0.0.1:8765/` ;
- testthat : 174 tests, 0 échec ;
- `CHECK_EXPERT_MODULES_OK` : 10 modules experts, 0 échec ;
- `CHECK_ALL_MODULES_OK` : 39 checks vérifiés en isolation.

Les quatre jeux d'onglets experts sont exécutés de bout en bout par leurs
checks dédiés : descriptif (7 onglets), inférentiel (8 onglets, synthèse
incluse), épidémiologie (7 onglets) et temporel (7 techniques). Les connecteurs
DHIS2, ODK Central et REDCap disposent en plus de tests HTTP mockés
(`test-connecteurs_http.R`) qui vérifient URL, authentification, paramètres,
corps de requête, parsing et propagation des erreurs sans aucun accès réseau.
Leurs checks d'isolation vont plus loin : après l'échec propre, ils simulent
une connexion réussie (statut, métadonnées, org units, projets, instruments)
et vérifient que les sorties se rendent réellement.

La CI GitHub Actions (`.github/workflows/ci.yml`) rejoue ces vérifications sur
Windows avec R 4.5.2 et l'environnement `renv`, et refuse toute clé `AIzaSy…`
dans les fichiers versionnés.

## Sécurité et configuration

| Sujet | Mise en œuvre |
|---|---|
| Clé Gemini | `GEMINI_API_KEY` dans `.Renviron` ou l'environnement serveur ; jamais dans le code |
| Modèle local | `.Renviron.example` à copier en `.Renviron` (ignoré par git) |
| Utilisateurs | `config/users.rds` (ignoré), géré par `tools/manage_users.R` |
| Droits | identiques pour tous les comptes authentifiés, sans rôles |
| Mots de passe | hachés `sodium` (argon2), jamais en clair |
| Production | `NUTRI_ENV=production` refuse les comptes de démonstration |
| Petits effectifs | exports experts (case activée), Prévalences SMART, IYCF, rapport Word et résumé Z-scores : `n < 30` ou `1-4 cas` |

Voir `SECURITY_GUIDE.md` pour la procédure complète et la rotation des comptes.

## Conventions pour la suite

### Ajouter un onglet / un module
1. Créer `mod_<nom>.R` avec `mod_<nom>_ui(id)` et `mod_<nom>_server(id, ...)`.
2. Ajouter `source("mod_<nom>.R")` dans `00_setup.R`.
3. Ajouter `mod_<nom>_ui("<nom>")` dans le `tabItems()` de `ui_body.R`.
4. Ajouter l'appel `mod_<nom>_server("<nom>", ...)` dans un fichier
   `app_parts/server/server_<domaine>.R` sourcé par l'orchestrateur, au bon
   endroit dans l'ordre.

```r
mod_x_ui <- function(id) { ns <- NS(id); ... }
mod_x_server <- function(id, df_f, map_cols, lang) {
  moduleServer(id, function(input, output, session) { ... })
}
```

## Phase 2 — conversion en vrais modules Shiny

Le découpage mécanique et la conversion en modules namespacés sont terminés.
État :

| Onglet | Statut |
|---|---|
| `oms` | ✅ converti (`mod_oms.R`) — sert de modèle |
| `uni` | ✅ converti (`mod_uni.R`) |
| `biv` | ✅ converti (`mod_biv.R`) |
| `clust` | ✅ converti (`mod_clust.R`) |
| `qualite` | ✅ converti (`mod_qualite.R`) |
| `prevalence` | ✅ converti (`mod_prevalence.R`) |
| `secu_alim` | ✅ converti (`mod_secu_alim.R`) |
| `explor` | ✅ converti (`mod_explor.R`) |
| `dplyr` | ✅ converti (`mod_dplyr.R`) |
| `about` | ✅ converti (`mod_about.R`) — UI statique |
| `descoms` | ✅ converti (`mod_descoms.R`) |
| `infer` | ✅ converti (`mod_infer.R`) |
| `rdim` | ✅ converti (`mod_rdim.R`) |
| `mortalite` | ✅ converti (`mod_mortalite.R`, helper `mod_sens_helpers.R`) |
| `paludisme` | ✅ converti (`mod_paludisme.R`) |
| `wash` | ✅ converti (`mod_wash.R`) |
| `handicap` | ✅ converti (`mod_handicap.R`) |
| `anemie` | ✅ converti (`mod_anemie.R`) |
| `menage` | ✅ converti (`mod_menage.R`) |
| `iycf` | ✅ converti (`mod_iycf.R`) — bloc SENS 71-424 |
| `import` | ✅ converti (`mod_import.R`) — store racine conservé dans `server_import.R` |
| `accueil` | ✅ converti (`mod_accueil.R`) — filtres `f_*` globaux, pont dans `server_accueil.R` |
| `zscore` | ✅ converti (`mod_zscore.R`) — `zs_data` racine partagé, pont dans `server_zscore_setup.R` |

Les 23 onglets sont convertis. Aucun fichier `app_parts/ui/tabs/` ne subsiste.

### Pattern validé par le pilote `oms`

```r
# mod_<nom>.R — UI
mod_<nom>_ui <- function(id) {
  ns <- shiny::NS(id)
  tabItem(
    tabName = "<nom>",                       # PAS namespacé (lien du menu)
    checkboxGroupInput(ns("groupe"), ...),   # IDs namespacés
    DTOutput(ns("table")),
    ...
  )
}

# mod_<nom>.R — serveur
mod_<nom>_server <- function(id, df_f, map_cols, lang, ...) {
  moduleServer(id, function(input, output, session) {
    output$table <- renderDT({ ... })        # input$/output$ inchangés :
  })                                         # moduleServer les namespacé
}
```

Points d'attention :

1. **UI uniquement** : les IDs sont préfixés avec `ns()`. Côté serveur, on garde
   `input$` / `output$` tels quels — `moduleServer` applique le namespace.
2. **Réactifs partagés** : les passer en arguments (`df_f`, `map_cols`, `lang`,
   `vars_cat`, `has_oms`, `filter_context`…).
3. **Helpers locaux au serveur** : `gpal()` dépend de `input$global_palette` et
   n'est pas global. Il doit être passé en argument, comme dans `mod_oms.R`.
4. **IDs JS/CSS** : vérifier les sélecteurs qui ciblent des IDs globaux.
5. **Un onglet = un commit**, avec les vérifications ci-dessus.

### Procédure

1. Créer `mod_<nom>.R` avec `mod_<nom>_ui(id)` et `mod_<nom>_server(id, ...)`.
2. Ajouter `source("mod_<nom>.R")` dans `00_setup.R`.
3. Ajouter `mod_<nom>_ui("<nom>")` dans `ui_body.R`.
4. Créer ou adapter `app_parts/server/server_<domaine>.R` pour appeler
   `mod_<nom>_server(...)` avec les réactifs racine nécessaires.
5. Lancer `check_app`, `check_server`, `launch_test`, `run_tests`, puis un test
   d'isolation du module comme `tools/check_mod_oms.R`.
