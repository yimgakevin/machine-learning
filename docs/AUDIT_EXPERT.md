# Audit expert complet — Application Shiny Malaria AI Decision System

**Date** : 2026-12-12 · **Périmètre** : 97 fichiers `R/` (+ fragments `.Rfrag`, pilote V2),
application principale (3839) + pilote (3840) · **Méthode** : inventaire automatisé
(473 fonctions top-level, comptage de références repo-entier), matrice de câblage
UI↔serveur↔sidebar, tests `testServer` réels, `R CMD check`, revues spécialisées par
groupe (cœur/infrastructure, épidémiologie/prévisions/cartographie intégrées ci-dessous ;
études et données/IA/V2 : passe complémentaire en cours d'intégration — les constats
ci-dessous pour ces groupes reposent sur les preuves vérifiées en session).
Chaque affirmation cite `fichier:ligne` ou un comptage reproductible.

> Corrections déjà appliquées pendant l'audit (signalées **CORRIGÉ**) :
> seed démo `hasher_mdp`, cache districts carte interactive, colonnes TPR/Décès carte
> statique, export PNG/PDF carte décisionnelle (`classe`).

---

## 1. Synthèse exécutive

| Métrique | Valeur |
|---|---|
| Fichiers R/Rfrag | 97 (+ 6 V2) |
| Fonctions top-level | 473 |
| Doublons de définition restants | **0** |
| Fonctions candidates mortes (inventaire) | 67 brutes → **~50 confirmées** après exclusion des faux positifs (§3) |
| Fonctions > 80 lignes | **103** |
| Plus gros fichiers | `i18n_dict_dom.R` 2264 · `mod_epidemio.R` 1812 · `db_utils.R` 1639 · `mod_longitudinales.R` 1592 · `mod_transversales.R` 1557 · `data_dictionary.R` 1508 |
| SQL direct (`dbGetQuery/dbExecute/dbWriteTable`) | 81 occurrences, 65 dans `db_utils.R` |
| `eval()` | 3 sites (agent IA, console R, bridge V2) |
| `suspendWhenHidden=FALSE` | 19 occurrences / 12 fichiers |
| Tests | 1609 lignes (utilitaires) + smoke modules opt-in branché en CI |

**Verdict** : application fonctionnelle et durcie, mais architecture « scripts sourcés »
héritée (chargement alphabétique + fragments en scope hérité), god functions de
500–1100 lignes, bibliothèque de helpers largement orpheline, et plusieurs bugs silencieux
de données fausses corrigés pendant cet audit (§4). Le niveau expert mondial demande la
consolidation du §9.

---

## 2. Câblage UI ↔ serveur ↔ sidebar

- 47 serveurs définis ; aucun serveur appelé sans définition, **un serveur jamais appelé** :
  `mod_data_profiler_server` (`R/data_profiler.R:681`) — module entier mort (§3).
- UI jamais appelées : `mod_data_profiler_ui` (même module), `mod_selecteur_avance_ui`
  (`R/mod_selecteur_variables.R:348`, variante morte de `mod_selecteur_variables`).
  Les UI `mod_selecteur_*`/`mod_validation_status_*` sont appelées depuis les UI ML/TS —
  vivantes.
- 38 `tabItem` vs sidebar : les onglets dits « sans menu » (`dashboard`, `import`, `admin`,
  `notifications`, `rapports`, `alertes`, `accessibilite`, `carto_inla`, `manipulation_r`)
  sont des `menuItem` top-level (`R/app_main_ui.Rfrag:71,77,261`…) — câblage complet.
- `dashboard_tab_*.R` (8 sous-servers) : tous appelés depuis `mod_dashboard.R:244-251` — vivants.
- **Lanceur périmé** : `LANCER_SIMPLE.R:25-37` (racine) liste explicitement des fichiers en
  omettant `dashboard_tab_*`, `dashboard_fns.R`, `map_*.R`, `mod_carto_inla.R`,
  `mod_ts_forecast.R`, `mod_carte_*.R`, `mod_hotspots.R`, `mod_tendances.R` → échec au rendu
  `contenu` s'il est utilisé. À supprimer ou à régénérer depuis `app.R`.

---

## 3. Code mort confirmé (à supprimer)

Faux positifs **écartés après vérification** : points d'entrée framework
(`app_ui` `R/app_ui.R:12`, `app_server` `R/app_server.R:8`, `run_app_v2`, `v2_server`),
hook `.onLoad` (`R/config_logging.R:369` — mais voir §3.2 : le fichier n'est jamais chargé),
dispatch `.predict_future_*` (`R/mod_predictions.R:586-637`, appels directs),
shims V2 référencés par chaînes dans `R/v2/ui_source.R:23-28`,
`classifier_tous_patients`/`compter_visites_tes` (vivants, `R/mod_tes.R:700,1128`),
`ct_fichier_depose` (vivant), `add_ribbons_shim` (vivant par effet de bord au sourçage,
`R/utils.R:35`).

### 3.1 Fonctions mortes (0 référence hors définition/test)

| Fichier | Morts confirmés |
|---|---|
| `R/utils_performance.R` (257 l.) | **fichier entier mort en app** (usages uniquement `dev/profile_app.R`) : `info_cache:62`, `calculer_kpis:87`, `calculer_tendance_recente_cached:121`, `agreger_carte:139`, `bench_log:171`, `bench_compare:193`, `profiler:232`, `with_cache:34` (transitif) |
| `R/utils_wcag.R` (42 l.) | **fichier entier mort** : `check_wcag_contrast:10`, `get_relative_luminance:26`, `wcag_palettes:36` |
| `R/config_logging.R` (375 l.) | **jamais chargé** (skip-list `app.R:32`) : `setup_logging:35`, `log_user_action:116`, `log_algorithm:168`, `log_database:225`, `log_validation:264`, `view_logs:295`, `log_file_stats:342`, `.onLoad:369` (corps vide) |
| `R/utils_notifications.R` (159 l.) | quasi-doublon mort : définitions gardées par `if(!exists())` puis écrasées par `utils_ux.R` (ordre alphabétique) ; `notify_info:78`, `make_waiter_page:125`, `with_waiter:148` morts partout |
| `R/config_logging.R` (375 l.) | **fichier jamais chargé** (skip-list `app.R:32`, `run_app.R:32`) : `setup_logging:35`, `log_user_action:116`, `log_algorithm:168`, `log_database:225`, `log_validation:264`, `view_logs:295`, `log_file_stats:342`, `.onLoad:369` (corps vide) |
| `R/utils_notifications.R` (159 l.) | quasi-doublon mort : définitions gardées par `if(!exists())` puis **écrasées** par `utils_ux.R` (ordre alphabétique) ; `notify_info:78`, `make_waiter_page:125`, `with_waiter:148` morts partout |
| `R/utils_etudes.R` | `donnees_manquantes:1177`, `interaction_additive:1089`, `meta_analyse_dl:1105`, `mantel_haenszel_or:1042`, `pwr_cohorte:988`, `ic_clopper_pearson:17` |
| `R/utils_tes_advanced.R` | `calculate_monthly_churn:392`, `summarize_tes_study:546` (et ses callees exclusifs) |
| `R/mod_tests_statistiques.R` | `run_bartlett:526`, `run_fisher:453`, `run_friedman:589`, `run_ks:497`, `run_levene:512`, `run_manova:572`, `run_mcnemar:468`, `run_shapiro:482`, `run_t_paired:540`, `run_tukey:558` — absents du `switch` et des choix UI |
| `R/db_utils.R` | `explain_query:92`, `requeter_climat:690` |
| `R/utils.R` | `couleur_tpr:140`, `couleur_risque:154`, `palette_carte:262`, `generer_synthese_texte:279`, `exporter_excel:309`, `resume_executif:338`, `bloc_lecture:577`, `placeholder_resultat:585` — **morts en app mais vivants en tests** pour `couleur_*`, `agreger_donnees:171`, `palette_carte`, `generer_synthese_texte` (appels `tests/testthat/test-utils.R:55-72`) : supprimer les tests avec, ou assumer une API publique testée |
| `R/utils_metrics.R` | `calculer_metriques_regression:11`, `plot_confusion_senior:98` |
| `R/utils_data_adapter.R` | `agreger_stratifie:288` (`adapter_donnees:348` vivant via `db_utils`) |
| `R/validation_module.R` | `module_est_valide:432`, `suggere_variables_role:445` ; typo `eget_config_module_defaut:156` conservé derrière un alias (`utils_missing_functions.R:184`) |
| `R/mod_ml_predictions.R` | `dalpha:890` |
| `R/mod_forecast.R` | `prevoir_ensemble:76` **réfuté** (référencé worker `:693`, UI `:224`) — mais le backtest demandé en mode « ensemble » retombe silencieusement sur ETS (`:121`) |
| `R/mod_rapports.R` | `.generer_word` **résolu le 2026-12-14** (supprimé, jamais appelé) |
| `R/map_gadm.R` | `gadm_polygones_bruts:94`, `dd_key:169` (logique inlinée dans `attribuer_districts_polygones:129,160`) — `attribuer_districts_polygones:124` **vivant** (`map_decisionnel.R:259`), réfuté |
| `R/dashboard_fns.R` | `dash_resoudre_transforms:136` (auto-récursion seule `:138,148`) |
| `R/app_config.R` | `is_prod:52` |
| `R/mod_agent_ia.R` | `private_score_badge:662` |
| `R/data_profiler.R` | `mod_data_profiler_ui:629` + `mod_data_profiler_server:681` (~265 l.) — les 14 helpers restent vivants via `profiler_dataset:430` (appelé par `app_modules.Rfrag:69`) |

Estimation : **~50 fonctions + 2 fichiers entiers** (`utils_wcag`, `utils_notifications`
doublon) + **~9 000 lignes** reclaimables en supprimant aussi `data_profiler` (module),
`utils_performance` (si `dev/profile_app.R` est abandonné) et `config_logging` (voir §3.2).

### 3.2 Fichiers jamais chargés / lanceurs morts
- `R/config_logging.R` et `R/00_startup.R` : **jamais chargés par l'app** (skip-list
  `app.R:31-37`). `00_startup.R` est un second chargeur divergent (ordre différent — c'est lui
  qui inversait `utils_etudes`/`Rfonctions_epidemio` avant déduplication) avec effets dormants
  dangereux si sourcé manuellement (`install.packages()` automatique `:29`, `library()` massif).
  Un doublon racine `00_startup.R` (134 l. vs 157) existe aussi.
- `R/diagnostic_app.R`, `R/fix_rapide.R`, `R/RVALIDATION_MODULES_EPIDEMIO.R` : scripts dev
  dans la skip-list runtime — à déplacer hors `R/` (`dev/`).
- `R/GUIDE_INTEGRATION.md`, `R/PLAN_ANALYSE_ARCHITECTURE.md`, `R/RECAPITULATIF_LIVRABLES.md` :
  documentation dans `R/` → `docs/`.
- `R/globals.R` : fantômes linter (`mod_audit_ui/server`, `val_vec`, `odbc_escape` — 1 occ. =
  ce fichier) ; le module Audit étant supprimé, ses entrées sont mortes.

---

## 4. Bugs fonctionnels (dont 3 corrigés pendant cet audit)

1. **CORRIGÉ — seed démo silencieusement cassé** : `seed_comptes_demo` appelait
   `hasher_mdp(salt, mdp)` (2 args) alors que `hasher_mdp` n'en prend qu'1
   (`R/db_utils.R:1446`) ; erreur avalée par `tryCatch` ⇒ comptes jamais créés/mis à jour sur
   base fraîche. Corrigé en hachage sodium cohérent avec `verifier_utilisateur_db:1503`
   (qui migre legacy → sodium au premier login).
2. **CORRIGÉ — carte interactive districts muette** : le worker résolvait mais n'assignait
   jamais `sf_districts_cache(res)` (`R/mod_carte_interactive.R:174-180`) ⇒ modes
   choroplèthe-districts et proportionnel **permanemment vides** ; + log dupliqué `:178-179`,
   double déclaration `carto_retries` (`:147` et `:216`).
3. **CORRIGÉ — carte statique : mauvais indicateur en silence** : l'UI propose `tpr`/`deces`
   mais le worker créait `tpr_v`/`deces_v` (`R/mod_carte_statique.R:94-105`), le rendu
   retombait sur `pos` (`:126`) ⇒ « TPR » et « Décès » affichaient les **cas confirmés**.
   Colonnes renommées `tpr`/`deces` dans les deux branches.
4. **CORRIGÉ — export carte décisionnelle cassé** : `carte_statique_gg` dessinait
   `aes(fill = .data[["classe"]])` sans jamais créer la colonne (`R/map_decisionnel.R:630`,
   vecteur `col` abandonné `:621-628`) ⇒ PNG/PDF en erreur. Colonne `classe` construite
   (labels de classification + « No data »).
5. **Sorties UI sans serveur** : `dl_forecast_png` (`R/mod_forecast.R:350`, seul
   `dl_forecast_csv` existe) ; `inla_dispo_note` (`R/map_decisionnel.R:82`).
6. **Choix fantômes** : « Prophet » en UI TS sans branche worker (`R/mod_ts_forecast.R:87`) ;
   « Kulldorff » hotspots renvoyant « non implémentée » (`R/mod_hotspots.R:155`) ;
   paramètres ignorés : `var` jamais utilisé par `run_dbscan/run_kmeans`
   (`R/mod_hotspots.R:291,308`), `var_groupe` du TS instancié (`:138`) jamais lu
   (`serie_ts` ne groupe que par date), choix `comparaison` « trend »/« prev_year » des
   tendances jamais testés (`R/mod_tendances.R:47-49`, seul `"ma"` lu `:244`),
   `ts_compare` dashboard générale jamais lu (`dashboard_tab_generale.R:253`+).
7. **Indicateurs OMS permanents** : 11 indicateurs sur 25 ont `calc = NA_real_` constant
   (B4, C1–C4, D2–D4, E2, F1–F2 — `R/mod_indicateurs_oms.R:73-160`) alors que l'en-tête
   promet « 38 indicateurs ». À implémenter ou à retirer de l'affichage.
8. **Backtest forecast divergent** : demander le mode « ensemble » au backtest retombe sur
   ETS (`R/mod_forecast.R:121,236`) — le chiffre affiché ne correspond pas à la méthode vue.
9. **Prédictions : métriques structurellement vides** : le worker initialise
   `metrics_df`/`roc_df` à NULL et ne les construit jamais (`R/mod_predictions.R:511,809,821`)
   ⇒ `metrics_table`, `plot_roc`, `roc_auc_badge` toujours vides ; sortie UI
   `performance_metrics` sans serveur ; `.compute_roc_df:1407` mort ; `cat("SHAPFIX-v2…")`
   de debug en plein rendu (`:1151`).
10. **DHIS2 export : push non filtré** : l'envoi utilise `df()` brut (`R/mod_dhis2_export.R:272`)
    au lieu de `df_export` filtré (`:258-268`) et ignore `d2_dates` — tout l'historique part,
    quelle que soit la période affichée ; inputs morts `d2_dates:137`, `exp_format:186` ;
    XML ADX interpolé sans échappement (`:38-45`).
11. **Autorisation décorative (transversal)** : les `tabItem` (UI) et les serveurs
    (`R/app_modules.Rfrag:86-208`) sont montés **inconditionnellement** ; seul le menu latéral
    est gaté par rôle. Un compte lecture seule reçoit donc le DOM et les serveurs de la
    console R, de l'agent IA et de l'admin — le gating doit être côté serveur.
12. **Import destructif** : la case « Remplacer les doublons (UPSERT) » exécute
    `DELETE FROM cas_paludisme/cas_individuels/ref_districts` sans confirmation
    (`R/mod_import.R:1094-1099`) ; cible d'écriture issue d'`input$target_table` non
    revalidée côté serveur (`:1087,1135`) ; URLs de fetch libres (SSRF, `:73,88,114,148`) ;
    `load()` sur `.rda` accepté en UI (`:57,207`).

---

## 5. Audit module par module

Échelle : **Expert** (patron de référence) · **Standard** · **À refactoriser** · **Mort**.

| Module | Taille serveur | État | Constats (preuves) |
|---|---|---|---|
| `mod_cas_temoin` | 702 l. | **Expert (référence)** | Dépôt diagnostiqué, Tableau 1, forest async, E-value/PAR, NOS. Reste : sorties dans handlers (patron assumé), god function. |
| `mod_transversales` | 1015 l. | Standard+ | Réactif (onglets 0–4), Tableau 1, Poisson ajustée async, E-value, dépôt+diagnostic. Reste : std/MH à bouton. |
| `mod_longitudinales` | ~1100 l. | Standard+ | Réactif (1–4), cohorte, Cox async, IRR générique. Reste : LME async fait ; CA/NB à bouton. |
| `mod_tes` | 784 l. | **À refactoriser** | Lit la base en direct (`patients()` via `requeter_patients_tes`, hors `df` central — seul module dans ce cas) ; bras dynamiques faits ; classifications OMS codées (référentiel légitime) ; sorties dans handlers. |
| `mod_tes_kpis_avances` | 882 l. | **À refactoriser** | God function, calculs synchrones ; bugs `href`/`calculate_rrr` corrigés pendant l'audit ; dépend d'une bibliothèque largement orpheline. |
| `mod_epidemio` | 1098 l. | **À refactoriser** | Incidence async OK ; reste synchrone : `canal_epidemique` calculé 2× (plot + interprétation `:1049,1110`), Farrington recalculé (`:1279,1321`), CUSUM/EWMA en renderer. Historique de récursion contenu. |
| `mod_forecast` | 847 l. | Standard | Async prévision OK ; alertes synchrones dans le handler (`:1209-1249`) ; double forçage suspend (`:1055`, `:1353`) ; sortie `dl_forecast_png` sans serveur. |
| `mod_ts_forecast` | 571 l. | Standard | Async OK (garde saison >24 corrigée) ; plots imbriqués dans `renderUI` ; `var_groupe` mort ; choix Prophet fantôme. |
| `mod_dashboard` + 8 `dashboard_tab_*` | 605 l. + tabs | Standard | Découpage sain ; génération d'UI en `renderUI` + outputs créés dans un `observe` (`:400`) ; plots synchrones ; `ts_compare` mort (générale). |
| `dashboard_filters` | 147 l. | **Expert** | Gardes mémo dates/régions/districts — le patron à généraliser (§9-P1.4). |
| `dashboard_fns` | 156 l. | Standard | Helpers purs vivants sauf `dash_resoudre_transforms` (mort). Seuils codés en dur (anémie, classes d'âge). |
| `mod_carte_interactive` | 333 l. | **À refactoriser** | Bug cache districts corrigé ; repaint perpétuel `invalidateLater(15000)` à chaque exécution (`:233`) + retry 5 s + heartbeat 30 s ; `clearMarkers` avant même le test d'existence de `sf` (clignotement) ; `output$map_info` assigné dans l'observer (×3 branches) ; mode pays synchrone (`sf_pays:190`). |
| `mod_carte_statique` | 118 l. | Standard | Jointure async OK ; bug TPR/Décès corrigé ; `dernier_plot` alimenté par effet de bord du rendu. |
| `mod_carto_inla` | 420 l. | Standard | Fits async OK ; graphe kNN + mesh synchrones **avant** le worker (`:206-208`, `:338`) ; priors/grille 40×40 codés en dur ; handler SPDE déclenché aussi par « Lancer le modèle » (garde `req(m)`). |
| `map_decisionnel` | 570 l. | **À refactoriser** | Monolithe 100 % synchrone (aucun `future_promise`) : jointures GADM, `popup_unité` par polygone, animation `invalidateLater(1200)` ; export `classe` corrigé ; `inla_dispo_note` sans serveur. |
| `map_gadm` | 175 l. | Standard | 2 fonctions mortes ; repli lecture de tous les `_L1.rds` (~60 s commenté `:20`) ; chemins relatifs `gadm_cache` dépendants du CWD (contrairement à `utils_carto.R:18`). |
| `mod_hotspots` | 174 l. | Standard | Async OK ; Kulldorff fantôme ; `var_analyse` ignoré par DBSCAN/KMeans ; agrégation districts à colonnes codées en dur quel que soit le choix. |
| `mod_import` | ui 394 l. | Standard | 5 sources fonctionnelles ; historique supprimé ; 7 SQL directs ; fetch réseau synchrone dans les handlers (risque websocket). |
| `mod_qualite` | srv ~330 l. | Standard+ | Audité et corrigé le 2026-12-13 : 8 contrôles (complétude universelle via colonnes requises résolues, doublons, TPR, cas>testés, décès>cas, négatifs, dates futures, extrêmes/âge/température), score sur lignes distinctes borné [0,100], garde avant premier clic, export CSV des problèmes, paramètre `con` mort retiré. Reste : contrôles synchrones (rapides), pas de gate bloquant à l'import (avertissement seul, cf. `mod_import`). |
| `mod_predictions` | 1432 l. (fichier) | **À refactoriser** | Dispatch `.predict_future_*` vivant mais indirect ; **métriques/ROC structurellement vides** (§4.9) ; `performance_metrics` UI sans serveur ; debug `cat("SHAPFIX…")` en rendu (`:1151`). |
| `mod_dhis2_export` | 173 l. | **À refactoriser** | Push sur données **non filtrées** (§4.10), 2 inputs morts (`d2_dates`, `exp_format`), XML non échappé, envois synchrones. |
| `mod_notifications` | — | Standard | Envoi des alertes en arrière-plan (worker) ; « Tester l'email » envoie un vrai message de test ; configuration SMTP partagée avec Rapports (`rv_global$smtp_config`, repli `MALARIA_SMTP_*`). Reste : webhook sans timeout explicite. |
| `mod_agent_ia` + `agent_v4` | srv 384 l. + 730 l. | **À refactoriser** | Eval du code LLM en sandbox (§7) ; pipeline privé `agent_v4:496-730` mort ; mémoire SQLite **partagée inter-utilisateurs** ; clé API en URL. |
| `mod_rapports` + `rapports_expert` | srv ~700 l. + 340 l. | Standard+ | Audité et corrigé le 2026-12-14 : génération async (bouton Préparer → worker → Télécharger), extension fichier selon format (docx/pptx/html — le pptx sortait en `.html`), API officer/flextable à jour (`ph_with`, `flextable::body_add_flextable`, `run_word_field`), appels sans document supprimés (`titre_sec`, boucles, `body_add_break`), HTML autonome sans pandoc respectant les sections, comparaison inter-périodes sur dates réactives résolues, historique daté correctement. `.generer_word` mort retiré. Envoi direct par e-mail : rapport en pièce jointe (`docx`/`html`/`pptx`) et résultats en corps HTML (KPI, comparaison, districts, alertes ; `NA` affichés `N/D`) via `envoyer_email()` (`R/utils_email.R`), configuration SMTP partagée (`rv_global$smtp_config`) ou `MALARIA_SMTP_*`. |
| `mod_agent_ia` | 384 l. | **À refactoriser** | `eval(parse())` du code LLM (`:471`) en sandbox baseenv ; clé API Gemini en query-string (`agent_v4.R:62-65`, fuite via logs) ; SQL SQLite dispersé dans `agent_v4.R:160-227`. |
| `mod_manipulation_r` | — | Standard | Console sandboxée + shim `library()` ; `eval()` assumé par design (console). |
| `mod_notifications` | — | Standard | Alertes envoyées en arrière-plan (worker, statut journalisé) ; test e-mail synchrone réel. |
| `mod_admin` | srv ~220 l. | Standard+ | Audité et corrigé le 2026-12-14 : `table_logs` fictive remplacée par le journal de sécurité réel en mémoire (alimenté par `journaliser_securite()` : connexions, refus, créations), table des comptes réels sans secret, création de compte fonctionnelle en modale (rôle validé, gatée `can_manage_users`, refus journalisés), texte rôles corrigé. Carte Santé (compteurs réels) inchangée. Test permanent `test-admin.R` sur DuckDB temporaire. |
| `mod_aide` | 92 l. | Standard | Statique, correct. |
| `mod_predictions` | 1432 l. (fichier) | **À refactoriser** | Dispatch `.predict_future_*` vivant mais indirect ; mélange tout dans le fichier le plus dense après épidémiologie. |
| `mod_ml_predictions` | ~700 l. | Standard | Worker vérifié (rf+glmnet) ; sorties imbriquées dans `renderUI` ; filtre packages ajouté. |
| `mod_survie` / `mod_cox` | 200/193 l. | Standard | Fits **synchrones** eventReactive — conversion async attendue (patron LME/Cox-longi disponible). |
| `mod_regression_expert` | — | Standard | GLM/GLMNET/stepwise synchrones. |
| `mod_multivariee` | 1093 l. (fichier) | Standard | Async ACP OK ; suspend forcé ×3. |
| `mod_tests_statistiques` | 205 l. | **À refactoriser** | 10 `run_*` morts (§3.1) — catalogue amputé ou fonctions à brancher dans le switch. |
| `mod_stats_descriptives` | 212 l. | Standard | Synchrone léger. |
| `mod_tendances` | 230 l. | Standard | Choix `comparaison` partiellement morts ; agrégations répétées synchrones. |
| `mod_indicateurs_oms` | 675 l. | **À refactoriser** | 11 indicateurs `NA` permanents (§4.7) ; suspend forcé ×10 outputs ; recalculs par année dans les plots. |
| `mod_alertes` | srv ~240 l. | Standard+ | Audité et corrigé le 2026-12-14 : niveaux/statuts normalisés (accents/casse/synonymes — avant, les filtres `modere`/`nouveau` ne matchaient jamais les valeurs DB `Modéré`/`active`/`résolue`), filtres NULL tolérés (erreur « longueur nulle » avant), camembert sur les alertes filtrées aux couleurs alignées (avant : non filtré, jaune sur « critique »), carte gardée sans coordonnées, sélection de ligne câblée au zoom carte, paramètre `rv_global` mort retiré. Test permanent `test-alertes.R`. |
| `mod_simulation` | srv ~255 l. | Standard+ | Audité et corrigé le 2026-12-14 : `df`/`con` jamais utilisés avant — modèle désormais calibré sur les données importées (TPR initial observé via curseur recalé, population par district, tests mensuels observés, repli explicite documenté) ; tableau des scénarios codé en dur remplacé par le même modèle calculé sur les paramètres du run ; réduction NaN si TPR initial = 0 gardée ; efficacités affichées dans l’UI ; `con` retiré de la signature et du câblage. Test permanent `test-simulation.R`. |
| `mod_climat` | srv ~240 l. | Standard+ | Audité et corrigé le 2026-12-14 : ne lit plus la BDD en direct (contournait le démarrage vide gaté) — source = `df` central ; table `donnees_climat` enfin jointe par date via `requeter_climat()` (jamais appelé avant) pour la variable X météo, repli sur les variables des cas ; lag appliqué sur la série quotidienne agrégée (avant : lignes inter-districts mélangées) et libellé « périodes » ; défauts de variables pertinents (température/cas_confirmes) ; résultats étiquetés depuis le résultat stocké. Test permanent `test-climat.R`. |
| `mod_anomalies` | srv ~300 l. | Standard+ | Audité et corrigé le 2026-12-14 : détecteurs au contrat « jamais de NA » (z-score sur série constante marquait 20/20 avant, MA courte que des NA), handler gardé (variable/méthode/série trop courte, tryCatch), LOF repli étiqueté, étiquettes méthode/variable lues du résultat stocké, `empty_state()` fantôme remplacé, variable par défaut pertinente. Test permanent `test-anomalies.R`. |
| `mod_risque` | srv ~280 l. | Standard+ | Audité et corrigé le 2026-12-14 : calcul protégé (tryCatch + message), colonnes optionnelles (coords/population) créées en NA au lieu d’une erreur dure, garde somme des poids > 0 (score NaN silencieux avant), NaN→NA sur les moyennes, carte gardée sans coordonnées, texte sombre sur niveau « Modéré » jaune. Test permanent `test-risque.R`. |
| `mod_accessibilite` | srv ~190 l. | Standard+ | Audité et corrigé le 2026-12-14 : badge « AA » codé en dur remplacé par un contraste WCAG réellement mesuré sur 6 paires de la palette (verdict honnête par paire), réglages JS null-safe appliqués en direct (contraste, daltonisme, police), aides navigation fonctionnelles (liens soulignés, animations désactivées), préférences persistées dans `rv_global` et restaurées à la reconnexion. Test permanent `test-accessibilite.R`. |
| `mod_selecteur_variables` | — | Standard | Variante `avance` morte ; cœur vivant (ML/TS). |
| `validation_module` | 481 l. | Standard | `mod_validation_status_*` vivant ; 2 fonctions mortes ; typo `eget_` contourné par alias. |
| `mod_data_profiler` | 895 l. | **Mort** | Jamais câblé (§3.1). |
| V2 (`R/v2/*`) | srv 159 l. | Standard | Bridge par réécriture de source : les shims `v2_*` ne vivent que par la table de réécriture (`ui_source.R:23-28`) — élégant mais fragile ; l'`eval()` du texte UI (`ui_source.R:74`) est une surface à documenter. |

\* non audités en profondeur dans cette passe (câblage vérifié, pas de testServer dédié).

---

## 5. Duplication structurelle (le vrai coût)

1. **Deux chargeurs GADM** : `utils_carto.R:charger_polygones_gadm:14` (.gadm_env) vs
   `map_gadm.R:gadm_polygones:64` (.gadm_hi_env) — même lecture/jointure, caches séparés,
   jamais invalidés.
2. **Trois jointures point-dans-polygone** parallèles (`utils_carto.R:224`, repli
   `:117-152`, `map_gadm.R:attribuer_districts_polygones:124` + copie `cle_pos` dans
   `map_decisionnel.R:270`).
3. **Agrégation par district recopiée ≥ 5 fois** avec des renommages divergents
   (`pos/Deces` vs `Positifs/Deces`…) — divergence à l'origine du bug carte statique (§4.3).
4. **Dérivation « positif » recopiée dans 9 fichiers** dashboard (`dashboard_tab_*.R`,
   `utils_carto.R:255-279`, `mod_carte_interactive.R:359-361`) au lieu d'un helper unique.
5. **Peuplement de sélecteurs recopié ~20 fois** avec des gardes inégales (§9-P1.4).
6. **Double implémentation notifications** (`utils_ux.R` écrase `utils_notifications.R`).

## 6. Performance / robustesse

- **Synchrone bloquant restant** : survie/Cox dédiés, régression experte, alertes forecast,
  mesh+graphe INLA pré-worker, DHIS2 push, notifications, rapports, complétude qualité
  O(districts × variables × lignes) (`dashboard_tab_qualite.R:240-246`).
- **Repaint perpétuel** : carte interactive (`invalidateLater` 15 s/5 s/30 s, journal pollué
  en continu), animation décisionnelle (1,2 s tant qu'animé).
- **`suspendWhenHidden=FALSE`** : 19 occurrences / 12 fichiers — chaque module doit le
  justifier ou passer en paresseux (correctif épidémiologie du 2026-12-12).
- **Démarrage** : découverte renv 10–30 s à chaque lancement + enregistrement de
  38 serveurs ; `.renvignore` sur les dossiers lourds (scripts dev, données) est le gain
  le plus rentable.
- **Multisession** : plan 2 workers (`run_app.R:116`) — les futures ML/TS/LME/Cox courts
  paient le démarrage à froid du worker (~30 s la première fois) ; à documenter dans l'UI
  (« premier calcul : démarrage du worker ») plutôt que spinner muet.

## 7. Sécurité

- **`eval()` ×3** : agent IA (`mod_agent_ia.R:471`, sandbox baseenv — confinement par
  convention, `system()` reste accessible via base), console R (`mod_manipulation_r.R:336`,
  assumé), bridge V2 (`ui_source.R:74`, code interne de confiance).
- **Clé API Gemini en query-string** (`agent_v4.R:62-65`) : visible dans les logs/erreurs httr2 —
  passer en header `x-goog-api-key`.
- **Seed démo** : mots de passe en clair dans le code (`db_utils.R:1539`) créés à chaque
  démarrage — à désactiver en production (`MALARIA_PRODUCTION=1`), ne plus les afficher
  sur la page de login en prod. Sel/jetons : `sample()` non cryptographique (remplacé pour
  le seed par hachage sodium sans sel applicatif, `openssl::rand_bytes` ou `sodium::random`).
- **SQL** : paramétré dans `db_utils` (sain) ; les 16 appels directs hors couche d'accès
  (`agent_v4` 7, `mod_import` 7, `mod_admin` 1, `config_logging` 1) à rapatrier.
- Cookie HttpOnly + Secure + SameSite : fait (restart/ws recovery par en-tête serveur).
- **Autorisation décorative** (§4.11) : le gating par rôle ne masque que la sidebar ;
  serveurs et onglets sont montés pour tous — à appliquer côté serveur (le rôle standard
  ne doit pas recevoir console R / agent IA / admin).
- **Seed démo gated prod** : `seed_comptes_demo` ne crée les comptes que si
  `MALARIA_ENABLE_DEMO=1` (les bases existantes conservent leurs comptes) ; l'affichage
  des identifiants sur la page de login doit suivre la même condition en production.
- **Agent IA** : clé Gemini en query-string (passer en header), mémoire SQLite **partagée
  entre utilisateurs** (`agent_v4.R:152,383-404`) — cloisonner par utilisateur ou désactiver
  en multi-utilisateurs ; pipeline privé mort (`agent_v4.R:496-730`).
- **Import / notifications / DHIS2** : SSRF sur URLs libres sans timeout (webhook
  `mod_notifications.R:52-55`), tokens en `textInput` clair (KoBo/REDCap) — passer en
  `passwordInput` + validation d'URL + timeouts.

## 8. Qualité / tests / outillage

- Tests : 1609 lignes sur utilitaires uniquement ; deux fichiers quasi doublons
  (`test-utils.R` 283 l. vs `test_utils.R` — conventions contradictoires, à fusionner).
  Aucun test de module dans la suite ordinaire ; smoke testServer opt-in branché en CI.
- `R CMD check` : **0 ERROR, 4 WARNINGs, 3 NOTEs** (archive HEAD, `--no-manual
  --no-tests --no-examples`, `_R_CHECK_FORCE_SUGGESTS_=false` pour les Suggests dev
  absents localement). Warnings : caractères non-ASCII dans le code (chaînes FR,
  encodage UTF-8 déclaré), entrées de documentation manquantes (exports sans Rd —
  générer avec roxygen2), vignettes sans `inst/doc` (construites en CI sans le flag).
  Notes résolues dans le chantier : pointeur LICENSE (fichier ajouté) et dépendances
  `::` non déclarées (17 packages ajoutés aux Imports, INLA en Suggests car non-CRAN) ;
  reste la note assumée sur le shim `assignInNamespace` plotly (`utils.R:24-35`).
- Aucun lint (lintr/styler) en CI ; `globalVariables` éparpillées (`mod_tes.R:3`,
  `globals.R` avec entrées fantômes : `mod_audit_*`, `val_vec`, `odbc_escape`).
- `get_malaria_data_dictionary` (1365 l.) reconstruit le littéral à chaque appel et le
  normalise 3× par import — externaliser en CSV/JSON versionné chargé une fois.

---

## 9. Recommandations priorisées (niveau expert mondial)

### P0 — Suppressions (risque nul, preuves §3)
1. Les ~50 fonctions mortes du §3.1 + `mod_data_profiler` + `mod_selecteur_avance` +
   `utils_wcag` + `utils_notifications` (doublon écrasé) + `config_logging.R` (jamais chargé).
2. Scripts dev hors `R/` (`diagnostic_app.R`, `fix_rapide.R`, `RVALIDATION_*.R`, racine
   `00_startup.R`/`LANCER_SIMPLE.R`) → `dev/` ; `.md` de `R/` → `docs/`.
3. Bouton mort `btn_new_user`, tableau de logs fictifs (Admin), sorties UI sans serveur
   (`dl_forecast_png`, `inla_dispo_note`), choix fantômes (Prophet, Kulldorff,
   `ts_compare`, `comparaison` tendances mortes, `var_groupe` TS).
4. Purge définitive de la table `audit_log` (déjà vidée le 2026-12-12 : 344+364 lignes)
   une fois le code de lecture supprimé — ne pas recréer la table dans le schéma.

### P1 — Extraire les patrons communs (fiabilité)
5. Helper unique de peuplement avec garde mémo (généralise `dashboard_filters`).
6. Helper unique d'agrégation géographique + dérivation « positif » (supprime §5.2–5.4,
   dont la classe de bugs « mauvais indicateur »).
7. Workers async : survie, Cox dédié, régression experte, alertes forecast, DHIS2,
   notifications, rapports. Boucles `invalidateLater` conditionnées à la visibilité.
8. `calculate_rrr`-like : balayer les `mutate(if(...))` vectoriels et les `n()` nus
   restants des helpers TES (dépendance à dplyr attaché).

### P2 — Architecture (le vrai passage expert)
9. **Tuer le sourcing par scope hérité** : fragments `.Rfrag` → fonctions serveur à
   dépendances explicites ; un seul chargeur (`app.R`) ; ordre de chargement documenté
   dans DESCRIPTION (Collate complet — y compris les fragments renommés, qui doivent
   alors être des fonctions pures sans effet au chargement).
10. Découper les god functions par onglet (modèle `dashboard_tab_*`) ; calculs purs
    extraits dans `utils_*` testés.
11. `rv_global` en groupes thématiques documentés ; toute lecture SQL via `db_utils`
    (y compris TES : passer par le `df` central gaté).
12. Migrer les 3 modules pilotes V2 en UI natives (supprime bridge + `eval()` de
    `ui_source.R`) ou assumer le bridge comme dette documentée avec tests de conformité.

### P3 — Qualité continue
13. CI verte bloquante : `R CMD check` complet (avec tests), smoke modules, lintr.
14. Couverture testServer pour **tous** les modules (risque, anomalies, climat, simulation,
    alertes, accessibilité, qualité) avant toute suppression les concernant.
15. `renv` : `.renvignore` (démarrage < 10 s) ; seed démo désactivé en production ;
    clé API en header ; sel/jetons via `sodium::random`.

---

## 10. Annexes

### A. Méthode et limites
Inventaire : regex `^nom <- function` sur 97 fichiers (473 définitions, 0 doublon),
comptage `nom(` repo-entier corrigé manuellement pour dispatch dynamique (vérifié par
grep sur `.predict_future_*`, shims V2, hooks). Câblage : extraction des appels
`mod_*_server/ui` et `tabName`. Limites : les appels via `get(nom)` en chaîne autre que
`.predict_future_*`, les fonctions passées en argument sans `(` immédiat, et le code des
modules non testés en testServer (§10-C) peuvent laisser passer des morts/vivants — chaque
suppression P0 doit être suivie d'un run du smoke test + démarrage complet.

### B. État des corrections appliquées pendant cet audit
Seed démo (arité `hasher_mdp` + gate production `MALARIA_ENABLE_DEMO`), cache districts
carte interactive, colonnes TPR/Décès carte statique, export carte décisionnelle
(`classe`), multivariée (statut orphelin, `n_clust` dédoublonné, exports), tests
statistiques (10 cas câblés), KPI TES fabriqués gatés + RRR réel, bras TES dynamiques,
NAMESPACE purgé des exports Audit, gating serveur des handlers sensibles
(`verifier_droits`), métriques Prédictions construites dans le worker, backtest
forecast aligné, push DHIS2 filtré — voir commits du 2026-12-12.
`R CMD check` sur archive HEAD : **0 ERROR, 4 WARNINGs, 3 NOTEs** (détail §8) ;
notes LICENSE/dépendances résolues par le chantier ci-dessus.

### C. Passe complémentaire (groupes Études et Données/IA/V2)
Revues spécialisées intégrées le 2026-12-12 : constats détaillés reversés en §3–§7
(fichiers:ligne). Restent à couvrir par le smoke test (§9.3) : risque, anomalies,
climat, simulation, alertes, accessibilité, qualité (câblage vérifié, pas de testServer dédié).
les constats vérifiés en session pour ces groupes (TES bras/KPI/RRR, ML worker,
TS saisonnalité, audit supprimé, dispatch `.predict_future_*`, shims V2)
sont déjà intégrés ci-dessus avec preuves.

## 11. Passe production P0 et test de bout en bout (2026-12-19)

### 11.1 Méthode
Test au navigateur, en boîte noire, de `app.R` (port 3839) sur une **copie** de
`data/malaria.duckdb`, avec `MALARIA_ENABLE_DEMO=1` : 4 connexions, parcours des
37 onglets, administration. La base réelle n'a pas été ouverte par l'application
(dernière modification inchangée : 12/12). Captures : 20 écrans.
Non couverts : envoi de fichier (le navigateur de test ne le permet pas),
Assistant IA (clé API), DHIS2 / SMTP / webhooks (services externes), pilote
`app_v2.R`, auto-inscription « Demander un accès ».

### 11.2 Corrections appliquées pendant le test
Trois défauts empêchaient de poursuivre le parcours ; corrigés dès le constat,
sans chercher les autres tant que le parcours n'était pas terminé.

| Défaut constaté | Cause | Correction | Garde |
|---|---|---|---|
| Après connexion, tout compte autre que « standard » obtenait un écran d'erreur interne (depuis le commit `2ac2f14` du 13/12) | Un argument vide en fin d'appel (`pickerInput(...),` puis `)`) dans trois modules : `mod_dhis2_export.R` (non protégé : fait tomber tout le tableau de bord), `mod_import.R`, `mod_notifications.R`. R l'accepte à l'analyse, `bs4Dash`/`rlang::dots_list` échoue au rendu. | Virgules retirées ; `dhis2_export` encapsulé par `.safe_mod_ui` comme les autres. | `tests/testthat/test-ui-principale.R` (UI construite pour 5 rôles, aucun module en erreur ; balayage des arguments vides). |
| Le gestionnaire d'erreur du tableau de bord plantait à son tour et masquait l'alerte destinée à l'utilisateur | `logger::log_error` au format glue sur une pile d'appels contenant des accolades. | `logger::skip_formatter()` ; pile relevée dans un gestionnaire d'appel. | — |
| Admin → « Nouvel Utilisateur » : « impossible de trouver la fonction "ns" » (création de compte impossible depuis l'interface) | `ns` défini dans la fonction UI du module, pas dans son serveur. | `ns <- session$ns`. | `test-ui-principale.R` (tout serveur qui appelle `ns()` le définit). |

### 11.3 Résultats du parcours
| Point | Résultat |
|---|---|
| Page de connexion | OK |
| Mot de passe erroné | Refusé, compteur 1/5 — mais l'alerte est invisible (§11.4 D7) |
| Connexion admin | OK après correction ; 14 à 40 s |
| Chargement des données de démonstration | OK (3000 enregistrements, journalisé) |
| Parcours des 37 onglets | Tous affichent leur interface, sans alerte d'erreur de module |
| Dashboard, Tendances, Console R, INLA, Prédictions, Anomalies | Rendu correct sur les données |
| Cartes choroplèthes (interactive, statique, risque, alertes, décisionnelle) | Vides ou sans couche de données (D4) |
| Rt, OMS, Prévoir | Résultats au-delà de 25 s ; ACF/PACF sans graphique |
| Modules d'études (Cas-Témoin, Longitudinales, KPIs Avancés, Transversales) | Indicateurs vides, puis session figée (D2) ; KPIs Avancés en erreur (D3) |
| Qualité, DHIS2, Alertes, Notifications, Rapports, Accessibilité | Interface seule ; résultats non arrivés (session figée) |
| Reconnexion avec des données en base | Session vide : « Aucune donnée n'est encore chargée » (D1) |
| Création de compte | OK après correction (mot de passe faible refusé, compte utilisable) — listes non rafraîchies (D8) |
| Déconnexion | OK — identifiant et mot de passe conservés (D6) |
| Rôle standard | Menu limité aux modules de lecture, pas d'admin ni de console R |

### 11.4 Défauts ouverts (non corrigés, par priorité)
- **D1 — Les données de la base ne sont pas reprises à l'ouverture d'une session.**
  `rv_global$data_imported` démarre à `FALSE` (`R/app_server.R:25`) et n'est mis à
  `TRUE` que par un import ou le bouton de démonstration de la session
  (`R/app_modules.Rfrag:16-18`, `R/mod_admin.R:118`). Après un rechargement de
  page ou pour un autre utilisateur, tout est vide alors que `cas_individuels`
  contient les données ; un compte non administrateur ne peut rien charger sans
  fichier.
- **D2 — Session figée après les modules d'études.** Reproduction : admin, données
  de démonstration, ouvrir Cas-Témoin, Longitudinales, KPIs Avancés,
  Transversales, puis n'importe quel onglet. Plus aucun résultat n'arrive
  (sorties « en calcul » plus de 2 minutes), l'application reste « occupée », le
  processus R principal tourne à pleine charge. Seul un rechargement de page
  rétablit la situation.
- **D3 — KPIs Avancés en erreur** : `Column 'site' is not found`
  (`R/mod_tes_kpis_avances.R:509`, sortie `table_geo_sites`).
- **D4 — Cartes sans données.** Interactive : fond affiché, aucune couche, légende
  vide après 60 s. Statique : vide. Risque, Alertes, Décisionnelle : widget non
  initialisé. Décisionnelle : pays « Afghanistan » par défaut, « Nothing selected »
  non traduit. Par ailleurs, une session sur trois, le composant Leaflet n'est pas
  initialisé du tout (`L.Proj` absent au chargement des dépendances).
- **D5 — Aucun onglet actif à l'arrivée** : zone de contenu vide jusqu'au premier
  clic dans le menu (2 connexions sur 4).
- **D6 — Après déconnexion, identifiant et mot de passe restent dans le
  formulaire** (`R/auth_server.Rfrag`, observateur `btn_logout`).
- **D7 — Alerte de connexion échouée invisible** : la boîte SweetAlert2 (z-index
  1060) passe derrière la page de connexion (z-index 9999) ; message « Identifiant
  incorrect » même pour un mot de passe erroné ; ~3 s de latence.
- **D8 — Administration** : après création d'un compte, la table des comptes et le
  journal de sécurité ne montrent ni le compte ni l'événement ; horodatages du
  journal en UTC.
- **D9 — Messages de validation présentés comme des erreurs** (cadre d'erreur
  Shiny) dans Survie, Cox, Climat, Simulation.
- **D10 — Réglages par défaut et présentation** : Statistiques et Prédictions
  proposent `latitude` comme variable ; Climat propose X = Y = `cas_confirmés`
  (aucune variable climatique dans le jeu de démo) ; Multivariée affiche un
  libellé parasite `{"plugins":["select",…` ; ML Dynamique et TES affichent
  « Fonctionnement limité » alors que le type détecté figure dans la liste des
  types pris en charge ; encart d'avertissement de TES à un mot par ligne ; la
  barre supérieure et son menu « Déconnexion » défilent hors écran ; tables plus
  larges que leur carte ; libellés DataTables en anglais.
- **D11 — Bruit et performances** : avertissement `Unknown or uninitialised
  column: ts_obj` répété des dizaines de fois ; recalcul `[DASH] contenu` toutes
  les 20 s ; Rt au-delà de 25 s ; worker à 1,9 Go après les cartes ;
  `00_startup.R` liste deux fichiers absents (`utils_notifications.R`,
  `config_logging.R`).
- **D12 — Appels à des fonctions inexistantes** (signalés par
  `R CMD check`, « Objets manquants ou non exportés », tous antérieurs à
  cette passe ; non déclenchés par le parcours). `shiny::runjs` dans le bouton
  « Imprimer / PDF » du dashboard (`R/mod_dashboard.R:638`) ;
  `arrow::read_orc` à l'import d'un fichier ORC (`R/mod_import.R:53`) ;
  `graphics::heatmap` dans Multivariée (`R/mod_multivariee.R:1067`) ;
  `gtsummary::plot` dans Régression (`R/mod_regression_expert.R:233`) ;
  `shiny::badge` et `shiny::progressBar` dans le profileur
  (`R/data_profiler.R:772`, `:780`, `:849`).

### 11.5 Vérifications de l'arbre final
- Batterie complète (`MALARIA_MODULE_SMOKE=1`, 3,8 min) : 21 fichiers, 165 tests,
  894 assertions — **819 réussites, 0 erreur, 4 échecs**. Les quatre échecs sont
  dans `test-data_dictionary.R` et laissés en échec exprès : le dictionnaire
  fusionne `district_id` et `district_nom` en `district_sanitaire`, le nom du
  district est perdu à l'import avec mapping automatique (décision à prendre).
  22 tests sont vides (gabarits sans assertion).
- `R CMD check` (locale native, arbre final) : **0 ERROR, 4 WARNINGs, 3 NOTEs**,
  soit la référence du 12/12. Warnings connus : caractères non-ASCII, pages
  d'aide manquantes, vignettes. Notes connues : DESCRIPTION, code R, dépendances
  déclarées non utilisées et fonctions inexistantes (D12).
- Sauvegarde / restauration (`scripts/backup_duckdb.R`) : 32 assertions réussies.
- `R CMD check` en vraie locale C (arbre avant les corrections de §11.2) :
  0 ERROR, 6 WARNINGs, 2 NOTEs — le package s'y installe et s'y charge.
- `.Rbuildignore` exclut désormais `*.log` : les journaux locaux (ignorés par
  git) se retrouvaient dans l'archive du package (note « hidden files »).
