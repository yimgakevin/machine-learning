# tools/

## Vérifications opérationnelles

| Script | Rôle |
|---|---|
| `check_app.R` | Charge le setup, construit l'UI et définit `server()` sans lancer l'app. |
| `check_server.R` | Exécute `server()` dans une session mock `shiny::testServer`. |
| `check_expert_modules.R` | Exécute les onglets experts des 10 modules remontés sur un jeu synthétique. |
| `check_all_modules.R` | Lance les 38 `tools/check_mod_*.R` en isolation (modules et connecteurs). |
| `benchmark_expert.R` | Micro-benchmark des helpers experts (IC, design, qualité, tests, bootstrap). |
| `run_tests.R` | Lance la suite `tests/testthat`. |
| `manage_users.R` | Gère `config/users.rds` : `list`, `add`, `passwd`, `remove`. |
| `launch_test.R` | Démarre l'app sur le port 8765, vérifie la réponse HTTP, puis l'arrête. |

Tous se lancent depuis la racine du projet :

```bash
Rscript tools/check_app.R
Rscript tools/check_server.R
Rscript tools/check_expert_modules.R
Rscript tools/check_all_modules.R
Rscript tools/benchmark_expert.R
Rscript tools/run_tests.R
Rscript tools/launch_test.R
```

## Vérification des modules en isolation

Chaque `check_mod_<module>.R` charge le module seul, construit son UI et
exécute ses sorties principales sur un jeu synthétique. Ils servent de filet de
sécurité lors d'un refactor : une erreur d'UI ou de serveur est signalée sans
attendre le lancement complet de l'application.

`check_all_modules.R` les enchaîne tous et retourne un code de sortie non nul
au premier échec. La CI exécute ce script après les tests unitaires.

| Script | Module vérifié |
|---|---|
| `check_mod_about.R` | À propos |
| `check_mod_accueil.R` | Accueil / tableau de bord (20 IDs, 35 sorties, 7 exports) |
| `check_mod_advanced_benchmarking.R` | Benchmarking avancé |
| `check_mod_advanced_forecasting.R` | Prévisions avancées |
| `check_mod_advanced_geolocation.R` | Géolocalisation avancée (k-means, Haversine, exports) |
| `check_mod_advanced_nlp.R` | NLP avancé (sentiments, LDA, nettoyage, exports) |
| `check_mod_anemie.R` | Anémie |
| `check_mod_audit_trail.R` | Journal d'audit persistant |
| `check_mod_clust.R` | Clustering (k optimal, PCA, CAH/DBSCAN, ARI bootstrap, qualité, exports) |
| `check_mod_dashboard_exec.R` | Dashboard exécutif (score, alertes, priorités) |
| `check_mod_database_sql.R` | Connecteur SQL |
| `check_mod_descoms.R` | Statistiques descriptives (tableau OMS, 7 moteurs experts) |
| `check_mod_dhis2.R` | Connecteur DHIS2 |
| `check_mod_dplyr.R` | Exploration dplyr |
| `check_mod_epidemio.R` | Épidémiologie (2×2, MH, logistique, Poisson, PAF) |
| `check_mod_explor.R` | Exploration |
| `check_mod_handicap.R` | Handicap (Washington Group) |
| `check_mod_import.R` | Import de données |
| `check_mod_infer.R` | Inférence |
| `check_mod_iycf.R` | IYCF (indicateurs, design, verdict, exports) |
| `check_mod_menage.R` | Ménage / protection |
| `check_mod_mortalite.R` | Mortalité |
| `check_mod_odk_central.R` | Connecteurs ODK Central / KoboToolbox |
| `check_mod_oms.R` | Indicateurs OMS (prévalences, forêt, jauges) |
| `check_mod_paludisme.R` | Paludisme |
| `check_mod_predictif.R` | Modélisation prédictive |
| `check_mod_prevalence.R` | Prévalences SMART (design, DEFF, exports) |
| `check_mod_qualite.R` | Qualité SMART (flags, plausibilité, DPS, complétude) |
| `check_mod_qualite_auto.R` | Contrôle qualité automatique (score, DPS, clusters, export) |
| `check_mod_rapport.R` | Rapport |
| `check_mod_rdim.R` | Réduction de dimension |
| `check_mod_redcap.R` | Connecteur REDCap |
| `check_mod_secu_alim.R` | Sécurité alimentaire |
| `check_mod_survie.R` | Analyse de survie (KM, Cox, PH, exports) |
| `check_mod_temporal_tests.R` | Tests temporels (proportions, 7 onglets expert) |
| `check_mod_uni_biv.R` | Uni/bivarié (design, tests, exports) |
| `check_mod_wash.R` | WASH |
| `check_mod_zscore.R` | Z-scores OMS (LMS/SD23, flags, MUAC, qualité 10 critères, exports) |

Les checks des connecteurs n'utilisent aucun secret réel : SQL s'exécute sur
une base SQLite temporaire (schéma, requêtes, garde lecture seule,
confirmation d'écriture, historique, export, import et écriture de table), et
DHIS2, ODK/Kobo et REDCap vérifient d'abord l'échec propre sur un endpoint
local invalide, puis un parcours complet entièrement mocké par `httr2` :
analytics, data value sets, tracker et métadonnées DHIS2 ; dictionnaire,
import et logs REDCap ; téléchargements JSON/CSV/ZIP et imports ODK/Kobo.
Les tests unitaires `test-connecteurs_http.R` complètent ces checks au niveau
des helpers HTTP, sans aucun accès réseau.

Les modules SENS disposent en outre d'un sélecteur de stratification rendu par
un `output$<préfixe>_strat_ui` dédié, vérifié dans chaque check. Les checks
approfondis couvrent l'ensemble des sorties : `check_mod_menage.R` (44 IDs UI,
40 sorties, 14 prévalences stratifiées et export Excel), `check_mod_dplyr.R`
(60 IDs, 26 sorties : tous les verbes, pivots, `across`, 5 graphiques et
4 exports) et `check_mod_zscore.R` (43 IDs, 42 sorties : 18 graphiques Plotly,
8 tableaux DT, 6 cartes HTML et 4 exports réels). Ce dernier recalcule
indépendamment la formule LMS/SD23 ligne à ligne, les flags SMART, le résumé,
les dix critères de qualité, les prévalences MUAC avec Wilson, les tranches
d'âge, les narratifs OMS et le rapport. Le scénario de position de mesure
vérifie la conversion +0,7/−0,7 cm et la bascule WFL/WFH à 24 mois ; le
scénario dégradé couvre sexe unique, âge absent et MUAC insuffisant. Le check
a révélé que `add_vline` et `add_hline` ne sont pas exportés par plotly 4.12 :
les trois graphiques MUAC et le boxplot par âge étaient silencieusement vides,
désormais construits avec des `shapes` et des `annotations`.
`check_mod_clust.R` couvre 23 IDs et 18 sorties : il recalcule le k optimal par
silhouette indépendante, vérifie la partition k-means contre l'optimum seedé et
l'inertie intra-cluster, reconstruit les coordonnées PCA, les profils et la
courbe de stabilité. Le bootstrap ARI est répliqué exactement avec le seed 2026,
la CAH et DBSCAN sont comparés à leurs partitions déterministes, et la qualité
est recalculée variable par variable. Les scénarios couvrent aussi la colonne
constante, le minimum de 10 lignes, le masquage `n < 30` et les exports réels
CSV/Excel.
`check_mod_epidemio.R` couvre 66 IDs et 35 sorties : il recalcule le tableau 2×2
strict (RR, OR, PAF, FAE, RAR, NNT, χ², Fisher), la multi-exposition (les
variables à plus de deux niveaux sont ignorées), Cochran-Armitage avec scores
ordonnés, Mantel-Haenszel (OR commun et χ² de continuité identiques à
`mantelhaen.test`), le screening univarié, la logistique multivariée (OR et IC de
profil, AIC/BIC, R² de McFadden et Nagelkerke, Hosmer-Lemeshow, AUC, VIF), le
Poisson (IRR, déviance, surdispersion), la dose-réponse continue, l'interaction
(LRT et RERI) et l'hétérogénéité (Q, I², tau², effets fixe/aléatoire). La PAF
ajustée est reproduite par l'estimateur de Bruzzi et par un bootstrap seedé
(seed 7193, 1000 réplications). Les scénarios couvrent les garde-fous d'effectif,
le refus des tableaux 3×2/2×3, la neutralité des sorties et les exports réels
CSV, Excel et PNG.
`check_mod_iycf.R` couvre 45 IDs, 63 sorties et 3 scénarios : il recalcule les
14 indicateurs par tranche d'âge (IC de Wilson indépendants), les écarts aux
cibles, le score du verdict et son IC 90 % simulé (2000 tirages, seed
20261120), les strates, l'équité sur 13 indicateurs, les trois vagues, les
contrôles qualité et le profil par âge. La table enfants est comparée
ligne à ligne et les exports Excel/CSV sont lus pour vérifier les feuilles, les
effectifs et le masquage `n < 30`. Le scénario design reconstruit le plan de
sondage avec `survey` et compare prévalences, IC, DEFF et chi² ajusté. Le check
a révélé deux défauts réels : l'ANC4 binaire oui/non n'était jamais détecté et
les vagues libellées (« R1 », « R2 »…) perdaient la tendance ajustée au design.
`check_mod_accueil.R` couvre
20 IDs, 35 sorties et 7 exports réels, dont le tableau croisé rCSI × FCS, la
carte de double vulnérabilité avec GADM simulé et le rapport automatique.
`check_mod_infer.R` couvre 33 IDs, 45 sorties (15 sélecteurs dynamiques, les
7 onglets experts, la régression et ses diagnostics) et l'export réel de la
synthèse expert. `check_mod_explor.R` vérifie les 6 sorties, les deux branches
statistiques et les exports CSV/Excel en excluant les colonnes de travail.
`check_mod_rapport.R` couvre 15 IDs, 8 sorties et 5 exports réels (2 Word, PDF,
HTML, Excel complet), dont un scénario où toutes les prévalences sont masquées.
`check_mod_import.R` vérifie les 16 sélecteurs du mappeur, la conformité OMS,
l'application du mapping, les corrections manuelles et un import réel d'export
ODK/Kobo (CSV local, colonnes système nettoyées, zéro réseau).
`check_mod_advanced_benchmarking.R` couvre 19 IDs, 15 sorties (5 graphiques,
3 tableaux, rapport texte) et 4 exports réels (comparaison, écarts, rankings,
HTML) ; il a révélé l'appel `tr(..., lang)` sur un réactif dans le graphique
des z-scores.
`check_mod_temporal_tests.R` couvre 71 IDs, 59 sorties et 3 scénarios. Le
scénario à trois vagues vérifie le chi² de Yates sur GAM, le Fisher exact sur
SAM, la correction de Holm, l'audit trail, les six tests par zone et les sept
onglets expert : moyennes continues avec Cohen d bootstrap, DID, tendances
Cochran-Armitage/Jonckheere-Terpstra, CUSUM global et par zone, bootstrap
percentile/BCa, heatmap de transitions et trajectoires par zone. Le scénario à
deux vagues contrôle l'absence de zone, de Jonckheere et de régression
linéaire ; le troisième verrouille sept garde-fous des moteurs. Les valeurs sont
recalculées indépendamment (`t.test`, `lm`, `prop.trend.test`, `clinfun`,
formules CUSUM et trajectoires). Le check a révélé la présélection inversée du
groupe traitement dans le DID : les libellés sont désormais détectés par motifs
(`Traitement`, `Controle`) avec repli sur la deuxième valeur triée.
`check_mod_advanced_geolocation.R` couvre 17 IDs, 22 sorties et 4 scénarios.
Le scénario explicite recalcule le k-means (graine 3742, `nstart = 10`), les
centroïdes, les tailles, la coloration, la matrice Haversine et le rapport
spatial (bornes, densité, résumé de l'indicateur), puis vérifie les quatre
exports réels : CSV des clusters, GeoJSON, KML et Shapefile zippé. Le scénario
par adresses contrôle les coordonnées simulées, les bornes, la note d'export et
le marquage `simule` ; le scénario administratif conserve la région. Les
garde-fous couvrent les coordonnées hors bornes, moins de trois observations,
le bornage de k et l'absence de colonne latitude. Le pilote Shapefile abrège
les noms longs : le check vérifie les champs courts conservés (`cluster`,
`cl_lat`, `cl_lon`, `cl_size`), le marqueur `simule` et le fournisseur.
`check_mod_advanced_forecasting.R` couvre 21 IDs, 15 sorties, 4 exports réels
et 4 scénarios. Le scénario mensuel recalcule l'agrégation par moyenne, le
modèle ETS, AIC/BIC, l'ADF, le Ljung-Box, les prévisions et IC 80/95, le
backtest (MAE, RMSE, MAPE) et les valeurs du CSV, du HTML et du JSON. Le
scénario trimestriel vérifie la somme, le parsing des dates françaises, ARIMA,
la formule affichée et les exports. Le troisième couvre l'agrégation par
comptage puis par médiane ; le quatrième verrouille les garde-fous (série trop
courte, backtest refusé sous 8 périodes, absence de date ou de variable
numérique). Le check a révélé que le libellé ARIMA utilisait `arma[1:3]`
(p, q, P) au lieu de (p, d, q) : un helper `forecast_arima_label()` restitue
désormais les ordres non saisonniers et saisonniers.
`check_mod_descoms.R` couvre 29 IDs, 20 sorties et 8 scénarios. Le tableau OMS
est vérifié en mode global puis stratifié par sexe, avec et sans p-values, y
compris les moyennes/écarts-types, les effectifs et l'export Word réel
(`word/document.xml`). Les scores Z contrôlent les six boxplots et les neuf
lignes de seuils OMS (-2, -3, 0). Les sept moteurs experts sont recalculés
indépendamment : bootstrap (500 rééchantillons, graine 4827, dix statistiques),
quinze mesures robustes, six tests de normalité et sensibilité à alpha,
cinq méthodes d'outliers, cinq lois triées par AIC, profil par groupe et
corrélations Spearman avec ajustement BH puis sans ajustement. Les garde-fous
couvrent les seuils minimaux (5, 8, 10, 20 et 5 observations), le groupe absent
et le pourcentage de NA. Les huit blocs correspondants sont aussi verrouillés
par `tests/testthat/test-desc_expert.R`.
`check_mod_predictif.R` couvre 73 IDs, 61 sorties et 4 scénarios. Le scénario
binaire GLM + Random Forest recalcule indépendamment les 14 métriques, la
matrice de confusion, les courbes ROC/PR, gain et lift, la calibration, les
importances varImp et par permutation, le seuil de Youden, les courbes
d'apprentissage, la stabilité multi-seeds, le PDP, le scoring batch et huit
exports réels (métriques CSV, prédictions, Excel à sept feuilles, PNG ROC,
PNG 300 dpi, PDF, RDS et données scorées). Le deuxième scénario vérifie le CV
groupé : grappes entières, folds 66/67/69, aucune fuite et ROSE désactivé. Le
troisième contrôle les 9 métriques macro multiclasse et les sorties
conditionnelles. Le quatrième verrouille les garde-fous (cible à un seul
niveau, split groupé impossible). Le check a révélé trois défauts : l'export
PNG ROC utilisait le rendu Plotly au lieu du ggplot et produisait `NULL` ;
Hosmer-Lemeshow appelait `hoslem.test` d'un `ResourceSelection` ni déclaré ni
installé, remplacé par un `hosmer_lemeshow()` pur et testé ; l'UI proposait SVM
dès que `e1071` était présent alors que caret exige `kernlab`, et ROSE sans
vérifier son installation. Les neuf tests correspondants sont dans
`tests/testthat/test-predictif_expert.R`.
`check_mod_audit_trail.R` couvre 18 IDs, 17 sorties et 6 exports réels, avec un
fichier JSONL temporaire : statistiques, timeline, intégrité MD5 des données,
chaîne SHA-256 du magasin persistant et exports session/persistant.
`check_mod_paludisme.R` couvre 28 IDs, 22 sorties et 2 exports réels sur deux
scénarios : Wilson stratifié par région avec masquage des petits effectifs, puis
plan de sondage complet (grappes, strates, poids) en estimation globale avec
DEFF et masquage désactivé.
`check_mod_wash.R` couvre 31 IDs, 25 sorties et 2 exports réels : dix sélecteurs
dynamiques, échelle JMP, neuf prévalences recodées, tests par strate, masquage
des petits effectifs puis scénario design-based avec DEFF.
`check_mod_anemie.R` couvre 26 IDs, 19 sorties et 2 exports réels : KPI Hb,
distribution ajustée, classification OMS à quatre catégories, tests par strate,
masquage puis scénario design-based.
`check_mod_handicap.R` couvre 28 IDs, 20 sorties et 2 exports réels : six
domaines Washington Group, seuil paramétrable, radar, sévérité, tests par
strate, masquage puis scénario design-based.
`check_mod_mortalite.R` couvre 31 IDs, 23 sorties et 2 exports réels : CMR et
U5MR, causes, pyramide, taux par strate, tests GLM quasi-Poisson, masquage des
cas 1-4 puis scénario design-based (svyratio).
`check_mod_oms.R` couvre 18 IDs, 16 sorties et 2 exports réels : six
stratifications (global, région, sexe, âge, déplacement, FCS), huit indicateurs,
forêt, deux jauges et distribution des z-scores face à N(0,1), masquage des
petits effectifs puis scénario design-based avec DEFF.
`check_mod_dashboard_exec.R` couvre 16 IDs et 16 sorties : score global,
alertes OMS, quatre KPI anthropométriques, MUAC/z-scores, sécurité alimentaire,
quatre jauges, forêt des prévalences, heatmap, table de priorités,
recommandations, distribution des z-scores et journalisation de l'actualisation.
Un second scénario sans OMS vérifie la neutralisation des sorties et les états
vides, tout en conservant la sécurité alimentaire et les z-scores.
`check_mod_prevalence.R` couvre 26 IDs, 24 sorties et 2 exports réels : plan de
sondage grappes/strates/poids, prévalences globales et par strate, moyennes SA
design-based, comparaison des trois designs, ICC, DEFF, diagnostics des tailles
de grappe, export CSV avec masquage des cas 1-4 et export ENA/SMART avec
classification OMS. Un second scénario sans grappe vérifie le placeholder des
diagnostics — auparavant inatteignable à cause d'un `req()` trop strict — et le
design SRS seul.
`check_mod_qualite.R` couvre 21 IDs, 20 sorties et 2 scénarios : sélecteurs
dynamiques avec détection automatique, flags SMART aux comptes exacts, score de
plausibilité à dix critères avec somme des pénalités, digit preference, age
heaping, SD par équipe et complétude. Le second scénario supprime les colonnes
âge et équipe et dégrade la complétude pour vérifier les placeholders et les
sorties neutralisées. Le check a révélé que `calc_digit_preference()` appliquait
toujours le chiffre décimal : une colonne entière comme MUAC tombait à 100 % sur
le chiffre 0. Le chiffre des unités est désormais utilisé pour les colonnes
entières, verrouillé par un test de non-régression.
`check_mod_uni_biv.R` couvre 36 IDs, 30 sorties et 4 scénarios : barplot
catégoriel avec statistiques et export Wilson, histogramme numérique sous plan
de sondage (grappes, strates, poids) avec moyenne pondérée, khi-deux bivarié nul
contrôlé avec V de Cramér = 0, puis nuage de points quantitatif avec sélecteur X
numérique. Les exports CSV/XLSX et les deux exports PNG sont réels. Le check a
révélé deux défauts corrigés : le sélecteur X bivarié ne proposait que des
variables catégorielles pour les graphiques quanti × quanti, et les exports PNG
sauvegardaient `last_plot()` alors que le rendu est un objet Plotly — le ggplot
est désormais conservé avant conversion.
`check_mod_qualite_auto.R` couvre 24 IDs, 23 sorties et 2 scénarios : audit
complet à 120 observations avec quatre digit preferences recalculés, age heaping,
score pondéré et somme exacte, trois indicateurs de flags, neuf variables de
complétude, anomalie critique et suspecte par cluster, cohérences poids/taille et
âge/taille, rapport et export CSV à six lignes. Le scénario dégradé retire
hauteur, MUAC et cluster, laisse 20 poids et 40 âges : DPS et age heaping
insuffisants, sorties neutralisées, complétude partielle, score 22/45 = 49/100 et
rapport CSV à trois lignes. Le check a corrigé les données du scénario pour
qu'aucun z-score ne dépasse ±5, et vérifie désormais `index_6` seulement quand
l'age heaping est calculable.
`check_mod_advanced_nlp.R` couvre 22 IDs, 15 sorties et 3 scénarios. Le corpus
complet vérifie le nettoyage exact (casse, ponctuation, mots vides), les scores
et catégories de sentiment, les statistiques du rapport, le LDA déterministe à
k = 3 puis k = 2, le nuage de mots, les 51 mots-clés exportés, la racinisation
et les bigrammes. Le second scénario conserve casse et ponctuation d'une colonne
secondaire ; le troisième neutralise sept sorties sur un corpus vide. Le check a
révélé que la case « racinisation » échouait : `tm::stemDocument` exigeait
`SnowballC`, absent du `renv.lock`. Le helper appelle désormais explicitement
`SnowballC::wordStem`, la dépendance est déclarée et verrouillée. Les deux
moteurs optionnels `ROSE` et `kernlab` sont déclarés en `Suggests` ;
`check_dependencies` compte 119 packages utilisés, tous déclarés.
`check_mod_survie.R` couvre 24 IDs, 19 sorties et 2 scénarios. Les valeurs sont
recalculées indépendamment avec `survival` : effectifs, log-rank, médianes et
IC, coefficients et performance du Cox, table de Schoenfeld, résidus et
diagnostics. Le scénario groupé vérifie 140 sujets, 79 événements, 43,6 % de
censure, le chi² 5,856 (p = 0,0535), le C-index 0,6313 et le PH global à 0,84.
Le scénario global sans groupe contrôle la branche médiane unique (36,1 ;
IC95 25,3–53,2), l'absence de log-rank et le Cox à une covariable. Les quatre
exports sont réels, dont le classeur Excel à cinq feuilles. Le check a corrigé
l'affichage d'une borne supérieure d'IC non atteinte, qui montrait « NA » au
lieu de « NR ».

## Historique du refactor

`refactor_2026-11/` contient les scripts one-shot qui ont découpé
`app_v2_final.R` (setup, UI, onglets, serveur). Ils référencent les numéros de
lignes de l'ancien monolithe et ne sont **pas** idempotents : ne pas les
relancer sur l'arborescence actuelle. Ils sont conservés pour traçabilité.
