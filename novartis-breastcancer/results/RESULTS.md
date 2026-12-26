# results/ — métriques mesurées, budgets et réserves

Tout ce dossier est **reproductible** depuis le code du dépôt. Aucun chiffre ici
n'est un score Kaggle : ce sont des mesures locales (CV répétée honnête, plis
stratifiés censure × décile de temps), intrinsèquement **non comparables** au
LB public (échantillon différent, soumissions uniques).

## Fil principal (pipeline → moteur)

| Étape | C-index (CV répétée 2×5) | Budget | Fichier |
|---|---|---|---|
| V2 référence (Cox + AFT) | 0,6157 | — | `v2_results.json` |
| V3b (FE 485 features, dynamique précoce) | 0,6227 ± 0,019 | — | `v3b_results.json` |
| V3c (V3b + fixes) | 0,6247 ± 0,018 | — | `v3c_results.json` |
| V4/V4b/V4c (candidats intermédiaires) | ~0,625 | — | `v4*_results.json` |
| V5 (ablations) | — | — | `v5_results.json`, `v5_prune_list.json` |
| Moteur quick (smoke, 2 trials/famille) — audit OOF du candidat | **0,6319** | smoke 16 | `quick17a.log`, `quick17b.log` |
| Moteur quick — sonde groupée (187 non-éligibles → 959 éligibles) | HILL/STACK **+0,0196** vs BASE | smoke 16 | `quick17a.log` |

## Ce que le smoke valide — et ce qu'il ne valide PAS

- ✅ Validé (mécanique) : les 13 familles tournent, la fusion 2-cibles produit ses
  candidats, les gates 1-SE s'appliquent, les checkpoints sauvent/reprennent, les
  deux soumissions A/B s'écrivent au bon format.
- ❌ Non validé (perf) : 2 trials/famille ne sont PAS un search (150 attendus au run
  complet), les seeds sont réduits, la sonde groupée n'a que 187 lignes d'entraînement
  (« part of the gap is sample size and not shift » — Sitraka_Forler).
- ⚠️ Les deux proxys de transfert (tranche éligibles, sonde groupée) donnent des
  signaux **opposés** → aucun ne tranche ; l'expérience décisive est la double
  soumission A/B au LB (une seule variable : full vs compact-strict sur ST1).

## Audits de revue (3 passes)

Les 3 passes d'audit du moteur sont documentées dans `docs/README_maxsearch.md`
(§ « Revue du 25/12 ») : 6 points vérifiés réels puis corrigés dans la 3e — dont le
compact-strict (40/105 features de trajectoire exclues → 65 features) qui change
PANEL_VER et la nature exacte du bras B.

## Figures

| Figure | Contenu |
|---|---|
| `ml_per_model.png` | C-index par famille (OOF, budget smoke) |
| `ml_ensemble_search.png` | recherche de la fusion (poids vs C) |
| `ml_score_dist.png` | distribution des scores du candidat |
| `ml_km_deciles.png` | KM par déciles de score (calibration du risque) |
| `charts_eda/*.png` | figures de l'EDA (censure, trajectoires, SHAP…) |

## Soumissions

Les soumissions produites localement sur les 6 patientes du test **public** ne
sont pas publiées ici : elles contiennent des identifiants du set de test réel
(règle Kaggle). Le notebook Kaggle les régénère côté compétition.
