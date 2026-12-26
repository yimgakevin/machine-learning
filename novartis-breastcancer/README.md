# Novartis — Breast Cancer Progression (Kaggle)

Prédiction de la progression du cancer du sein (survie, C-index stratifié par étude)
pour la compétition Kaggle **Novartis · Featured Code Competition** (17 déc. 2026 → 18 mars 2027).

## ⚠️ Données de compétition — absentes du dépôt (règle Kaggle)

Les règles de la compétition (§ « Data Security ») interdisent de transmettre, dupliquer,
publier ou redistribuer les données de la compétition. **Ce dépôt ne contient donc AUCUNE
donnée réelle.** À la place :

- `src/gen_synthetic_data.py` — générateur de données synthétiques (seed 42) reproduisant
  le schéma exact de la compétition (voir `data/README.md`) ;
- `data/` — le dataset synthétique déjà régénéré (~3 Mo), pour exécuter tout le pipeline
  hors compétition ;
- pour reproduire sur les données réelles : téléchargez-les depuis la page officielle
  Kaggle (participation requise), puis `export NOVARTIS_DATA=/chemin/vers/données`.

## Structure

```
├── src/                      # code principal
│   ├── ml_maxsearch.py        #   moteur : 13 familles + fusion + gates 1-SE + checkpoints
│   ├── novartis_extras.py    #   modèles optionnels (TabPFN v2 offline, etc.)
│   ├── pipeline.py            #   pipeline V3b autonome (FE 485 features + ensemble)
│   └── gen_synthetic_data.py  #   générateur de données synthétiques
├── notebooks/
│   ├── ML_Novartis_Kaggle_autonome.ipynb   # notebook ML autonome (29 cellules, exécuté)
│   ├── EDA_Novartis_Rang_Mondial.ipynb     # EDA expert (37 cellules, 11 figures)
│   └── pipeline_novartis_kaggle.ipynb      # notebook Kaggle prêt à soumettre
├── data/                      # dataset synthétique (régénérable, seed 42)
├── experiments/               # journal de prototypage V2 → V5 (traçabilité)
├── results/                   # métriques mesurées, logs de validation, figures
└── docs/                      # documentation moteur + plan stratégique (PDF)
```

## Démarrage rapide

```bash
# 1. Environnement (Python ≥ 3.10)
pip install -r requirements.txt

# 2. Données synthétiques (déjà présentes dans data/, ou régénérer) :
python src/gen_synthetic_data.py

# 3. Smoke test — ~10 min, valide toute la chaîne :
NOVARTIS_DATA=data python src/ml_maxsearch.py --stage all --quick

# 4. Run complet (search 150 trials/famille + fusion + final) :
NOVARTIS_DATA=data python src/ml_maxsearch.py --stage all --trials 150 --hours 11
```

Sur Kaggle, l'autodétection des chemins fait tout (`/kaggle/input/competitions/novartis-breastcancer`
et `/kaggle/working/` sont codés en dur) — voir le runbook dans `docs/README_maxsearch.md`.

## Ce que fait le moteur (`src/ml_maxsearch.py`)

- **13 familles de modèles** (XGBoost Cox/AFT, LightGBM rank, CatBoost Cox/AFT, IPCW,
  discrete hazard, ridge, Cox-L1, PO/two-stage…) + TabPFN v2 optionnel (offline) ;
- **recherche Optuna par famille** avec confirmation 1-SE intra-famille (la config la plus
  simple à égalité statistique gagne) ;
- **fusion 2-cibles** (C-index + probabilité d'événement avant J730) sur OOF en cache ;
- **gates 1-SE annoncés** : la complexité ne passe que si elle bat la baseline au-delà du bruit ;
- **checkpoints partout** : state sauvegardé par famille, OOF adressés par contenu,
  reprise multi-sessions via `--seed-cache` ;
- **double soumission A/B** : A = hedge 50/50 sur la strate essai, B = panel clinique
  **compact-strict** (65 features : baseline + états cliniques, sans trajectoires ni
  comptages de visites — leçon ajuarez93 : « visit counts, trends and missingness describe
  the care setting, not the patient »).

## Résultats mesurés

Voir `results/RESULTS.md` — chiffres complets, budgets et réserves honnêtes.
Résumé (CV répétée 2×5 folds) :

| Étape | C-index | Note |
|---|---|---|
| V2 (Cox + AFT) | 0,6157 | référence |
| V3c (FE dynamique précoce) | 0,6247 ± 0,018 | `experiments/` |
| Moteur, audit OOF candidat (budget smoke) | 0,6319 | validation mécanique, **pas** la perf finale |

Aucune de ces valeurs n'est comparable au LB public : plis honnêtes répétés ≠ échantillon LB.
La sonde groupée (train registre → score essai) et la tranche éligibles donnent des signaux
**opposés** — aucun des deux proxys ne tranche ; la double soumission A/B est l'expérience
décisive, une seule variable à la fois.

## Documentation

| Fichier | Contenu |
|---|---|
| `docs/README_maxsearch.md` | moteur complet : étapes, gates, reprise Kaggle, audits des 3 revues |
| `docs/Plan_Strategique_Novartis_Kaggle.pdf` | plan stratégique (12 pages) : analyse, piège du domaine, feuille de route |
| `docs/README_pipeline_v3b.md` | document d'époque du pipeline V3b (FE 485 features) |
| `notebooks/EDA_Novartis_Rang_Mondial.ipynb` | 10 diagnostics que la métrique officielle ne montre pas |
| `results/RESULTS.md` | toutes les métriques mesurées, avec leurs limites |

## Crédits — leçons externes

- **ajuarez93** (public 0,70) : panel clinique compact, transfert registre → essai ;
- « **Breasts and Hope** » (public 0,72) : TabPFN v2 offline, compact ;
- **Sitraka_Forler**, **hengck23** : biais de la tranche éligibles, effet taille d'échantillon.

## Licence

MIT pour le code (voir `LICENSE`). Les données de compétition, si vous les ajoutez localement
pour reproduire, ne doivent jamais être commitées — le `.gitignore` les exclut par défaut.
