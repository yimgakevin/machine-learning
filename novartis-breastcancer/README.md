# Novartis — Breast Cancer Progression

**[Français](#-français) · [English](#-english)**

![Python](https://img.shields.io/badge/Python-3.10%2B-3776AB?logo=python&logoColor=white)
![Stack](https://img.shields.io/badge/survival-XGBoost%20%7C%20LightGBM%20%7C%20CatBoost-6E6E6E)
![Licence](https://img.shields.io/badge/License-MIT-green)
![Kaggle](https://img.shields.io/badge/Kaggle-Featured%20Code%20Competition-20BEFF?logo=kaggle&logoColor=white)

---

## 🇫🇷 Français

### Contexte

Compétition Kaggle à code requis sponsorisée par **Novartis** (Featured Code Competition,
17 déc. 2026 → 18 mars 2027, 12 000 $). L'objectif : prédire le risque de **progression
d'un cancer du sein** pour chaque patiente, évalué par le **C-index de concordance**
(`lifelines.concordance_index`) calculé **par strate d'étude** — ST1 (essai clinique)
et ST2 (registre).

Le défi n'est pas le volume de données mais leur structure :

- **censure informative** — le rythme des visites dépend de l'état de la patiente ;
- **décalage de domaine** — l'entraînement se fait sur le registre (1 146 patientes
  ST2), le test caché mélange 574 registre + 346 essai avec des schémas de
  surveillance différents ;
- **485 features candidates** dont une majorité (trajectoires J0→J99, comptages de
  visites) décrit le *cadre de soins* plus que la patiente — d'où le sur-apprentissage
  du domaine, piège principal de la compétition.

### Données

Toutes les données officielles sont **exclusivement disponibles sur Kaggle** :

> ### [`kaggle.com/competitions/novartis-breastcancer/data`](https://www.kaggle.com/competitions/novartis-breastcancer/data)

Ce dépôt n'en redistribue aucune (règle Kaggle « Data Security ») : ni les tables,
ni les identifiants. Tous les résultats chiffrés de ce dépôt sont obtenus sur les
**données réelles de la compétition**, traitées localement.

### Méthodologie

Un moteur unique, [`src/ml_maxsearch.py`](src/ml_maxsearch.py), orchestre la chaîne
complète :

1. **13 familles de modèles** couvrant les trois paradigmes de survie — Cox pénalisé
   (Coxnet L1, ridge), boosting de survie (XGBoost Cox/AFT, LightGBM ranking,
   CatBoost Cox/AFT), horizons discrets (discrete-time hazard, proportional odds,
   two-stage classifier+regressor), pondération IPCW — plus **TabPFN v2** en option
   (offline, skip silencieux si absent).
2. **Recherche Optuna par famille** (150 trials en run complet) avec **confirmation
   1-SE intra-famille** : à égalité statistique, la configuration la plus simple
   gagne. La complexité doit se payer au-delà du bruit.
3. **Fusion 2-cibles** : les OOF servent simultanément le C-index et la probabilité
   d'événement avant J730 (horizon métier du rerun), à poids calibrés sur CV répétée.
4. **Gates 1-SE annoncés** : chaque gain revendiqué doit battre la baseline au-delà
   d'une erreur standard, sinon il est rejeté.
5. **Caches adressés par contenu + checkpoints** : reprise multi-sessions exacte
   (OOF hashés par configuration + empreinte de features), garde `DATA_FP` interdisant
   à l'état d'un dataset d'en piloter un autre (archivage, jamais écrasement).
6. **Double soumission A/B** — l'expérience décisive, une seule variable à la fois :
   - **A** : candidat complet, hedge 50/50 sur la strate essai ;
   - **B** : panel clinique **compact-strict** — 65 features de baseline et d'états
     cliniques uniquement, sans trajectoires ni comptages de visites
     (« visit counts, trends and missingness describe the care setting, not the
     patient » — ajuarez93, LB public 0,70).

### Résultats mesurés

Chiffres obtenus sur les **données réelles de la compétition** (registre ST2,
1 146 patientes) :

| Étape | C-index (CV répétée 2×5) | Fichier |
|---|---|---|
| V2 — référence (Cox + AFT) | 0,6157 | [`results/v2_results.json`](results/v2_results.json) |
| V3b — FE 485 features, dynamique précoce | 0,6227 ± 0,019 | [`results/v3b_results.json`](results/v3b_results.json) |
| V3c — V3b + fixes | 0,6247 ± 0,018 | [`results/v3c_results.json`](results/v3c_results.json) |
| Moteur, audit OOF du candidat (budget smoke) | 0,6319 | [`results/quick17a.log`](results/quick17a.log) |
| Sonde groupée (registre → essai, 187 lignes) | +0,0196 vs base | [`results/quick17a.log`](results/quick17a.log) |

**Réserves honnêtes** — la CV répétée honnête (plis stratifiés censure × décile de
temps, métrique identique à l'officielle) n'est pas un échantillon LB à soumission
unique : aucun chiffre local n'est comparable au LB public. Les deux proxys de
transfert (sonde groupée, tranche éligibles) donnent des **signaux opposés** — aucun
ne tranche ; la double soumission A/B est l'expérience qui décide. Le smoke valide la
mécanique (13 familles, fusion, gates, checkpoints, soumissions au format exact), pas
la performance d'un run complet (150 trials/famille attendus).

### Structure du dépôt

```text
├── src/                     code principal
│   ├── ml_maxsearch.py       moteur : 13 familles + fusion 2-cibles + gates 1-SE + checkpoints
│   ├── novartis_extras.py    modèles optionnels (TabPFN v2 offline)
│   └── pipeline.py           pipeline autonome V3b (FE 485 features + ensemble survival)
├── notebooks/                ML autonome · EDA expert (37 cellules, 11 figures) · pipeline Kaggle
├── experiments/              journal de prototypage V2 → V5 (traçabilité complète)
├── results/                  métriques mesurées, logs d'audit, figures
└── docs/                     runbook moteur (3 audits), plan stratégique (PDF), doc V3b
```

### Reproduction

```bash
# Environnement (Python ≥ 3.10)
pip install -r requirements.txt

# 1. Téléchargez les données depuis Kaggle (lien ci-dessus) : acceptez les règles,
#    puis kaggle competitions download -c novartis-breastcancer (ou bouton Download All).
# 2. Pointez le moteur vers le dossier décompressé :
export NOVARTIS_DATA=/chemin/vers/novartis-breastcancer   # jamais commité (.gitignore)

# Smoke test (~10 min, 2 trials/famille) — valide la chaîne complète :
python src/ml_maxsearch.py --stage all --quick

# Run complet (150 trials/famille + fusion + final) :
python src/ml_maxsearch.py --stage all --trials 150 --hours 11
```

Sur **Kaggle**, l'autodétection des chemins fait tout : attachez le dataset de la
compétition, exécutez `notebooks/pipeline_novartis_kaggle.ipynb`, il produit
`submission.csv`. Le runbook complet (reprise multi-sessions Kaggle, budgets, gates)
est dans [`docs/README_maxsearch.md`](docs/README_maxsearch.md).

**Dépendances optionnelles** : `scikit-survival` (RSF du pipeline ; fallback propre
vers les 2 GBM seuls si absent) et `tabpfn` (skip silencieux si absent).

### Documentation

| Fichier | Contenu |
|---|---|
| [`docs/README_maxsearch.md`](docs/README_maxsearch.md) | moteur complet : étapes, gates, reprise Kaggle, audits des 3 revues |
| [`docs/Plan_Strategique_Novartis_Kaggle.pdf`](docs/Plan_Strategique_Novartis_Kaggle.pdf) | plan stratégique (12 pages) : analyse, piège du domaine, feuille de route |
| [`docs/README_pipeline_v3b.md`](docs/README_pipeline_v3b.md) | document d'époque du pipeline V3b (FE 485 features) |
| [`notebooks/EDA_Novartis_Rang_Mondial.ipynb`](notebooks/EDA_Novartis_Rang_Mondial.ipynb) | les 10 diagnostics que la métrique officielle ne montre pas |
| [`results/RESULTS.md`](results/RESULTS.md) | toutes les métriques mesurées, budgets et réserves |

### Crédits — leçons externes

**ajuarez93** (public 0,70) — panel clinique compact, transfert registre → essai ;
« **Breasts and Hope** » (public 0,72) — TabPFN v2 offline ; **Sitraka_Forler**,
**hengck23** — biais de la tranche éligibles, effet taille d'échantillon.

### Licence

Code sous **MIT** ([`LICENSE`](LICENSE)). Les données de la compétition ne sont pas
incluses et ne doivent jamais être commitées — le [`.gitignore`](.gitignore) les
exclut par défaut.

---

## 🇬🇧 English

### Context

A code-required Kaggle competition sponsored by **Novartis** (Featured Code
Competition, Dec 17, 2026 → Mar 18, 2027, $12,000). The goal: predict **breast
cancer progression** risk for each patient, scored by the **concordance C-index**
(`lifelines.concordance_index`) computed **per study stratum** — ST1 (clinical
trial) and ST2 (registry).

The challenge is not data volume but data structure:

- **informative censoring** — visit cadence depends on the patient's condition;
- **domain shift** — training comes from the registry (1,146 ST2 patients), while
  the hidden test mixes 574 registry + 346 trial patients with different
  monitoring patterns;
- **485 candidate features**, most of which (J0→J99 trajectories, visit counts)
  describe the *care setting* rather than the patient — the competition's main trap.

### Data

All official data is **exclusively available on Kaggle**:

> ### [`kaggle.com/competitions/novartis-breastcancer/data`](https://www.kaggle.com/competitions/novartis-breastcancer/data)

None of it is redistributed here (Kaggle "Data Security" rule): no tables, no
identifiers. Every figure reported in this repository was obtained on the **real
competition data**, processed locally.

### Methodology

A single engine, [`src/ml_maxsearch.py`](src/ml_maxsearch.py), orchestrates the full
chain:

1. **13 model families** spanning the three survival paradigms — penalized Cox
   (Coxnet L1, ridge), survival boosting (XGBoost Cox/AFT, LightGBM ranking,
   CatBoost Cox/AFT), discrete horizons (discrete-time hazard, proportional odds,
   two-stage classifier+regressor), IPCW weighting — plus optional **TabPFN v2**
   (offline, silent skip if absent).
2. **Per-family Optuna search** (150 trials on a full run) with **1-SE
   intra-family confirmation**: at statistical parity, the simplest configuration
   wins. Complexity must pay beyond noise.
3. **2-target fusion**: out-of-fold predictions jointly serve the C-index and the
   probability of event before day 730 (the rerun's business horizon), with weights
   calibrated on repeated CV.
4. **Announced 1-SE gates**: every claimed gain must beat the baseline beyond one
   standard error, or it is rejected.
5. **Content-addressed caches + checkpoints**: exact multi-session resume (OOF
   hashed by configuration + feature fingerprint), plus a `DATA_FP` guard that
   prevents one dataset's state from steering another's run (archived, never
   overwritten).
6. **A/B double submission** — the decisive experiment, one variable at a time:
   - **A**: full candidate, 50/50 hedge on the trial stratum;
   - **B**: **compact-strict** clinical panel — 65 baseline and clinical-state
     features only, no trajectories, no visit counts ("visit counts, trends and
     missingness describe the care setting, not the patient" — ajuarez93, 0.70
     public LB).

### Measured results

Figures obtained on the **real competition data** (ST2 registry, 1,146 patients):

| Step | C-index (repeated 2×5 CV) | File |
|---|---|---|
| V2 — baseline (Cox + AFT) | 0.6157 | [`results/v2_results.json`](results/v2_results.json) |
| V3b — 485-feature FE, early dynamics | 0.6227 ± 0.019 | [`results/v3b_results.json`](results/v3b_results.json) |
| V3c — V3b + fixes | 0.6247 ± 0.018 | [`results/v3c_results.json`](results/v3c_results.json) |
| Engine, candidate OOF audit (smoke budget) | 0.6319 | [`results/quick17a.log`](results/quick17a.log) |
| Grouped probe (registry → trial, 187 rows) | +0.0196 vs base | [`results/quick17a.log`](results/quick17a.log) |

**Honest caveats** — honest repeated CV (folds stratified by censoring × time
decile, official-identical metric) is not a single-submission LB sample: no local
figure is comparable to the public LB. The two transfer proxies (grouped probe,
eligible cohort) yield **opposite signals** — neither settles the question; the A/B
double submission is the deciding experiment. The smoke validates mechanics (13
families, fusion, gates, checkpoints, exact-format submissions), not the performance
of a full run (150 trials/family expected).

### Repository layout

```text
├── src/                     core code
│   ├── ml_maxsearch.py       engine: 13 families + 2-target fusion + 1-SE gates + checkpoints
│   ├── novartis_extras.py    optional models (offline TabPFN v2)
│   └── pipeline.py           standalone V3b pipeline (485-feature FE + survival ensemble)
├── notebooks/                standalone ML · expert EDA (37 cells, 11 figures) · Kaggle pipeline
├── experiments/              V2 → V5 prototyping journal (full traceability)
├── results/                  measured metrics, audit logs, figures
└── docs/                     engine runbook (3 audits), strategic plan (PDF), V3b doc
```

### Reproduction

```bash
# Environment (Python ≥ 3.10)
pip install -r requirements.txt

# 1. Download the data from Kaggle (link above): accept the rules, then
#    kaggle competitions download -c novartis-breastcancer (or the Download All button).
# 2. Point the engine at the unzipped folder:
export NOVARTIS_DATA=/path/to/novartis-breastcancer   # never committed (.gitignore)

# Smoke test (~10 min, 2 trials/family) — validates the whole chain:
python src/ml_maxsearch.py --stage all --quick

# Full run (150 trials/family + fusion + final):
python src/ml_maxsearch.py --stage all --trials 150 --hours 11
```

On **Kaggle**, path autodetection does everything: attach the competition dataset,
run `notebooks/pipeline_novartis_kaggle.ipynb`, it produces `submission.csv`. The
full runbook (multi-session Kaggle resume, budgets, gates) lives in
[`docs/README_maxsearch.md`](docs/README_maxsearch.md).

**Optional dependencies**: `scikit-survival` (pipeline RSF; clean fallback to the 2
GBMs alone if absent) and `tabpfn` (silent skip if absent).

### Documentation

| File | Content |
|---|---|
| [`docs/README_maxsearch.md`](docs/README_maxsearch.md) | full engine: stages, gates, Kaggle resume, 3 review audits |
| [`docs/Plan_Strategique_Novartis_Kaggle.pdf`](docs/Plan_Strategique_Novartis_Kaggle.pdf) | strategic plan (12 pages): analysis, domain trap, roadmap |
| [`docs/README_pipeline_v3b.md`](docs/README_pipeline_v3b.md) | period document of the V3b pipeline (485-feature FE) |
| [`notebooks/EDA_Novartis_Rang_Mondial.ipynb`](notebooks/EDA_Novartis_Rang_Mondial.ipynb) | the 10 diagnostics the official metric does not show |
| [`results/RESULTS.md`](results/RESULTS.md) | all measured metrics, budgets and caveats |

### Credits — external lessons

**ajuarez93** (0.70 public) — compact clinical panel, registry → trial transfer;
"**Breasts and Hope**" (0.72 public) — offline TabPFN v2; **Sitraka_Forler**,
**hengck23** — eligible-cohort bias, sample-size effects.

### License

Code under **MIT** ([`LICENSE`](LICENSE)). Competition data is not included and must
never be committed — the [`.gitignore`](.gitignore) excludes it by default.
