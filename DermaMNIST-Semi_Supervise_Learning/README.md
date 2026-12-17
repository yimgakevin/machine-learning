# Semi-Supervised Learning under Extreme Class Imbalance — DermaMNIST

![Python 3.10–3.12](https://img.shields.io/badge/python-3.10%20%7C%203.11%20%7C%203.12-blue)
![Runs](https://img.shields.io/badge/experiments-82%20runs%20%2F%203%20seeds-informational)
![Tests](https://img.shields.io/badge/pytest-69%2F69-brightgreen)
![Code license](https://img.shields.io/badge/code-MIT-green)
![Data license](https://img.shields.io/badge/data%20%28DermaMNIST%29-CC%20BY--NC%204.0-lightgrey)

A seed-replicated, pre-registered benchmark of **eight semi-supervised
learning (SSL) families** on **DermaMNIST** (MedMNIST v2 — 7,007 training
images, 7 lesion classes, **66.98% common nevi**) at **10% and 20% labelled
fractions**. 82 runs, 3 seeds per cell, 6 ablated countermeasures, 4 post-hoc
ensembling strategies, graph-based label propagation, calibrated-uncertainty
metrics and exact statistical testing (pooled McNemar, Holm correction,
paired effect sizes, Wilson intervals) — designed to run end-to-end on a
**free Kaggle GPU session**.

**Headline result:** under extreme class imbalance, the natural-image SSL
hierarchy inverts. The oldest adversarial method (**SS-GAN**, 2016) and plain
**pseudo-labelling** (2013) beat *every* modern consistency method, all of
which fall below the supervised baseline.

## Table of contents

- [Why this project](#why-this-project)
- [Headline results](#headline-results)
- [What is in this repository](#what-is-in-this-repository)
- [Quick start](#quick-start)
- [The eight method families](#the-eight-method-families)
- [The six countermeasures](#the-six-countermeasures)
- [Pre-registered protocol](#pre-registered-protocol)
- [Results](#results)
- [Reproducibility and integrity](#reproducibility-and-integrity)
- [Manuscript and citation](#manuscript-and-citation)
- [Assumed limitations](#assumed-limitations)
- [Main references](#main-references)
- [Author · License · Contact](#author--license--contact)

## Why this project

SSL leaderboards (FixMatch, FlexMatch on top) are measured on **artificially
balanced** natural-image benchmarks. Clinical data are radically different:
in DermaMNIST, one class holds two thirds of the images, the rarest holds
1.1%, and global accuracy is dominated by the majority class — so **balanced
accuracy** is the honest yardstick. This project delivers the controlled
comparison that was missing: the full method genealogy under one identical,
pre-registered protocol, with imbalance/bias countermeasures switched off one
at a time, post-hoc model combination tested, and clinically decisive
per-class performance (melanoma sensitivity) reported alongside calibration
and selective risk.

**No number in the report is typed by hand** — every table and figure is
generated programmatically from the runs' `final.json` artefacts.

## Headline results

| Method (10% labels) | Balanced acc. | Accuracy | AUC | ECE (raw) | AURC |
|---|---:|---:|---:|---:|---:|
| **SS-GAN (2016)** | **40.7 ± 3.9** | 60.7 ± 1.8 | 78.6 ± 0.4 | **7.3 ± 1.3** | 27.7 ± 2.6 |
| Pseudo-labelling (2013) | 35.5 ± 2.2 | **70.1 ± 1.4** | **86.6 ± 0.8** | 15.9 ± 1.7 | **10.9 ± 1.4** |
| Supervised (baseline) | 33.6 ± 5.2 | 65.9 ± 3.6 | 81.9 ± 4.4 | 22.3 ± 4.7 | 16.8 ± 4.4 |
| Mean Teacher (2017) | 31.2 ± 0.9 | 59.5 ± 5.2 | 79.3 ± 1.5 | 21.7 ± 3.6 | 21.9 ± 5.8 |
| FixMatch (2020) | 29.8 ± 5.3 | 56.7 ± 7.3 | 77.4 ± 2.0 | 30.1 ± 6.0 | 22.8 ± 7.6 |
| Hybrid FixMatch+MT | 29.5 ± 4.2 | 58.5 ± 4.7 | 78.0 ± 0.9 | 28.7 ± 4.5 | 20.8 ± 5.5 |
| FlexMatch (2021) | 29.4 ± 1.4 | 59.6 ± 7.9 | 77.5 ± 3.6 | 29.9 ± 11.2 | 23.4 ± 13.7 |
| MixMatch (2019) | 18.4 ± 3.6 | 54.6 ± 10.9 | 76.5 ± 3.5 | 32.7 ± 11.9 | 26.3 ± 12.4 |

Three findings:

1. **The hierarchy inverts.** Only SS-GAN (+7.1 points over supervision,
   paired effect size d = 1.25, pooled exact McNemar p < 10⁻⁴,
   Holm-corrected p = 0.026) and pseudo-labelling sit above the supervised
   baseline; every consistency method falls below it. The ordering holds at
   20% labels (SS-GAN 42.0 ± 2.4, MixMatch 17.7 ± 3.1).
2. **The failure is traceable to one component.** Removing the EMA
   stabilisation of pseudo-labels from FixMatch — a standard
   confirmation-bias countermeasure — recovers **+16.0 points** of balanced
   accuracy (present in every seed: +19.6, +11.2, +17.2). All other
   countermeasure removals shift the result by at most ~2 points.
3. **The clinical reading is nuanced.** SS-GAN raises melanoma sensitivity to
   **53.7%** (95% Wilson CI 47.3–60.2) versus **45.3%** (38.9–51.8) for
   supervision — +8.4 points — at the cost of nevus recall (81.2% → 70.4%)
   and melanoma PPV (39.8% → 31.1%). Meanwhile pseudo-labelling dominates
   every calibration and selective-risk metric (AURC 10.9%). No single method
   wins everywhere; the choice must follow the deployment objective.

## What is in this repository

```
DermaMNIST-Semi_Supervise_Learning/
├── README.md            ← this file
├── dermamnist.ipynb     ← end-to-end notebook (Kaggle T4): env setup → smoke
│                           test → E01–E06 → report → result archives
├── sslmed_github.zip    ← complete source code (sslmed v3.0.1)
└── sslmed_results.zip   ← all run artefacts + the generated report
```

<details>
<summary><b>Inside sslmed_github.zip</b> (click to expand)</summary>

```
sslmed/
├── src/sslmed/
│   ├── config.py seed.py losses.py ema.py engine.py calibration.py
│   ├── stats.py experiments.py ensembles.py report.py train.py demo.py
│   ├── data/       dermamnist loaders, weak/strong augmentations, synthetic
│   ├── models/     WideResNet-28-2, ResNet-18-MedMNIST, TinyCNN (tests)
│   └── methods/    supervised, pseudo_label, fixmatch, flexmatch, mixmatch,
│                   mean_teacher, ssgan, hybrid (FixMatch+MT), label_prop
├── tests/          69 CPU tests (pytest, no downloads)
├── docs/           PROTOCOL.md (pre-registration), SOTA_REFERENCES.md,
│                   sota_references.yaml, CHANGELOG.md
├── colab/ kaggle/  ready-to-run notebooks (Colab + Kaggle)
├── configs/ scripts/  experiment configs, notebook builders
└── pyproject.toml requirements.txt Makefile LICENSE (MIT)
```
</details>

<details>
<summary><b>Inside sslmed_results.zip</b> (click to expand)</summary>

```
runs/<method>_<frac>_<seed>/
│   final.json          every metric of the run (single source of truth)
│   data_split.json    audit of the labelled subset (stratification)
│   config.json        exact training configuration
│   train_log.txt      per-epoch training log
│   predictions.npz    test-set probabilities (per-class metrics, ensembles)
report/
    RESULTS.generated.md   all tables of the study, generated by sslmed.report
    tables/                 LaTeX tables (main metrics, significance, clinical)
```
</details>

## Quick start

### Option A — Kaggle / Colab (recommended)

1. Create a Kaggle notebook with **GPU T4 ×2** (or a Colab GPU session).
2. Upload `sslmed_github.zip` and `sslmed_results.zip` as input datasets,
   then open `dermamnist.ipynb`.
3. Run top-to-bottom: the notebook installs the environment, smoke-tests the
   full chain, executes experiments E01–E06, and archives results.

The pipeline is **idempotent and checkpoint-resumable**: `ckpt_last.pth` is
written atomically after every epoch, finished runs are never re-executed,
and the restoration cell recovers previous runs from any attached input — so
free GPU-session limits never lose work.

### Option B — local

```bash
unzip sslmed_github.zip && cd sslmed
pip install -e .[dev]        # CPU torch included if absent
pytest -q                    # 69 tests (CPU, synthetic data, no downloads)
make smoke                   # full-chain demo on synthetic data, ~1 minute

# single run of one method
python -m sslmed.train --method ssgan --frac 0.1 --seed 0 --epochs 50

# post-hoc ensembles (E05) then the full report
python -m sslmed.ensembles --runs runs --frac 0.1 --seeds 0 1 2
python -m sslmed.report --runs runs --out report --sota docs/sota_references.yaml
```

## The eight method families

| Method | Principle | Reference |
|---|---|---|
| Supervised (baseline) | labelled batch only | MedMNIST+ anchor (Yang et al. 2023) |
| Pseudo-labelling | CE on pseudo-labels filtered by a rising threshold | Lee 2013; Arazo et al. 2020 |
| FixMatch | weak→strong consistency, threshold τ = 0.95 | Sohn et al. 2020 |
| FlexMatch | **per-class** curriculum thresholds | Zhang et al. 2021 |
| MixMatch | global MixUp + sharpening T = 0.5 | Berthelot et al. 2019 |
| Mean Teacher | consistency toward the weight EMA | Tarvainen & Valpola 2017 |
| SS-GAN | K+1-logit discriminator + feature matching | Salimans et al. 2016 |
| **Hybrid** | FixMatch + Mean-Teacher consistency in one objective (documented house combination) | Sohn 2020 + Tarvainen 2017 |

Plus two post-hoc components: **graph-based label propagation** (mutual kNN,
Laplacian; Iscen et al. 2019 / Zhou et al. 2003) and **4 ensembling
strategies** (soft vote, weighted geometric pool fitted on validation,
majority vote, greedy selection with replacement — Caruana et al. 2004).

## The six countermeasures

Each countermeasure is one line of ablation (E02, removed one at a time from
the full FixMatch configuration):

| Countermeasure | Target | Principle |
|---|---|---|
| `logit_adjust` | imbalance | τ·log(prior) logit shift (Menon et al. 2021) |
| `balanced_sampling` | class prior in batches | sampler with uniform class probability |
| `ema_pseudo` | confirmation bias | pseudo-labels from the EMA, not the current model |
| `mixup_correction` | confirmation bias | labelled↔pseudo mixup (Arazo et al. 2020) |
| `strong_aug` | generalisation | RandAugment + Cutout (FixMatch strong view) |
| `temperature_scaling` | calibration | temperature fitted on validation (Guo et al. 2017) |

## Pre-registered protocol

Choices were frozen **before** any SSL run (spirit of pre-registration — see
`docs/PROTOCOL.md` inside `sslmed_github.zip`):

- official DermaMNIST splits 7,007 / 1,003 / 2,005; labelled subsets
  **stratified by class**, identical for all methods at a fixed seed
  (per-run `data_split.json` audit);
- **WideResNet-28-2** backbone (~1.5M parameters) + **ResNet-18-MedMNIST**
  as the comparability anchor with published numbers;
- SGD (Nesterov 0.9, weight decay 5×10⁻⁴, lr 0.03 cosine decay), 50 epochs,
  batch 64, unlabelled:labelled ratio μ = 7, mixed precision (fp16),
  single Tesla T4;
- model selection on **validation balanced accuracy**; the test set is
  scored exactly **once** per run;
- **3 seeds** (0, 1, 2) per method × fraction cell — 82 runs in total;
- exact **McNemar** tests pooled over seeds + **Holm** correction across
  the family of eleven comparisons, **paired Cohen's d**, 95% intervals,
  and **Wilson score intervals** for per-class sensitivity (valid at small
  support, e.g. n = 23 for dermatofibroma).

## Results

### Main benchmark (E01)

See [Headline results](#headline-results) for the 10% table. At **20%
labels** the ordering is preserved: SS-GAN 42.0 ± 2.4, supervised
37.5 ± 3.6, pseudo-labelling 35.3 ± 1.2, Mean Teacher 33.4 ± 5.0,
FlexMatch 32.4 ± 4.9, FixMatch 30.6 ± 4.8, hybrid 29.9 ± 2.4, MixMatch
17.7 ± 3.1.

**Reproduction anchor (100% labels, ResNet-18):** our accuracy **74.8%**
(95% CI 71.5–78.1) and AUC **92.2%** match the published MedMNIST+ values
(73.5% / 91.7%) within **1.3 / 0.5 points** — inside the pre-registered
tolerance (±3 ACC, ±2 AUC), which validates the training recipe itself.
The balanced-accuracy anchor at 100% labels is 55.9%.

### Ablations (E02)

| Ablation (removed from full FixMatch, 10% labels) | Δ balanced acc. | Per-seed deltas |
|---|---:|---|
| **EMA pseudo-labels** | **+16.0** | +19.6, +11.2, +17.2 |
| Strong augmentation | +6.2 | +3.1, +1.2, +14.3 |
| Balanced sampler | −0.2 | +3.1, −11.3, +7.5 |
| Logit adjustment | −0.9 | +0.6, −8.6, +5.4 |
| Corrective mixup | −1.1 | −3.7, −4.3, +4.7 |
| Temperature treatment | −2.0 | −6.3, −4.3, +4.7 |

Mechanistic reading: under extreme imbalance, a weight-averaged teacher
inherits the class prior of the data; its confidence on rare classes rarely
crosses any fixed threshold, rare-class pseudo-labels are starved, and
rare-class recall collapses. The two winning methods sit at the two extremes
of this mechanism — SS-GAN uses no EMA pseudo-labels at all, and plain
pseudo-labelling trains directly on hard labels without a stabilised
teacher.

### Ensembles and label propagation do not rescue consistency methods (E03/E05)

Against the validation-selected **best member** of each seed:

| Strategy | Balanced acc. | Δ vs best member | Pooled exact McNemar p |
|---|---:|---:|---:|
| Greedy selection | 32.5 ± 0.3 | +0.1 | < 10⁻⁴ |
| Majority vote | 30.2 ± 3.4 | −2.2 | < 10⁻⁴ |
| Soft vote | 29.8 ± 2.3 | −2.6 | < 10⁻⁴ |
| Geometric pooling | 28.1 ± 7.0 | −4.3 | 0.026 |

Only the geometric pool materially improved calibration (ECE 3.7 ± 1.2
after temperature scaling). Graph-based label propagation (mutual kNN
k = 50, Laplacian propagation α = 0.99, acceptance guard: confidence ≥ 0.93,
top-two margin ≥ 0.10, connectivity to a labelled seed) produced 2,170
pseudo-labels that were **97.9% correct** — yet retraining on them yielded
only **23.6%** balanced accuracy versus 43.5% for its own base model: the
propagated labels concentrate in easy regions of the majority classes, so
the retrained model learns that prior and abandons the rare classes.
Reported as a negative result.

### Melanoma clinical panel (E06)

Per-class sensitivity (recall) with 95% Wilson intervals, 10% labels:

| Class | Supervised | SS-GAN | Δ |
|---|---:|---:|---:|
| **MEL (melanoma)** | **45.3 [38.9–51.8]** | **53.7 [47.3–60.2]** | **+8.4** |
| NV (nevi) | 81.2 [79.0–83.2] | 70.4 [67.9–72.8] | −10.8 |
| BKL | 32.3 [26.4–38.7] | 35.6 [29.4–42.0] | +3.3 |
| BCC | 36.6 [28.2–46.5] | 41.1 [31.8–50.4] | +4.5 |
| AKIEC | 30.3 [20.6–42.2] | 24.2 [15.5–35.8] | −6.1 |
| VASC | 6.9 [1.9–22.0] | 52.9 [34.4–68.6] | +46.0 |
| DF | 2.9 [0.8–21.0] | 7.2 [2.4–26.8] | +4.3 |

One-vs-rest melanoma AUC is essentially unchanged (80.5% vs 81.4%), so the
sensitivity gain reflects genuinely better rare-class separation rather than
a threshold artefact. Melanoma PPV moves from 39.8% to 31.1% — a more
exploratory decision policy that fires more melanoma predictions and catches
more true cases at a higher false-alarm cost. Since missing a melanoma
dominates the cost of over-referring a nevus, this is precisely the trade-off
dermatology asks for.

### Calibration and selective risk (E07)

Consistency methods are massively over-confident (raw ECE 28.7–32.7%) while
SS-GAN is the best calibrated out of the box (ECE 7.3%); temperature scaling
rescues every method to 3.5–6.2%. Selective risk dissociates from balanced
accuracy: pseudo-labelling has the lowest AURC (10.9 ± 1.4%, the most
trustworthy under selective prediction) while SS-GAN has the highest
(27.7 ± 2.6%, the worst deferrer). Practical deployments should pair an
imbalance-oriented detector with a well-calibrated model for deferral.

### Statistical analysis (E04)

SS-GAN is the only method with a positive mean paired difference against
supervision: **+7.1 points** (95% CI −7.0 to +21.2, paired d = 1.25, pooled
exact McNemar p < 10⁻⁴, Holm-corrected p = 0.026). With three seeds,
seed-level paired t-tests are not significant for any method (SS-GAN:
p = 0.162) — an honest reflection of seed variance, and the motivation for
reporting effect sizes and intervals rather than binary verdicts.

## Reproducibility and integrity

- **Protocol pre-registered** before any SSL run (`docs/PROTOCOL.md`).
- **Zero hand-typed numbers**: every table and figure is generated by
  `python -m sslmed.report` from the runs' `final.json`.
- **Atomic per-epoch checkpointing** (model, optimiser, EMA states,
  schedulers, RNG states) — exact resumption across Kaggle session
  interruptions; a local integration test kills session 1 mid-run and
  proves session 2 resumes at the exact epoch.
- **69 CPU tests** (pytest, synthetic data, no downloads): every method goes
  through the full engine (train → validate → test → `final.json`),
  ensembles (simplex weights, greedy selection, idempotence, rejection of
  incompatible splits), resumption after interruption, Wilson / McNemar /
  Holm / Cohen's d, per-class clinical panel, calibration, and a v3
  regression test proving the balanced-sampling ablation actually switches
  the data loader.
- **Per-run audit files** (`data_split.json`, `config.json`,
  `predictions.npz`) let anyone re-derive every published number from
  artefacts alone.

## Manuscript and citation

A preprint describes the full study:
*“Extreme class imbalance reverses the hierarchy of semi-supervised learning
methods in dermatological image classification”* — Yimga Wandji Kevin
L'Agneau, December 2026. Every number in the manuscript is generated
programmatically from the artefacts in `sslmed_results.zip`.

If you use this code or benchmark, please cite:

```bibtex
@misc{yimga2026sslmed,
  author       = {Yimga Wandji, Kevin L'Agneau},
  title        = {Extreme class imbalance reverses the hierarchy of
                  semi-supervised learning methods in dermatological
                  image classification},
  year         = {2026},
  howpublished = {\url{https://github.com/yimgakevin/machine-learning/tree/main/DermaMNIST-Semi_Supervise_Learning}},
  note         = {Preprint; benchmark of 8 SSL families on DermaMNIST,
                  82 runs, 3 seeds}
}
```

## Assumed limitations

- Salimans et al. (2016)'s VBN is not implemented in SS-GAN (memory cost) —
  documented; the GAN is included as an honest stability comparison.
- The training budget (50 epochs) is far below the original papers'
  million-step regimes, fitted to Kaggle quotas — identical for every
  method, documented in `docs/PROTOCOL.md`, and the published-anchor
  reproduction supports its adequacy.
- FlexMatch estimates per-class accuracy via weak/strong agreement (the
  official TorchSSL implementation's approach).
- The FixMatch + Mean Teacher hybrid is a house combination, not the
  reproduction of a single paper — documented as such.
- Ensembles combine runs at the same training budget as single methods
  (no extra training).
- No 224 px experiments — deliberately bounded scope; the 28×28 regime is
  the study's object.

## Main references

Lee (2013) · Tarvainen & Valpola (2017) · Salimans et al. (2016) ·
Berthelot et al. (2019) · Arazo et al. (2020) · Sohn et al. (2020) ·
Oliver et al. (2018) · Menon et al. (2021) · Zhang et al. (2021) ·
Iscen et al. (2019) · Zhou et al. (2003) · Guo et al. (2017) ·
Zagoruyko & Komodakis (2016) · Lakshminarayanan et al. (2017) ·
Caruana et al. (2004) · Li et al. (2021) · Yang et al. (2023, MedMNIST v2).
Full details and links: `docs/SOTA_REFERENCES.md` in `sslmed_github.zip`.

## Author · License · Contact

**Yimga Wandji Kevin L'Agneau** — Data Scientist · Statistician

- Email: [yimgakevin2000@gmail.com](mailto:yimgakevin2000@gmail.com)
- GitHub: [@yimgakevin](https://github.com/yimgakevin)
- LinkedIn: [kevin-l-agneau-yimga-wandji](https://www.linkedin.com/in/kevin-l-agneau-yimga-wandji-b6959b2a7)

Code: **MIT** (see `LICENSE` inside `sslmed_github.zip`).
DermaMNIST data: **CC BY-NC 4.0**, distributed by the
[MedMNIST](https://medmnist.com) team — cite Yang et al. (Scientific Data,
2023) when using the dataset.

