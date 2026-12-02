<!--
📌 BANNIÈRE : placez le fichier banner.png fourni dans un dossier `docs/`
à la racine du dépôt (git add docs/banner.png) pour qu'elle s'affiche ici.
Sinon, supprimez simplement le bloc <img> ci-dessous.
-->
<div align="center">
<img src="docs/banner.png" alt="Banner — Machine Learning & Bioinformatics Portfolio" width="100%">
</div>

🧠 Machine Learning & Bio-informatics — Portfolio
<div align="center">

🇬🇧 English · 🇫🇷 Français

</div>

<div align="center">

📈 Repository activity
Commit activity
Last commit
Repo size
Top language
Languages count
Stars
Issues

🎯 Portfolio in numbers
Projects
Certifications
Jupyter

🐍 Python & data science
Python
scikit-learn
TensorFlow
Keras
PyTorch
XGBoost
LightGBM
CatBoost
statsmodels
SciPy
Pandas
NumPy
Polars
Biopython
Matplotlib
SHAP
LIME

📊 R & Bioconductor
R
Shiny
Quarto
tidyverse
tidymodels
caret
golem
renv
edgeR
DESeq2
limma
WGCNA

🤖 MLOps & AI engineering
MLflow
BentoML
Evidently
Hugging Face
Jupyter
Google Colab

🛠️ Dev, data & BI
Git
GitHub Actions
Docker
SQL
Linux
Power BI
Tableau

</div>

<a id="english"></a>

🇬🇧 English
My hands-on portfolio: 15+ Machine Learning, Deep Learning and Bioinformatics projects — protein language models (ESM-2), graph neural networks on the Gene Ontology DAG, pan-cancer transcriptomics classification, RNA-Seq differential analysis, semi-supervised deep learning on medical imaging, interpretable clinical models, time-series forecasting — plus NutriAnalyse Pro, a production-grade R/Shiny platform for nutrition and epidemiology survey analytics. Built in Python and R, backed by 63 certifications.

Contents: Overview · Flagship · Bioinformatics · Deep learning · Applied ML · Fundamentals & MLOps · Certifications · Structure · Explore · Author

<a id="en-overview"></a>

🗺️ Project overview
#
Project
Domain
Main stack (verified in the code)
Folder
1	NutriAnalyse Pro	Nutrition & epidemiology — production Shiny platform	R · Shiny · golem · renv · GADM · Gemini AI · SQL	nutrianalyse/
2	PANCAN RNA-Seq	Cancer genomics — multi-tumor classification (801 × 20,531 genes)	R (Quarto) + Python · XGBoost · LightGBM · tidymodels · Boruta · SHAP	PANCAN_RNASeq_Cancer/
3	NGS RNA-Seq	Transcriptomics — differential analysis, GEO leukemia study, airway (Nature)	Quarto · DESeq2 · edgeR · limma · WGCNA · ComBat · survival · Keras (R)	NGS RNASq/
4	CAFA — protein function prediction	Proteomics — GO annotation with protein language models	PyTorch · ESM-2 + LoRA · GNN/DAGNet · XGBoost/LightGBM stacking · Biopython	cafa_protein_prediction/
5	Semi-supervised learning	SSL on medical imaging — FixMatch, GANs, pseudo-labeling	PyTorch · torchvision · MedMNIST · albumentations	Semi_Supervised_Learning/
6	Introduction to deep learning	Multi-output ANN, CNN, RNN/LSTM	TensorFlow · Keras	Introduction_to_deep_learning/
7	Heart disease	Clinical prediction — statistical audit + interpretability	statsmodels · scikit-learn · SHAP · LIME	heart-disease/
8	Time series (AAPL)	Box–Jenkins ARIMA forecasting	statsmodels · pandas	Times series/
9	Clustering & PCA	Unsupervised — dimensionality reduction, KMeans	scikit-learn · scipy	Clustering/
10	Malaria Shiny app	Public health — malaria analytics	R · Shiny	malaria_shiny_app/
11	Fundamentals & MLOps	Supervised ML + end-to-end MLOps pipeline	XGBoost · CatBoost · MLflow · BentoML · Evidently · Polars	root notebooks

📌 The ml_data/ folder (formerly data/) holds the datasets used by the root notebooks.

<a id="en-flagship"></a>

🏆 Flagship — NutriAnalyse Pro
🍎 NutriAnalyse Pro — nutrition & epidemiology analysis platform
A production-grade R/Shiny application, structured with the {golem} framework and {renv} environment isolation, dedicated to nutrition and epidemiological survey analytics (SMART, SENS, WHO methodology).

R
Shiny
golem
renv
Plotly
Gemini API
SQL

🧩 60+ modular R modules (mod_*.R / module_*.R): univariate/bivariate analysis, clustering, inferential & predictive statistics, executive dashboards, automated reports.
📏 WHO z-scores for child nutrition (zscore_expert_engine.R, expert guides + user manual).
🗺️ Worldwide GADM mapping preloaded with spatial, predictive and expert engines (carto_*.R, gadm_loader.R).
🤖 Integrated AI agents: master / analysis / diagnosis / report agents, conversational chatbot (Gemini API) and RAG over a nutrition knowledge base (rag_nutrition_kb.R).
🔌 Field-data connectors: DHIS2, ODK Central, REDCap/KoboToolbox, SQL databases.
🧪 Sector modules: anemia, malaria, mortality, survival, WASH, IYCF breastfeeding, food security, disability, households.
🔒 Software quality: i18n, audit trail, security (auth, secured API), tests, complete documentation and a one-click launch script.
📚 Docs: README · Architecture · Launch guide · Full documentation v2

<a id="en-bio"></a>

🧬 Bioinformatics & omics
1. CAFA — protein function prediction
Solution to the international CAFA challenge (Critical Assessment of Functional Annotation): predicting Gene Ontology annotations for uncharacterized proteins. This is the most advanced deep-learning pipeline in the portfolio (27+ modules in a single notebook).

PyTorch
ESM2
XGBoost
LightGBM
Biopython
networkx

🧬 ESM-2 protein language model (Meta AI, esm2_t33) for sequence embeddings, fine-tuned with LoRA adapters — Hugging Face / transformers-style deep learning on proteins.
🕸️ DAGNet: deep architecture integrating the GO DAG; IA-aware attention (information-accretion-aware attention mechanism).
🔗 Heterogeneous GNN over the protein + GO graph (Biopython, obonet, networkx).
🎓 Curriculum learning ordered by DAG depth, focal loss, AMP mixed-precision training, multi-GPU embedding extraction.
🧬 BLAST-KNN homology component (DIAMOND) ensembled with the neural models.
🥇 Stacking meta-learner (XGBoost learning-to-rank) combining DAGNet, BLAST-KNN and other predictors — meta-learning in practice.
⚖️ Rigorous evaluation: Fmax metric weighted by information accretion (IA.tsv), GroupKFold 5-fold cross-validation, bootstrap + conformal prediction, Wilcoxon signed-rank tests, per-ontology calibration (BPO/MFO/CCO) with isotonic regression.
📚 Analysis of the Nature CAFA 6 (DAGStack) paper included in the folder.
📚 Details: README · Notebook

2. PANCAN RNA-Seq — pan-cancer classification
PhD-level Machine Learning pipeline for tumor classification from RNA-Seq expression data (matrix of 801 samples × 20,531 genes), in R (Quarto) and Python.

R
Python
XGBoost
LightGBM
SHAP
Quarto
tidymodels

🧪 Biomarker selection: ANOVA + mutual information (infotheo), Boruta, method concordance, gene panels and stability analysis.
🧰 Model zoo via tidymodels/caret: XGBoost, LightGBM, glmnet (elastic net), ranger (random forests), kknn, nnet, SVM — plus UMAP/t-SNE visualizations (FactoMineR).
⚖️ Rigorous validation: nested cross-validation, permutation tests, bootstrap BCa confidence intervals.
📈 Full evaluation: ROC & PR curves, confusion matrices, model comparison; final XGBoost and LightGBM models saved.
🔍 Interpretability: SHAP (shapviz/vip) and biomarker heatmaps.
📄 An outputs/ folder with publication-ready figures and a pre-written “Methods” section ready to submit.
📚 Details: Readme · Python notebook · Quarto document

3. NGS RNA-Seq — transcriptomics
A suite of 4 reproducible Quarto documents (.qmd) covering the full RNA-Seq analysis chain with Bioconductor packages.

R
Quarto
DESeq2
edgeR
limma
WGCNA
Keras

📊 GEO leukemia study (Gene_Expression_Omnibus-1.qmd): GEO import and probe annotation, EDA/PCA, outlier detection (Mahalanobis distance, Cook's leverage), ComBat batch correction (sva), limma differential analysis, WGCNA co-expression networks, clusterProfiler functional enrichment, survival analysis (survival/survminer, MSigDB gene sets).
🧬 airway dataset analysis (published Nature reference, airway_analysis_nature.qmd): DESeq2 differential expression + machine-learning classifiers — caret, glmnet elastic net, random forest, SVM — and even Keras/TensorFlow deep learning in R.
🧪 Differential analysis with DESeq2 (AnalyseDifferentielle.qmd).
📖 A pedagogical introduction to NGS / RNA-Seq concepts (explication_NGS.qmd).
📚 Details: Readme

<a id="en-dl"></a>

🧠 Deep learning & advanced learning
1. Semi-Supervised Learning
A complete study of semi-supervised learning — training models when little labeled data is available — through 5 PyTorch notebooks on MedMNIST medical imaging with weak/strong augmentations (albumentations, OpenCV):

PyTorch
torchvision
MedMNIST

🔁 FixMatch / FlexMatch / MixMatch — SOTA confidence-based pseudo-labeling on weakly/strongly augmented views.
🧷 Consistency regularization — “the art of being consistent with oneself”.
🎭 Semi-supervised GANs — “the art of generating to classify better” (discriminator as joint classifier).
🏷️ Label propagation (graph-based) and Pseudo-Labeling — classic self-training baselines, with CNN backbones.
2. Introduction to deep learning
Neural-network fundamentals with TensorFlow/Keras, raw data included:

🧠 Multi-output and deep fully-connected networks.
🔁 Recurrent networks (RNN/LSTM/GRU) and convolutional networks (CNN).
TensorFlow
Keras

<a id="en-applied"></a>

📊 Applied machine learning
1. Heart disease — interpretable clinical diagnosis
Predicting heart disease on real clinical data (age, chest-pain type, cholesterol, ECG, oldpeak…).

statsmodels
scikit-learn
SHAP
LIME

📋 Full EDA (EDA.ipynb) then modeling (heart_disease.ipynb).
📐 Statistical rigor first: logistic regression via statsmodels with a complete assumptions audit — VIF multicollinearity, linearity of log-odds, independence of errors, Cook's distance influential points.
🧠 Machine-learning models: boosting, random forests, KNN, Naive Bayes — plus local interpretability with LIME and SHAP.
2. Time series — ARIMA forecasting of Apple stock
Complete Box–Jenkins methodology on the AAPL series: trend/seasonal decomposition, ADF and KPSS stationarity tests, moving-average smoothing, deseasonalization by linear regression, ARIMA identification, fitting and out-of-sample forecast.

statsmodels
pandas

3. Clustering & PCA
Unsupervised learning: PCA (French & English versions: ACP.ipynb, PCA.ipynb), KMeans clustering, dimensionality reduction for visualization — and an ozone-concentration prediction notebook combining PCA with statsmodels regression.

scikit-learn
SciPy

4. Malaria Shiny app
Shiny application (R) for malaria data analysis.

R
Shiny

<a id="en-fundamentals"></a>

📗 Fundamentals & MLOps (root notebooks)
Notebook
Content
apprentissage_supervise.ipynb	End-to-end supervised ML + MLOps pipeline (see below)
supervised_machine_learning.ipynb	Canonical ML workflow: task definition → clean data → model → evaluation; decision trees, logistic regression
linear_regression_et_polinomiale.ipynb	Linear and polynomial regression
PCA.ipynb	PCA + KMeans on real data

The MLOps pipeline inside apprentissage_supervise.ipynb:

XGBoost
CatBoost
MLflow
BentoML
Evidently
Polars
SHAP

⚙️ Feature engineering and scaling, cross-validated train/test splits; models: XGBoost, CatBoost, scikit-learn (logistic regression, random forests, SVM), statsmodels.
🔍 Evaluation for regression and classification + SHAP feature importance.
🚀 Deployment with BentoML (packaged service + API), exposed through pyngrok.
📋 MLflow experiment tracking (UI + MlflowClient).
📉 Data & prediction drift detection with Evidently, plus Polars for fast dataframes, mlxtend ensembling and pydantic validation.
<a id="en-certs"></a>

🎓 Certifications & continuous learning
The Certifications/ folder archives 63 certificates earned through continuous learning (OpenClassrooms, GTA, EU-OS School, Google…), grouped below by theme.

ML &amp; AI
Data &amp; BI
Prog &amp; DevOps
Governance

🤖 Machine Learning & AI — 24 certificates (titles as issued, in French)
📊 Data & Business Intelligence — 18 certificates
💻 Programming & DevOps — 16 certificates
⚖️ Governance, law & soft skills — 5 certificates
<a id="en-structure"></a>

📂 Repository structure
text
machine-learning/
├── nutrianalyse/               # 🏆 NutriAnalyse Pro — production Shiny platform
├── PANCAN_RNASeq_Cancer/       # 🧬 Pan-cancer RNA-Seq classification (XGBoost, SHAP)
├── NGS RNASq/                  # 🧬 RNA-Seq transcriptomics (DESeq2, limma, WGCNA, survival)
├── cafa_protein_prediction/    # 🧬 Protein function prediction (ESM-2, GNN, stacking)
├── Semi_Supervised_Learning/   # 🧠 FixMatch, MixMatch, semi-supervised GANs (PyTorch)
├── Introduction_to_deep_learning/  # 🧠 ANN, CNN, RNN/LSTM (TensorFlow/Keras)
├── heart-disease/              # 🫀 Clinical diagnosis + LIME/SHAP interpretability
├── Times series/               # 📈 ARIMA forecasting (AAPL, Box–Jenkins)
├── Clustering/                 # 🔍 PCA / KMeans unsupervised learning
├── malaria_shiny_app/          # 🦟 Malaria Shiny application (R)
├── Certifications/             # 🎓 63 certificates (ML, data, web, devops)
├── ml_data/  doc/  dataset/    # 📦 Datasets for the root notebooks
├── apprentissage_supervise.ipynb · supervised_machine_learning.ipynb
│   · linear_regression_et_polinomiale.ipynb · PCA.ipynb   # Fundamentals + MLOps
└── .github/workflows/          # ⚙️ GitHub Actions CI
<a id="en-explore"></a>

🚀 Explore the repository
bash
git clone https://github.com/yimgakevin/machine-learning.git
cd machine-learning
🐍 Python notebooks: open in Jupyter or Google Colab — usual dependencies per project: pandas, numpy, scikit-learn, statsmodels, torch, torchvision, tensorflow, keras, xgboost, lightgbm, catboost, shap, lime, mlflow, bentoml, evidently, biopython.
📊 R projects: R ≥ 4.x in RStudio; for NutriAnalyse Pro restore the locked environment with renv::restore() then run the app (app.R).
🧬 Quarto documents (.qmd): render with quarto render or directly in RStudio.
<a id="en-author"></a>

👤 Author & contact
yimgakevin — Data Scientist / Machine Learning & Bioinformatics

GitHub
Email

⚠️ Replace the placeholder email above with your real address (2 occurrences: badge label and mailto: link).

<a id="francais"></a>

🇫🇷 Français
Mon portfolio pratique : 15+ projets de Machine Learning, Deep Learning et bio-informatique — modèles de langage protéiques (ESM-2), réseaux de neurones sur graphes du DAG Gene Ontology, classification multi-cancer sur données transcriptomiques, analyse différentielle RNA-Seq, apprentissage semi-supervisé sur imagerie médicale, modèles cliniques interprétables, prévision de séries temporelles — sans oublier NutriAnalyse Pro, une plateforme R/Shiny de niveau production pour l'analyse d'enquêtes nutritionnelles et épidémiologiques. Réalisé en Python et R, appuyé par 63 certifications.

Sommaire : Vue d'ensemble · Projet phare · Bio-informatique · Deep learning · ML appliqué · Fondamentaux & MLOps · Certifications · Structure · Explorer · Auteur

<a id="fr-vue-densemble"></a>

🗺️ Vue d'ensemble des projets
#
Projet
Domaine
Stack principale (vérifiée dans le code)
Dossier
1	NutriAnalyse Pro	Nutrition & épidémiologie · application Shiny de production	R · Shiny · golem · renv · GADM · IA Gemini · SQL	nutrianalyse/
2	PANCAN RNA-Seq	Génomique du cancer · classification multi-tumeurs (801 × 20 531 gènes)	R (Quarto) + Python · XGBoost · LightGBM · tidymodels · Boruta · SHAP	PANCAN_RNASeq_Cancer/
3	NGS RNA-Seq	Transcriptomique · analyse différentielle, étude GEO leucémie, airway (Nature)	Quarto · DESeq2 · edgeR · limma · WGCNA · ComBat · survival · Keras (R)	NGS RNASq/
4	CAFA — prédiction de fonctions protéiques	Protéomique · annotation GO par modèles de langage	PyTorch · ESM-2 + LoRA · GNN/DAGNet · stacking XGBoost/LightGBM · Biopython	cafa_protein_prediction/
5	Apprentissage semi-supervisé	SSL sur imagerie médicale · FixMatch, GANs, pseudo-labels	PyTorch · torchvision · MedMNIST · albumentations	Semi_Supervised_Learning/
6	Introduction au deep learning	Réseaux multi-sorties, CNN, RNN/LSTM	TensorFlow · Keras	Introduction_to_deep_learning/
7	Heart Disease	Santé clinique · audit statistique + explicabilité	statsmodels · scikit-learn · SHAP · LIME	heart-disease/
8	Séries temporelles (AAPL)	Prévision ARIMA selon Box–Jenkins	statsmodels · pandas	Times series/
9	Clustering & ACP	Non-supervisé · réduction de dimension, KMeans	scikit-learn · scipy	Clustering/
10	Malaria Shiny App	Santé publique · paludisme	R · Shiny	malaria_shiny_app/
11	Fondamentaux & MLOps	ML supervisé + pipeline MLOps complet	XGBoost · CatBoost · MLflow · BentoML · Evidently · Polars	notebooks racine

📌 Le dossier ml_data/ (anciennement data/) contient les jeux de données utilisés par les notebooks de la racine.

<a id="fr-projet-phaire"></a>

🏆 Projet phare — NutriAnalyse Pro
🍎 NutriAnalyse Pro — plateforme d'analyse nutritionnelle & épidémiologique
Application R/Shiny de niveau production, structurée avec le framework {golem} et l'isolation d'environnement {renv}, dédiée à l'analyse des données d'enquêtes nutritionnelles et épidémiologiques (SMART, SENS, méthodologie OMS).

R
Shiny
golem
renv
Plotly
Gemini API
SQL

🧩 60+ modules R modulaires (mod_*.R / module_*.R) : analyses univariées, bivariées, clusterisation, inférentiel, prédictif, dashboards exécutifs, rapports automatisés.
📏 Z-scores OMS pour la nutrition infantile (moteur zscore_expert_engine.R, guides expert + manuel utilisateur).
🗺️ Cartographie mondiale GADM préchargée avec moteurs spatial, prédictif et expert (carto_*.R, gadm_loader.R).
🤖 Agents IA intégrés : master / analyse / diagnostic / rapport, chatbot conversationnel (Gemini API) et RAG sur base de connaissances nutrition (rag_nutrition_kb.R).
🔌 Connecteurs données de terrain : DHIS2, ODK Central, REDCap/KoboToolbox, bases SQL.
🧪 Modules sectoriels : anémie, paludisme, mortalité, survie, WASH, allaitement (IYCF), sécurité alimentaire, handicap, ménages.
🔒 Qualité logicielle : i18n, piste d'audit, sécurité (auth, API sécurisée), tests, documentation complète et script de lancement en un clic.
📚 Documentation : README · Architecture · Guide de lancement · Documentation complète v2

<a id="fr-bio"></a>

🧬 Bio-informatique & sciences omiques
1. CAFA — prédiction de fonctions protéiques
Solution à la compétition internationale CAFA (Critical Assessment of Functional Annotation) : prédire les annotations Gene Ontology de protéines non caractérisées. C'est le pipeline de deep learning le plus avancé du portfolio (plus de 27 modules dans un seul notebook).

PyTorch
ESM2
XGBoost
LightGBM
Biopython
networkx

🧬 Modèle de langage protéique ESM-2 (Meta AI, esm2_t33) pour l'extraction d'embeddings de séquences, fine-tuné avec des adaptateurs LoRA — du deep learning de type transformers/Hugging Face appliqué aux protéines.
🕸️ DAGNet : architecture de deep learning intégrant le DAG de l'ontologie GO ; attention IA-aware (sensible à l'information d'accrétion).
🔗 GNN hétérogène sur le graphe protéines + GO (Biopython, obonet, networkx).
🎓 Curriculum learning par profondeur dans le DAG, focal loss, entraînement en précision mixte AMP, extraction d'embedments multi-GPU.
🧬 Composant BLAST-KNN par homologie (DIAMOND) ensembé au modèle neuronal.
🥇 Stacking avec méta-apprenant (XGBoost learning-to-rank) combinant DAGNet, BLAST-KNN et les autres prédicteurs — le méta-apprentissage en pratique.
⚖️ Évaluation rigoureuse : métrique Fmax pondérée par l'information d'accrétion (IA.tsv), validation croisée GroupKFold 5-fold, bootstrap + conformal prediction, tests de Wilcoxon, calibration par ontologie (BPO/MFO/CCO) avec régression isotonique.
📚 Analyse de l'article Nature CAFA 6 (DAGStack) fourni dans le dossier.
📚 Détails : README · Notebook

2. PANCAN RNA-Seq — classification multi-cancer
Pipeline Machine Learning de niveau doctoral pour la classification de tumeurs à partir de données d'expression RNA-Seq (matrice 801 échantillons × 20 531 gènes), en R (Quarto) et Python.

R
Python
XGBoost
LightGBM
SHAP
Quarto
tidymodels

🧪 Sélection de biomarqueurs : ANOVA + information mutuelle (infotheo), Boruta, concordance des méthodes, panels de gènes et analyse de stabilité.
🧰 Zoo de modèles via tidymodels/caret : XGBoost, LightGBM, glmnet (elastic net), ranger (forêts aléatoires), kknn, nnet, SVM — et visualisations UMAP/t-SNE (FactoMineR).
⚖️ Validation rigoureuse : validation croisée imbriquée (nested CV), tests de permutation, bootstrap BCa avec intervalles de confiance.
📈 Évaluation complète : courbes ROC & PR, matrices de confusion, comparaison de modèles ; modèles finaux XGBoost et LightGBM sauvegardés.
🔍 Explicabilité : SHAP (shapviz/vip) et heatmaps de biomarqueurs.
📄 Un dossier outputs/ avec figures prêtes pour publication et une section « Methods » rédigée prête à soumettre.
📚 Détails : Readme · Notebook Python · Document Quarto

3. NGS RNA-Seq — transcriptomique
Un ensemble de 4 documents Quarto reproductibles (.qmd) couvrant toute la chaîne d'analyse RNA-Seq avec les packages Bioconductor.

R
Quarto
DESeq2
edgeR
limma
WGCNA
Keras

📊 Étude GEO leucémie (Gene_Expression_Omnibus-1.qmd) : import GEO et annotation des sondes, EDA/ACP, détection de valeurs aberrantes (distance de Mahalanobis, leviers de Cook), correction de batch ComBat (sva), analyse différentielle limma, réseaux de co-expression WGCNA, enrichissement fonctionnel clusterProfiler, analyse de survie (survival/survminer, jeux de gènes MSigDB).
🧬 Analyse du jeu airway (référence publiée Nature, airway_analysis_nature.qmd) : expression différentielle DESeq2 + classifieurs machine-learning — caret, glmnet elastic net, forêts aléatoires, SVM — et même du deep learning Keras/TensorFlow en R.
🧪 Analyse différentielle avec DESeq2 (AnalyseDifferentielle.qmd).
📖 Une introduction pédagogique aux concepts NGS / RNA-Seq (explication_NGS.qmd).
📚 Détails : Readme

<a id="fr-dl"></a>

🧠 Deep learning & apprentissage avancé
1. Apprentissage semi-supervisé
Étude complète de l'apprentissage semi-supervisé — entraîner des modèles quand peu de données sont étiquetées — à travers 5 notebooks PyTorch sur l'imagerie médicale MedMNIST, avec augmentations faibles/fortes (albumentations, OpenCV) :

PyTorch
torchvision
MedMNIST

🔁 FixMatch / FlexMatch / MixMatch — pseudo-étiquetage SOTA par confiance sur vues faiblement/fortement augmentées.
🧷 Régularisation par cohérence — « l'art d'être constant avec soi-même ».
🎭 GANs semi-supervisés — « l'art de générer pour mieux classer » (discriminateur comme classifieur joint).
🏷️ Propagation de labels (approche graphe) et Pseudo-Labeling — baselines classiques d'auto-apprentissage, avec backbones CNN.
2. Introduction au deep learning
Fondamentaux des réseaux de neurones avec TensorFlow/Keras, données brutes incluses :

🧠 Réseaux multi-sorties et entièrement connectés profonds.
🔁 Réseaux récurrents (RNN/LSTM/GRU) et convolutionnels (CNN).
TensorFlow
Keras

<a id="fr-applique"></a>

📊 Machine Learning appliqué
1. Heart Disease — diagnostic cardiaque explicable
Prédiction de la maladie cardiaque sur données cliniques réelles (âge, type de douleur thoracique, cholestérol, ECG, oldpeak…).

statsmodels
scikit-learn
SHAP
LIME

📋 EDA complète (EDA.ipynb) puis modélisation (heart_disease.ipynb).
📐 Rigueur statistique d'abord : régression logistique via statsmodels avec audit complet des hypothèses — multicolinéarité (VIF), linéarité des log-odds, indépendance des erreurs, distance de Cook.
🧠 Modèles ML : boosting, forêts aléatoires, KNN, Naive Bayes — et explicabilité locale avec LIME et SHAP.
2. Séries temporelles — prévision ARIMA du cours Apple
Méthodologie de Box–Jenkins complète sur la série AAPL : décomposition tendance/saisonnalité, tests de stationnarité ADF et KPSS, lissage par moyennes mobiles, désaisonnalisation par régression linéaire, identification, ajustement et prévision ARIMA out-of-sample.

statsmodels
pandas

3. Clustering & ACP
Apprentissage non supervisé : ACP (versions FR & EN : ACP.ipynb, PCA.ipynb), clustering KMeans, réduction de dimension pour visualisation — et un notebook de prévision de la concentration en ozone combinant ACP et régression statsmodels.

scikit-learn
SciPy

4. Malaria Shiny App
Application Shiny (R) d'analyse de données sur le paludisme.

R
Shiny

<a id="fr-fondamentaux"></a>

📗 Fondamentaux & MLOps (notebooks racine)
Notebook
Contenu
apprentissage_supervise.ipynb	ML supervisé de bout en bout + pipeline MLOps (voir ci-dessous)
supervised_machine_learning.ipynb	Workflow ML canonique : définition de la tâche → données propres → modèle → évaluation ; arbres de décision, régression logistique
linear_regression_et_polinomiale.ipynb	Régression linéaire et polynomiale
PCA.ipynb	ACP + KMeans sur données réelles

Le pipeline MLOps d'apprentissage_supervise.ipynb :

XGBoost
CatBoost
MLflow
BentoML
Evidently
Polars
SHAP

⚙️ Ingénierie des caractéristiques et scaling, séparation train/test par validation croisée ; modèles : XGBoost, CatBoost, scikit-learn (régression logistique, forêts aléatoires, SVM), statsmodels.
🔍 Évaluation en régression et en classification + importance des variables par SHAP.
🚀 Déploiement avec BentoML (service packagé + API), exposé via pyngrok.
📋 Suivi d'expériences avec MLflow (UI + MlflowClient).
📉 Détection de drift des données et des prédictions avec Evidently, plus Polars pour les dataframes rapides, l'ensembling mlxtend et la validation pydantic.
<a id="fr-certifications"></a>

🎓 Certifications & formation continue
Le dossier Certifications/ archive 63 certificats obtenus en formation continue (OpenClassrooms, GTA, EU-OS School, Google…), regroupés ci-dessous par thème.

ML &amp; IA
Data &amp; BI
Prog &amp; DevOps
Gouvernance

🤖 Machine Learning & Intelligence Artificielle — 24 certificats
📊 Data & Business Intelligence — 18 certificats
💻 Programmation & DevOps — 16 certificats
⚖️ Gouvernance, droit & soft skills — 5 certificats
<a id="fr-structure"></a>

📂 Structure du dépôt
text
machine-learning/
├── nutrianalyse/               # 🏆 NutriAnalyse Pro — application Shiny production
├── PANCAN_RNASeq_Cancer/       # 🧬 Classification multi-cancer RNA-Seq (XGBoost, SHAP)
├── NGS RNASq/                  # 🧬 Transcriptomique RNA-Seq (DESeq2, limma, WGCNA, survival)
├── cafa_protein_prediction/    # 🧬 Prédiction de fonctions protéiques (ESM-2, GNN, stacking)
├── Semi_Supervised_Learning/   # 🧠 FixMatch, MixMatch, GANs semi-supervisés (PyTorch)
├── Introduction_to_deep_learning/  # 🧠 ANN, CNN, RNN/LSTM (TensorFlow/Keras)
├── heart-disease/              # 🫀 Diagnostic cardiaque + explicabilité LIME/SHAP
├── Times series/               # 📈 Prévision ARIMA (AAPL, Box–Jenkins)
├── Clustering/                 # 🔍 ACP / KMeans non supervisé
├── malaria_shiny_app/          # 🦟 Application Shiny paludisme (R)
├── Certifications/             # 🎓 63 certificats (ML, data, web, devops)
├── ml_data/  doc/  dataset/    # 📦 Jeux de données des notebooks racine
├── apprentissage_supervise.ipynb · supervised_machine_learning.ipynb
│   · linear_regression_et_polinomiale.ipynb · PCA.ipynb   # Fondamentaux + MLOps
└── .github/workflows/          # ⚙️ Intégration continue GitHub Actions
<a id="fr-explorer"></a>

🚀 Explorer le dépôt
bash
git clone https://github.com/yimgakevin/machine-learning.git
cd machine-learning
🐍 Notebooks Python : ouvrir dans Jupyter ou Google Colab — dépendances usuelles selon le projet : pandas, numpy, scikit-learn, statsmodels, torch, torchvision, tensorflow, keras, xgboost, lightgbm, catboost, shap, lime, mlflow, bentoml, evidently, biopython.
📊 Projets R : R ≥ 4.x avec RStudio ; pour NutriAnalyse Pro, restaurer l'environnement verrouillé avec renv::restore() puis lancer l'application (app.R).
🧬 Documents Quarto (.qmd) : rendu via quarto render ou directement dans RStudio.
<a id="fr-auteur"></a>

👤 Auteur & contact
yimgakevin — Data Scientist / Machine Learning & Bio-informatique

GitHub
Email

⚠️ Pensez à remplacer l'adresse email ci-dessus par votre vraie adresse (2 occurrences : le libellé du badge et le lien mailto:).

<div align="center">

⭐ Si ce portfolio vous est utile, une étoile sur le dépôt est toujours appréciée ! · If this portfolio is useful to you, a star is always appreciated!

</div>
