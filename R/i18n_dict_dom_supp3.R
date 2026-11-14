# =============================================================================
# R/i18n_dict_dom_supp3.R
# COMPLÉMENT 3 au dictionnaire DOM FR→EN
#
# Libellés de CHOIX nommés (pickerInput/selectInput : "Label" = "valeur")
# et fragments composés (phrases coupées par des éléments inline).
# =============================================================================

I18N_DOM_FR_EN <- c(I18N_DOM_FR_EN, c(
  # ── Choix nommés : méthodes et modèles ──
  "ACP — Analyse en Composantes Principales" = "PCA — Principal Component Analysis",
  "Analyse Discriminante (LDA)" = "Discriminant Analysis (LDA)",
  "Classification Ascendante Hiérarchique" = "Hierarchical Clustering (CAH)",
  "Heatmap + Dendrogramme" = "Heatmap + Dendrogram",
  "Scaling Multidimensionnel (MDS)" = "Multidimensional Scaling (MDS)",
  "ANOVA mesures répétées" = "Repeated-measures ANOVA",
  "Test t de Student" = "Student's t-test",
  "Test t apparié" = "Paired t-test",
  "Test de Wilcoxon" = "Wilcoxon test",
  "Test exact de Fisher" = "Fisher's exact test",
  "Test de McNemar" = "McNemar test",
  "Test de Kruskal-Wallis" = "Kruskal-Wallis test",
  "Test de Friedman" = "Friedman test",
  "Corrélation de Pearson" = "Pearson correlation",
  "Corrélation de Spearman" = "Spearman correlation",
  "Shapiro-Wilk (normalité)" = "Shapiro-Wilk (normality)",
  "Levene (homogénéité)" = "Levene (homogeneity)",
  "Bartlett (variances)" = "Bartlett (variances)",
  "Tukey HSD (post-hoc)" = "Tukey HSD (post-hoc)",
  "Régression Elastic Net (Ridge/Lasso)" = "Elastic Net Regression (Ridge/Lasso)",
  "Régression Linéaire (Continue)" = "Linear Regression (Continuous)",
  "Régression Logistique (Binaire)" = "Logistic Regression (Binary)",
  "Régression de Poisson (Compte)" = "Poisson Regression (Count)",
  "Régression Binomiale Négative" = "Negative Binomial Regression",
  "Régression (continu)" = "Regression (continuous)",
  "Arbre de décision" = "Decision tree",
  "Gradient Boosting (GBM)" = "Gradient Boosting (GBM)",
  "Classification binaire" = "Binary classification",
  "Classification multi-classe" = "Multi-class classification",
  "DBSCAN (densité)" = "DBSCAN (density)",
  "LOF (Isolation locale)" = "LOF (Local Outlier Factor)",
  "Moyenne mobile" = "Moving average",
  "Moyenne" = "Mean",
  "Médiane" = "Median",
  "Incidence / 1000" = "Incidence / 1000",
  "Scan spatial de Kulldorff" = "Kulldorff spatial scan",
  "Moran Local (LISA)" = "Local Moran (LISA)",
  "Symboles proportionnels" = "Proportional symbols",
  "SIR — Standardized Incidence Ratio (descriptif)" = "SIR — Standardized Incidence Ratio (descriptive)",
  "Incertitude posterior (INLA)" = "Posterior uncertainty (INLA)",
  "RR posterior (INLA)" = "Posterior RR (INLA)",
  "P(RR > 1) (INLA)" = "P(RR > 1) (INLA)",
  "Seuils épidémiologiques" = "Epidemiological thresholds",
  "Tendances temporelles" = "Time trends",
  "Tendance" = "Trend",
  "Observé (données)" = "Observed (data)",
  "Districts de référence" = "Reference districts",

  # ── Choix nommés : granularité et périodes ──
  "Journalier" = "Daily",
  "Quotidienne" = "Daily",
  "Hebdomadaire" = "Weekly",
  "Bimensuel" = "Biweekly",
  "Mensuel" = "Monthly",
  "Mensuelle" = "Monthly",
  "Trimestre" = "Quarter",
  "Trimestrielle" = "Quarterly",
  "Annuelle" = "Yearly",
  "Semaine" = "Week",
  "Année précédente" = "Previous year",
  "En cours" = "In progress",

  # ── Choix nommés : formats et sources ──
  "CSV standard OMS" = "WHO standard CSV",
  "Excel multi-feuilles" = "Multi-sheet Excel",
  "Parquet (big data)" = "Parquet (big data)",
  "Word (.docx)" = "Word (.docx)",
  "PowerPoint (.pptx)" = "PowerPoint (.pptx)",
  "Pays (monde)" = "Country (world)",
  "Régions / districts" = "Regions / districts",
  "Cas confirmés" = "Confirmed cases",
  "Nombre de décès" = "Number of deaths",
  "TPR (%)" = "TPR (%)",
  "Auto-détecté" = "Auto-detected",
  "Auto-détectée" = "Auto-detected",
  "Recherche (~2 min)" = "Search (~2 min)",

  # ── Choix nommés : qualité des données ──
  "Complétude" = "Completeness",
  "Plausibilité" = "Plausibility",
  "Cohérence" = "Consistency",
  "Critique" = "Critical",

  # ── Fragments composés (phrases coupées par du code inline) ──
  "Manipulez vos données directement avec du code R. Les packages" =
    "Manipulate your data directly with R code. The packages",
  "(dplyr, tidyr, ggplot2, stringr, forcats, lubridate, purrr) sont pré-chargés. La variable" =
    "(dplyr, tidyr, ggplot2, stringr, forcats, lubridate, purrr) are pre-loaded. The variable",
  "contient le jeu de données importé. Utilisez" =
    "contains the imported dataset. Use",
  "pour stocker vos résultats et les afficher." =
    "to store your results and display them.",
  "Cliquez « Insérer » pour charger le code dans l'éditeur, puis « Exécuter ». La variable" =
    "Click 'Insert' to load the code into the editor, then 'Run'. The variable",
  "le résultat affiché." = "the displayed result.",
  "Nombre et pourcentage de manquants par colonne, avec graphique." =
    "Count and percentage of missing values per column, with chart.",
  "Détection des lignes dupliquées et suppression éventuelle." =
    "Duplicate row detection and optional removal.",
  "Une petite multiple d'histogrammes pour toutes les colonnes numériques." =
    "A small multiple of histograms for all numeric columns.",
  "Effectifs croisés avec pourcentages en ligne — remplacez les noms de colonnes." =
    "Cross counts with row percentages — replace the column names.",
  "Les N premières entités selon une mesure (ex : top districts par cas)." =
    "Top N entities by a measure (e.g. top districts by cases).",
  "Aggregation par mois d'une variable avec graphique d'évolution." =
    "Monthly aggregation of a variable with an evolution chart.",
  "Exporter un data frame en CSV (dossier téléchargements du navigateur)." =
    "Export a data frame to CSV (browser downloads folder).",
  "Outliers par la règle 1.5×IQR pour chaque variable numérique + boxplots." =
    "Outliers using the 1.5×IQR rule for each numeric variable + boxplots.",
  "Correlations de Pearson entre toutes les variables numériques (matrice visuelle)." =
    "Pearson correlations across all numeric variables (visual matrix).",
  "Afficher outliers" = "Show outliers",
  "Regrouper les points" = "Group points",
  "Résultats Inférentiels" = "Inferential Results",
  "Cas de paludisme" = "Malaria cases",
  "Aucune" = "None",
  "Afficher" = "Display",

  # ── Résidus relevés en E2E (3e passe) ──
  "Valider l'import" = "Validate import",
  "Test du Chi²" = "Chi-squared test",
  "Exporter le tableau RR (CSV)" = "Export RR table (CSV)",
  "Profondeur d'analyse" = "Analysis depth",
  "Effacer le chat" = "Clear chat",
  "Aucune variable disponible" = "No variable available",
  "Tous les districts" = "All districts",
  "Aucun" = "None",
  "Nouveau" = "New",
  "Envoyer les alertes maintenant" = "Send alerts now",
  "Analyse par district" = "District analysis",
  "Rapport de surveillance" = "Surveillance report",
  "Afficher les raccourcis clavier" = "Show keyboard shortcuts",
  "Valeurs manquantes (tableau + graphique)" = "Missing values (table + chart)",

  # ── Fragments résiduels (4e passe — descriptions méthodes) ──
  "La PACF (Partial ACF) isole l’effet direct de chaque lag." =
    "The PACF (Partial ACF) isolates the direct effect of each lag.",
  "(Bortman 1999) compare" = "(Bortman 1999) compares",
  "l’année courante aux quartiles des années précédentes." =
    "the current year against the quartiles of previous years.",
  "(ECDC/PHE) utilise un" = "(ECDC/PHE) uses a",
  "suivent le protocole WHO/HTM/GMP/2009.3. Les patients avec un" =
    "follow the WHO/HTM/GMP/2009.3 protocol. Patients with a",
  "TDR positif à J0 sont inclus et traités. Le suivi à J1-J28" =
    "positive RDT at D0 are included and treated. Day 1-28 follow-up",
  "Ruban = IC 95% autour de la moyenne. Chaque point = une visite." =
    "Ribbon = 95% CI around the mean. Each point = a visit.",
  "Les" = "The",
  "études longitudinales" = "longitudinal studies",
  "L'" = "The ",
  "Zone d'alerte" = "Alert zone",
  "Canal OMS (quartiles)" = "WHO channel (quartiles)",
  "Protocole OMS — TES" = "WHO Protocol — TES"
))
