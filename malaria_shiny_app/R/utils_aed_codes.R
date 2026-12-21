# =============================================================================
# R/utils_aed_codes.R
# Bibliothèque de codes pour l'Analyse Exploratoire des Données (AED)
# Injectés dans l'éditeur du module Console R (bouton « Insérer »).
# La variable `donnees` désigne le dataset chargé ; `resultat` le résultat.
# =============================================================================

AED_CODES <- list(
  list(
    key = "aed_structure", categorie = "Structure",
    titre = "Structure du jeu de données",
    description = "Dimensions, types de colonnes et aperçu des premières/dernières lignes.",
    code = paste(
      "# ── Structure du jeu de données ──",
      "resultat <- list(",
      "  dimensions = paste(nrow(donnees), 'lignes ×', ncol(donnees), 'colonnes'),",
      "  structure  = str(donnees),",
      "  apercu     = head(donnees, 10)",
      ")",
      "resultat$apercu",
      sep = "\n")
  ),
  list(
    key = "aed_resume", categorie = "Structure",
    titre = "Résumé statistique complet",
    description = "Par colonne : type, valeurs uniques, manquants, min, max, moyenne, médiane.",
    code = paste(
      "# ── Résumé statistique par colonne ──",
      "resultat <- do.call(rbind, lapply(names(donnees), function(col) {",
      "  x <- donnees[[col]]",
      "  data.frame(",
      "    colonne   = col,",
      "    type      = class(x)[1],",
      "    n_uniques = length(unique(x[!is.na(x)])),",
      "    manquants = sum(is.na(x)),",
      "    min       = if (is.numeric(x)) round(min(x, na.rm = TRUE), 2) else NA,",
      "    max       = if (is.numeric(x)) round(max(x, na.rm = TRUE), 2) else NA,",
      "    moyenne   = if (is.numeric(x)) round(mean(x, na.rm = TRUE), 2) else NA,",
      "    mediane   = if (is.numeric(x)) round(median(x, na.rm = TRUE), 2) else NA",
      "  )",
      "}))",
      "resultat",
      sep = "\n")
  ),
  list(
    key = "aed_manquants", categorie = "Qualité",
    titre = "Valeurs manquantes (tableau + graphique)",
    description = "Nombre et pourcentage de manquants par colonne, avec graphique.",
    code = paste(
      "# ── Valeurs manquantes ──",
      "manq <- data.frame(",
      "  colonne = names(donnees),",
      "  n  = sapply(donnees, function(x) sum(is.na(x))),",
      "  pct = sapply(donnees, function(x) round(100 * mean(is.na(x)), 1))",
      ") |> arrange(desc(pct))",
      "resultat <- manq",
      "",
      "# Graphique",
      "resultat_graphique <- manq |>",
      "  ggplot(aes(x = reorder(colonne, pct), y = pct)) +",
      "  geom_col(fill = '#e67e22') +",
      "  coord_flip() +",
      "  theme_minimal() +",
      "  labs(title = 'Valeurs manquantes par colonne',",
      "       x = NULL, y = '% manquant')",
      sep = "\n")
  ),
  list(
    key = "aed_doublons", categorie = "Qualité",
    titre = "Doublons",
    description = "Détection des lignes dupliquées et suppression éventuelle.",
    code = paste(
      "# ── Doublons ──",
      "n_doublons <- sum(duplicated(donnees))",
      "cat('Lignes dupliquées :', n_doublons, '\\n')",
      "",
      "# Aperçu des doublons",
      "resultat <- donnees |> filter(duplicated(donnees))",
      "",
      "# Suppression (décommentez) :",
      "# donnees <- donnees |> distinct()",
      sep = "\n")
  ),
  list(
    key = "aed_distributions", categorie = "Distributions",
    titre = "Histogrammes des variables numériques",
    description = "Une petite multiple d'histogrammes pour toutes les colonnes numériques.",
    code = paste(
      "# ── Histogrammes des variables numériques ──",
      "nums <- names(donnees)[sapply(donnees, is.numeric)]",
      "resultat_graphique <- lapply(nums, function(col) {",
      "  ggplot(donnees, aes(x = .data[[col]])) +",
      "    geom_histogram(bins = 30, fill = '#087f74', color = 'white') +",
      "    theme_minimal() +",
      "    labs(title = col, x = NULL, y = 'Effectif')",
      "})",
      "# Les graphiques s'affichent dans le panneau 'Graphique'",
      sep = "\n")
  ),
  list(
    key = "aed_categories", categorie = "Distributions",
    titre = "Fréquences des variables catégorielles",
    description = "Effectifs et pourcentages par modalité, avec graphique en barres.",
    code = paste(
      "# ── Fréquences catégorielles ──",
      "# Remplacez 'sexe' par la colonne souhaitée",
      "resultat <- donnees |>",
      "  count(sexe, name = 'effectif', sort = TRUE) |>",
      "  mutate(pct = round(100 * effectif / sum(effectif), 1))",
      "",
      "resultat_graphique <- resultat |>",
      "  ggplot(aes(x = reorder(sexe, effectif), y = effectif)) +",
      "  geom_col(fill = '#126b8b') +",
      "  coord_flip() + theme_minimal() +",
      "  labs(title = 'Répartition par sexe', x = NULL, y = 'Effectif')",
      sep = "\n")
  ),
  list(
    key = "aed_correlations", categorie = "Relations",
    titre = "Matrice de corrélations",
    description = "Corrélations de Pearson entre toutes les variables numériques (matrice visuelle).",
    code = paste(
      "# ── Matrice de corrélations ──",
      "nums <- donnees[sapply(donnees, is.numeric)]",
      "cor_mat <- round(cor(nums, use = 'pairwise.complete.obs'), 2)",
      "resultat <- cor_mat",
      "",
      "# Visualisation en tuiles",
      "gr <- expand.grid(x = colnames(cor_mat), y = rownames(cor_mat))",
      "gr$valeur <- as.vector(cor_mat)",
      "resultat_graphique <- ggplot(gr, aes(x = x, y = y, fill = valeur)) +",
      "  geom_tile() +",
      "  geom_text(aes(label = valeur), size = 3) +",
      "  scale_fill_gradient2(low = '#2166ac', mid = 'white', high = '#b2182b',",
      "                       limits = c(-1, 1)) +",
      "  theme_minimal() +",
      "  labs(title = 'Corrélations (Pearson)', x = NULL, y = NULL, fill = 'r')",
      sep = "\n")
  ),
  list(
    key = "aed_outliers", categorie = "Relations",
    titre = "Détection des valeurs aberrantes (IQR)",
    description = "Outliers par la règle 1.5×IQR pour chaque variable numérique + boxplots.",
    code = paste(
      "# ── Outliers (règle 1.5 × IQR) ──",
      "nums <- names(donnees)[sapply(donnees, is.numeric)]",
      "resultat <- do.call(rbind, lapply(nums, function(col) {",
      "  x <- donnees[[col]][!is.na(donnees[[col]])]",
      "  q <- quantile(x, c(.25, .75))",
      "  iqr <- q[2] - q[1]",
      "  seuil_bas <- q[1] - 1.5 * iqr",
      "  seuil_haut <- q[2] + 1.5 * iqr",
      "  data.frame(variable = col,",
      "             n_outliers = sum(x < seuil_bas | x > seuil_haut),",
      "             pct = round(100 * mean(x < seuil_bas | x > seuil_haut), 1))",
      "}))",
      "",
      "# Boxplots",
      "donnees_long <- tidyr::pivot_longer(donnees[nums], everything())",
      "resultat_graphique <- ggplot(donnees_long, aes(x = name, y = value)) +",
      "  geom_boxplot(fill = '#087f74', alpha = .6) +",
      "  theme_minimal() + labs(x = NULL, y = 'Valeur')",
      sep = "\n")
  ),
  list(
    key = "aed_croise", categorie = "Relations",
    titre = "Tableau croisé (deux variables)",
    description = "Effectifs croisés avec pourcentages en ligne — remplacez les noms de colonnes.",
    code = paste(
      "# ── Tableau croisé ──",
      "# Remplacez 'sexe' et 'age_groupe' par vos colonnes",
      "resultat <- table(donnees$sexe, donnees$age_groupe)",
      "",
      "# En pourcentages par ligne",
      "resultat_pct <- round(100 * prop.table(resultat, margin = 1), 1)",
      "resultat_pct",
      sep = "\n")
  ),
  list(
    key = "aed_temporel", categorie = "Séries temporelles",
    titre = "Évolution temporelle mensuelle",
    description = "Agrégation par mois d'une variable avec graphique d'évolution.",
    code = paste(
      "# ── Évolution mensuelle ──",
      "# Remplacez 'date' et 'cas_confirmes' par vos colonnes",
      "resultat <- donnees |>",
      "  mutate(mois = floor_date(date, 'month')) |>",
      "  group_by(mois) |>",
      "  summarise(total = sum(cas_confirmes, na.rm = TRUE))",
      "",
      "resultat_graphique <- ggplot(resultat, aes(x = mois, y = total)) +",
      "  geom_line(linewidth = 1, color = '#087f74') +",
      "  geom_point(color = '#d7301f') +",
      "  theme_minimal() +",
      "  labs(title = 'Évolution mensuelle', x = NULL, y = 'Cas confirmés')",
      sep = "\n")
  ),
  list(
    key = "aed_top", categorie = "Relations",
    titre = "Top N par groupe",
    description = "Les N premières entités selon une mesure (ex : top districts par cas).",
    code = paste(
      "# ── Top 10 par groupe ──",
      "# Remplacez 'district_nom' et 'cas_confirmes'",
      "resultat <- donnees |>",
      "  group_by(district_nom) |>",
      "  summarise(total = sum(cas_confirmes, na.rm = TRUE)) |>",
      "  arrange(desc(total)) |>",
      "  head(10)",
      "",
      "resultat_graphique <- resultat |>",
      "  ggplot(aes(x = total, y = reorder(district_nom, total))) +",
      "  geom_col(fill = '#087f74') +",
      "  theme_minimal() +",
      "  labs(title = 'Top 10 districts', x = 'Cas confirmés', y = NULL)",
      sep = "\n")
  ),
  list(
    key = "aed_export", categorie = "Export",
    titre = "Export des résultats",
    description = "Exporter un data frame en CSV (dossier téléchargements du navigateur).",
    code = paste(
      "# ── Export CSV ──",
      "# Remplacez 'mon_resultat' par votre data frame",
      "write.csv(resultat, 'resultat_aed.csv', row.names = FALSE)",
      "cat('Fichier exporté — utilisez « Télécharger résultat » dans la barre d outils.\\n')",
      sep = "\n")
  )
)
