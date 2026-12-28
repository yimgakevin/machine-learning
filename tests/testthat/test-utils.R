# =============================================================================
# tests/testthat/test-utils.R
# Tests unitaires complets pour R/utils.R
# =============================================================================

# ── %||% ─────────────────────────────────────────────────────────────────────

test_that("%||% retourne la valeur de droite si gauche est NULL", {
  expect_equal(NULL %||% "default", "default")
  expect_equal(NULL %||% 42L,       42L)
  expect_equal(NULL %||% NULL,      NULL)
})

test_that("%||% retourne la valeur de gauche si non-NULL", {
  expect_equal("value" %||% "default", "value")
  expect_equal(0       %||% 10,        0)       # 0 n'est pas NULL
  expect_equal(FALSE   %||% TRUE,      FALSE)   # FALSE n'est pas NULL
  expect_equal(NA      %||% "fallback", NA)      # NA n'est pas NULL
})

# ── fmt_nombre ────────────────────────────────────────────────────────────────

test_that("fmt_nombre formate les entiers avec séparateurs", {
  expect_equal(fmt_nombre(1000),    "1,000")
  expect_equal(fmt_nombre(1000000), "1,000,000")
  expect_equal(fmt_nombre(0),       "0")
})

test_that("fmt_nombre gère NA et NULL", {
  expect_equal(fmt_nombre(NA),   "N/A")
  expect_equal(fmt_nombre(NULL), "N/A")
})

test_that("fmt_nombre ajoute le suffixe", {
  expect_equal(fmt_nombre(500, suffix = " cas"), "500 cas")
})

# ── fmt_pourcent ──────────────────────────────────────────────────────────────

test_that("fmt_pourcent convertit correctement", {
  expect_equal(fmt_pourcent(0.25),            "25%")
  expect_equal(fmt_pourcent(0.1234, digits = 2), "12.34%")
  expect_equal(fmt_pourcent(1.0),             "100%")
  expect_equal(fmt_pourcent(0),               "0%")
})

test_that("fmt_pourcent gère NA et NULL", {
  expect_equal(fmt_pourcent(NA),   "N/A")
  expect_equal(fmt_pourcent(NULL), "N/A")
})

# Vert « faible » = #1C9950 depuis l'audit WCAG (8d3f0c2), ex #27ae60.

test_that("couleur_tpr retourne la bonne couleur selon les seuils OMS", {
  expect_equal(couleur_tpr(0.03),  "#1C9950")  # < 5% : vert
  expect_equal(couleur_tpr(0.05),  "#1C9950")  # = 5% : vert (limite basse)
  expect_equal(couleur_tpr(0.10),  "#f1c40f")  # 5–15% : jaune
  expect_equal(couleur_tpr(0.20),  "#e67e22")  # 15–30% : orange
  expect_equal(couleur_tpr(0.40),  "#c0392b")  # > 30% : rouge
})

test_that("couleur_tpr gère NA", {
  expect_equal(couleur_tpr(NA), "#95a5a6")
})

# ── couleur_risque ────────────────────────────────────────────────────────────

test_that("couleur_risque retourne la bonne couleur par niveau", {
  expect_equal(couleur_risque("critique"), "#c0392b")
  expect_equal(couleur_risque("élevé"),    "#e67e22")
  expect_equal(couleur_risque("modéré"),   "#3498db")
  expect_equal(couleur_risque("faible"),   "#1C9950")
})

test_that("couleur_risque insensible à la casse", {
  expect_equal(couleur_risque("CRITIQUE"), "#c0392b")
  expect_equal(couleur_risque("Élevé"),    "#e67e22")
})

test_that("couleur_risque retourne gris pour niveau inconnu", {
  expect_equal(couleur_risque("inconnu"),  "#95a5a6")
  expect_equal(couleur_risque(""),         "#95a5a6")
})

# ── calculer_tendance_recente ─────────────────────────────────────────────────

test_that("calculer_tendance_recente retourne N/A sur df vide", {
  res <- calculer_tendance_recente(NULL)
  expect_equal(res$label,    "N/A")
  expect_true(is.na(res$variation))

  res2 <- calculer_tendance_recente(data.frame())
  expect_equal(res2$label, "N/A")
})

test_that("calculer_tendance_recente détecte une hausse > 20%", {
  df  <- make_cas_tendance(variation_pct = 50)  # +50%
  res <- calculer_tendance_recente(df)
  expect_match(res$label, "hausse", ignore.case = TRUE)
  expect_gt(res$variation, 20)
  expect_equal(res$couleur, "#c0392b")
})

test_that("calculer_tendance_recente détecte une baisse > 20%", {
  df  <- make_cas_tendance(variation_pct = -50)  # -50%
  res <- calculer_tendance_recente(df)
  expect_match(res$label, "baisse", ignore.case = TRUE)
  expect_lt(res$variation, -20)
  expect_equal(res$couleur, "#1C9950")
})

test_that("calculer_tendance_recente détecte la stabilité (±20%)", {
  # variation_pct = 0 → cas_recents = 10/jour
  # La fonction compare 8 jours récents (× 10 = 80) vs 7 jours précédents (× 10 = 70)
  # variation = (80 - 70) / 70 × 100 = +14.3% → stable (< 20%)
  df  <- make_cas_tendance(variation_pct = 0)
  res <- calculer_tendance_recente(df)
  expect_match(res$label, "Stable", fixed = TRUE)
  expect_equal(res$couleur, "#7f8c8d")
})

test_that("calculer_tendance_recente gère une période précédente vide", {
  # Données sur seulement les 7 derniers jours → pas de précédent
  df <- data.frame(
    date         = seq(as.Date("2024-01-25"), as.Date("2024-01-31"), by = "day"),
    district_id  = "DIST_1",
    cas_confirmes = 10,
    stringsAsFactors = FALSE
  )
  res <- calculer_tendance_recente(df)
  expect_equal(res$label, "Nouvelle donnée")
  expect_true(is.na(res$variation))
})

# ── agreger_donnees ───────────────────────────────────────────────────────────

test_that("agreger_donnees retourne tibble vide sur df NULL/vide", {
  expect_equal(nrow(agreger_donnees(NULL)),              0)
  expect_equal(nrow(agreger_donnees(tibble::tibble())),  0)
})

test_that("agreger_donnees granularite = 'month' regroupe par mois", {
  df  <- make_cas_df(n_days = 60, n_districts = 2,
                     date_max = as.Date("2024-02-29"))
  agg <- agreger_donnees(df, granularite = "month")

  expect_true("periode" %in% names(agg))
  # Doit donner 2 mois : 2024-01 et 2024-02
  expect_equal(nrow(agg), 2)
  expect_true("2024-01" %in% agg$periode)
})

test_that("agreger_donnees granularite = 'day' conserve chaque jour", {
  df  <- make_cas_df(n_days = 7, n_districts = 1,
                     date_max = as.Date("2024-01-07"))
  agg <- agreger_donnees(df, granularite = "day")
  expect_equal(nrow(agg), 7)
})

test_that("agreger_donnees granularite = 'year' regroupe par année", {
  df  <- make_cas_df(n_days = 31, n_districts = 1,
                     date_max = as.Date("2024-01-31"))
  agg <- agreger_donnees(df, granularite = "year")
  expect_equal(nrow(agg), 1)
  expect_equal(agg$periode[1], "2024")
})

test_that("agreger_donnees somme correctement les cas", {
  # Dataset simple : 3 jours, 1 district, 10 cas/jour
  df <- tibble::tibble(
    date         = as.Date(c("2024-01-01", "2024-01-02", "2024-01-03")),
    district_id  = "DIST_1",
    cas_confirmes = 10L,
    cas_testes    = 50L,
    deces         = 0L,
    guerisons     = 10L,
    tpr           = 0.2
  )
  agg <- agreger_donnees(df, granularite = "month")
  expect_equal(agg$cas_confirmes, 30)
})

# ── stats_desc ────────────────────────────────────────────────────────────────

test_that("stats_desc calcule les statistiques de base", {
  s <- stats_desc(c(1, 2, 3, 4, 5))
  expect_equal(s$n,       5)
  expect_equal(s$moyenne, 3)
  expect_equal(s$mediane, 3)
  expect_equal(s$min,     1)
  expect_equal(s$max,     5)
})

test_that("stats_desc ignore les NA", {
  s <- stats_desc(c(1, NA, 3, NA, 5))
  expect_equal(s$n,       3)
  expect_equal(s$moyenne, 3)
})

test_that("stats_desc retourne des NA sur vecteur vide ou tout-NA", {
  s1 <- stats_desc(c())
  expect_equal(s1$n, 0)
  expect_true(is.na(s1$moyenne))

  s2 <- stats_desc(c(NA, NA))
  expect_equal(s2$n, 0)
})

test_that("stats_desc retourne les bons quartiles", {
  s <- stats_desc(1:100)
  # quantile() retourne un vecteur nommé ; unname() pour comparer valeurs seules
  expect_equal(unname(s$q25), 25.75)
  expect_equal(unname(s$q75), 75.25)
})

# ── test_normalite ────────────────────────────────────────────────────────────

test_that("test_normalite retourne p_value et booléen normal", {
  set.seed(8831)
  res <- test_normalite(rnorm(100))
  expect_type(res$p_value, "double")
  expect_type(res$normal,  "logical")
})

test_that("test_normalite accepte un grand échantillon sans erreur", {
  set.seed(1234)
  res <- test_normalite(rnorm(10000))
  expect_false(is.na(res$p_value))
  expect_match(res$message, "sous-échantillon")
})

test_that("test_normalite retourne NA sur échantillon trop petit", {
  res <- test_normalite(c(1, 2))
  expect_true(is.na(res$normal))
  expect_match(res$message, "trop petit")
})

test_that("test_normalite gère le vecteur vide", {
  res <- test_normalite(c())
  expect_true(is.na(res$normal))
})

# ── generer_synthese_texte ────────────────────────────────────────────────────

test_that("generer_synthese_texte retourne un message sur df vide", {
  res <- generer_synthese_texte(NULL, NULL)
  expect_match(res, "Aucune donnée", ignore.case = TRUE)

  res2 <- generer_synthese_texte(data.frame(), NULL)
  expect_match(res2, "Aucune donnée", ignore.case = TRUE)
})

test_that("generer_synthese_texte inclut les chiffres clés", {
  df <- make_cas_df(n_days = 31, n_districts = 3)
  alertes <- data.frame(district_id = c("A", "B"))

  texte <- generer_synthese_texte(df, alertes)
  expect_true(nchar(texte) > 50)
  # Doit mentionner les alertes
  expect_match(texte, "2 districts", ignore.case = TRUE)
})

test_that("generer_synthese_texte indique 'Aucun district en alerte' si 0 alertes", {
  df  <- make_cas_df(n_days = 10, n_districts = 1)
  res <- generer_synthese_texte(df, NULL)
  expect_match(res, "Aucun district en alerte")
})

# ── kpis_vides ────────────────────────────────────────────────────────────────

test_that("kpis_vides retourne NA pour tous les indicateurs (aucun zéro inventé)", {
  k <- kpis_vides()
  expect_true(is.na(k$total_cas))
  expect_true(is.na(k$tpr_moyen))
  expect_true(is.na(k$n_districts))
  expect_true(is.na(k$total_deces))
  expect_true(is.na(k$total_guerisons))
  expect_true(is.na(k$incidence_moy))
})

# ── palette_carte ─────────────────────────────────────────────────────────────

test_that("palette_carte retourne le bon nombre de couleurs", {
  p <- palette_carte(5, type = "sequential")
  expect_length(p, 5)
  expect_true(all(grepl("^#[0-9A-Fa-f]{6}$", p)))
})

test_that("palette_carte fonctionne pour les 3 types", {
  expect_no_error(palette_carte(5, type = "sequential"))
  expect_no_error(palette_carte(5, type = "diverging"))
  expect_no_error(palette_carte(5, type = "qualitative"))
})
