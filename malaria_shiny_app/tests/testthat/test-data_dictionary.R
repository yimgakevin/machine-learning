# =============================================================================
# tests/testthat/test-data_dictionary.R
# Tests unitaires pour R/data_dictionary.R
# =============================================================================

# ── nettoyer_nom_colonne ──────────────────────────────────────────────────────

test_that("nettoyer_nom_colonne met tout en minuscules", {
  expect_equal(nettoyer_nom_colonne("CasPaludisme"), "caspaludisme")
  expect_equal(nettoyer_nom_colonne("DISTRICT_ID"),  "district_id")
})

test_that("nettoyer_nom_colonne remplace espaces et ponctuation par _", {
  expect_equal(nettoyer_nom_colonne("cas confirmes"), "cas_confirmes")
  expect_equal(nettoyer_nom_colonne("cas.confirmes"), "cas_confirmes")
  expect_equal(nettoyer_nom_colonne("cas-confirmes"), "cas_confirmes")
})

test_that("nettoyer_nom_colonne élimine les underscores multiples et en bord", {
  expect_equal(nettoyer_nom_colonne("_cas__confirmes_"), "cas_confirmes")
  expect_equal(nettoyer_nom_colonne("  cas  "),           "cas")
})

test_that("nettoyer_nom_colonne supprime les accents", {
  res <- nettoyer_nom_colonne("cas_confirmés")
  # Le résultat ne doit pas contenir é, è, ê, etc.
  expect_false(grepl("[éèêëàâùûîï]", res))
})

# ── normaliser_noms_colonnes ──────────────────────────────────────────────────

test_that("normaliser_noms_colonnes renomme les synonymes DHIS2 courants", {
  df_terrain <- data.frame(
    confirmed_cases = 10,       # synonyme DHIS2 de cas_confirmes
    districtid      = "DIST_1", # synonyme de district_id
    date            = "2024-01-01",
    stringsAsFactors = FALSE
  )
  df_norm <- normaliser_noms_colonnes(df_terrain)
  noms    <- names(df_norm)

  expect_true("cas_confirmes" %in% noms)
  expect_true("district_id"   %in% noms)
})

test_that("normaliser_noms_colonnes ne touche pas les noms déjà standards", {
  df <- data.frame(
    cas_confirmes = 10,
    district_id   = "DIST_1",
    stringsAsFactors = FALSE
  )
  df_norm <- normaliser_noms_colonnes(df)
  expect_equal(names(df_norm), names(df))
})

test_that("normaliser_noms_colonnes laisse les colonnes inconnues intactes", {
  df <- data.frame(
    ma_colonne_custom = 42,
    stringsAsFactors  = FALSE
  )
  df_norm <- normaliser_noms_colonnes(df)
  expect_equal(names(df_norm), "ma_colonne_custom")
})

test_that("normaliser_noms_colonnes préserve les données", {
  df <- data.frame(confirmed = c(10, 20, 30), stringsAsFactors = FALSE)
  df_norm <- normaliser_noms_colonnes(df)
  expect_equal(df_norm[[1]], c(10, 20, 30))
})

test_that("normaliser_noms_colonnes gère les variantes de latitude/longitude", {
  df <- data.frame(lat = 5.5, long = -10.0, stringsAsFactors = FALSE)
  df_norm <- normaliser_noms_colonnes(df)
  expect_true("latitude"  %in% names(df_norm))
  expect_true("longitude" %in% names(df_norm))
})

# ── detecter_type_donnees ─────────────────────────────────────────────────────

test_that("detecter_type_donnees identifie les données cas paludisme", {
  df  <- data.frame(confirmed = 10, district = "X", stringsAsFactors = FALSE)
  res <- detecter_type_donnees(df)
  expect_equal(res$type_detecte, "cas_paludisme")
})

test_that("detecter_type_donnees identifie les données climatiques", {
  df  <- data.frame(rainfall = 50, temperature = 28, stringsAsFactors = FALSE)
  res <- detecter_type_donnees(df)
  expect_equal(res$type_detecte, "climat")
})

test_that("detecter_type_donnees identifie les données MII (moustiquaires)", {
  df  <- data.frame(hml12 = 1, mosquito_net = 1, stringsAsFactors = FALSE)
  res <- detecter_type_donnees(df)
  expect_equal(res$type_detecte, "mii")
})

test_that("detecter_type_donnees retourne 'inconnu' pour données ambiguës", {
  df  <- data.frame(col_inconnue = 1, autre_col = 2, stringsAsFactors = FALSE)
  res <- detecter_type_donnees(df)
  expect_equal(res$type_detecte, "inconnu")
})

test_that("detecter_type_donnees retourne les bonnes métriques de reconnaissance", {
  # Un df avec des colonnes standard connues
  df <- data.frame(
    cas_confirmes = 10,
    district_id   = "X",
    ma_colonne    = 99,
    stringsAsFactors = FALSE
  )
  res <- detecter_type_donnees(df)
  expect_true(res$n_colonnes   == 3)
  expect_true(res$n_reconnues  >= 2)  # cas_confirmes + district_id reconnus
  expect_type(res$taux_reconnaissance, "double")
  expect_true(res$taux_reconnaissance >= 0 & res$taux_reconnaissance <= 100)
})

# ── generer_rapport_mapping ───────────────────────────────────────────────────

test_that("generer_rapport_mapping retourne un data.frame avec 5 colonnes", {
  df_orig <- data.frame(confirmed_cases = 10, lat = 5.5, stringsAsFactors = FALSE)
  df_norm <- normaliser_noms_colonnes(df_orig)
  rapport <- generer_rapport_mapping(df_orig, df_norm)

  expect_s3_class(rapport, "data.frame")
  expect_true("colonne_originale"    %in% names(rapport))
  expect_true("colonne_standardisee" %in% names(rapport))
  expect_true("a_ete_reconnue"       %in% names(rapport))
  expect_true("description"          %in% names(rapport))
  expect_true("source"               %in% names(rapport))
})

test_that("generer_rapport_mapping a une ligne par colonne", {
  df_orig <- data.frame(confirmed_cases = 10, lat = 5.5, foo = "bar",
                        stringsAsFactors = FALSE)
  df_norm <- normaliser_noms_colonnes(df_orig)
  rapport <- generer_rapport_mapping(df_orig, df_norm)
  expect_equal(nrow(rapport), ncol(df_orig))
})

test_that("generer_rapport_mapping marque correctement les colonnes reconnues", {
  df_orig <- data.frame(confirmed_cases = 10, stringsAsFactors = FALSE)
  df_norm <- normaliser_noms_colonnes(df_orig)
  rapport <- generer_rapport_mapping(df_orig, df_norm)

  # "confirmed_cases" est un synonyme DHIS2 de cas_confirmes → reconnu
  expect_true(rapport$a_ete_reconnue[rapport$colonne_originale == "confirmed_cases"])
})

# ── get_malaria_data_dictionary ───────────────────────────────────────────────

test_that("get_malaria_data_dictionary retourne une liste non vide", {
  dict <- get_malaria_data_dictionary()
  expect_type(dict, "list")
  expect_gt(length(dict), 0)
})

test_that("chaque entrée du dictionnaire contient standard et synonyms", {
  dict <- get_malaria_data_dictionary()
  for (var in names(dict)) {
    entry <- dict[[var]]
    expect_true("standard"  %in% names(entry), label = paste(var, ": standard manquant"))
    expect_true("synonyms"  %in% names(entry), label = paste(var, ": synonyms manquant"))
    expect_true(length(entry$synonyms) > 0,    label = paste(var, ": synonyms vide"))
  }
})

test_that("les variables clés sont présentes dans le dictionnaire", {
  dict  <- get_malaria_data_dictionary()
  noms  <- names(dict)
  cles  <- c("district_id", "cas_confirmes", "cas_testes", "deces", "date")
  for (cle in cles) {
    expect_true(cle %in% noms, label = paste("Clé manquante :", cle))
  }
})
