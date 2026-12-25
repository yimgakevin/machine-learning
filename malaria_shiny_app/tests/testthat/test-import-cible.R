# =============================================================================
# tests/testthat/test-import-cible.R
# Preparation des donnees d'import vers le schema DuckDB des tables cibles.
# Couvre le bug historique : auto_map renommait district_nom en
# district_sanitaire, rendant tout import agrege impossible (gate district_nom).
# =============================================================================

test_that("normaliser_noms_colonnes preserve district_nom et district_id", {
  df <- data.frame(
    date = "2025-01-15",
    district = "District Alpha",
    district_id = "DIST_001",
    confirmed_cases = 45,
    tested_cases = 180,
    deaths = 1,
    stringsAsFactors = FALSE
  )
  noms <- names(normaliser_noms_colonnes(df))
  expect_true(all(c("date", "district_nom", "district_id", "cas_confirmes",
                    "cas_testes", "deces") %in% noms))
  # Normalisation idempotente
  expect_equal(names(normaliser_noms_colonnes(normaliser_noms_colonnes(df))),
               noms)
  # districtid (DHIS2) -> district_id, jamais district_nom
  df2 <- data.frame(districtid = "D1", confirmed = 3, stringsAsFactors = FALSE)
  expect_true("district_id" %in% names(normaliser_noms_colonnes(df2)))
})

test_that("preparer_import_cible cas_paludisme : alias DHIS2, dates, nombres", {
  df <- data.frame(
    dates = "202501",
    district = "District Alpha",
    confirmed_cases = "45",
    tested = "1 200",
    deaths = 2,
    stringsAsFactors = FALSE
  )
  out <- preparer_import_cible(normaliser_noms_colonnes(df), "cas_paludisme")
  expect_equal(as.character(out$date[1]), "2025-01-01")
  expect_equal(out$district_nom[1], "District Alpha")
  expect_true(grepl("^DIST_", out$district_id[1]))
  expect_equal(out$cas_confirmes[1], 45L)
  expect_equal(out$cas_testes[1], 1200L)
  expect_equal(out$deces[1], 2L)
  # Meme nom -> meme district_id (deterministe, independant de l'ordre)
  df_autre_ordre <- data.frame(
    date = c("2025-02-01", "2025-02-01"),
    district = c("District Beta", "District Alpha"),
    cas_confirmes = c(1, 2),
    stringsAsFactors = FALSE
  )
  out2 <- preparer_import_cible(df_autre_ordre, "cas_paludisme")
  expect_equal(out2$district_id[out2$district_nom == "District Alpha"],
               out$district_id[1])
})

test_that("preparer_import_cible cas_paludisme ecarte les lignes sans date", {
  df <- data.frame(
    date = c("2025-01-15", NA, "pas une date"),
    district = c("D1", "D1", "D2"),
    cas_confirmes = c(1, 2, 3),
    stringsAsFactors = FALSE
  )
  out <- preparer_import_cible(df, "cas_paludisme")
  expect_equal(nrow(out), 1L)
  expect_error(preparer_import_cible(data.frame(x = 1), "cas_paludisme"),
               "requises")
})

test_that("preparer_import_cible donnees_climat mappe le schema de la table", {
  # Apres auto_map, temperature/precipitations ont ete renommes par le
  # dictionnaire (temperature_axillaire_c, pluviometrie_annuelle_mm) : la
  # preparation cible doit les ramener vers le schema donnees_climat.
  df <- normaliser_noms_colonnes(data.frame(
    date = "2025-01-15", district_id = "DIST_001",
    precipitations_mm = 85.2, temperature_moy_c = 27.1,
    temperature_min_c = 21.3, temperature_max_c = 33.0,
    humidite_pct = 72.5, ndvi = 0.54
  ))
  out <- preparer_import_cible(df, "donnees_climat")
  expect_true(all(c("id", "date", "district_id", "precipitations_mm",
                    "temperature_moy_c", "temperature_min_c",
                    "temperature_max_c", "humidite_pct", "ndvi") %in%
                    names(out)))
  expect_equal(out$precipitations_mm[1], 85.2)
  expect_equal(out$temperature_moy_c[1], 27.1)
  expect_true(grepl("^CLIM_", out$id[1]))
})

test_that("preparer_import_cible climate resout district et periodes partielles", {
  df <- data.frame(period = "202501", district = "District Alpha",
                   rainfall = "120,5", temp = 26.4, humidity = 78,
                   stringsAsFactors = FALSE)
  out <- preparer_import_cible(df, "donnees_climat")
  expect_equal(as.character(out$date[1]), "2025-01-01")
  expect_equal(out$precipitations_mm[1], 120.5)
  expect_equal(out$district_id[1], "DIST_DISTRICT_ALPHA")
})

test_that("preparer_import_cible ref_districts et autres tables", {
  ref <- preparer_import_cible(data.frame(
    district_id = "DIST_001", district = "District Exemple",
    region = "Nord", lat = 5.364, long = 10.324,
    population = "250000", superficie = 3500
  ), "ref_districts")
  expect_equal(names(ref), c("district_id", "district_nom", "region_nom",
                             "latitude", "longitude", "population_totale",
                             "superficie_km2"))
  expect_equal(ref$population_totale[1], 250000L)

  inter <- preparer_import_cible(data.frame(
    date = "2024-02-01", district_id = "DIST_001", type = "MII",
    coverage = "85%"
  ), "interventions")
  expect_true(all(c("id", "date_debut", "district_id", "type_intervention",
                    "couverture_pct") %in% names(inter)))
  expect_equal(inter$couverture_pct[1], 85)

  alerte <- preparer_import_cible(data.frame(
    date = "2024-02-01", district_id = "DIST_001", level = "eleve", cas = 12
  ), "alertes")
  expect_true(all(c("id", "date_detection", "district_id", "niveau",
                    "cas_semaine", "statut") %in% names(alerte)))
  expect_equal(alerte$statut[1], "active")
  expect_error(preparer_import_cible(data.frame(foo = 1), "alertes"),
               "requises")
  expect_error(preparer_import_cible(data.frame(foo = 1), "inconnue"),
               "invalide")
})

test_that("preparer_import_cible ecarte les lignes invalides (NOT NULL)", {
  # Interventions : date_debut / district_id / type_intervention obligatoires
  inter <- data.frame(
    date_debut = c("2024-02-01", NA, "pas une date", "2024-03-01"),
    district_id = c("D1", "D1", "D1", NA),
    type = c("MII", "MII", "MII", "IRS"),
    stringsAsFactors = FALSE
  )
  out <- preparer_import_cible(inter, "interventions")
  expect_equal(nrow(out), 1L)
  expect_equal(out$type_intervention[1], "MII")

  # Climat : date + district obligatoires, periode partielle et noms FR
  clim <- data.frame(
    period = c("202501", NA, "202502"),
    district = c("D1", "D1", ""),
    rainfall = c("10,5", 20, 30),
    stringsAsFactors = FALSE
  )
  out_clim <- preparer_import_cible(clim, "donnees_climat")
  expect_equal(nrow(out_clim), 1L)
  expect_equal(out_clim$precipitations_mm[1], 10.5)

  # Alertes : lignes sans niveau ecartees, statut par defaut conserve
  alerte <- data.frame(
    date_detection = c("2024-02-01", "2024-02-02"),
    district_id = "D1",
    niveau = c("eleve", ""),
    stringsAsFactors = FALSE
  )
  out_al <- preparer_import_cible(alerte, "alertes")
  expect_equal(nrow(out_al), 1L)
  expect_equal(out_al$statut[1], "active")

  expect_error(
    preparer_import_cible(data.frame(date = NA, district_id = "D1"),
                          "donnees_climat"),
    "aucune date valide"
  )
  expect_error(
    preparer_import_cible(data.frame(date = "2024-02-01", district_id = "D1",
                                     niveau = ""), "alertes"),
    "Aucune ligne valide"
  )
})

test_that("preparer_import_cible ref_districts deduplique et resout district_id", {
  ref <- data.frame(
    district_id = c("D1", "D1", "D2", "D2"),
    district = c("Alpha", "Alpha", "Beta", ""),
    stringsAsFactors = FALSE
  )
  out <- preparer_import_cible(ref, "ref_districts")
  expect_equal(nrow(out), 2L)
  expect_equal(out$district_id, c("D1", "D2"))

  ref2 <- data.frame(district = c("Alpha", "Beta"), stringsAsFactors = FALSE)
  out2 <- preparer_import_cible(ref2, "ref_districts")
  expect_equal(out2$district_id, c("DIST_ALPHA", "DIST_BETA"))
})

test_that("les tables preparees s'inserent dans le schema DuckDB", {
  skip_if_not_installed("duckdb")
  con <- DBI::dbConnect(duckdb::duckdb(), tempfile(fileext = ".duckdb"))
  on.exit(DBI::dbDisconnect(con, shutdown = TRUE), add = TRUE)
  initialize_schema(con)

  climat <- preparer_import_cible(data.frame(
    date = "2025-01-15", district_id = "DIST_001",
    precipitations_mm = 85.2, temperature_moy_c = 27.1,
    temperature_min_c = 21.3, temperature_max_c = 33,
    humidite_pct = 72.5, ndvi = 0.54
  ), "donnees_climat", con)
  DBI::dbWriteTable(con, "donnees_climat", climat, append = TRUE,
                    row.names = FALSE)

  ref <- preparer_import_cible(data.frame(
    district = "District Alpha", region = "Nord", lat = 5.1, long = 10.2,
    population = "200000"
  ), "ref_districts", con)
  DBI::dbWriteTable(con, "ref_districts", ref, append = TRUE,
                    row.names = FALSE)

  inter <- preparer_import_cible(data.frame(
    date_debut = "2024-02-01", date_fin = NA, district_id = "DIST_001",
    type = "MII", coverage = "85%"
  ), "interventions", con)
  DBI::dbWriteTable(con, "interventions", inter, append = TRUE,
                    row.names = FALSE)

  alerte <- preparer_import_cible(data.frame(
    date = "2024-02-01", district_id = "DIST_001", level = "eleve",
    cas = 12, date_resolution = NA
  ), "alertes", con)
  DBI::dbWriteTable(con, "alertes", alerte, append = TRUE, row.names = FALSE)

  compter <- function(t) {
    DBI::dbGetQuery(con, paste("SELECT COUNT(*) AS n FROM", t))$n
  }
  expect_equal(compter("donnees_climat"), 1L)
  expect_equal(compter("ref_districts"), 1L)
  expect_equal(compter("interventions"), 1L)
  expect_equal(compter("alertes"), 1L)
})
