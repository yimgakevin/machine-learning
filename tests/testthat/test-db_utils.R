# =============================================================================
# tests/testthat/test-db_utils.R
# Tests unitaires complets pour R/db_utils.R
# =============================================================================

# ── Connexion ─────────────────────────────────────────────────────────────────

test_that("open_db crée une connexion valide", {
  con <- open_db(path = ":memory:")
  expect_true(DBI::dbIsValid(con))
  close_db(con)
})

test_that("close_db invalide proprement la connexion", {
  con <- open_db(path = ":memory:")
  close_db(con)
  expect_false(DBI::dbIsValid(con))
})

test_that("close_db libère réellement une base fichier", {
  # Après dbDisconnect(shutdown = TRUE), une base ayant reçu du DDL restait
  # verrouillée par le processus jusqu'au ramasse-miettes (duckdb 1.5.1,
  # 2026-12-19) : réouverture immédiate impossible, WAL non rejoué.
  d <- tempfile("fermeture"); dir.create(d)
  chemin <- file.path(d, "base.duckdb")
  con <- open_db(path = chemin)
  initialize_schema(con)
  inserer_cas(con, make_cas_df(n_days = 3, n_districts = 1), source = "test_fermeture")
  close_db(con)

  wal <- paste0(chemin, ".wal")
  expect_false(file.exists(wal) && file.size(wal) > 0)
  con2 <- DBI::dbConnect(duckdb::duckdb(),
                         dbdir = normalizePath(chemin, winslash = "/"),
                         read_only = TRUE)
  expect_equal(DBI::dbGetQuery(con2, "SELECT count(*) AS n FROM cas_paludisme")$n, 3L)
  DBI::dbDisconnect(con2, shutdown = TRUE)
})

# ── initialize_schema ─────────────────────────────────────────────────────────

test_that("initialize_schema crée les 6 tables attendues", {
  con    <- open_db(path = ":memory:")
  initialize_schema(con)
  tables <- DBI::dbListTables(con)

  attendues <- c("cas_paludisme", "ref_districts", "donnees_climat",
                 "interventions", "audit_log", "alertes")
  for (t in attendues) {
    expect_true(t %in% tables, label = paste("Table manquante :", t))
  }
  close_db(con)
})

test_that("initialize_schema est idempotent (double appel sans erreur)", {
  con <- open_db(path = ":memory:")
  initialize_schema(con)
  # Deuxième appel — ne doit pas lever d'erreur (IF NOT EXISTS attendu)
  expect_no_error(initialize_schema(con))
  close_db(con)
})

test_that("cas_paludisme contient les colonnes essentielles", {
  con <- open_db(path = ":memory:")
  initialize_schema(con)
  cols <- DBI::dbListFields(con, "cas_paludisme")

  for (col in c("date", "district_id", "cas_confirmes", "cas_testes", "deces", "tpr")) {
    expect_true(col %in% cols, label = paste("Colonne manquante :", col))
  }
  close_db(con)
})

# ── inserer_cas ───────────────────────────────────────────────────────────────

test_that("inserer_cas insère et retourne le bon compte", {
  con <- make_test_con()
  df  <- make_cas_df(n_days = 5, n_districts = 1)

  n <- inserer_cas(con, df, source = "test")
  expect_equal(n, 5L)

  result <- DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM cas_paludisme")
  expect_equal(result$n, 5L)
  close_db(con)
})

test_that("inserer_cas calcule le TPR automatiquement si absent", {
  con <- make_test_con()
  df  <- tibble::tibble(
    date         = as.Date("2024-01-01"),
    district_id  = "DIST_1",
    district_nom = "District 1",
    cas_confirmes = 25L,
    cas_testes    = 100L,
    deces         = 0L,
    guerisons     = 25L
    # tpr volontairement absent
  )
  inserer_cas(con, df, source = "test")
  res <- DBI::dbGetQuery(con, "SELECT tpr FROM cas_paludisme")
  expect_equal(round(res$tpr[1], 2), 0.25)
  close_db(con)
})

test_that("inserer_cas refuse un df sans colonnes obligatoires", {
  con <- make_test_con()
  df_incomplet <- data.frame(district_id = "X", stringsAsFactors = FALSE)
  expect_error(inserer_cas(con, df_incomplet))
  close_db(con)
})

test_that("inserer_cas accepte un df vide sans erreur et retourne 0", {
  con <- make_test_con()
  n   <- inserer_cas(con, tibble::tibble(), source = "test")
  expect_equal(n, 0L)
  close_db(con)
})

# ── requeter_cas ──────────────────────────────────────────────────────────────

test_that("requeter_cas filtre correctement par date", {
  x   <- make_test_con_with_data(n_days = 31, n_districts = 1,
                                  date_max = as.Date("2024-01-31"))
  con <- x$con

  res <- requeter_cas(con,
                      date_debut = as.Date("2024-01-15"),
                      date_fin   = as.Date("2024-01-31"))
  expect_equal(nrow(res), 17L)
  expect_true(all(res$date >= as.Date("2024-01-15")))
  expect_true(all(res$date <= as.Date("2024-01-31")))
  close_db(con)
})

test_that("requeter_cas filtre correctement par district", {
  x   <- make_test_con_with_data(n_days = 10, n_districts = 3,
                                  date_max = as.Date("2024-01-10"))
  con <- x$con

  res <- requeter_cas(con,
                      date_debut = as.Date("2024-01-01"),
                      date_fin   = as.Date("2024-01-10"),
                      districts  = "DIST_1")
  expect_true(nrow(res) > 0)
  expect_true(all(res$district_id == "DIST_1"))
  close_db(con)
})

test_that("requeter_cas retourne 0 ligne sur plage hors données", {
  x   <- make_test_con_with_data(n_days = 5,
                                  date_max = as.Date("2024-01-05"))
  con <- x$con

  res <- requeter_cas(con,
                      date_debut = as.Date("2025-01-01"),
                      date_fin   = as.Date("2025-01-31"))
  expect_equal(nrow(res), 0L)
  close_db(con)
})

test_that("requeter_cas retourne toutes les lignes sur large plage", {
  x   <- make_test_con_with_data(n_days = 10, n_districts = 2,
                                  date_max = as.Date("2024-01-10"))
  con <- x$con

  res <- requeter_cas(con,
                      date_debut = as.Date("2024-01-01"),
                      date_fin   = as.Date("2024-01-10"))
  expect_equal(nrow(res), 20L)  # 10 jours × 2 districts
  close_db(con)
})

# ── log_audit ─────────────────────────────────────────────────────────────────
# Aucun historique persistant en base (décision du 2026-12-12) : l'audit reste
# dans le journal serveur, la table audit_log demeure vide.

test_that("log_audit ne persiste rien en base", {
  con <- make_test_con()
  res <- log_audit(con, "IMPORT", "cas_paludisme", "Import test", "user_test")

  expect_null(res)
  expect_equal(nrow(DBI::dbGetQuery(con, "SELECT * FROM audit_log")), 0L)
  close_db(con)
})

test_that("log_audit tolère une connexion absente ou fermée", {
  expect_null(log_audit(NULL, "LOGIN"))
  con <- open_db(path = ":memory:")
  close_db(con)
  expect_null(log_audit(con, "LOGIN"))
})

# ── Intégrité des données ──────────────────────────────────────────────────────

test_that("requeter_cas renvoie les colonnes attendues", {
  x   <- make_test_con_with_data(n_days = 3, n_districts = 1,
                                  date_max = as.Date("2024-01-03"))
  con <- x$con

  res  <- requeter_cas(con,
                       date_debut = as.Date("2024-01-01"),
                       date_fin   = as.Date("2024-01-03"))
  cols <- names(res)
  for (col in c("date", "district_id", "cas_confirmes", "cas_testes", "deces", "tpr")) {
    expect_true(col %in% cols, label = paste("Colonne manquante :", col))
  }
  close_db(con)
})

test_that("tpr calculé est bien entre 0 et 1 après insertion", {
  x   <- make_test_con_with_data(n_days = 20, n_districts = 2,
                                  date_max = as.Date("2024-01-20"))
  con <- x$con

  res <- requeter_cas(con,
                      date_debut = as.Date("2024-01-01"),
                      date_fin   = as.Date("2024-01-20"))
  expect_true(all(res$tpr >= 0 & res$tpr <= 1, na.rm = TRUE))
  close_db(con)
})
