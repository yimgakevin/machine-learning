# Lot 2 — sécurité et traçabilité : audit persistant, garde-fous SQL,
# connecteurs HTTPS et géocodage réel avec cache.

source("../../utils.R", chdir = TRUE)
source("../../i18n.R", chdir = TRUE)
source("../../connector_guard.R", chdir = TRUE)
source("../../audit_store.R", chdir = TRUE)
source("../../geocode_client.R", chdir = TRUE)

test_that("les secrets sont rédigés avant toute journalisation", {
  texte <- paste(
    "token=abc123 password: motdepasse",
    "Authorization: Bearer eyJhbGciOiJIUzI1NiJ9",
    "https://user:secret@example.org/api?api_key=AIzaSyB3xxxxxxxxxxxxxxxxxxxxxxxx"
  )
  sortie <- nutri_redact_secrets(texte)
  expect_false(grepl("abc123", sortie, fixed = TRUE))
  expect_false(grepl("motdepasse", sortie, fixed = TRUE))
  expect_false(grepl("eyJhbGciOiJIUzI1NiJ9", sortie, fixed = TRUE))
  expect_false(grepl("secret@example", sortie, fixed = TRUE))
  expect_false(grepl("AIzaSyB3", sortie, fixed = TRUE))
  expect_match(sortie, "REDACTED")
})

test_that("les URL de connecteurs sont normalisées et forcées en HTTPS", {
  distant <- connector_normalize_url("http://dhis2.example.org/api")
  expect_equal(distant$scheme, "https")
  expect_true(distant$upgraded)
  expect_equal(distant$url, "https://dhis2.example.org/api")

  local <- connector_normalize_url("http://localhost:8080/api")
  expect_equal(local$scheme, "http")
  expect_false(local$upgraded)

  sans_schema <- connector_normalize_url("redcap.example.org/api/")
  expect_equal(sans_schema$url, "https://redcap.example.org/api")

  expect_error(connector_normalize_url("ftp://example.org/data"))
  expect_error(connector_normalize_url(""))
})

test_that("le garde-fou SQL bloque les écritures en lecture seule", {
  expect_true(sql_guard("SELECT * FROM enquete LIMIT 10", FALSE)$ok)
  expect_true(sql_guard("WITH x AS (SELECT 1) SELECT * FROM x", FALSE)$ok)
  expect_false(sql_guard("DELETE FROM enquete", FALSE)$ok)
  expect_false(sql_guard("UPDATE enquete SET age = 2", FALSE)$ok)
  expect_false(sql_guard("DROP TABLE enquete", FALSE)$ok)
  expect_false(sql_guard("SELECT 1; DROP TABLE enquete", FALSE)$ok)
  expect_false(sql_guard("WITH x AS (SELECT 1) DELETE FROM enquete", FALSE)$ok)
  expect_false(sql_guard("SELECT * INTO copie FROM enquete", FALSE)$ok)

  # Les mots-clés dans les chaînes et commentaires ne doivent pas déclencher
  # de faux positif.
  expect_true(sql_guard(
    "SELECT * FROM t WHERE commentaire = 'DROP TABLE t' -- DELETE also",
    FALSE
  )$ok)
  expect_true(sql_guard("SELECT ';' AS separateur FROM t", FALSE)$ok)
})

test_that("le garde-fou SQL exige une confirmation pour les écritures risquées", {
  g <- sql_guard("UPDATE enquete SET age = 2 WHERE id = 1", TRUE)
  expect_true(g$ok)
  expect_false(g$needs_confirm)

  expect_true(sql_guard("UPDATE enquete SET age = 2", TRUE)$needs_confirm)
  expect_true(sql_guard("DELETE FROM enquete", TRUE)$needs_confirm)
  expect_true(sql_guard("DROP TABLE enquete", TRUE)$needs_confirm)
  expect_true(sql_guard("SELECT 1; DELETE FROM enquete WHERE id = 2", TRUE)$needs_confirm)
})

test_that("le journal d'audit persistant est chaîné et vérifiable", {
  path <- tempfile(fileext = ".jsonl")
  on.exit(unlink(path), add = TRUE)

  e1 <- audit_append(
    list(timestamp = Sys.time(), action = "import", module = "Import",
         details = "Fichier: enquete.csv token=secret123"),
    path = path, user = "alice", session_id = "session-1"
  )
  e2 <- audit_append(
    list(timestamp = Sys.time(), action = "export", module = "Rapport",
         details = "Export CSV"),
    path = path, user = "alice", session_id = "session-1"
  )

  expect_equal(e1$prev_hash, "")
  expect_equal(e2$prev_hash, e1$hash)
  expect_false(identical(e1$hash, e2$hash))

  df <- audit_read(path)
  expect_equal(nrow(df), 2)
  expect_equal(df$user, c("alice", "alice"))
  expect_false(grepl("secret123", paste(readLines(path, warn = FALSE), collapse = "")))

  verif <- audit_verify(path)
  expect_true(verif$ok)
  expect_equal(verif$n, 2)
})

test_that("toute modification du journal persistant casse la chaîne", {
  path <- tempfile(fileext = ".jsonl")
  on.exit(unlink(path), add = TRUE)

  audit_append(list(timestamp = Sys.time(), action = "import",
                    module = "Import", details = "ligne originale"),
               path = path, user = "bob", session_id = "s")
  lignes <- readLines(path, warn = FALSE)
  lignes[1] <- sub("ligne originale", "ligne falsifiee", lignes[1], fixed = TRUE)
  writeLines(lignes, path)

  verif <- audit_verify(path)
  expect_false(verif$ok)
  expect_equal(verif$first_bad, 1L)
  expect_match(verif$message, "Hash invalide")
})

test_that("le géocodage réel met en cache et ne rappelle pas le service", {
  appels <- 0L
  faux_transport <- function(address, timeout, user_agent) {
    appels <<- appels + 1L
    if (grepl("Paris", address, ignore.case = TRUE)) {
      list(status = "ok", lat = 48.8566, lon = 2.3522,
           display_name = "Paris, France")
    } else {
      list(status = "not_found", lat = NA_real_, lon = NA_real_,
           display_name = NA_character_)
    }
  }

  cache <- tempfile(fileext = ".rds")
  on.exit(unlink(cache), add = TRUE)

  res <- geocode_nominatim(
    c("Paris", "Paris", "", "Adresse inconnue"),
    cache_file = cache, transport = faux_transport, pause = 0
  )

  expect_equal(nrow(res), 4)
  expect_equal(appels, 2L)
  expect_equal(res$status, c("ok", "ok", "empty", "not_found"))
  expect_equal(res$lat[1], 48.8566)
  expect_false(res$from_cache[1])

  res2 <- geocode_nominatim("Paris", cache_file = cache,
                            transport = faux_transport, pause = 0)
  expect_equal(appels, 2L)
  expect_true(res2$from_cache[1])
  expect_equal(res2$lat[1], 48.8566)
})

test_that("le module SQL reste en lecture seule tant que le mode n'est pas choisi", {
  skip_if_not_installed("RSQLite")
  skip_if_not_installed("DBI")
  skip_if_not_installed("shiny")
  source("../../mod_database_sql.R", chdir = TRUE, local = TRUE)

  db <- tempfile(fileext = ".sqlite")
  on.exit(unlink(db), add = TRUE)
  con <- DBI::dbConnect(RSQLite::SQLite(), db)
  DBI::dbWriteTable(con, "enquete", data.frame(id = 1:3, age = c(10, 20, 30)))
  DBI::dbDisconnect(con)

  entrees <- list()
  audit_fun <- function(entry) {
    entrees[[length(entrees) + 1L]] <<- entry
    invisible(TRUE)
  }

  shiny::testServer(
    databaseSQLServer,
    args = list(
      mapped_data = shiny::reactive(mtcars),
      set_mapped_data = function(df) NULL,
      lang = shiny::reactive("fr"),
      audit_log = audit_fun
    ),
    {
      session$setInputs(
        db_type = "sqlite",
        sqlite_file = list(datapath = db, name = basename(db)),
        btn_connect = 1
      )
      # `db_readonly` n'est volontairement pas défini : le défaut doit être sûr.
      session$setInputs(sql_query = "DELETE FROM enquete", btn_run_query = 1)
      expect_null(query_result())
    }
  )

  con2 <- DBI::dbConnect(RSQLite::SQLite(), db)
  on.exit(DBI::dbDisconnect(con2), add = TRUE)
  expect_equal(nrow(DBI::dbGetQuery(con2, "SELECT * FROM enquete")), 3)
  expect_true(any(vapply(
    entrees, function(e) identical(e$action, "sql_blocked"), logical(1)
  )))
})

test_that("le géocodage réel refuse les lots trop volumineux", {
  expect_error(
    geocode_nominatim(c("Adresse A", "Adresse B", "Adresse C"),
                      cache_file = tempfile(),
                      transport = function(...) list(status = "not_found"),
                      pause = 0, max_unique = 2),
    "Trop d'adresses"
  )
})
