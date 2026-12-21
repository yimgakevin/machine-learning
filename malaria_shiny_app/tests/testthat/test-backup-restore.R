# =============================================================================
# tests/testthat/test-backup-restore.R
# Sauvegarde / restauration DuckDB (scripts/backup_duckdb.R) : sauvegarde
# publiée seulement si elle se restaure à l'identique (schéma + contenu,
# colonne par colonne), altération refusée, rotation ciblée, écrasement
# interdit sans --force.
# =============================================================================

dkb <- new.env(parent = globalenv())

source_dkb <- function() {
  if (length(ls(dkb))) return(invisible(dkb))
  racine <- getwd()
  for (i in 1:5) {
    if (file.exists(file.path(racine, "scripts", "backup_duckdb.R"))) break
    racine <- dirname(racine)
  }
  source(file.path(racine, "scripts", "backup_duckdb.R"), local = dkb,
         encoding = "UTF-8")
  invisible(dkb)
}

# Schéma réel + cas + compte + une table aux types délicats (accents dans les
# données et les noms de colonnes, NA, dates, horodatages)
creer_base_test <- function(chemin) {
  con <- open_db(path = chemin)
  initialize_schema(con)
  inserer_cas(con, make_cas_df(n_days = 6, n_districts = 2), source = "test_backup")
  creer_utilisateur(con, "sauv", "s@ex.org", "abcd1234", "Sauvegarde Test",
                    role = "admin")
  DBI::dbWriteTable(con, "t_delicat", data.frame(
    id = 1:4,
    "Région" = c("Extrême-Nord", NA, "Adamaoua", "a,b"),
    mesure = c(1.5, NA, 2.25, 3),
    jour = as.Date("2024-03-01") + 0:3,
    instant = as.POSIXct("2024-03-01 07:30:00", tz = "UTC") + (0:3) * 3600,
    check.names = FALSE))
  close_db(con)
  chemin
}

empreinte_fichier <- function(chemin) {
  con <- dkb$dkb_connect(chemin)
  emp <- dkb$dkb_fingerprint(con)
  dkb$dkb_deconnect(con)
  emp
}

test_that("backup puis restore : schéma et contenu identiques", {
  source_dkb()
  d <- tempfile("dkb"); dir.create(d)
  base <- creer_base_test(file.path(d, "source.duckdb"))

  res <- dkb$dkb_backup(base, out_root = file.path(d, "backups"), keep = 5)

  expect_true(dir.exists(res$backup))
  expect_match(basename(res$backup), "^[0-9]{4}-[0-9]{2}-[0-9]{2}_[0-9]{6}$")
  expect_true(file.exists(file.path(res$backup, "manifest.csv")))
  expect_true(any(grepl("[.]parquet$", list.files(res$backup))))
  expect_false(any(grepl("[.]partiel$", list.files(d, recursive = TRUE))))

  cible <- file.path(d, "restauree.duckdb")
  dkb$dkb_restore(res$backup, cible)
  expect_true(file.exists(cible))
  expect_false(file.exists(paste0(cible, ".wal")))
  expect_false(file.exists(paste0(cible, ".restauration")))

  source_emp <- empreinte_fichier(base)
  expect_gt(nrow(source_emp), 20L)
  expect_true("Région" %in% source_emp$column)
  expect_true(dkb$dkb_identiques(source_emp, empreinte_fichier(cible)))

  v <- dkb$dkb_verify(res$backup, db_path = base)
  expect_true(v$manifeste)
  expect_true(v$source)
  expect_length(v$ecarts, 0L)
})

test_that("une sauvegarde altérée est refusée", {
  source_dkb()
  d <- tempfile("dkb"); dir.create(d)
  base <- creer_base_test(file.path(d, "source.duckdb"))
  bk <- dkb$dkb_backup(base, out_root = file.path(d, "backups"))$backup

  # a) une donnée manquante : l'import échoue et rien n'est livré
  unlink(list.files(bk, pattern = "[.]parquet$", full.names = TRUE)[1])
  expect_error(dkb$dkb_restore(bk, file.path(d, "r1.duckdb")))
  expect_false(file.exists(file.path(d, "r1.duckdb")))

  # b) manifeste falsifié : la sauvegarde ne correspond plus à son empreinte
  Sys.sleep(1.1)   # le dossier porte la seconde de création
  bk2 <- dkb$dkb_backup(base, out_root = file.path(d, "backups"))$backup
  m <- dkb$dkb_lire_manifeste(bk2)
  m$sum_hash[1] <- if (identical(m$sum_hash[1], "0")) "1" else "0"
  utils::write.csv(m, file.path(bk2, "manifest.csv"), row.names = FALSE,
                   fileEncoding = "UTF-8")
  expect_false(dkb$dkb_verify(bk2)$manifeste)
  expect_error(dkb$dkb_restore(bk2, file.path(d, "r2.duckdb")), "manifeste")
  expect_false(file.exists(file.path(d, "r2.duckdb")))
})

test_that("rotation : seules les sauvegardes au-delà de keep sont purgées", {
  source_dkb()
  racine <- tempfile("rot"); dir.create(racine)
  for (n in c("2026-01-01_090000", "2026-01-02_090000", "2026-01-03_090000")) {
    dir.create(file.path(racine, n))
    writeLines("manifeste", file.path(racine, n, "manifest.csv"))
  }
  dir.create(file.path(racine, "notes"))                 # dossier étranger
  dir.create(file.path(racine, "2026-01-04_090000"))     # sans manifeste

  purges <- dkb$dkb_purge(racine, keep = 2)

  expect_identical(basename(purges), "2026-01-01_090000")
  expect_true(dir.exists(file.path(racine, "2026-01-02_090000")))
  expect_true(dir.exists(file.path(racine, "notes")))
  expect_true(dir.exists(file.path(racine, "2026-01-04_090000")))
  expect_length(dkb$dkb_purge(racine, keep = 0), 0L)     # keep < 1 : jamais
  expect_length(dkb$dkb_purge(racine, keep = 10), 0L)
})

test_that("restauration : écrasement refusé sans --force, erreurs explicites", {
  source_dkb()
  d <- tempfile("dkb"); dir.create(d)
  base <- creer_base_test(file.path(d, "source.duckdb"))
  bk <- dkb$dkb_backup(base, out_root = file.path(d, "backups"))$backup

  cible <- file.path(d, "cible.duckdb")
  dkb$dkb_restore(bk, cible)
  expect_error(dkb$dkb_restore(bk, cible), "existe déjà")
  dkb$dkb_restore(bk, cible, force = TRUE)
  expect_true(dkb$dkb_identiques(dkb$dkb_lire_manifeste(bk),
                                 empreinte_fichier(cible)))

  expect_error(dkb$dkb_connect(file.path(d, "absente.duckdb")), "introuvable")
  expect_error(dkb$dkb_restore(file.path(d, "pas_une_sauvegarde"), cible),
               "manifeste")
  expect_error(dkb$dkb_main("purge"), "Action inconnue")
  expect_error(dkb$dkb_main(c("backup", "--garder", "3")), "Option inconnue")
  expect_error(dkb$dkb_main(c("restore", "--backup", bk)), "requis")
})
