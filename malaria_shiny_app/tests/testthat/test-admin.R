# =============================================================================
# tests/testthat/test-admin.R
# Module Admin : comptes réels en base (création avec rôle, aucun secret
# listé), refus can_manage_users journalisés, journal de sécurité alimenté
# par journaliser_securite() — plus aucune ligne fictive.
# Opt-in lourd : MALARIA_MODULE_SMOKE=1
# =============================================================================

test_that("admin : création de compte, rôles, journal réel, refus", {
  skip_if(Sys.getenv("MALARIA_MODULE_SMOKE") != "1",
          "Smoke Admin opt-in : MALARIA_MODULE_SMOKE=1 requis")

  racine <- getwd()
  for (i in 1:5) {
    if (file.exists(file.path(racine, "R", "mod_admin.R"))) break
    racine <- dirname(racine)
  }
  skip_if_not(file.exists(file.path(racine, "R", "mod_admin.R")))
  oldwd <- getwd()
  on.exit(setwd(oldwd), add = TRUE)
  setwd(racine)

  source("R/00_startup.R", encoding = "UTF-8")
  source("R/mod_admin.R", encoding = "UTF-8")
  library(shiny)

  # ── Base temporaire avec le schéma utilisateurs réel ─────────────────────
  fichier_db <- tempfile(fileext = ".duckdb")
  con <- DBI::dbConnect(duckdb::duckdb(fichier_db))
  on.exit({
    try(DBI::dbDisconnect(con, shutdown = TRUE), silent = TRUE)
    unlink(c(fichier_db, paste0(fichier_db, ".wal")))
  }, add = TRUE)
  DBI::dbExecute(con, "
    CREATE TABLE utilisateurs (
      identifiant VARCHAR PRIMARY KEY, email VARCHAR,
      mot_de_passe_hash VARCHAR NOT NULL, salt VARCHAR NOT NULL,
      nom_complet VARCHAR, organisation VARCHAR,
      region VARCHAR DEFAULT 'Toutes', role VARCHAR DEFAULT 'viewer',
      statut VARCHAR DEFAULT 'actif',
      date_inscription TIMESTAMP DEFAULT CURRENT_TIMESTAMP)")

  # ── Helper : rôle validé, doublon refusé, liste sans secret ──────────────
  r_bad <- creer_utilisateur(con, "userx", "u@ex.org", "abcd1234", "X",
                             role = "superadmin")
  expect_false(r_bad$ok)
  r_ok <- creer_utilisateur(con, "userx", "u@ex.org", "abcd1234", "X Y",
                            role = "analyste")
  expect_true(r_ok$ok)
  r_dup <- creer_utilisateur(con, "userx", "u2@ex.org", "abcd1234", "X Y")
  expect_false(r_dup$ok)
  lst <- lister_utilisateurs(con)
  expect_true("userx" %in% lst$Identifiant)
  expect_identical(lst[["Rôle"]][lst$Identifiant == "userx"], "analyste")
  expect_false(any(grepl("hash|salt|mdp", tolower(colnames(lst)))))

  # ── Journal mémoire alimenté par journaliser_securite ────────────────────
  journaliser_securite(con, "admin", "test_unitaire", "vérification")
  snap <- journal_securite_snapshot()
  expect_true(any(snap$Action == "test_unitaire"))
  expect_true(any(snap$Utilisateur == "admin"))

  # ── Flux admin complet : modale + création via le module ─────────────────
  rv_admin <- shiny::reactiveValues(user = list(
    username = "admin",
    permissions = list(modules = "admin", can_manage_users = TRUE)))
  verdict <- NULL
  testServer(mod_admin_server,
             args = list(rv_global = rv_admin, con = con), {
    verdict <<- tryCatch({
      force(output$sante); "OK"
    }, shiny.silent.error = function(e) "SILENCIEUX",
       error = function(e) paste("ERREUR:", conditionMessage(e)))
    session$setInputs(btn_new_user = 1)
    session$setInputs(
      nu_identifiant = "nouveau", nu_email = "n@ex.org",
      nu_nom = "Nouveau User", nu_mdp = "abcd1234", nu_role = "standard",
      btn_creer_user = 1)
    force(output$table_users)
  })
  expect_identical(verdict, "OK")
  expect_true("nouveau" %in% lister_utilisateurs(con)$Identifiant)
  snap2 <- journal_securite_snapshot()
  expect_true(any(snap2$Action == "creation_compte" &
                  grepl("nouveau", snap2[["Détails"]])))

  # ── Refus : sans can_manage_users, rien n'est créé et c'est journalisé ────
  rv_viewer <- shiny::reactiveValues(user = list(
    username = "viewer1",
    permissions = list(modules = "admin", can_manage_users = FALSE)))
  testServer(mod_admin_server,
             args = list(rv_global = rv_viewer, con = con), {
    session$setInputs(
      nu_identifiant = "intrus", nu_email = "i@ex.org", nu_nom = "Intrus",
      nu_mdp = "abcd1234", nu_role = "admin", btn_creer_user = 1)
  })
  expect_false("intrus" %in% lister_utilisateurs(con)$Identifiant)
  snap3 <- journal_securite_snapshot()
  expect_true(any(snap3$Action == "acces_refuse" &
                  snap3$Utilisateur == "viewer1"))
})
