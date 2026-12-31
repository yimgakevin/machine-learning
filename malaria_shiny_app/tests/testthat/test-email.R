# =============================================================================
# tests/testthat/test-email.R
# Envoi d'e-mails : validation destinataires, configuration SMTP (session/env,
# STARTTLS/SSL/sans chiffrement), pièces jointes, corps HTML des résultats
# (NA -> N/D, échappement), et handlers du module Rapports (opt-in smoke).
# =============================================================================

trouver_racine_email <- function() {
  racine <- getwd()
  for (i in 1:5) {
    if (file.exists(file.path(racine, "R", "utils_email.R"))) break
    racine <- dirname(racine)
  }
  racine
}

test_that("destinataires : parseur et validation syntaxique", {
  racine <- trouver_racine_email()
  skip_if_not(file.exists(file.path(racine, "R", "utils_email.R")))
  source(file.path(racine, "R", "utils_email.R"), encoding = "UTF-8", local = FALSE)

  expect_identical(
    parser_destinataires("a@b.fr\nc@d.org; e@f.com , a@b.fr\r\ng@h.net"),
    c("a@b.fr", "c@d.org", "e@f.com", "g@h.net")
  )
  expect_identical(parser_destinataires("   "), character(0))
  expect_identical(parser_destinataires(NULL), character(0))

  expect_identical(.email_valide(c("a@b.fr", "x@y.c", "bad", NA, "", "a b@c.fr")),
                   c(TRUE, FALSE, FALSE, FALSE, FALSE, FALSE))
  expect_identical(valider_destinataires("a@b.fr\nc@d.org"),
                   c("a@b.fr", "c@d.org"))
  expect_error(valider_destinataires("  "), "Aucun destinataire")
  expect_error(valider_destinataires("a@b.fr\nbad"), "Adresse\\(s\\) e-mail invalide")
})

test_that("configuration SMTP : session prioritaire puis variables d'env", {
  racine <- trouver_racine_email()
  skip_if_not(file.exists(file.path(racine, "R", "utils_email.R")))
  source(file.path(racine, "R", "utils_email.R"), encoding = "UTF-8", local = FALSE)

  old_env <- Sys.getenv(c("MALARIA_SMTP_HOST", "MALARIA_SMTP_PORT",
                          "MALARIA_SMTP_USER", "MALARIA_SMTP_PASS",
                          "MALARIA_SMTP_FROM", "MALARIA_SMTP_SECURITE"),
                        unset = NA_character_)
  on.exit({
    for (n in names(old_env)) {
      if (is.na(old_env[[n]])) Sys.unsetenv(n) else do.call(Sys.setenv, setNames(list(old_env[[n]]), n))
    }
  }, add = TRUE)
  for (n in names(old_env)) Sys.unsetenv(n)

  # Rien de configuré -> NULL (aucun serveur inventé)
  expect_null(config_smtp_effective(NULL))
  expect_null(config_smtp_effective(list(smtp_config = list(host = ""))))

  # Session : SSL impose le port 465 ; port invalide -> 587 ; starttls -> tls
  cfg <- config_smtp_effective(list(smtp_config = list(
    host = "127.0.0.1", port = 2525, user = "u", pass = "p",
    from = "exp@test.fr", securite = "aucune", source = "rapports")))
  expect_identical(cfg$host, "127.0.0.1")
  expect_identical(cfg$port, 2525L)
  expect_identical(cfg$securite, "aucune")
  expect_identical(cfg$source, "rapports")

  cfg_ssl <- config_smtp_normaliser(list(
    host = "smtp.test", port = 587, securite = "ssl"))
  expect_identical(cfg_ssl$port, 465L)
  expect_identical(cfg_ssl$securite, "ssl")

  cfg_bad <- config_smtp_normaliser(list(
    host = "smtp.test", port = 99999, securite = NULL))
  expect_identical(cfg_bad$port, 587L)
  expect_identical(cfg_bad$securite, "starttls")

  # Repli env quand la session est vide
  Sys.setenv(MALARIA_SMTP_HOST = "smtp.env.test", MALARIA_SMTP_PORT = "2525",
             MALARIA_SMTP_USER = "envuser", MALARIA_SMTP_PASS = "envpass",
             MALARIA_SMTP_FROM = "env@test.fr", MALARIA_SMTP_SECURITE = "aucune")
  cfg_env <- config_smtp_effective(list(smtp_config = list(host = "")))
  expect_identical(cfg_env$host, "smtp.env.test")
  expect_identical(cfg_env$port, 2525L)
  expect_identical(cfg_env$user, "envuser")
  expect_identical(cfg_env$source, "env")

  # Session prioritaire sur env
  cfg_sess <- config_smtp_effective(list(smtp_config = list(
    host = "sess.test", port = 1025, securite = "aucune")))
  expect_identical(cfg_sess$host, "sess.test")
  expect_identical(cfg_sess$port, 1025L)
})

test_that("corps HTML des résultats : NA -> N/D, échappement, agrégats réels", {
  racine <- trouver_racine_email()
  skip_if_not(file.exists(file.path(racine, "R", "utils_email.R")))
  source(file.path(racine, "R", "utils_email.R"), encoding = "UTF-8", local = FALSE)

  d <- data.frame(
    district_nom = c("Alpha", "Alpha", "Beta"),
    cas_confirmes = c(10, 5, NA_real_),
    deces = c(1, 0, NA_real_),
    tpr = c(0.2, 0.4, NA_real_),
    stringsAsFactors = FALSE
  )
  kp <- list(cas = NA_real_, deces = 0, hosp = NA_real_, tpr = 12.5,
             cfr = NA_real_, districts = 2L, n_alertes = 3L)
  comp <- list(periode_cur = "01/01/2024 - 31/01/2024",
               periode_prec = "01/12/2023 - 31/12/2023",
               cur = list(cas = 15, deces = 1, hop = NA_real_, tpr = 20),
               prec = list(cas = 10, deces = 1, hop = NA_real_, tpr = NA_real_),
               cas_change = 50, deces_change = 0, hop_change = NA_real_)
  html <- .construire_corps_resultats(
    titre = "Rapport <script>alert(1)</script>",
    institution = "Ministère & co", auteur = "Équipe",
    dd = as.Date("2024-01-01"), df_ = as.Date("2024-01-31"),
    kp = kp, comparaison = comp, d = d,
    al = data.frame(x = 1:2), note = "Pièce <jointe>"
  )
  txt <- gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", html))

  # Aucune valeur manquante remplacée par 0
  expect_match(txt, "Cas confirmés N/D")
  expect_match(txt, "Hospitalisations N/D")
  expect_match(txt, "Létalité \\(CFR\\) N/D")
  expect_match(txt, "Districts touchés 2")
  # Un 0 réel (décès = 0) reste affiché
  expect_match(txt, "Décès 0")
  # TPR moyen fourni (12,5 %) et TPR comparatif non fourni (N/D)
  expect_match(txt, "TPR moyen 12,5 %")
  expect_match(txt, "TPR \\(%\\) 20,0 % N/D —")
  # Comparaison : variation réelle +50,0 %, non calculable sinon
  expect_match(txt, "Cas confirmés 15 10 \\+50,0 %")
  expect_match(txt, "Décès 1 1 0,0 %")
  expect_match(txt, "Hospitalisations N/D N/D non calculable")
  # Agrégats district réels : Alpha 15 cas / 1 décès / TPR moyen 30,0 %
  expect_match(txt, "Alpha 15 1 30,0 %")
  # Beta n'a que des NA -> N/D partout, jamais 0
  expect_match(txt, "Beta N/D N/D N/D")
  # Alertes dénombrées réellement (2 lignes)
  expect_match(txt, "2 alerte\\(s\\) active\\(s\\)")
  # Échappement HTML
  expect_true(grepl("&lt;script&gt;", html, fixed = TRUE))
  expect_false(grepl("<script>", html, fixed = TRUE))
  expect_true(grepl("Pièce &lt;jointe&gt;", html, fixed = TRUE))

  # Absences explicites (jamais de 0 inventé)
  html_vide <- .construire_corps_resultats(
    titre = "T", kp = NULL, comparaison = NULL, d = NULL, al = NULL)
  txt_vide <- gsub("[[:space:]]+", " ", gsub("<[^>]+>", " ", html_vide))
  expect_match(txt_vide, "Indicateurs clés non disponibles")
  expect_match(txt_vide, "Répartition par district non disponible")
  expect_match(txt_vide, "Alertes non disponibles")
  expect_match(txt_vide, "Période : N/D → N/D")
  expect_false(grepl("Aucune alerte active", html_vide, fixed = TRUE))

  html_zero <- .construire_corps_resultats(
    titre = "T", kp = NULL, al = data.frame(x = integer()))
  expect_true(grepl("Aucune alerte active enregistrée", html_zero, fixed = TRUE))
})

test_that("envoyer_email : validations avant tout envoi", {
  racine <- trouver_racine_email()
  skip_if_not(file.exists(file.path(racine, "R", "utils_email.R")))
  skip_if_not(suppressWarnings(suppressMessages(
    requireNamespace("mailR", quietly = TRUE))),
    "Package mailR indisponible")
  source(file.path(racine, "R", "utils_email.R"), encoding = "UTF-8", local = FALSE)

  expect_error(
    envoyer_email("pas-un-email", "Sujet", "Corps", "smtp.test", 587,
                  "u", "p"),
    "Adresse\\(s\\) e-mail invalide")
  expect_error(
    envoyer_email("a@b.fr", "  ", "Corps", "smtp.test", 587, "u", "p"),
    "Objet de l'e-mail manquant")
  expect_error(
    envoyer_email("a@b.fr", "Sujet", "Corps", "smtp.test", 587, "", "",
                  authenticate = FALSE),
    "Expéditeur \\(From\\) manquant")
  expect_error(
    envoyer_email("a@b.fr", "Sujet", "Corps", "smtp.test", 587, "",
                  "", from = "bad-from", authenticate = FALSE),
    "Adresse expéditrice invalide")
  expect_error(
    envoyer_email("a@b.fr", "Sujet", "Corps", "", 587, from = "exp@test.fr",
                  authenticate = FALSE),
    "Serveur SMTP manquant")
  expect_error(
    envoyer_email("a@b.fr", "Sujet", "Corps", "smtp.test", 99999,
                  from = "exp@test.fr", authenticate = FALSE),
    "Port SMTP invalide")
  expect_error(
    envoyer_email("a@b.fr", "Sujet", "Corps", "smtp.test", 587,
                  "u", "", from = "exp@test.fr", authenticate = TRUE),
    "Utilisateur et mot de passe SMTP requis")
  expect_error(
    envoyer_email("a@b.fr", "Sujet", "Corps", "smtp.test", 587,
                  from = "exp@test.fr", authenticate = FALSE,
                  pieces_jointes = tempfile(fileext = ".docx")),
    "Pièce\\(s\\) jointe\\(s\\) introuvable")
})

test_that("envoyer_email : paramètres transmis à mailR (tls/ssl/pièces jointes)", {
  racine <- trouver_racine_email()
  skip_if_not(file.exists(file.path(racine, "R", "utils_email.R")))
  skip_if_not_installed("mailR")
  source(file.path(racine, "R", "utils_email.R"), encoding = "UTF-8", local = FALSE)

  capture <- new.env(parent = emptyenv())
  capture$args <- NULL
  testthat::local_mocked_bindings(
    send.mail = function(...) {
      capture$args <- list(...)
      invisible(TRUE)
    },
    .package = "mailR"
  )

  f <- tempfile(fileext = ".docx")
  on.exit(unlink(f), add = TRUE)
  writeBin(as.raw(1:8), f)

  # STARTTLS + pièce jointe + plusieurs destinataires
  envoyer_email(c("a@b.fr", "c@d.org"), "Rapport", "<p>Corps</p>",
                "smtp.test", 587, "user", "pass", from = "exp@test.fr",
                pieces_jointes = f, securite = "starttls")
  expect_identical(capture$args$to, c("a@b.fr", "c@d.org"))
  expect_true(isTRUE(capture$args$html))
  expect_identical(capture$args$encoding, "utf-8")
  expect_true(isTRUE(capture$args$send))
  expect_true(isTRUE(capture$args$smtp$tls))
  expect_null(capture$args$smtp$ssl)
  expect_identical(capture$args$smtp$port, 587L)
  expect_identical(capture$args$smtp$user.name, "user")
  expect_identical(capture$args$smtp$passwd, "pass")
  expect_true(isTRUE(capture$args$authenticate))
  expect_identical(capture$args$attach.files, f)
  expect_identical(capture$args$file.names, basename(f))

  # SSL -> port 465 imposé, ssl = TRUE, pas de tls
  envoyer_email("a@b.fr", "Rapport", "<p>Corps</p>",
                "smtp.test", 587, "user", "pass", from = "exp@test.fr",
                securite = "ssl")
  expect_true(isTRUE(capture$args$smtp$ssl))
  expect_null(capture$args$smtp$tls)
  expect_identical(capture$args$smtp$port, 465L)

  # Relais local sans auth ni chiffrement
  envoyer_email("a@b.fr", "Rapport", "<p>Corps</p>",
                "127.0.0.1", 2525, from = "exp@test.fr", securite = "aucune")
  expect_false(isTRUE(capture$args$authenticate))
  expect_null(capture$args$smtp$user.name)
  expect_null(capture$args$smtp$tls)
  expect_null(capture$args$smtp$ssl)
  expect_null(capture$args$attach.files)
})

test_that("module Rapports : envoi des résultats et validations e-mail", {
  skip_if(Sys.getenv("MALARIA_MODULE_SMOKE") != "1",
          "Smoke Rapports opt-in : MALARIA_MODULE_SMOKE=1 requis")
  skip_if_not(suppressWarnings(suppressMessages(
    requireNamespace("mailR", quietly = TRUE))),
    "Package mailR indisponible")

  racine <- trouver_racine_email()
  skip_if_not(file.exists(file.path(racine, "R", "mod_rapports.R")))
  oldwd <- getwd()
  on.exit(setwd(oldwd), add = TRUE)
  setwd(racine)

  old_env <- Sys.getenv(c("MALARIA_SMTP_HOST", "MALARIA_SMTP_USER",
                          "MALARIA_SMTP_PASS", "MALARIA_SMTP_FROM"),
                        unset = NA_character_)
  on.exit({
    for (n in names(old_env)) {
      if (is.na(old_env[[n]])) Sys.unsetenv(n) else do.call(Sys.setenv, setNames(list(old_env[[n]]), n))
    }
  }, add = TRUE)
  for (n in names(old_env)) Sys.unsetenv(n)

  source("R/00_startup.R", encoding = "UTF-8")
  source("R/mod_rapports.R", encoding = "UTF-8")
  library(shiny)

  d <- tibble::tibble(
    date = as.Date(c("2024-01-05", "2024-01-12")),
    district_id = c("D1", "D2"), district_nom = c("Alpha", "Beta"),
    cas_confirmes = c(10, 30), cas_testes = c(40, 60),
    deces = c(1, 2), cas_hospitalises = c(2, 3), tpr = c(.25, .5)
  )
  df_r <- shiny::reactive(d)
  al_r <- shiny::reactive(tibble::tibble())
  dd_r <- shiny::reactive(as.Date("2024-01-01"))
  dfn_r <- shiny::reactive(as.Date("2024-03-01"))
  rv <- shiny::reactiveValues(smtp_config = list(
    host = "127.0.0.1", port = 2525L, user = "", pass = "",
    from = "exp@test.fr", securite = "aucune", source = "rapports"))

  appels <- list()
  mock <- function(destinataires, sujet, corps, smtp_host, smtp_port = 587L,
                   smtp_user = "", smtp_pass = "", from = NULL,
                   pieces_jointes = NULL, securite = NULL, ...) {
    appels[[length(appels) + 1L]] <<- list(
      destinataires = destinataires, sujet = sujet, corps = corps,
      smtp_host = smtp_host, smtp_port = smtp_port, from = from,
      pieces_jointes = pieces_jointes, securite = securite)
    invisible(TRUE)
  }
  # Mocke envoyer_email() là où le module serveur le résout : namespace du
  # package si chargé (test_local via pkgload), sinon son environnement
  # (globalenv après source() direct).
  env_srv <- environment(get("mod_rapports_server", mode = "function"))
  if (isNamespace(env_srv)) {
    testthat::local_mocked_bindings(envoyer_email = mock,
                                    .package = "malariaAISystem")
  } else {
    old_mock <- if (exists("envoyer_email", envir = env_srv, inherits = FALSE)) {
      get("envoyer_email", envir = env_srv, inherits = FALSE)
    } else NULL
    assign("envoyer_email", mock, envir = env_srv)
    on.exit({
      if (is.null(old_mock)) rm("envoyer_email", envir = env_srv)
      else assign("envoyer_email", old_mock, envir = env_srv)
    }, add = TRUE)
  }

  testServer(mod_rapports_server,
             args = list(df = df_r, alertes = al_r,
                         date_debut = dd_r, date_fin = dfn_r,
                         rv_global = rv), {
    session$setInputs(
      titre = "Veille paludisme", institution = "Ministère",
      auteur = "Équipe", intro = "Intro",
      sections = c("resume", "kpi"), format = "docx",
      col_cas = "cas_confirmes", col_deces = "deces",
      col_tpr = "tpr", col_district = "district_nom",
      email_dest = "dest@test.fr", email_objet = "",
      email_smtp_host = "127.0.0.1", email_smtp_port = 2525,
      email_smtp_securite = "aucune", email_smtp_user = "",
      email_smtp_pass = "", email_smtp_from = "exp@test.fr"
    )

    # 1) Rapport non préparé : aucun envoi, pas de crash
    session$setInputs(btn_envoyer_rapport = 1)
    expect_length(appels, 0L)

    # 2) Destinataires invalides : aucun envoi
    session$setInputs(email_dest = "adresse-invalide",
                      btn_envoyer_resultats = 1)
    expect_length(appels, 0L)

    # 3) Envoi des résultats : un appel avec corps HTML réel
    session$setInputs(email_dest = "dest@test.fr\nautre@test.fr",
                      btn_envoyer_resultats = 2)
    expect_length(appels, 1L)
    a <- appels[[1]]
    expect_identical(a$destinataires, c("dest@test.fr", "autre@test.fr"))
    expect_match(a$sujet, "^Résultats — Veille paludisme")
    expect_match(a$corps, "Indicateurs clés")
    expect_match(a$corps, "Cas confirmés")
    expect_match(a$corps, "Alpha")
    expect_identical(a$smtp_host, "127.0.0.1")
    expect_identical(a$smtp_port, 2525L)
    expect_identical(a$from, "exp@test.fr")
    expect_identical(a$securite, "aucune")
    expect_null(a$pieces_jointes)

    # 4) SMTP vidé : aucun envoi
    session$setInputs(email_smtp_host = "",
                      btn_envoyer_resultats = 3)
    expect_length(appels, 1L)
  })
})

test_that("module Notifications : test e-mail réel et config SMTP partagée", {
  skip_if(Sys.getenv("MALARIA_MODULE_SMOKE") != "1",
          "Smoke Notifications opt-in : MALARIA_MODULE_SMOKE=1 requis")
  skip_if_not(suppressWarnings(suppressMessages(
    requireNamespace("mailR", quietly = TRUE))),
    "Package mailR indisponible")

  racine <- trouver_racine_email()
  skip_if_not(file.exists(file.path(racine, "R", "mod_notifications.R")))
  oldwd <- getwd()
  on.exit(setwd(oldwd), add = TRUE)
  setwd(racine)

  old_env <- Sys.getenv(c("MALARIA_SMTP_HOST", "MALARIA_SMTP_USER",
                          "MALARIA_SMTP_PASS", "MALARIA_SMTP_FROM",
                          "MALARIA_SMTP_SECURITE", "MALARIA_SMTP_PORT"),
                        unset = NA_character_)
  on.exit({
    for (n in names(old_env)) {
      if (is.na(old_env[[n]])) Sys.unsetenv(n) else do.call(Sys.setenv, setNames(list(old_env[[n]]), n))
    }
  }, add = TRUE)
  for (n in names(old_env)) Sys.unsetenv(n)

  source("R/00_startup.R", encoding = "UTF-8")
  source("R/mod_notifications.R", encoding = "UTF-8")
  library(shiny)

  d <- tibble::tibble(
    date = as.Date(c(Sys.Date() - 2, Sys.Date() - 1)),
    district_nom = c("Alpha", "Beta"),
    tpr = c(0.10, 0.12), deces = c(0, 0)
  )
  df_r <- shiny::reactive(d)
  al_r <- shiny::reactive(tibble::tibble())
  rv <- shiny::reactiveValues(smtp_config = list(
    host = "", port = 587L, user = "", pass = "",
    from = "", securite = "starttls", source = ""))

  appels <- list()
  mock <- function(destinataires, sujet, corps, smtp_host, smtp_port = 587L,
                   smtp_user = "", smtp_pass = "", ...) {
    appels[[length(appels) + 1L]] <<- list(
      destinataires = destinataires, sujet = sujet, corps = corps,
      smtp_host = smtp_host, smtp_port = smtp_port, smtp_user = smtp_user,
      smtp_pass = smtp_pass, ...)
    invisible(TRUE)
  }
  # Mocke envoyer_email() là où le module serveur le résout (cf. test Rapports)
  env_srv <- environment(get("mod_notifications_server", mode = "function"))
  if (isNamespace(env_srv)) {
    testthat::local_mocked_bindings(envoyer_email = mock,
                                    .package = "malariaAISystem")
  } else {
    old_mock <- if (exists("envoyer_email", envir = env_srv, inherits = FALSE)) {
      get("envoyer_email", envir = env_srv, inherits = FALSE)
    } else NULL
    assign("envoyer_email", mock, envir = env_srv)
    on.exit({
      if (is.null(old_mock)) rm("envoyer_email", envir = env_srv)
      else assign("envoyer_email", old_mock, envir = env_srv)
    }, add = TRUE)
  }

  testServer(mod_notifications_server,
             args = list(df = df_r, alertes = al_r, rv_global = rv,
                         con = NULL), {
    session$setInputs(
      email_dest = "dest@test.fr",
      smtp_host = "127.0.0.1", smtp_port = 2525L,
      smtp_securite = "aucune", smtp_user = "", smtp_pass = "",
      smtp_from = "exp@test.fr",
      seuil_tpr = 25, seuil_deces = 5,
      notif_email = TRUE, notif_sms = FALSE, notif_wh = FALSE
    )

    # La configuration saisie est partagée dans rv_global
    session$flushReact()
    expect_identical(rv$smtp_config$host, "127.0.0.1")
    expect_identical(rv$smtp_config$port, 2525L)
    expect_identical(rv$smtp_config$securite, "aucune")
    expect_identical(rv$smtp_config$source, "notifications")

    # Bouton « Tester l'email » : envoi réel (mocké) vers les destinataires
    session$setInputs(btn_test_email = 1)
    expect_length(appels, 1L)
    expect_identical(appels[[1]]$destinataires, "dest@test.fr")
    expect_match(appels[[1]]$sujet, "Test de configuration")
    expect_identical(appels[[1]]$smtp_host, "127.0.0.1")
    expect_identical(appels[[1]]$smtp_port, 2525L)
    expect_identical(appels[[1]]$from, "exp@test.fr")
    expect_identical(appels[[1]]$securite, "aucune")

    # Destinataire vide : pas d'envoi
    session$setInputs(email_dest = "", btn_test_email = 2)
    expect_length(appels, 1L)

    # Aucune alerte (TPR sous seuil, décès 0) : aucun envoi d'alerte
    session$setInputs(email_dest = "dest@test.fr",
                      btn_envoyer_maintenant = 1)
    expect_length(appels, 1L)
  })
})
