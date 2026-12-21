# =============================================================================
# tests/testthat/test-donnees-partagees.R
# Les données déjà en base sont lues à l'ouverture d'une session, sans import
# dans cette session (défaut D1 du 19/12/2026 : après un rechargement de page
# ou pour un autre utilisateur, tout apparaissait vide alors que la base
# contenait les données ; un compte lecture seule ne pouvait rien charger).
# =============================================================================

racine_projet_donnees <- function() {
  r <- getwd()
  for (i in 1:5) {
    if (file.exists(file.path(r, "R", "app_data.Rfrag"))) break
    r <- dirname(r)
  }
  r
}

rv_session <- function() {
  shiny::reactiveValues(
    date_debut = as.Date("1900-01-01"), date_fin = as.Date("2100-12-31"),
    data_imported = FALSE)
}

# Le fragment lit rv_global et con dans le scope du module : une fermeture
# joue ce rôle (testServer n'accepte pas d'arguments sur un serveur d'app).
lire_session <- function(con) {
  rv_global <- rv_session()
  serveur <- function(input, output, session) {
    source(file.path(racine_projet_donnees(), "R", "app_data.Rfrag"),
           local = TRUE, encoding = "UTF-8")
  }
  res <- NULL
  testServer(serveur, {
    res <<- list(imported = rv_global$data_imported, n_df = nrow(df()),
                 n_ind = nrow(df_individuel()), n_alertes = nrow(alertes()))
  })
  res
}

test_that("base_contient_donnees : base vide, agrégats seuls, individuels seuls, sans connexion", {
  con <- make_test_con()
  on.exit(close_db(con), add = TRUE)
  expect_false(base_contient_donnees(con))

  inserer_cas(con, make_cas_df(), source = "test")
  expect_true(base_contient_donnees(con))

  con_ind <- make_test_con()
  on.exit(close_db(con_ind), add = TRUE)
  n <- 20L
  indiv <- data.frame(
    subject_id = sprintf("S%03d", seq_len(n)),
    date = seq(as.Date("2024-01-10"), by = "day", length.out = n),
    district_id = "DIST_1", district_nom = "District 1",
    latitude = 10.5, longitude = 14.3, age = sample(1:60, n),
    sexe = sample(c("M", "F"), n, replace = TRUE),
    test_TDR = sample(c("Positif", "Negatif"), n, replace = TRUE),
    bras_etude = "A", stringsAsFactors = FALSE)
  inserer_cas(con_ind, indiv, source = "test")
  expect_identical(base_contient_donnees(con_ind), TRUE)

  expect_false(base_contient_donnees(NULL))
})

test_that("une session lit les données déjà en base, sans import de la session", {
  x <- make_test_con_with_data()
  on.exit(close_db(x$con), add = TRUE)

  res <- lire_session(x$con)
  # Le drapeau est posé d'après la base, pas par un import de la session
  expect_true(res$imported)
  expect_gt(res$n_df, 0L)
  expect_identical(res$n_alertes, 0L)
})

test_that("une base vide reste vide : aucun import déguisé", {
  con <- make_test_con()
  on.exit(close_db(con), add = TRUE)
  res <- lire_session(con)
  expect_false(res$imported)
  expect_identical(res$n_df, 0L)
  expect_identical(res$n_ind, 0L)
})

test_that("sans connexion, la session ne plante pas et reste vide", {
  res <- lire_session(NULL)
  expect_false(res$imported)
  expect_identical(res$n_df, 0L)
})

# Le rafraîchissement inter-sessions (sondage du mtime, toutes les 30 s)
# repose sur une horloge : on vérifie le câblage, pas l'exécution.
test_that("le sondage inter-sessions réévalue la présence de données", {
  lignes <- readLines(file.path(racine_projet_donnees(), "R", "app_data.Rfrag"),
                     encoding = "UTF-8", warn = FALSE)
  debut <- grep("poll du mtime", lignes)
  expect_length(debut, 1L)
  sondage <- lignes[debut:length(lignes)]
  expect_true(any(grepl("base_contient_donnees(con)", sondage, fixed = TRUE)))
  expect_true(any(grepl("rv_global$data_imported <- TRUE", sondage, fixed = TRUE)))
})
