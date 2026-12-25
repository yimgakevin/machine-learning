# =============================================================================
# tests/testthat/test-auth-db.R
# Authentification en base : hachage salé (sodium), verrouillage par compte
# après échecs répétés, jetons « Se souvenir de moi » (hash stocké).
# =============================================================================

test_that("creer_utilisateur + verifier_utilisateur_db (sodium)", {
  con <- make_test_con()
  on.exit(close_db(con), add = TRUE)

  # Politique de mot de passe et rôles
  expect_false(creer_utilisateur(con, "ab", "a@ex.org", "Passw0rd1", "AB")$ok)
  expect_false(creer_utilisateur(con, "user1", "pas-un-email",
                                 "Passw0rd1", "U")$ok)
  expect_false(creer_utilisateur(con, "user1", "u@ex.org",
                                 "faible", "U")$ok)
  expect_false(creer_utilisateur(con, "user1", "u@ex.org",
                                 "Passw0rd1", "U", role = "superadmin")$ok)

  r <- creer_utilisateur(con, "user1", "u@ex.org", "Passw0rd1", "Utilisateur Un",
                         role = "analyste")
  expect_true(r$ok)
  expect_false(creer_utilisateur(con, "USER1", "u2@ex.org",
                                 "Passw0rd1", "Doublon")$ok)

  u <- verifier_utilisateur_db(con, "user1", "Passw0rd1")
  expect_equal(nrow(u), 1L)
  expect_identical(u$username, "user1")
  expect_identical(u$role, "analyste")
  expect_identical(u$region, "Toutes")

  # Casse de l'identifiant indifférente
  expect_equal(nrow(verifier_utilisateur_db(con, "USER1", "Passw0rd1")), 1L)
  # Mauvais mot de passe / compte inconnu
  expect_equal(nrow(verifier_utilisateur_db(con, "user1", "Passw0rd2")), 0L)
  expect_equal(nrow(verifier_utilisateur_db(con, "inconnu",
                                            "Passw0rd1")), 0L)
  # Le mot de passe n'est jamais stocké en clair
  hash <- DBI::dbGetQuery(con,
    "SELECT mot_de_passe_hash, salt FROM utilisateurs WHERE identifiant = 'user1'")
  expect_true(startsWith(hash$mot_de_passe_hash, "$7$"))
  expect_identical(hash$salt, "sodium")
  expect_false(grepl("Passw0rd1", hash$mot_de_passe_hash, fixed = TRUE))
})

test_that("le verrouillage par compte est persistant et se réinitialise", {
  con <- make_test_con()
  on.exit(close_db(con), add = TRUE)
  seuil <- .verrou_connexion$seuil
  expect_gt(seuil, 1L)

  for (i in seq_len(seuil - 1L)) {
    res <- enregistrer_echec_connexion(con, "Victime")
    expect_true(isTRUE(res$enregistre))
    expect_equal(res$n_echecs, i)
    expect_true(is.na(res$verrouille_jusqu))
  }
  # Casse et espaces : même compteur
  res <- enregistrer_echec_connexion(con, " victime ")
  expect_equal(res$n_echecs, seuil)
  expect_false(is.na(res$verrouille_jusqu))
  expect_gt(duree_verrouillage_restante(con, "VICTIME"), 0)
  # Une tentative pendant le verrouillage ne le prolonge pas
  res_bis <- enregistrer_echec_connexion(con, "victime")
  expect_equal(res_bis$n_echecs, seuil)
  expect_equal(as.numeric(res_bis$verrouille_jusqu),
               as.numeric(res$verrouille_jusqu))
  # Réinitialisation après succès
  expect_true(reinitialiser_echecs_connexion(con, "victime"))
  expect_equal(duree_verrouillage_restante(con, "victime"), 0)
  expect_equal(etat_verrouillage(con, "victime")$n_echecs, 0L)
})

test_that("jetons souvenir : création, validation, révocation", {
  con <- make_test_con()
  on.exit(close_db(con), add = TRUE)
  expect_true(creer_utilisateur(con, "user1", "u@ex.org", "Passw0rd1",
                                "Utilisateur Un", role = "analyste")$ok)

  tok <- creer_token_souvenir(con, "user1", jours = 1)
  expect_type(tok, "character")
  expect_match(tok, "^[A-Za-z0-9]{64}$")
  # Seul le hash est en base
  stock <- DBI::dbGetQuery(con, "SELECT token_hash FROM sessions_tokens")
  expect_equal(nrow(stock), 1L)
  expect_false(identical(stock$token_hash[1], tok))
  expect_identical(stock$token_hash[1], digest::digest(tok, algo = "sha256"))

  val <- valider_token_souvenir(con, tok)
  expect_equal(nrow(val), 1L)
  expect_identical(val$username, "user1")
  expect_true("role" %in% names(val))
  expect_true("region" %in% names(val))

  # Jeton mal formé refusé sans requête
  expect_null(valider_token_souvenir(con, "abc"))
  expect_null(valider_token_souvenir(con, paste(rep("z", 64), collapse = "")))

  revoquer_token_souvenir(con, tok)
  expect_null(valider_token_souvenir(con, tok))
  expect_equal(DBI::dbGetQuery(con,
    "SELECT COUNT(*) n FROM sessions_tokens")$n, 0L)
})
