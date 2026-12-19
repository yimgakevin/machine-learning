# =============================================================================
# tests/testthat/test-ascii-identifiants.R
# Garde-fou : aucun identifiant non-ASCII dans les sources du package.
# Un identifiant accentué (Rôle, popup_unité…) passe en locale française mais
# fait échouer R CMD INSTALL en locale C (« unexpected invalid token »,
# constaté le 2026-12-19). Les libellés accentués se posent en chaînes.
# Travaille sur les octets : indépendant de la locale de la session.
# =============================================================================

# Lignes contenant un octet > 127 hors chaînes, commentaires et backticks
lignes_non_ascii <- function(chemin) {
  b <- as.integer(readBin(chemin, "raw", n = file.size(chemin)))
  etat <- 0L            # 0 = code, 39/34 = chaîne, 96 = nom entre backticks
  ligne <- 1L
  fautes <- integer(0)
  i <- 1L
  while (i <= length(b)) {
    x <- b[i]
    if (x == 10L) {
      ligne <- ligne + 1L
    } else if (etat %in% c(39L, 34L)) {
      if (x == 92L) i <- i + 1L            # caractère échappé
      else if (x == etat) etat <- 0L
    } else if (etat == 96L) {
      if (x == 96L) etat <- 0L
    } else if (x == 35L) {                 # commentaire jusqu'en fin de ligne
      while (i < length(b) && b[i + 1L] != 10L) i <- i + 1L
    } else if (x %in% c(39L, 34L, 96L)) {
      etat <- x
    } else if (x > 127L) {
      fautes <- c(fautes, ligne)
    }
    i <- i + 1L
  }
  unique(fautes)
}

test_that("le détecteur repère uniquement les identifiants non-ASCII", {
  f <- tempfile(fileext = ".R")
  writeLines(c(
    'x <- "Rôle"',                  # chaîne : toléré
    "# popup_unité en commentaire", # commentaire : toléré
    "names(x) <- `Période`",        # backticks : toléré
    "y <- 1",                       # code ASCII
    "popup_unité <- function() 1",  # identifiant : fautif
    "z <- Rôle"),                   # identifiant : fautif
    f, useBytes = TRUE)
  expect_identical(lignes_non_ascii(f), 5:6)
  unlink(f)
})

test_that("aucun identifiant non-ASCII dans R/ (y compris .Rfrag et v2)", {
  racine <- getwd()
  for (i in 1:5) {
    if (file.exists(file.path(racine, "DESCRIPTION")) &&
        dir.exists(file.path(racine, "R"))) break
    racine <- dirname(racine)
  }
  fichiers <- list.files(file.path(racine, "R"), pattern = "[.](R|Rfrag)$",
                         full.names = TRUE, recursive = TRUE)
  # Échoue franchement si la racine du projet n'a pas été retrouvée
  expect_gt(length(fichiers), 50)
  fautes <- vapply(fichiers, function(f) {
    l <- lignes_non_ascii(f)
    if (length(l)) sprintf("%s:%s", basename(f), paste(head(l, 5), collapse = ",")) else ""
  }, character(1))
  expect_identical(unname(fautes[nzchar(fautes)]), character(0))
})
