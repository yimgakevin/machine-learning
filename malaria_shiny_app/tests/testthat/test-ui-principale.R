# =============================================================================
# tests/testthat/test-ui-principale.R
# L'UI principale doit se construire pour chaque rôle. Un seul module en
# erreur au rendu vidait tout le tableau de bord après connexion (défaut
# constaté le 19/12/2026 : argument vide en fin d'appel dans trois modules).
# =============================================================================

# testthat exécute chaque fichier depuis tests/testthat
racine_projet <- function() {
  r <- getwd()
  for (i in 1:5) {
    if (file.exists(file.path(r, "DESCRIPTION"))) break
    r <- dirname(r)
  }
  r
}

# Listes de modules de R/auth_server.Rfrag, relues telles quelles pour ne pas
# diverger de l'application.
lire_modules_role <- function(nom) {
  lignes <- readLines(file.path(racine_projet(), "R", "auth_server.Rfrag"),
                      encoding = "UTF-8", warn = FALSE)
  debut <- grep(paste0("^[ \t]*", nom, " <- c[(]"), lignes)
  expect_length(debut, 1L)
  fin <- debut + which(grepl("[)]", lignes[debut:length(lignes)]))[1] - 1L
  eval(parse(text = lignes[debut:fin]), envir = new.env())
}

construire_ui_principale <- function(role, mods) {
  user <- list(username = "test", role = role, nom_complet = "Utilisateur Test",
               region = NA_character_,
               permissions = list(modules = mods),
               connexion_time = Sys.time())
  # Même périmètre que mod_authentification_server pour ce fragment
  env <- new.env(parent = globalenv())
  env$ns              <- shiny::NS("auth")
  env$rv_global       <- shiny::reactiveValues(lang = "fr")
  env$trigger_refresh <- shiny::reactiveVal(0L)
  source(file.path(racine_projet(), "R", "app_main_ui.Rfrag"), local = env,
         encoding = "UTF-8")
  env$.render_main_app(user, user$permissions, mods, env$ns)
}

test_that("l'UI principale se construit pour tous les rôles, sans module en erreur", {
  complets <- lire_modules_role("tous_les_modules")
  lecture  <- lire_modules_role("modules_lecture")
  expect_gt(length(complets), 30L)
  expect_true(all(lecture %in% complets))

  for (role in c("admin", "analyste", "viewer", "supervisor")) {
    ui <- construire_ui_principale(role, complets)
    expect_true(inherits(ui, c("shiny.tag", "shiny.tag.list")))
    html <- paste(as.character(ui), collapse = "\n")
    # .safe_mod_ui isole un module en échec en affichant cette mention
    expect_identical(sum(grepl("erreur de chargement", html, fixed = TRUE)), 0L)
  }

  ui <- construire_ui_principale("standard", lecture)
  expect_true(inherits(ui, c("shiny.tag", "shiny.tag.list")))
  html <- paste(as.character(ui), collapse = "\n")
  expect_identical(sum(grepl("erreur de chargement", html, fixed = TRUE)), 0L)
  # Le rôle lecture seule ne voit ni l'admin ni la console R
  expect_identical(sum(grepl('data-value="admin"', html, fixed = TRUE)), 0L)
  expect_identical(sum(grepl('data-value="manipulation_r"', html, fixed = TRUE)), 0L)
})

# Un appel qui se termine par une virgule (f(a, b, )) est accepté par
# l'analyseur puis échoue au rendu (« Argument n can't be empty »,
# « argument manquant »). Rien ne le signale avant l'exécution.
test_that("aucun argument vide en fin d'appel dans le code de l'application", {
  racine <- racine_projet()
  fichiers <- c(list.files(racine, pattern = "[.]R$", full.names = TRUE),
                list.files(file.path(racine, "R"), pattern = "[.](R|Rfrag)$",
                           recursive = TRUE, full.names = TRUE))
  expect_gt(length(fichiers), 50L)
  fautifs <- character(0)
  for (f in fichiers) {
    lignes <- readLines(f, encoding = "UTF-8", warn = FALSE)
    for (i in seq_along(lignes)) {
      l <- sub("#.*$", "", lignes[i])
      if (!grepl(",[ \t]*$", l)) next
      j <- i + 1L
      while (j <= length(lignes) && grepl("^[ \t]*$", lignes[j])) j <- j + 1L
      if (j <= length(lignes) && grepl("^[ \t]*[)][,]?[ \t]*$", lignes[j])) {
        fautifs <- c(fautifs, paste0(f, ":", i))
      }
    }
  }
  expect_identical(fautifs, character(0))
})

# Un serveur de module qui appelle ns() sans l'avoir défini échoue à
# l'exécution (« impossible de trouver la fonction "ns" ») : le formulaire
# « Nouvel Utilisateur » ne s'ouvait plus.
test_that("tout serveur de module qui utilise ns() le définit", {
  fichiers <- list.files(file.path(racine_projet(), "R"),
                         pattern = "^mod_.*[.]R$", full.names = TRUE)
  expect_gt(length(fichiers), 30L)
  fautifs <- character(0)
  for (f in fichiers) {
    lignes <- readLines(f, encoding = "UTF-8", warn = FALSE)
    debut <- grep("_server <- function", lignes)
    if (length(debut) == 0L) next
    corps <- lignes[debut[1]:length(lignes)]
    if (any(grepl('ns("', corps, fixed = TRUE)) &&
        !any(grepl("ns[ \t]*<-[ \t]*(session[$]ns|shiny::NS[(])", corps))) {
      fautifs <- c(fautifs, basename(f))
    }
  }
  expect_identical(fautifs, character(0))
})
