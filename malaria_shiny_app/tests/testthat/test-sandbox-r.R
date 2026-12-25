# =============================================================================
# tests/testthat/test-sandbox-r.R
# Garde-fou d'exécution de code R (console R et agent IA) : contrôle statique
# de l'AST + environnement restreint (leurre + library() limitée).
# =============================================================================

test_that(".verifier_code_r bloque les commandes système/fichiers/éval", {
  expect_equal(.verifier_code_r("system('calc')"), "system")
  expect_equal(.verifier_code_r("base::system('calc')"), "base::system")
  expect_equal(.verifier_code_r("shell('dir')"), "shell")
  expect_equal(.verifier_code_r("unlink('fichier.txt')"), "unlink")
  expect_equal(.verifier_code_r("file.remove('a')"), "file.remove")
  expect_equal(.verifier_code_r("do.call('system', list('calc'))"), "do.call")
  expect_equal(.verifier_code_r("eval(parse(text = '1 + 1'))"), "eval")
  expect_equal(.verifier_code_r("f <- system\nf('calc')"), "system")
  expect_equal(.verifier_code_r("f <- base::system"), "base::system")
  expect_equal(.verifier_code_r("lapply(1:2, system)"), "lapply(system)")
  expect_equal(.verifier_code_r("(system)('calc')"), "system")
  expect_equal(.verifier_code_r("quit()"), "quit")
  expect_equal(.verifier_code_r("readRenviron('.Renviron')"), "readRenviron")
  expect_equal(.verifier_code_r("writeLines('x', 'f.txt')"), "writeLines")
  expect_equal(.verifier_code_r("base::library(dplyr)"), "base::library")
  expect_equal(.verifier_code_r("get('system')"), "get")
  expect_equal(.verifier_code_r("globalenv()"), "globalenv")
  # Packages non autorisés, internes :::, appareils graphiques
  expect_equal(.verifier_code_r("(base::system)('calc')"), "base::system")
  expect_equal(.verifier_code_r("((system))('calc')"), "system")
  expect_equal(.verifier_code_r("DBI::dbConnect(duckdb::duckdb())"), "DBI::dbConnect")
  expect_equal(.verifier_code_r("dplyr:::filter(donnees, x == 1)"), "dplyr:::filter")
  expect_equal(.verifier_code_r("data.table::fwrite(donnees, 'x.csv')"), "data.table::fwrite")
  expect_equal(.verifier_code_r("readr::write_lines('x', 'f.txt')"), "readr::write_lines")
  expect_equal(.verifier_code_r("library(DBI)"), "library(DBI)")
  expect_equal(.verifier_code_r("library('curl')"), "library(curl)")
  expect_equal(.verifier_code_r("ggplot2::ggsave('x.png', p)"), "ggplot2::ggsave")
  expect_equal(.verifier_code_r("png('x.png')"), "png")
  # cat() est autorisé statiquement ; le bac à sable refuse `file =`
  expect_null(.verifier_code_r("cat('x', file = 'f.txt')"))
})

test_that(".verifier_code_r laisse passer le code d'analyse légitime", {
  expect_null(.verifier_code_r("donnees |> head(10)"))
  expect_null(.verifier_code_r("resultat <- donnees |> dplyr::filter(source == 'x')"))
  expect_null(.verifier_code_r("donnees$source"))
  expect_null(.verifier_code_r("library(dplyr)\ndonnees |> summarise(n = n())"))
  expect_null(.verifier_code_r("ggplot2::ggplot(donnees, ggplot2::aes(x = cas)) + ggplot2::geom_point()"))
  expect_null(.verifier_code_r("cat('ok')"))
  expect_null(.verifier_code_r("data.table::as.data.table(donnees)"))
  expect_null(.verifier_code_r(
    "tidyr::pivot_longer(donnees, everything(), names_to = 'v')"
  ))
  # Les noms de colonnes ne sont pas confondus avec des fonctions
  expect_null(.verifier_code_r(
    "donnees |> dplyr::mutate(file = paste0('a', source)) |> head()"
  ))
  expect_null(.verifier_code_r(""))
  expect_null(.verifier_code_r(NULL))
  # Code non parsable : laissé à l'exécution (erreur de syntaxe normale)
  expect_null(.verifier_code_r("mean("))
})

test_that(".preparer_env_sandbox isole l'environnement d'exécution", {
  env <- new.env(parent = baseenv())
  .preparer_env_sandbox(env)

  # Les leurres remplacent les fonctions dangereuses dans l'environnement
  expect_true(is.function(env$system))
  expect_error(env$system("echo test"), "non autorisée")
  expect_error(env$unlink("fichier"), "non autorisée")

  # library() restreinte expose les exports dans l'environnement
  env$library(dplyr)
  expect_true(exists("mutate", envir = env, inherits = FALSE))
  expect_true(exists("filter", envir = env, inherits = FALSE))
  # ... les fonctions interdites exportées par utils sont des leurres
  env$library(utils)
  expect_true(exists("download.file", envir = env, inherits = FALSE))
  expect_error(env$download.file("http://exemple", "f"), "non autorisée")
  expect_error(env$write.csv(data.frame(x = 1), "f"), "non autorisée")
  expect_true(exists("head", envir = env, inherits = FALSE))
  expect_equal(env$head(1:5, 2), 1:2)

  # require() renvoie FALSE pour un package absent au lieu de planter
  expect_false(env$require("pkg_inexistant_xyz"))
  expect_true(env$require("stats"))

  # Packages non autorisés refusés (statiquement et à l'exécution)
  expect_error(.exposer_exports_sandbox(env, "DBI"), "non autorisé")
  expect_error(env$library(DBI), "non autorisé")
  expect_false(env$require("curl"))

  # cat() : sortie console autorisée, écriture dans un fichier refusée
  expect_output(env$cat("bonjour"), "bonjour")
  expect_error(env$cat("x", file = tempfile()), "non autorisée")

  # Les exports d'écriture/lecture de readr restent des leurres bloquants
  env$library(readr)
  expect_error(env$write_csv(data.frame(x = 1), "f"), "non autorisée")
  expect_error(env$read_csv("f"), "non autorisée")
  expect_true(exists("parse_number", envir = env, inherits = FALSE))
  expect_equal(env$parse_number("1234"), 1234)

  # Le contrôle statique + l'exécution dans le sandbox fonctionnent ensemble
  code <- "resultat <- d_app |> dplyr::summarise(n = dplyr::n())"
  expect_null(.verifier_code_r(code))
  assign("d_app", data.frame(x = 1:3), envir = env)
  eval(parse(text = code), envir = env)
  expect_equal(env$resultat$n, 3L)
})

test_that("echapper_html neutralise les balises et gère NULL/NA", {
  expect_identical(echapper_html("<b>x</b>"), "&lt;b&gt;x&lt;/b&gt;")
  expect_identical(echapper_html(c("a", NA_character_)), c("a", ""))
  expect_identical(echapper_html(NULL), "")
  expect_identical(echapper_html(character(0)), "")
  expect_identical(echapper_html(12), "12")
})
