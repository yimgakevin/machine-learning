source("../../utils.R", chdir = TRUE)

# Garde-fous d'architecture : une seule implémentation par domaine.
# Les modules UI (mod_*.R) doivent appeler les moteurs (module_*.R, utils.R),
# jamais recoder un IC Wilson ou une table LMS.

racine <- normalizePath("../..", winslash = "/", mustWork = TRUE)
fichiers <- list.files(racine, pattern = "\\.R$", recursive = TRUE,
                       full.names = TRUE)
rel <- substring(fichiers, nchar(racine) + 2L)
exclus <- grepl(
  "^(renv|R_backup|_archive|dev|tests|docs|scratch|gadm_cache|\\.Rproj\\.user)[/\\\\]",
  rel
)
fichiers <- fichiers[!exclus]
rel <- rel[!exclus]

lire <- function(f) {
  paste(readLines(f, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
}
textes <- vapply(fichiers, lire, character(1))
names(textes) <- rel

contient <- function(motif) {
  names(textes)[vapply(
    textes,
    function(txt) grepl(motif, txt, perl = TRUE),
    logical(1)
  )]
}

test_that("l'IC Wilson n'a qu'une définition, dans utils.R", {
  definitions <- contient("wilson_(bounds|ci)\\s*<-\\s*function")
  expect_equal(definitions, "utils.R")
})

test_that("aucun module ne recode un IC Wilson avec binom", {
  appels <- contient(
    "binom::binom\\.wilson|binom::binom\\.confint\\s*\\([^\\n]*[Ww]ilson"
  )
  expect_equal(appels, character(0))
})

test_that("les tables LMS OMS n'existent qu'en un seul exemplaire", {
  tables <- c("WFL_BOYS", "WFL_GIRLS", "WFH_BOYS", "WFH_GIRLS",
              "HFA_BOYS", "HFA_GIRLS", "WFA_BOYS", "WFA_GIRLS")
  for (tbl in tables) {
    definitions <- contient(paste0("(?m)^", tbl, "\\s*<-"))
    expect_equal(definitions, "module_zscore_oms.R", info = tbl)
  }
})

test_that("app.R est le seul point d'entrée exécutable", {
  points_entree <- contient("shinyApp\\s*\\(")
  expect_equal(points_entree, "app.R")
  expect_false(grepl("shinyApp\\s*\\(", textes[["app_v2_final.R"]]))
})

test_that("les modules UI délèguent aux moteurs métier", {
  expect_match(textes[["mod_zscore.R"]], "calcul_zscores_oms\\(")
  expect_match(textes[["mod_iycf.R"]], "calc_iycf_indicators\\(")
  expect_match(textes[["mod_secu_alim.R"]], "calc_fcs\\(")
  expect_match(textes[["mod_secu_alim.R"]], "calc_hhs\\(")
  expect_match(textes[["mod_secu_alim.R"]], "calc_hdds\\(")
})

test_that("chaque module UI/serveur possède un check_mod en isolation", {
  modules <- sub("\\.R$", "", list.files(racine, pattern = "^mod_.*\\.R$"))
  modules <- sub("^mod_", "", modules[!grepl("_helpers$", modules)])

  checks <- sub("\\.R$", "", list.files(file.path(racine, "tools"),
                                        pattern = "^check_mod_.*\\.R$"))
  checks <- sub("^check_mod_", "", checks)

  # mod_uni.R et mod_biv.R sont couverts ensemble par check_mod_uni_biv.R.
  couverts <- modules %in% checks |
    (modules %in% c("uni", "biv") & "uni_biv" %in% checks)

  expect_equal(modules[!couverts], character(0))
})

test_that("validate() est toujours appelé via shiny:: (jsonlite masque validate)", {
  # jsonlite est attaché après shiny : un appel nu à validate() exécute
  # jsonlite::validate(), qui exige un texte et fait échouer les modules.
  appels <- contient("(?m)(^|[^:A-Za-z0-9_.])validate\\s*\\(")
  expect_equal(appels, character(0))
})

test_that("font() est toujours appelé via flextable:: (ggpubr masque font)", {
  # ggpubr est attaché après flextable : un appel nu à font() exécute
  # ggpubr::font(), qui passe ses arguments à element_text() et casse le
  # rapport Word (repli silencieux sur un document minimal).
  appels <- contient("(?m)(^|[^:A-Za-z0-9_.])font\\s*\\(")
  expect_equal(appels, character(0))
})

test_that("les serveurs modulaires appellent tr() avec l() et non l", {
  # Dans un serveur, `l <- lang` est une fonction réactive : tr("cle", l)
  # indexe TRANSLATIONS avec une closure et casse l'UI dès qu'elle s'affiche.
  mods <- list.files(racine, pattern = "^mod_.*\\.R$")
  fautifs <- character()
  for (f in mods) {
    lignes <- readLines(file.path(racine, f), warn = FALSE, encoding = "UTF-8")
    debut <- grep("^[A-Za-z0-9_.]+Server\\s*<-\\s*function", lignes)
    if (length(debut) == 0) next
    corps <- lignes[seq.int(debut[1], length(lignes))]
    if (any(grepl("tr\\([^()]*, l\\)", corps))) fautifs <- c(fautifs, f)
  }
  expect_equal(fautifs, character(0))
})
