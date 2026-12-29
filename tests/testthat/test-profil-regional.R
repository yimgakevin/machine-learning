# =============================================================================
# tests/testthat/test-profil-regional.R
# Profil de risque régional : catalogue dynamique (aucune variable inventée),
# NA-safe (N/D jamais 0), agrégation ratio/incidence, rattachement régional,
# rendu de la figure (choroplèthe + fiches) et validations du module.
# =============================================================================

profil_racine <- function() {
  r <- getwd()
  for (i in 1:5) {
    if (file.exists(file.path(r, "DESCRIPTION"))) break
    r <- dirname(r)
  }
  r
}

profil_charger_contexte <- function() {
  racine <- profil_racine()
  setwd(racine)
  source("R/utils.R", encoding = "UTF-8")
  source("R/dashboard_fns.R", encoding = "UTF-8")
  source("R/utils_carto.R", encoding = "UTF-8")
  source("R/profil_regional_fns.R", encoding = "UTF-8")
  source("R/profil_regional_figure.R", encoding = "UTF-8")
  invisible(racine)
}

# Fixture minimale : 2 régions du Cameroun (Adamaoua 4 lignes, Extrême-Nord 2)
profil_fixture <- function() {
  tibble::tibble(
    district_id = c("CMR-D1", "CMR-D1", "CMR-D2", "CMR-D2", "CMR-D3", "CMR-D3"),
    region_nom = c("Adamaoua", "Adamaoua", "Adamaoua", "Adamaoua",
                   "Extrême-Nord", "Extrême-Nord"),
    latitude = c(7.20, 7.30, 7.10, 7.25, 11.50, 11.60),
    longitude = c(13.20, 13.25, 13.30, 13.15, 14.80, 14.90),
    test_TDR = c("Positif", "Négatif", "Positif", NA, "Positif", "Négatif"),
    goutte_epaisse = c(NA, "Négatif", NA, NA, NA, NA),
    cas_positif = c(TRUE, FALSE, TRUE, NA, TRUE, FALSE),
    age = c(4, 30, 2, 15, 22, 8),
    sexe = c("F", "F", "M", "F", "M", "F"),
    hospitalisation_bin = c(1, 0, 1, NA, 0, 1),
    deces_bin = c(0, 0, 1, NA, 0, 0),
    guerison_bin = c(1, 1, 0, NA, 1, 0),
    utilisation_MII = c("Toujours", "Parfois", "Jamais", NA,
                        "Toujours", "Toujours"),
    pulverisation_IRS = c("Oui", "Non", NA, "Non", "Non", "Oui"),
    hemoglobine_g_dl = c(9.5, 12.1, 7.2, NA, NA, NA),
    grossesse = c(NA, "Non", NA, NA, "Oui", "Non"),
    poids_kg = c(15, 60, 12, NA, 55, 25),
    traitement_recu = rep("ACT", 6),
    notes_libres = c("a", "b", "c", "d", "e", "f"),
    distance_km = c(1, 2, 3, 4, 5, 6),
    fumeur = c(0, 1, 0, 1, 0, 0)
  )
}

test_that("formats et couleurs : N/D si NA, 0 réel reste 0", {
  profil_charger_contexte()
  expect_identical(profil_fmt(NA_real_, "pct"), "N/D")
  expect_identical(profil_fmt(NaN, "num"), "N/D")
  expect_identical(profil_fmt(NULL, "n"), "N/D")
  expect_identical(profil_fmt(0, "pct"), "0,0 %")
  expect_identical(profil_fmt(NA_real_, "num"), "N/D")
  expect_identical(profil_fmt_axe(NA_real_, "pct"), "N/D")
  expect_length(profil_melanger(c("#000000", "#ffffff"), "#ffffff", 0.5), 2L)
  expect_identical(unname(profil_melanger("#000000", "#ffffff", 0)), "#000000")
  expect_identical(unname(profil_melanger("#000000", "#ffffff", 1)), "#FFFFFF")
  expect_identical(profil_nom_pays("Cameroon"), "Cameroun")
  expect_identical(profil_nom_pays("CentralAfricanRepublic"),
                   "République centrafricaine")
  expect_identical(profil_nom_pays("Tchad"), "Tchad")
  # Degrés : les multiples de 10 gardent leur zéro, les décimales entières sont épurées
  expect_identical(profil_degre(10), "10\u00b0E")
  expect_identical(profil_degre(12.0, pos = "N", neg = "S"), "12\u00b0N")
  expect_identical(profil_degre(12.5, pos = "N", neg = "S"), "12.5\u00b0N")
  expect_identical(profil_degre(-2, pos = "N", neg = "S"), "2\u00b0S")
  expect_identical(profil_degre(-10, pos = "E", neg = "O"), "10\u00b0O")
})

test_that("catalogue : aucune variable inventée sur jeu vide ou incomplet", {
  profil_charger_contexte()
  vide <- profil_construire_catalogue(data.frame())
  expect_identical(nrow(vide$catalogue), 0L)
  expect_length(vide$calculs, 0L)

  # Jeu sans aucune colonne exploitable (dates + identifiants uniquement)
  incomplet <- tibble::tibble(
    id = 1:3,
    date = as.Date("2024-01-01") + 0:2,
    region_nom = c("Adamaoua", "Adamaoua", "Extrême-Nord"),
    latitude = c(7.2, 7.3, 11.5), longitude = c(13.2, 13.25, 14.8)
  )
  c_inc <- profil_construire_catalogue(incomplet)
  expect_identical(nrow(c_inc$catalogue), 0L)

  # Colonnes présentes mais entièrement vides : ignorées (ni 0 ni KPI)
  vides <- tibble::tibble(
    region_nom = c("Adamaoua", "Extrême-Nord"),
    cas_confirmes = c(NA_real_, NA_real_),
    cas_testes = c(NA_real_, NA_real_),
    cas_positif = c(NA, NA),
    test_TDR = c(NA_character_, NA_character_),
    age = c(NA_real_, NA_real_)
  )
  c_vides <- profil_construire_catalogue(vides)
  expect_identical(nrow(c_vides$catalogue), 0L)
})

test_that("catalogue dynamique : indicateurs paludisme + colonnes brutes réelles", {
  profil_charger_contexte()
  d <- profil_fixture()
  cr <- profil_construire_catalogue(d)
  ids <- cr$catalogue$id
  expect_identical(cr$type_donnees, "individuelles")
  expect_identical(cr$unite_obs, "observations")
  for (id in c("pct_positifs", "pct_hospitalises", "pct_deces", "pct_gueris",
               "pct_mii", "pct_irs", "age_moyen", "pct_moins5", "pct_femmes",
               "pct_grossesse", "hb_moyenne", "poids_moyen",
               "raw::distance_km", "raw::fumeur")) {
    expect_true(id %in% ids, info = id)
  }
  # Texte multi-modalités / constant : ignoré, pas de faux indicateur
  expect_false("raw::traitement_recu" %in% ids)
  expect_false("raw::notes_libres" %in% ids)
  # Colonnes déjà consommées : pas de doublon brut
  expect_false("raw::hospitalisation_bin" %in% ids)
  expect_false("raw::cas_positif" %in% ids)
  expect_false("raw::test_TDR" %in% ids)
  # type et catégorie cohérents
  expect_identical(cr$catalogue$type[ids == "pct_positifs"], "pct")
  expect_identical(cr$catalogue$type[ids == "raw::distance_km"], "num")
  expect_identical(cr$catalogue$type[ids == "raw::fumeur"], "pct")
  expect_identical(cr$catalogue$categorie[ids == "raw::fumeur"],
                   "Autres variables")
  # La colonne brute numérique est calculée en moyenne
  expect_identical(cr$calculs[["raw::distance_km"]]$mode, "moyenne")
})

test_that("agrégation NA-safe : somme, moyenne, ratio et incidence", {
  profil_charger_contexte()
  somme <- list(mode = "somme", val = c(1, NA, 3))
  expect_equal(profil_calculer_region(somme, 1:3), 4)
  expect_true(is.na(profil_calculer_region(list(mode = "somme",
                                                val = c(NA_real_, NA_real_)),
                                           1:2)))
  expect_true(is.na(profil_calculer_region(list(mode = "moyenne",
                                                val = c(NA_real_, NA_real_)),
                                           1:2)))
  expect_equal(profil_calculer_region(list(mode = "moyenne",
                                           val = c(2, NA, 4)), 1:3), 3)

  # Ratio : somme(num) / somme(den), dénominateur > 0 seulement
  ratio <- list(mode = "ratio", num = c(1, 0, NA, 1), den = c(1, 1, 1, 0))
  expect_equal(profil_calculer_region(ratio, 1:4), 100)
  ratio_zero <- list(mode = "ratio", num = c(1, 2), den = c(0, NA))
  expect_true(is.na(profil_calculer_region(ratio_zero, 1:2)))
  ratio_na <- list(mode = "ratio", num = c(NA_real_, NA_real_),
                   den = c(NA_real_, NA_real_))
  expect_true(is.na(profil_calculer_region(ratio_na, 1:2)))
  # TPR non plafonné : 3 confirmés / 2 testés = 150 %
  ratio_cap <- list(mode = "ratio", num = c(3, 0), den = c(2, 0))
  expect_equal(profil_calculer_region(ratio_cap, 1:2), 150)

  # Incidence : population par district = max puis somme (pas somme brute)
  inc <- list(mode = "incidence", num = c(10, 20, 5, 5),
              pop = c(100, 200, 50, 50),
              district = c("D1", "D1", "D2", "D2"))
  expect_equal(profil_calculer_region(inc, 1:4), 1000 * 40 / 250)
  inc_zero <- list(mode = "incidence", num = c(3, 4), pop = c(0, NA),
                   district = c("D1", "D2"))
  expect_true(is.na(profil_calculer_region(inc_zero, 1:2)))
  pop <- list(mode = "population", pop = c(100, 200, 50, 50),
              district = c("D1", "D1", "D2", "D2"))
  expect_equal(profil_calculer_region(pop, 1:4), 250)
})

test_that("rattachement régional : noms normalisés, préfixes et repli GPS", {
  profil_charger_contexte()
  skip_if_not(file.exists("gadm_cache/CMR_L1.rds"), "gadm_cache absent")
  poly <- profil_charger_pays("CMR")
  expect_false(is.null(poly))
  expect_equal(nrow(poly), 10L)

  d <- tibble::tibble(
    region_nom = c("Région Nord", "adamaoua", "EXTREME-NORD", "Inconnue"),
    latitude = c(NA, NA, NA, NA), longitude = c(NA, NA, NA, NA)
  )
  a <- profil_associer_regions(d, poly)
  expect_identical(a$n_ok, 3L)
  expect_identical(a$n_ko, 1L)
  expect_identical(as.character(a$d$.nom_region[1:3]),
                   c("Nord", "Adamaoua", "Extrême-Nord"))
  expect_true("Inconnue" %in% a$exemples_ko)

  # Repli spatial : point GPS sans nom de région (Adamaoua)
  d2 <- tibble::tibble(region_nom = c(NA_character_, NA_character_),
                       latitude = c(7.2, 7.3), longitude = c(13.2, 13.25))
  a2 <- profil_associer_regions(d2, poly)
  expect_identical(a2$n_ok, 2L)
  expect_identical(unique(as.character(a2$d$.nom_region)), "Adamaoua")
})

test_that("détection du pays : colonnes explicites, noms de régions, défaut CMR", {
  profil_charger_contexte()
  skip_if_not(file.exists("gadm_cache/CMR_L1.rds"), "gadm_cache absent")
  d <- profil_fixture()
  expect_identical(profil_detecter_pays(d, c("CMR", "TCD")), "CMR")
  d_iso <- tibble::tibble(iso3 = c("TCD", "TCD"), region_nom = c("Logone", "Mayo"))
  expect_identical(profil_detecter_pays(d_iso, c("CMR", "TCD")), "TCD")
  d_pays <- tibble::tibble(pays = c("Tchad", "Tchad"))
  expect_identical(profil_detecter_pays(d_pays, c("CMR", "TCD")), "TCD")
  expect_identical(profil_detecter_pays(tibble::tibble(x = 1), c("CMR", "TCD")),
                   "CMR")
  expect_true(is.na(profil_detecter_pays(d, character(0))))
})

test_that("préparation, agrégation par région et figure complète (fixture CMR)", {
  profil_charger_contexte()
  skip_if_not(file.exists("gadm_cache/CMR_L1.rds"), "gadm_cache absent")
  skip_if_not(file.exists("gadm_cache/_all_L1.rds"), "cache GADM fusionné absent")
  skip_if_not_installed("ggplot2")

  d <- profil_fixture()
  prep <- profil_preparer(d, "CMR")
  expect_true(isTRUE(prep$ok))
  expect_identical(prep$n_total, 6L)
  expect_identical(prep$n_ok, 6L)
  expect_identical(prep$n_ko, 0L)
  expect_equal(nrow(prep$regions), 2L)
  expect_equal(nrow(prep$regions_all), 10L)
  expect_length(prep$regions_sans_donnees, 8L)

  reg <- prep$regions
  noms <- reg$NAME_1
  pos <- stats::setNames(reg$pct_positifs, noms)
  expect_equal(unname(pos[["Adamaoua"]]), 100 * 2 / 3)
  expect_equal(unname(pos[["Extrême-Nord"]]), 50)
  obs <- stats::setNames(reg$n_obs, noms)
  expect_identical(unname(obs[["Adamaoua"]]), 4L)
  expect_identical(unname(obs[["Extrême-Nord"]]), 2L)
  # Moyenne brute et % binaire brut
  dist <- stats::setNames(reg[["raw::distance_km"]], noms)
  expect_equal(unname(dist[["Adamaoua"]]), 2.5)
  expect_equal(unname(dist[["Extrême-Nord"]]), 5.5)
  fum <- stats::setNames(reg[["raw::fumeur"]], noms)
  expect_equal(unname(fum[["Adamaoua"]]), 50)
  # 0 réel (aucun fumeur) reste 0, pas NA
  expect_equal(unname(fum[["Extrême-Nord"]]), 0)
  # Hémoglobine absente pour Extrême-Nord -> NA (jamais 0)
  hb <- stats::setNames(reg$hb_moyenne, noms)
  expect_equal(unname(hb[["Adamaoua"]]), mean(c(9.5, 12.1, 7.2)))
  expect_true(is.na(hb[["Extrême-Nord"]]))

  # Figure : un seul ggplot, hauteur adaptative, méta cohérentes
  fig <- profil_construire_figure(
    prep, var_carte = "pct_positifs",
    vars_fiches = c("pct_positifs", "hb_moyenne", "raw::distance_km",
                    "pct_femmes"),
    palette = "viridis", tri = "valeur",
    etiquettes = TRUE, rappels = TRUE
  )
  expect_false(is.null(fig))
  expect_s3_class(fig$plot, "ggplot")
  expect_true(is.finite(fig$height_unit) && fig$height_unit >= 70)
  expect_identical(fig$width_in, 15)
  expect_identical(fig$meta$n_regions, 2L)
  expect_identical(fig$meta$n_cards, 2L)
  expect_identical(fig$meta$n_autres, 0L)
  expect_identical(fig$meta$var_carte, "pct_positifs")
  # ggplotGrob mesure le texte : ouvrir un périphérique temporaire pour ne pas
  # laisser un Rplots.pdf à la racine du projet.
  dev_tmp <- tempfile(fileext = ".png")
  grDevices::png(dev_tmp)
  expect_no_error(ggplot2::ggplotGrob(fig$plot))
  grDevices::dev.off()
  unlink(dev_tmp)

  # Variable sans aucune valeur -> pas de figure (validation ensuite)
  prep_vide <- prep
  prep_vide$regions$pct_irs <- NA_real_
  expect_null(profil_construire_figure(prep_vide, "pct_irs", "pct_irs"))
  expect_null(profil_construire_figure(NULL, "pct_positifs", "pct_positifs"))

  # Export image (même mécanisme que le module)
  png <- tempfile(fileext = ".png")
  on.exit(unlink(png), add = TRUE)
  dev_png <- if (requireNamespace("ragg", quietly = TRUE)) ragg::agg_png else "png"
  expect_no_error(ggplot2::ggsave(
    png, fig$plot, device = dev_png, width = fig$width_in,
    height = fig$width_in * fig$height_unit / 100,
    units = "in", dpi = 96, bg = "white", limitsize = FALSE
  ))
  expect_true(file.exists(png) && file.info(png)$size > 1000)
})

test_that("préparation : jeux vides ou non rattachables renvoient un motif clair", {
  profil_charger_contexte()
  skip_if_not(file.exists("gadm_cache/CMR_L1.rds"), "gadm_cache absent")

  p0 <- profil_preparer(data.frame(), "CMR")
  expect_false(isTRUE(p0$ok))
  expect_identical(p0$raison, "donnees_vides")
  expect_true(nzchar(profil_message_echec(p0)))

  p1 <- profil_preparer(tibble::tibble(region_nom = c("Atlantide", "Mu"),
                                       cas_confirmes = c(1, 2),
                                       cas_testes = c(10, 10)), "CMR")
  expect_false(isTRUE(p1$ok))
  expect_identical(p1$raison, "aucune_region")
  expect_true(grepl("CMR", profil_message_echec(p1), fixed = TRUE))

  p2 <- profil_preparer(tibble::tibble(region_nom = "Adamaoua"), "ZZZ")
  expect_false(isTRUE(p2$ok))
  expect_identical(p2$raison, "polygone_indisponible")
})

test_that("module : UI complète et validation sans données", {
  profil_charger_contexte()
  skip_if_not_installed("shiny")
  skip_if_not_installed("bs4Dash")
  skip_if_not_installed("shinyWidgets")
  racine <- profil_racine()
  oldwd <- getwd()
  if (!identical(oldwd, racine)) {
    setwd(racine)
    on.exit(setwd(oldwd), add = TRUE)
  }
  source("R/mod_profil_regional.R", encoding = "UTF-8")

  ui <- mod_profil_regional_ui("profil_regional")
  html <- paste(as.character(ui), collapse = "\n")
  for (id in c("profil_regional-pays", "profil_regional-var_carte",
               "profil_regional-vars_fiches", "profil_regional-palette",
               "profil_regional-tri", "profil_regional-etiquettes",
               "profil_regional-rappels", "profil_regional-export_png",
               "profil_regional-export_pdf")) {
    expect_true(grepl(id, html, fixed = TRUE), info = id)
  }

  statut <- function(expr) {
    tryCatch({ force(expr); "OK" },
             shiny.silent.error = function(e) "SILENCIEUX",
             error = function(e) paste("ERREUR:", conditionMessage(e)))
  }
  rv <- shiny::reactiveValues(visited_tabs = "profil_regional")
  testServer(mod_profil_regional_server,
             args = list(df = shiny::reactive(tibble::tibble()), rv_global = rv), {
    html_infos <- paste(as.character(output$infos_qualite), collapse = " ")
    expect_true(grepl("Aucune donnée chargée", html_infos, fixed = TRUE))
    expect_identical(statut(output$figure_ui), "SILENCIEUX")
  })
})
