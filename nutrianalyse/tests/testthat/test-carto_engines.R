# Tests des moteurs cartographiques prédictif et d'intelligence géographique.
# Les fonctions pures sont vérifiées sur de petits objets sf construits en local.

source("../../utils.R", chdir = TRUE)
source("../../carto_intelligence_engine.R", chdir = TRUE)
source("../../carto_predictive_engine.R", chdir = TRUE)

make_sf <- function(gam = c(8, 16, 25), n = c(2000, 6000, 12000),
                    priority = c(30, 65, 90),
                    effort = c("Faible", "Modéré", "Élevé"),
                    side = 0.1) {
  carre <- function(x0) {
    sf::st_polygon(list(rbind(
      c(x0, 0), c(x0 + side, 0), c(x0 + side, side),
      c(x0, side), c(x0, 0)
    )))
  }
  sf::st_sf(
    id = c("A", "B", "C"),
    GAM = gam,
    n = n,
    priority_score = priority,
    intervention_effort = effort,
    geometry = sf::st_sfc(carre(0), carre(1), carre(2), crs = 4326)
  )
}

test_that("predict_spatial_trend applique les facteurs de tendance", {
  res <- predict_spatial_trend(make_sf(), "GAM")

  expect_equal(res$trend_factor, c(0.97, 1.02, 1.05))
  expect_equal(res$predicted_value, c(7.76, 16.32, 26.25))
  expect_equal(res$prob_increase, c(0.25, 0.50, 0.75))
  expect_equal(
    res$prediction_class,
    c("Amélioration probable", "Stable probable", "Risque augmentation")
  )
})

test_that("calc_regional_benchmark compare la région au national et aux similaires", {
  d <- make_sf(gam = c(10, 12, 20))
  res <- calc_regional_benchmark(d, "A", "GAM")

  expect_equal(res$region, "A")
  expect_equal(res$value, 10)
  expect_equal(res$national_mean, 14)
  expect_equal(res$national_sd, sd(c(10, 12, 20)))
  expect_equal(res$vs_national, -4)
  expect_equal(res$similar_regions, 1)
  expect_equal(res$similar_mean, 12)
  expect_equal(res$vs_similar, -2)
  expect_equal(res$percentile, 0)
})

test_that("calc_accessibility classe densité et effort d'intervention", {
  res <- calc_accessibility(make_sf(), "n")

  expect_true(all(c("area_km2", "pop_density", "accessibility",
                    "intervention_effort") %in% names(res)))
  expect_equal(res$accessibility,
               c("Modérée", "Modérée", "Haute (urbain)"))
  expect_equal(res$intervention_effort, c("Modéré", "Modéré", "Faible"))
})

test_that("allocate_resources respecte le budget et pondère l'accès", {
  res <- allocate_resources(make_sf(), budget_percent = 0.70)

  expect_equal(res$id, c("B", "C", "A"))
  expect_equal(res$allocation_score, c(65, 63, 45))
  expect_equal(res$budget_allocated, c(TRUE, FALSE, FALSE))
  expect_equal(res$resource_level, c(
    "Ressources PARTIELLES",
    "Ressources PRIORITÉ SECONDAIRE",
    "Ressources PRIORITÉ SECONDAIRE"
  ))
})

test_that("calc_performance_trend interprète les pentes", {
  expect_equal(calc_performance_trend(12, 2020)$trend, "Insuffisantes données")
  expect_true(is.na(calc_performance_trend(12, 2020)$slope))

  rapide <- calc_performance_trend(c(10, 12, 14, 16), 2020:2023)
  expect_equal(rapide$trend, "Aggravation rapide")
  expect_equal(rapide$slope, 2)
  expect_equal(rapide$direction, "↑")

  lent <- calc_performance_trend(c(10, 10.2, 10.4, 10.6), 2020:2023)
  expect_equal(lent$trend, "Aggravation lente")
  expect_equal(lent$slope, 0.2)

  ameliore_lent <- calc_performance_trend(c(20, 19.8, 19.6, 19.4), 2020:2023)
  expect_equal(ameliore_lent$trend, "Amélioration lente")
  expect_equal(ameliore_lent$direction, "↓")

  ameliore_rapide <- calc_performance_trend(c(20, 18, 16, 14), 2020:2023)
  expect_equal(ameliore_rapide$trend, "Amélioration rapide")
  expect_equal(ameliore_rapide$slope, -2)
})

test_that("calc_synergy_opportunities identifie les zones doublement hautes", {
  d <- make_sf(gam = c(8, 16, 25))
  d$SAM <- c(5, 10, 20)
  res <- calc_synergy_opportunities(d, "GAM", "SAM")

  expect_equal(res$both_high, c(FALSE, FALSE, TRUE))
  expect_equal(res$synergy_score, c(0, 0, 100))
  expect_match(res$synergy_opportunity[3], "Haute opportunité", fixed = TRUE)
  expect_match(res$synergy_opportunity[1], "ciblées séparément", fixed = TRUE)
})

test_that("calc_prevalence_ic gère les méthodes et les effectifs nuls", {
  na <- calc_prevalence_ic(0, 0)
  expect_true(is.na(na$lower) && is.na(na$upper))

  exact <- calc_prevalence_ic(5, 10, "clopper-pearson")
  expect_equal(exact$lower, 18.7, tolerance = 0.1)
  expect_equal(exact$upper, 81.3, tolerance = 0.1)

  wilson <- calc_prevalence_ic(5, 10, "wilson")
  expect_equal(wilson$lower, 23.66, tolerance = 0.1)
  expect_equal(wilson$upper, 76.34, tolerance = 0.1)

  normal <- calc_prevalence_ic(5, 10, "normal")
  expect_equal(normal$lower, 19.0, tolerance = 0.1)
  expect_equal(normal$upper, 81.0, tolerance = 0.1)
})

test_that("add_ic_to_sf ajoute des bornes Wilson cohérentes", {
  res <- add_ic_to_sf(make_sf(gam = c(10, 20, 30)), "GAM", "n")

  expect_true(all(c("ic_low", "ic_high") %in% names(res)))
  expect_true(all(res$ic_low <= res$GAM & res$GAM <= res$ic_high))
  expect_true(all(res$ic_low >= 0 & res$ic_high <= 100))
})

test_that("gen_sparkline_html produit un SVG ou un repli N/A", {
  expect_match(gen_sparkline_html(c(NA, 5)), "N/A", fixed = TRUE)
  expect_match(gen_sparkline_html(c(5, 5, 5)), "<svg", fixed = TRUE)
  expect_match(gen_sparkline_html(c(5, 10, 7)), "stroke='#008DC9'", fixed = TRUE)
})

test_that("calc_intervention_priority calcule scores et classements", {
  res <- calc_intervention_priority(make_sf(gam = c(8, 16, 60)), "GAM", "n")

  expect_equal(res$id, c("C", "B", "A"))
  expect_equal(res$n_affected, c(7200, 960, 160))
  expect_equal(res$priority_class[1], "CRITIQUE - Action immédiate")
  expect_equal(res$priority_color[1], "#8b0000")
  expect_true(all(res$priority_score >= 0))
  expect_true(all(nzchar(res$recommendation)))
})

test_that("gen_region_report situe la région par rapport au national", {
  d <- make_sf()

  expect_match(gen_region_report(d, "C", "GAM", "n"), "## C", fixed = TRUE)
  expect_match(gen_region_report(d, "C", "GAM", "n"), "25%", fixed = TRUE)
  expect_match(gen_region_report(d, "C", "GAM", "n"), "AU-DESSUS", fixed = TRUE)
  expect_match(gen_region_report(d, "A", "GAM", "n"), "EN-DESSOUS", fixed = TRUE)
  expect_equal(gen_region_report(d, "Z", "GAM", "n"), "Région non trouvée")
})

test_that("summary_geographic trie et catégorise les régions", {
  res <- summary_geographic(make_sf(gam = c(8, 12, 16)), "GAM", "n")

  expect_equal(res$rank, 1:3)
  expect_equal(res$id, c("C", "B", "A"))
  expect_equal(res$category, c("Critique", "Sérieux", "Pauvre"))
})

test_that("export_spatial_data écrit un CSV sans géométrie", {
  fichier <- tempfile(fileext = ".csv")
  res <- export_spatial_data(make_sf(), format = "csv", filename = fichier)

  expect_match(res, "Exporté", fixed = TRUE)
  expect_true(file.exists(fichier))
  contenu <- utils::read.csv(fichier, stringsAsFactors = FALSE)
  expect_false("geometry" %in% names(contenu))
  expect_equal(contenu$id, c("A", "B", "C"))
})

source("../../carto_server_helpers.R", chdir = TRUE)
source("../../carto_expert_engine.R", chdir = TRUE)

test_that("calc_jenks_breaks produit classes, labels et couleurs", {
  res <- calc_jenks_breaks(seq(1, 45, by = 4), n_classes = 5)

  expect_length(res$breaks, 6)
  expect_length(res$labels, 5)
  expect_length(res$colors, 5)
  expect_equal(res$style, "jenks")
  expect_equal(res$n_classes, 5)
  expect_true(all(grepl("%$", res$labels)))
  expect_true(all(grepl("^#", res$colors)))

  quant <- calc_jenks_breaks(1:20, n_classes = 4, style = "quantile")
  expect_length(quant$breaks, 5)
  expect_equal(quant$style, "quantile")

  vide <- calc_jenks_breaks(NA_real_, n_classes = 5)
  expect_equal(vide$style, "error")
  expect_length(vide$colors, 1)
  expect_equal(vide$labels, "Pas de données")
})

test_that("fast_agg_by_zone agrège par zone et ignore les zones vides", {
  d <- data.frame(
    region = c("A", "A", "B", NA, "", "B"),
    GAM = c(10, 20, 30, 40, 50, NA)
  )

  avec_ind <- fast_agg_by_zone(d, "region", "GAM")
  avec_ind <- avec_ind[order(avec_ind$Zone), ]
  expect_equal(avec_ind$Zone, c("A", "B"))
  expect_equal(avec_ind$n, c(2, 2))
  expect_equal(avec_ind$value, c(15, 30))

  sans_ind <- fast_agg_by_zone(d, "region")
  sans_ind <- sans_ind[order(sans_ind$Zone), ]
  expect_equal(sans_ind$n, c(2, 2))
  expect_false("value" %in% names(sans_ind))

  expect_null(fast_agg_by_zone(d, NULL))
  expect_null(fast_agg_by_zone(d, "absente"))
})

test_that("resolve_geo_col retombe sur region", {
  expect_equal(resolve_geo_col(list(region = "zone")), "zone")
  expect_equal(resolve_geo_col(list()), "region")
  expect_equal(resolve_geo_col(NULL), "region")
})
