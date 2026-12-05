# Vérifie le module Géolocalisation avancée en isolation.
# Scénario A : coordonnées explicites, coloration, matrice de distance,
# carte, heatmap, clustering et 4 exports réels.
# Scénario B : adresses simulées (sans réseau) et note d'export.
# Scénario C : agrégation administrative simulée.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(advancedGeolocationUI("geo"))
ids <- c(
  "geo-geo_location_source", "geo-geo_col_selection", "geo-geo_indicator_ui",
  "geo-geo_n_clusters", "geo-geo_geocode", "geo-geo_map", "geo-geo_heatmap",
  "geo-geo_clustering_plot", "geo-geo_distance_heatmap",
  "geo-geo_spatial_report", "geo-geo_dl_clusters", "geo-geo_dl_geojson",
  "geo-geo_dl_shapefile", "geo-geo_dl_kml", "geo-geo_export_note"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_ADVANCED_GEOLOCATION_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_ADVANCED_GEOLOCATION_UI_OK |", length(ids), "IDs namespacés\n")

set.seed(61)
n <- 60
d <- data.frame(
  lat = runif(n, 6.0, 12.5),
  lon = runif(n, -4.0, 3.0),
  GAM = rbinom(n, 1, 0.12),
  adresse = paste0("Village ", seq_len(n)),
  region = rep(c("Nord", "Sud", "Est"), each = 20),
  district = rep(c("D1", "D2"), length.out = n),
  stringsAsFactors = FALSE
)

expect_out <- function(output, name, classes = NULL) {
  val <- output[[name]]
  if (is.null(val)) stop("Sortie vide : ", name)
  if (!is.null(classes) && !inherits(val, classes)) {
    stop("Classe inattendue pour ", name, " : ",
         paste(class(val), collapse = "/"))
  }
  invisible(val)
}

server_args <- list(
  data_reactive = shiny::reactive(d),
  lang = shiny::reactive("fr"),
  audit_log = NULL
)

# ── Scénario A : coordonnées explicites + exports ──────────────────────────
ok1 <- tryCatch({
  shiny::testServer(advancedGeolocationServer, args = server_args, {
    session$setInputs(
      geo_location_source = "explicit",
      geo_lat_col = "lat",
      geo_lon_col = "lon",
      geo_indicator = "GAM",
      geo_n_clusters = 3,
      geo_geocode = 1,
      geo_distance_matrix = TRUE
    )
    session$flushReact()

    sc <- spatial_clusters()
    if (is.null(sc)) stop("Clustering spatial vide")
    if (length(unique(sc$.geo_cluster)) != 3)
      stop("Clusters spatiaux : ", length(unique(sc$.geo_cluster)))

    # Sélecteurs dynamiques et carte
    expect_out(output, "geo_col_selection")
    expect_out(output, "geo_lat_ui")
    expect_out(output, "geo_lon_ui")
    expect_out(output, "geo_indicator_ui")
    expect_out(output, "geo_map")
    expect_out(output, "geo_heatmap")
    expect_out(output, "geo_clustering_plot", "json")
    expect_out(output, "geo_distance_heatmap", "json")
    expect_out(output, "geo_spatial_report")

    # Exports réels
    p_csv <- expect_out(output, "geo_dl_clusters", "character")
    if (!file.exists(p_csv)) stop("Export clusters CSV absent")
    csv <- utils::read.csv(p_csv, check.names = FALSE)
    if (!all(c("cluster", "lat", "lon", "size") %in% names(csv)))
      stop("Colonnes CSV manquantes : ", paste(names(csv), collapse = ", "))
    if (nrow(csv) != 3) stop("Export clusters : ", nrow(csv), " lignes")

    p_geojson <- expect_out(output, "geo_dl_geojson", "character")
    if (!file.exists(p_geojson) || file.info(p_geojson)$size == 0)
      stop("Export GeoJSON absent ou vide")
    gj <- sf::read_sf(p_geojson)
    if (nrow(gj) != nrow(sc)) stop("GeoJSON : ", nrow(gj), " entités")

    p_kml <- expect_out(output, "geo_dl_kml", "character")
    if (!file.exists(p_kml) || file.info(p_kml)$size == 0)
      stop("Export KML absent ou vide")

    p_zip <- expect_out(output, "geo_dl_shapefile", "character")
    if (!file.exists(p_zip) || file.info(p_zip)$size == 0)
      stop("Export Shapefile ZIP absent ou vide")
    shp_entries <- utils::unzip(p_zip, list = TRUE)$Name
    if (!any(grepl("\\.shp$", shp_entries)))
      stop("Archive sans .shp : ", paste(shp_entries, collapse = ", "))

    cat("scénario A        : coordonnées explicites | 3 clusters |",
        nrow(sc), "observations\n")
    cat("exports           :", nrow(csv), "clusters CSV |",
        nrow(gj), "entités GeoJSON |", length(shp_entries), "fichiers SHP\n")
  })
  TRUE
}, error = function(e) {
  cat("MOD_ADVANCED_GEOLOCATION_FAIL (scénario A):", conditionMessage(e), "\n")
  FALSE
})

# ── Scénario B : adresses simulées (sans réseau) ───────────────────────────
ok2 <- if (ok1) tryCatch({
  shiny::testServer(advancedGeolocationServer, args = server_args, {
    session$setInputs(
      geo_location_source = "address",
      geo_address_col = "adresse",
      geo_real_geocode = FALSE,
      geo_indicator = "__cluster_size__",
      geo_n_clusters = 4,
      geo_geocode = 1
    )
    session$flushReact()

    sc <- spatial_clusters()
    if (is.null(sc)) stop("Clustering spatial vide (adresses)")
    if (!isTRUE(geo_is_simulated(sc))) stop("Coordonnées non marquées comme simulées")
    expect_out(output, "geo_address_ui")
    expect_out(output, "geo_map")
    expect_out(output, "geo_export_note")
    p_csv <- expect_out(output, "geo_dl_clusters", "character")
    csv <- utils::read.csv(p_csv, check.names = FALSE)
    if (!all(csv$simule)) stop("CSV non marqué comme simulé")
    cat("scénario B        : adresses simulées | note d'export affichée\n")
  })
  TRUE
}, error = function(e) {
  cat("MOD_ADVANCED_GEOLOCATION_FAIL (scénario B):", conditionMessage(e), "\n")
  FALSE
}) else FALSE

# ── Scénario C : agrégation administrative simulée ─────────────────────────
ok3 <- if (ok1 && ok2) tryCatch({
  shiny::testServer(advancedGeolocationServer, args = server_args, {
    session$setInputs(
      geo_location_source = "admin",
      geo_region_col = "region",
      geo_district_col = "district",
      geo_indicator = "GAM",
      geo_n_clusters = 2,
      geo_geocode = 1
    )
    session$flushReact()

    expect_out(output, "geo_region_ui")
    expect_out(output, "geo_district_ui")
    expect_out(output, "geo_map")
    expect_out(output, "geo_spatial_report")
    cat("scénario C        : agrégation administrative simulée\n")
  })
  TRUE
}, error = function(e) {
  cat("MOD_ADVANCED_GEOLOCATION_FAIL (scénario C):", conditionMessage(e), "\n")
  FALSE
}) else FALSE

if (ok1 && ok2 && ok3) {
  cat("CHECK_MOD_ADVANCED_GEOLOCATION_OK | 3 scénarios, 17 sorties\n")
} else {
  quit(status = 1)
}
