# Vérifie le module Géolocalisation avancée en isolation : sources explicites,
# adresses simulées, agrégation administrative, k-means reproductible, matrice
# Haversine, rapport spatial, exports réels et garde-fous.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(advancedGeolocationUI("geo"))
ids <- c(
  "geo-geo_location_source", "geo-geo_col_selection", "geo-geo_indicator_ui",
  "geo-geo_n_clusters", "geo-geo_radius_km", "geo-geo_distance_matrix",
  "geo-geo_geocode", "geo-geo_map", "geo-geo_heatmap",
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

plain_text <- function(x) {
  txt <- paste(as.character(x), collapse = " ")
  txt <- gsub("<[^>]+>", "", txt)
  txt <- gsub("&gt;", ">", txt, fixed = TRUE)
  txt <- gsub("&lt;", "<", txt, fixed = TRUE)
  txt <- gsub("&amp;", "&", txt, fixed = TRUE)
  gsub("[[:space:]]+", " ", txt)
}
ui_text <- function(x) {
  if (is.list(x) && !is.null(x$html)) x <- x$html
  gsub("[[:space:]]+", " ", paste(as.character(x), collapse = " "))
}
same_num <- function(a, b, tol = 1e-8) {
  a <- as.numeric(a); b <- as.numeric(b)
  if (length(a) != length(b)) return(FALSE)
  if (length(a) == 0) return(TRUE)
  all((is.na(a) & is.na(b)) |
        (!is.na(a) & !is.na(b) & abs(a - b) <= tol))
}
haversine_km <- function(lon1, lat1, lon2, lat2) {
  R <- 6371
  dlat <- (lat2 - lat1) * pi / 180
  dlon <- (lon2 - lon1) * pi / 180
  a <- sin(dlat / 2)^2 + cos(lat1 * pi / 180) * cos(lat2 * pi / 180) *
    sin(dlon / 2)^2
  R * 2 * atan2(sqrt(a), sqrt(1 - a))
}
plotly_json <- function(val) {
  jsonlite::fromJSON(as.character(val), simplifyVector = FALSE)
}
plotly_data <- function(j) {
  dat <- j$data
  if (is.null(dat)) dat <- j$x$data
  if (is.null(dat) || length(dat) == 0) stop("Données Plotly absentes")
  dat
}
plotly_z <- function(j) {
  dat <- plotly_data(j)
  z <- dat[[1]]$z
  if (is.null(z)) stop("Matrice z absente du graphique Plotly")
  if (is.matrix(z)) return(z)
  do.call(rbind, lapply(z, as.numeric))
}
expect_silent_error <- function(expr, label) {
  err <- tryCatch({ force(expr); NULL }, error = function(e) e)
  if (is.null(err) || !inherits(err, "shiny.silent.error"))
    stop(label, " : erreur silencieuse attendue")
  invisible(err)
}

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

# Attendu pour le scénario explicite : même graine et mêmes coordonnées.
coords_a <- as.matrix(d[, c("lat", "lon")])
set.seed(3742)
km_a <- kmeans(coords_a, centers = 3, nstart = 10)
cent_a <- km_a$centers
size_a <- as.integer(table(km_a$cluster))
order_a <- order(cent_a[, 1], cent_a[, 2])
dist_a <- matrix(0, 3, 3)
for (i in 1:3) for (j in 1:3)
  dist_a[i, j] <- haversine_km(cent_a[i, 2], cent_a[i, 1],
                               cent_a[j, 2], cent_a[j, 1])
dimnames(dist_a) <- list(paste0("C", 1:3), paste0("C", 1:3))

ok <- tryCatch({
  rv <- shiny::reactiveVal(d)
  shiny::testServer(
    advancedGeolocationServer,
    args = list(data_reactive = rv, lang = shiny::reactive("fr"),
                audit_log = NULL),
    {
      expect_out <- function(name, classes = NULL) {
        val <- output[[name]]
        if (is.null(val)) stop("Sortie vide : ", name)
        if (!is.null(classes) && !inherits(val, classes)) {
          stop("Classe inattendue pour ", name, " : ",
               paste(class(val), collapse = "/"))
        }
        invisible(val)
      }

      # ── Scénario A : coordonnées explicites ──────────────────────────────
      session$setInputs(
        geo_location_source = "explicit",
        geo_lat_col = "lat",
        geo_lon_col = "lon",
        geo_indicator = "GAM",
        geo_n_clusters = 3,
        geo_radius_km = 50,
        geo_geocode = 1,
        geo_distance_matrix = 1
      )
      session$flushReact()

      lat_ui <- ui_text(expect_out("geo_lat_ui"))
      lon_ui <- ui_text(expect_out("geo_lon_ui"))
      ind_ui <- ui_text(expect_out("geo_indicator_ui"))
      for (motif in c('id="proxy1-geo_lat_col"', 'value="lat"'))
        if (!grepl(motif, lat_ui, fixed = TRUE))
          stop("Sélecteur latitude incomplet : ", motif)
      for (motif in c('id="proxy1-geo_lon_col"', 'value="lon"'))
        if (!grepl(motif, lon_ui, fixed = TRUE))
          stop("Sélecteur longitude incomplet : ", motif)
      for (motif in c('id="proxy1-geo_indicator"', "GAM",
                      "__cluster_size__"))
        if (!grepl(motif, ind_ui, fixed = TRUE))
          stop("Sélecteur d'indicateur incomplet : ", motif)

      sc <- spatial_clusters()
      if (is.null(sc)) stop("Clustering spatial vide")
      if (nrow(sc) != n) stop("Clustering : ", nrow(sc), " observations / ", n)
      if (!same_num(sc$.geo_cluster, km_a$cluster))
        stop("Affectation des clusters différente de k-means")
      if (!same_num(sc$.geo_cluster_size, size_a[km_a$cluster]))
        stop("Tailles de clusters incohérentes")
      cent_sc <- sc |>
        dplyr::select(.geo_cluster, .geo_cluster_lat, .geo_cluster_lon) |>
        dplyr::distinct() |>
        dplyr::arrange(.geo_cluster)
      if (!same_num(cent_sc$.geo_cluster_lat, cent_a[, 1]) ||
          !same_num(cent_sc$.geo_cluster_lon, cent_a[, 2]))
        stop("Centroïdes de clusters incohérents")
      if (!identical(geo_is_simulated(sc), FALSE))
        stop("Coordonnées explicites marquées comme simulées")

      cv <- color_values()
      if (!same_num(cv$.geo_color_val, d$GAM))
        stop("Coloration par l'indicateur incohérente")
      session$setInputs(geo_indicator = "__cluster_size__")
      session$flushReact()
      cv2 <- color_values()
      if (!same_num(cv2$.geo_color_val, cv2$.geo_cluster_size))
        stop("Coloration par taille de cluster incohérente")

      expect_out("geo_col_selection")
      expect_out("geo_map")
      expect_out("geo_heatmap")
      cluster_json <- as.character(expect_out("geo_clustering_plot", "json"))
      for (motif in c("K-means", "Longitude", "Latitude"))
        if (!grepl(motif, cluster_json, fixed = TRUE))
          stop("Graphique de clustering incomplet : ", motif)

      # ── Matrice Haversine (ordre des centroïdes du graphique) ────────────
      dj <- plotly_json(expect_out("geo_distance_heatmap", "json"))
      z <- plotly_z(dj)
      cent_plot <- sc |>
        dplyr::select(.geo_cluster, .geo_cluster_lat, .geo_cluster_lon) |>
        dplyr::distinct()
      dist_plot <- matrix(0, nrow(cent_plot), nrow(cent_plot))
      for (i in seq_len(nrow(cent_plot))) {
        for (j in seq_len(nrow(cent_plot))) {
          dist_plot[i, j] <- haversine_km(
            cent_plot$.geo_cluster_lon[i], cent_plot$.geo_cluster_lat[i],
            cent_plot$.geo_cluster_lon[j], cent_plot$.geo_cluster_lat[j]
          )
        }
      }
      labels_plot <- paste0("C", cent_plot$.geo_cluster)
      if (!identical(dim(z), dim(dist_plot)) ||
          !same_num(z, dist_plot, 1e-6))
        stop("Matrice de distances Haversine incohérente")
      if (!identical(as.character(unlist(plotly_data(dj)[[1]]$x)), labels_plot) ||
          !identical(as.character(unlist(plotly_data(dj)[[1]]$y)), labels_plot))
        stop("Libellés des centroïdes incohérents")
      if (!grepl("Distances inter-clusters (km)", as.character(expect_out(
          "geo_distance_heatmap", "json")), fixed = TRUE))
        stop("Titre de la matrice de distances absent")

      # ── Rapport spatial ─────────────────────────────────────────────────
      report <- plain_text(expect_out("geo_spatial_report", "character"))
      bbox_lat <- range(sc$.geo_lat)
      bbox_lon <- range(sc$.geo_lon)
      dx <- haversine_km(bbox_lon[1], bbox_lat[1], bbox_lon[2], bbox_lat[1])
      dy <- haversine_km(bbox_lon[1], bbox_lat[1], bbox_lon[1], bbox_lat[2])
      density <- round(nrow(sc) / max(dx * dy, 0.01), 4)
      for (motif in c(
        "RAPPORT D'ANALYSE SPATIALE",
        "SOURCE: Colonnes latitude / longitude",
        "Nombre de clusters: 3",
        "Total observations: 60",
        "DISTRIBUTION PAR CLUSTER",
        paste0("Latitude : [ ", round(bbox_lat[1], 4), " , ",
               round(bbox_lat[2], 4), " ]"),
        paste0("Longitude : [ ", round(bbox_lon[1], 4), " , ",
               round(bbox_lon[2], 4), " ]"),
        paste0("DENSITÉ (obs/km²): ", density)
      )) {
        if (!grepl(motif, report, fixed = TRUE))
          stop("Rapport spatial incomplet : ", motif)
      }

      # ── Exports réels ───────────────────────────────────────────────────
      csv <- utils::read.csv(expect_out("geo_dl_clusters", "character"),
                             check.names = FALSE)
      if (nrow(csv) != 3 ||
          !all(c("cluster", "lat", "lon", "size", "simule") %in% names(csv)))
        stop("Structure du CSV clusters incohérente")
      csv <- csv[order(csv$cluster), , drop = FALSE]
      if (!same_num(csv$lat, cent_a[, 1]) ||
          !same_num(csv$lon, cent_a[, 2]) ||
          !same_num(csv$size, size_a) || any(csv$simule))
        stop("Valeurs du CSV clusters incohérentes")

      gj <- sf::read_sf(expect_out("geo_dl_geojson", "character"))
      if (nrow(gj) != n || any(gj$simule) ||
          !all(gj$source_coordonnees == "coordinates"))
        stop("GeoJSON incohérent")

      kml <- expect_out("geo_dl_kml", "character")
      if (!file.exists(kml) || file.info(kml)$size == 0)
        stop("Export KML absent")
      if (!any(grepl("<kml", readLines(kml, warn = FALSE), fixed = TRUE)))
        stop("Contenu KML invalide")

      zip_path <- expect_out("geo_dl_shapefile", "character")
      entries <- utils::unzip(zip_path, list = TRUE)$Name
      for (ext in c("\\.shp$", "\\.dbf$", "\\.shx$", "\\.prj$"))
        if (!any(grepl(ext, entries)))
          stop("Archive Shapefile sans ", ext)
      tmp <- tempfile("geo_shp_")
      dir.create(tmp)
      utils::unzip(zip_path, exdir = tmp)
      shp <- sf::st_read(list.files(tmp, pattern = "\\.shp$", full.names = TRUE)[1],
                         quiet = TRUE)
      # Le pilote Shapefile abrège les noms longs : on vérifie les champs
      # courts conservés et le marqueur de simulation, pas leur abréviation.
      if (nrow(shp) != n ||
          !all(c("cluster", "cl_lat", "cl_lon", "cl_size") %in% names(shp)) ||
          !"simule" %in% names(shp) || any(shp$simule) ||
          !any(grepl("prov", names(shp))))
        stop("Shapefile incohérent : n=", nrow(shp), " | simule=",
             if ("simule" %in% names(shp)) any(shp$simule) else "absent",
             " | noms=", paste(names(shp), collapse = ","))
      if (!is.null(output$geo_export_note))
        stop("Note d'export affichée pour des coordonnées explicites")

      # ── Scénario B : adresses simulées ───────────────────────────────────
      rv(d)
      session$setInputs(
        geo_location_source = "address",
        geo_address_col = "adresse",
        geo_real_geocode = FALSE,
        geo_indicator = "__cluster_size__",
        geo_n_clusters = 4,
        geo_geocode = 2
      )
      session$flushReact()

      sc_b <- spatial_clusters()
      if (is.null(sc_b) || nrow(sc_b) != n)
        stop("Clustering par adresses vide")
      if (!geo_is_simulated(sc_b) ||
          !all(sc_b$.geo_provider == "simulation") ||
          any(sc_b$.geo_lat < -5 | sc_b$.geo_lat > 15) ||
          any(sc_b$.geo_lon < -15 | sc_b$.geo_lon > 50))
        stop("Coordonnées simulées par adresse incohérentes")
      if (length(unique(sc_b$.geo_cluster)) != 4)
        stop("Nombre de clusters par adresses : ",
             length(unique(sc_b$.geo_cluster)))
      note_b <- plain_text(expect_out("geo_export_note"))
      for (motif in c("Coordonnées simulées", "_SIMULE", "simule = true"))
        if (!grepl(motif, note_b, fixed = TRUE))
          stop("Note d'export simulée incomplète : ", motif)
      csv_b <- utils::read.csv(expect_out("geo_dl_clusters", "character"),
                               check.names = FALSE)
      if (nrow(csv_b) != 4 || !all(csv_b$simule))
        stop("CSV simulé incohérent")
      gj_b <- sf::read_sf(expect_out("geo_dl_geojson", "character"))
      if (any(!gj_b$simule) ||
          any(gj_b$source_coordonnees != "simulation"))
        stop("GeoJSON simulé incohérent")
      report_b <- plain_text(expect_out("geo_spatial_report", "character"))
      for (motif in c("SOURCE: Adresses géocodées (mode démo)",
                      "ATTENTION: coordonnées SIMULÉES"))
        if (!grepl(motif, report_b, fixed = TRUE))
          stop("Rapport par adresses incomplet : ", motif)
      expect_out("geo_map")
      expect_out("geo_heatmap")

      # ── Scénario C : agrégation administrative ───────────────────────────
      rv(d)
      session$setInputs(
        geo_location_source = "admin",
        geo_region_col = "region",
        geo_district_col = "district",
        geo_indicator = "GAM",
        geo_n_clusters = 2,
        geo_geocode = 3
      )
      session$flushReact()

      sc_c <- spatial_clusters()
      if (is.null(sc_c) || nrow(sc_c) != n)
        stop("Clustering administratif vide")
      if (!geo_is_simulated(sc_c) ||
          !all(sc_c$.geo_provider == "simulation_admin") ||
          !all(sc_c$.geo_region == d$region))
        stop("Agrégation administrative incohérente")
      if (length(unique(sc_c$.geo_cluster)) != 2)
        stop("Nombre de clusters administratifs incohérent")
      report_c <- plain_text(expect_out("geo_spatial_report", "character"))
      for (motif in c("SOURCE: Divisions admin (mode démo)",
                      "ATTENTION: coordonnées SIMULÉES",
                      "INDICATEUR COLORATION: GAM"))
        if (!grepl(motif, report_c, fixed = TRUE))
          stop("Rapport administratif incomplet : ", motif)
      expect_out("geo_map")
      expect_out("geo_heatmap")
      expect_out("geo_region_ui")
      expect_out("geo_district_ui")

      # ── Scénario D : garde-fous ──────────────────────────────────────────
      d_bad <- d
      d_bad$lat[1:2] <- c(100, -100)
      d_bad$lon[3] <- 200
      rv(d_bad)
      session$setInputs(
        geo_location_source = "explicit",
        geo_lat_col = "lat",
        geo_lon_col = "lon",
        geo_indicator = "GAM",
        geo_n_clusters = 3,
        geo_geocode = 4
      )
      session$flushReact()
      sc_bad <- spatial_clusters()
      if (is.null(sc_bad) || nrow(sc_bad) != n - 3)
        stop("Coordonnées hors bornes non filtrées")
      if (any(sc_bad$.geo_lat < -90 | sc_bad$.geo_lat > 90) ||
          any(sc_bad$.geo_lon < -180 | sc_bad$.geo_lon > 180))
        stop("Coordonnées invalides conservées")

      rv(d[1:2, ])
      session$setInputs(geo_geocode = 5)
      session$flushReact()
      if (!is.null(geocoded_data()))
        stop("Moins de 3 observations acceptées")
      expect_silent_error(spatial_clusters(), "Clustering sous le seuil")

      rv(d[1:4, ])
      session$setInputs(geo_geocode = 6, geo_n_clusters = 20)
      session$flushReact()
      sc_tiny <- spatial_clusters()
      if (is.null(sc_tiny) || nrow(sc_tiny) != 4 ||
          length(unique(sc_tiny$.geo_cluster)) != 2)
        stop("Bornage du nombre de clusters incohérent")

      rv(d)
      session$setInputs(geo_geocode = 7, geo_lat_col = "")
      session$flushReact()
      if (!is.null(geocoded_data()))
        stop("Latitude vide acceptée")

      cat("scénario A        : 3 clusters |", n, "observations |",
          round(max(dist_a), 1), "km max\n")
      cat("scénario B        : 4 clusters simulés | note et exports marqués\n")
      cat("scénario C        : 2 clusters administratifs | région conservée\n")
      cat("garde-fous        : hors bornes, <3 observations, k borné, lat vide\n")
      cat("exports           : CSV, GeoJSON, KML et Shapefile réels\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_ADVANCED_GEOLOCATION_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_ADVANCED_GEOLOCATION_OK | 17 IDs UI, 22 sorties, 4 scénarios\n") else quit(status = 1)
