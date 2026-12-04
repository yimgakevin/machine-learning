# Vérifie le module Géolocalisation avancée en isolation avec des coordonnées synthétiques.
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
  "geo-geo_spatial_report", "geo-geo_dl_clusters"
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
  region = rep(c("Nord", "Sud", "Est"), each = 20),
  stringsAsFactors = FALSE
)

ok <- tryCatch({
  shiny::testServer(
    advancedGeolocationServer,
    args = list(
      data_reactive = shiny::reactive(d),
      lang = shiny::reactive("fr"),
      audit_log = NULL
    ),
    {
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
      cat("geo_map             :", class(output$geo_map)[1], "\n")
      cat("geo_heatmap         :", class(output$geo_heatmap)[1], "\n")
      cat("geo_clustering_plot :", class(output$geo_clustering_plot)[1], "\n")
      cat("geo_distance_heatmap:", class(output$geo_distance_heatmap)[1], "\n")
      cat("geo_spatial_report  :", class(output$geo_spatial_report)[1], "\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_ADVANCED_GEOLOCATION_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_ADVANCED_GEOLOCATION_OK\n") else quit(status = 1)
