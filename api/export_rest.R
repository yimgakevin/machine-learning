# Export complémentaire (farrington, rt) : Rscript api/export_rest.R
.args <- commandArgs(trailingOnly = FALSE)
.script <- sub("^--file=", "", .args[grep("^--file=", .args)])
if (length(.script)) setwd(normalizePath(file.path(dirname(.script), "..")))
library(jsonlite)
library(dplyr)
library(duckdb)
library(DBI)

con <- DBI::dbConnect(duckdb::duckdb(), "data/malaria.duckdb", read_only = TRUE)
out_dir <- file.path("frontend", "public", "api")

to_json_file <- function(d, filename) {
  date_cols <- names(d)[sapply(d, function(x) inherits(x, "Date"))]
  for (col in date_cols) d[[col]] <- as.character(d[[col]])
  jsonlite::write_json(d, file.path(out_dir, filename),
                       na = "null", auto_unbox = FALSE, pretty = FALSE)
  cat("Export:", filename, "-", nrow(d), "lignes\n")
}

# ── Districts ────────────────────────────────────────────────────────────────
dist <- DBI::dbGetQuery(con, "
  SELECT c.district_nom,
         COALESCE(c.region_nom, r.region_nom) AS region_nom,
         SUM(c.cas_confirmes) AS cas,
         SUM(c.cas_testes) AS tests,
         SUM(c.deces) AS deces,
         SUM(c.cas_hospitalises) AS hop
  FROM cas_paludisme c
  LEFT JOIN ref_districts r ON c.district_id = r.district_id
  WHERE c.valide = TRUE
  GROUP BY c.district_nom, COALESCE(c.region_nom, r.region_nom)
  ORDER BY cas DESC")
to_json_file(dist, "districts.json")

# ── Alertes ──────────────────────────────────────────────────────────────────
al <- DBI::dbGetQuery(con, "
  SELECT date, district_nom, cas_confirmes, deces,
         CASE WHEN cas_confirmes > 100 THEN 'critique'
              WHEN cas_confirmes > 50 THEN 'eleve'
              ELSE 'normal' END AS niveau
  FROM cas_paludisme
  WHERE valide = TRUE AND cas_confirmes > 50
  ORDER BY date DESC, cas_confirmes DESC LIMIT 50")
al$date <- as.character(al$date)
to_json_file(al, "alertes.json")

# ── Farrington ────────────────────────────────────────────────────────────────
source("R/mod_epidemio.R", local = FALSE)
d <- DBI::dbGetQuery(con, "SELECT date, cas_confirmes FROM cas_paludisme WHERE valide = TRUE")
d$date <- as.Date(d$date)
far <- farrington(d, "cas_confirmes")
to_json_file(far, "farrington.json")

# ── Rt ────────────────────────────────────────────────────────────────────────
s <- d |>
  dplyr::mutate(periode = lubridate::floor_date(date, "week", week_start = 1)) |>
  dplyr::group_by(periode) |>
  dplyr::summarise(valeur = sum(cas_confirmes, na.rm = TRUE), .groups = "drop") |>
  dplyr::arrange(periode)
rt <- estimer_rt(s$valeur)
if (nrow(rt) > 0) rt$date <- as.character(s$periode[rt$t_end])
to_json_file(rt, "rt.json")

DBI::dbDisconnect(con, shutdown = TRUE)
cat("=== Export complementaire termine ===\n")
