# Exporte les données DuckDB en JSON statiques pour le frontend React
# Usage: Rscript api/export_json.R
.args <- commandArgs(trailingOnly = FALSE)
.script <- sub("^--file=", "", .args[grep("^--file=", .args)])
if (length(.script)) setwd(normalizePath(file.path(dirname(.script), "..")))
library(jsonlite)
library(dplyr)
library(duckdb)
library(DBI)

con <- DBI::dbConnect(duckdb::duckdb(), "data/malaria.duckdb", read_only = TRUE)
out_dir <- file.path("frontend", "public", "api")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

to_json_file <- function(d, filename) {
  date_cols <- names(d)[sapply(d, function(x) inherits(x, "Date"))]
  for (col in date_cols) d[[col]] <- as.character(d[[col]])
  jsonlite::write_json(d, file.path(out_dir, filename),
                       na = "null", auto_unbox = FALSE, pretty = FALSE)
  cat("Export:", filename, "—", nrow(d), "lignes\n")
}

# ── Summary ──────────────────────────────────────────────────────────────────
d_all <- DBI::dbGetQuery(con, "SELECT * FROM cas_paludisme WHERE valide = TRUE")
summary <- list(
  cas = sum(d_all$cas_confirmes, na.rm = TRUE),
  deces = sum(d_all$deces, na.rm = TRUE),
  hop = sum(d_all$cas_hospitalises, na.rm = TRUE),
  tpr = if (sum(d_all$cas_testes, na.rm = TRUE) > 0)
    round(sum(d_all$cas_confirmes, na.rm = TRUE) /
            sum(d_all$cas_testes, na.rm = TRUE) * 100, 1) else NA,
  districts = length(unique(d_all$district_id)),
  periode = paste(min(d_all$date, na.rm = TRUE), "-", max(d_all$date, na.rm = TRUE)),
  n_observations = nrow(d_all)
)
jsonlite::write_json(summary, file.path(out_dir, "summary.json"),
                     auto_unbox = TRUE)
cat("Export: summary.json\n")

# ── Incidence hebdomadaire ───────────────────────────────────────────────────
d_all$date <- as.Date(d_all$date)
inc <- d_all |>
  dplyr::mutate(periode = format(date, "%G-W%V")) |>
  dplyr::group_by(periode) |>
  dplyr::summarise(valeur = sum(cas_confirmes, na.rm = TRUE), .groups = "drop") |>
  dplyr::arrange(periode)
to_json_file(inc, "incidence.json")

# ── Comparaison de périodes ──────────────────────────────────────────────────
date_fin <- max(d_all$date)
duree <- 90
date_debut <- date_fin - duree
cur <- d_all |> filter(date >= date_debut)
prec <- d_all |> filter(date >= date_debut - duree - 1, date <= date_debut - 1)
calc <- function(dd) {
  if (nrow(dd) == 0) return(list(cas = 0, deces = 0, hop = 0))
  list(cas = sum(dd$cas_confirmes, na.rm = TRUE),
       deces = sum(dd$deces, na.rm = TRUE),
       hop = sum(dd$cas_hospitalises, na.rm = TRUE))
}
cur_s <- calc(cur); prec_s <- calc(prec)
pct <- function(a, b) if (b == 0) NA else round((a - b) / b * 100, 1)
comparaison <- list(
  periode_cur = paste(date_debut, "-", date_fin),
  periode_prec = paste(date_debut - duree - 1, "-", date_debut - 1),
  cur = cur_s, prec = prec_s,
  cas_change = pct(cur_s$cas, prec_s$cas),
  deces_change = pct(cur_s$deces, prec_s$deces),
  hop_change = pct(cur_s$hop, prec_s$hop)
)
jsonlite::write_json(comparaison, file.path(out_dir, "comparaison.json"),
                     auto_unbox = TRUE, na = "null")
cat("Export: comparaison.json\n")

# ── Inter-années ──────────────────────────────────────────────────────────────
annee_max <- max(lubridate::year(d_all$date))
inter <- d_all |>
  dplyr::filter(lubridate::year(date) %in% (annee_max-2):annee_max) |>
  dplyr::mutate(annee = lubridate::year(date), semaine = lubridate::week(date)) |>
  dplyr::group_by(annee, semaine) |>
  dplyr::summarise(cas = sum(cas_confirmes, na.rm = TRUE), .groups = "drop")
to_json_file(inter, "inter_annees.json")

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

DBI::dbDisconnect(con, shutdown = TRUE)
cat("=== Export JSON terminé ===\n")
