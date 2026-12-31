# =============================================================================
# api/plumber_api.R
# API REST — Malaria AI Decision System
# Expose les algorithmes R épidémiologiques en endpoints JSON
# Port 8080 — CORS activé pour le frontend React (port 5173)
# =============================================================================

library(plumber)
library(jsonlite)
library(dplyr)
library(lubridate)
library(duckdb)
library(DBI)

# Racine du projet (plumber peut changer le répertoire courant vers api/)
.find_project_root <- function(start = getwd()) {
  d <- normalizePath(start, winslash = "/", mustWork = FALSE)
  repeat {
    if (file.exists(file.path(d, "R", "mod_epidemio.R"))) return(d)
    parent <- dirname(d)
    if (identical(parent, d)) break
    d <- parent
  }
  stop("Racine du projet introuvable depuis : ", start)
}
.app_root <- .find_project_root()

# Sourcing des algorithmes épidémiologiques (réutilisés depuis les modules)
source(file.path(.app_root, "R", "mod_epidemio.R"), local = FALSE)

# ── Connexion DuckDB (partagée entre les requêtes) ──────────────────────────
.app_con <- NULL

#* @filter cors
function(req, res) {
  res$setHeader("Access-Control-Allow-Origin", "*")
  if (identical(req$REQUEST_METHOD, "OPTIONS")) {
    res$setHeader("Access-Control-Allow-Methods", "GET, POST, OPTIONS")
    res$setHeader("Access-Control-Allow-Headers", "Content-Type")
    res$status <- 200L
    return(list())
  }
  plumber::forward()
}

#* @filter db
function(req, res) {
  if (is.null(.app_con) || !DBI::dbIsValid(.app_con)) {
    db_path <- file.path(.app_root, "data", "malaria.duckdb")
    dir.create(dirname(db_path), showWarnings = FALSE, recursive = TRUE)
    .app_con <<- DBI::dbConnect(duckdb::duckdb(), db_path, read_only = TRUE)
  }
  plumber::forward()
}

# ── Helper : convertir un data.frame en JSON propre ─────────────────────────
to_json <- function(d) {
  # Convertir les Dates en caractères pour la sérialisation JSON
  date_cols <- names(d)[sapply(d, function(x) inherits(x, "Date"))]
  for (col in date_cols) {
    d[[col]] <- as.character(d[[col]])
  }
  jsonlite::toJSON(d, na = "null", auto_unbox = TRUE, digits = NA)
}

# ── Helper : parsing des dates depuis query params ──────────────────────────
parse_date <- function(x, default = as.Date("1900-01-01")) {
  if (is.null(x) || is.na(x) || x == "") return(default)
  tryCatch(as.Date(x), error = function(e) default)
}

#* @serializer contentType list(type="application/json; charset=utf-8")
#* @get /api/summary
function(req, res) {
  d <- DBI::dbGetQuery(.app_con,
    "SELECT * FROM cas_paludisme WHERE valide = TRUE")

  if (nrow(d) == 0) {
    return(to_json(list(cas = 0, deces = 0, hop = 0, tpr = NA_real_,
                        districts = 0, periode = "")))
  }

  cas_total <- sum(d$cas_confirmes, na.rm = TRUE)
  deces_total <- sum(d$deces, na.rm = TRUE)
  hop_total <- sum(d$cas_hospitalises, na.rm = TRUE)
  tests <- sum(d$cas_testes, na.rm = TRUE)
  tpr <- if (tests > 0) round(cas_total / tests * 100, 1) else NA_real_
  n_dist <- length(unique(d$district_id))

  to_json(list(
    cas = cas_total, deces = deces_total, hop = hop_total,
    tpr = tpr, districts = n_dist,
    periode = paste(min(d$date, na.rm = TRUE), "-", max(d$date, na.rm = TRUE)),
    n_observations = nrow(d)
  ))
}

#* @serializer contentType list(type="application/json; charset=utf-8")
#* @get /api/cas
function(req, res,
         date_debut = "", date_fin = "", district = "") {
  d <- DBI::dbGetQuery(.app_con,
    "SELECT c.id, c.date, c.district_id, c.district_nom,
            COALESCE(c.region_nom, r.region_nom) AS region_nom,
            COALESCE(c.latitude, r.latitude) AS latitude,
            COALESCE(c.longitude, r.longitude) AS longitude,
            COALESCE(c.population_totale, r.population_totale) AS population_totale,
            c.cas_confirmes, c.cas_testes, c.cas_hospitalises, c.deces,
            c.guerisons, c.tpr, c.incidence_pour_1000, c.sexe, c.age_groupe,
            c.espece_plasmodium, c.date_import, c.source, c.valide
     FROM cas_paludisme c
     LEFT JOIN ref_districts r ON c.district_id = r.district_id
     WHERE c.valide = TRUE")

  d$date <- as.Date(d$date)
  dd <- parse_date(date_debut, as.Date("1900-01-01"))
  df <- parse_date(date_fin, as.Date("2100-12-31"))
  d <- d |> filter(date >= dd, date <= df)

  if (!is.null(district) && district != "") {
    d <- d |> filter(district_id == district)
  }

  # Sélectionner les colonnes pertinentes (éviter le payload trop volumineux)
  cols <- intersect(c("date", "district_id", "district_nom", "region_nom",
                      "cas_confirmes", "cas_testes", "cas_hospitalises",
                      "deces", "guerisons", "tpr", "sexe", "age_groupe",
                      "latitude", "longitude", "population_totale"),
                    names(d))
  to_json(d[, cols])
}

#* @serializer contentType list(type="application/json; charset=utf-8")
#* @get /api/epidemio/incidence
function(req, res, granularite = "week", var = "cas_confirmes") {
  var <- match.arg(var, c("cas_confirmes", "cas_testes", "deces",
                          "cas_hospitalises", "tpr"))
  d <- DBI::dbGetQuery(.app_con,
    "SELECT date, cas_confirmes, cas_testes, deces, cas_hospitalises, tpr
     FROM cas_paludisme WHERE valide = TRUE")
  if (nrow(d) == 0) return(to_json(tibble::tibble()))
  d$date <- as.Date(d$date)

  d |>
    dplyr::mutate(
      periode = if (identical(granularite, "day")) {
        as.character(date)
      } else if (identical(granularite, "month")) {
        format(date, "%Y-%m")
      } else {
        format(date, "%G-W%V")
      }
    ) |>
    dplyr::group_by(periode) |>
    dplyr::summarise(
      valeur = if (var == "tpr")
        round(mean(tpr, na.rm = TRUE) * 100, 1)
      else sum(.data[[var]], na.rm = TRUE),
      .groups = "drop"
    ) |>
    dplyr::arrange(periode) |>
    to_json()
}

#* @serializer contentType list(type="application/json; charset=utf-8")
#* @get /api/epidemio/rt
function(req, res, window = 7, mean_si = 11.0, sd_si = 4.0) {
  d <- DBI::dbGetQuery(.app_con,
    "SELECT date, cas_confirmes FROM cas_paludisme WHERE valide = TRUE")
  if (nrow(d) == 0) return(to_json(tibble::tibble()))
  d$date <- as.Date(d$date)

  s <- d |>
    dplyr::mutate(periode = lubridate::floor_date(date, "week", week_start = 1)) |>
    dplyr::group_by(periode) |>
    dplyr::summarise(valeur = sum(cas_confirmes, na.rm = TRUE), .groups = "drop") |>
    dplyr::arrange(periode)

  I <- s$valeur
  I[is.na(I)] <- 0
  rt <- estimer_rt(I, window = as.integer(window),
                   mean_si = as.numeric(mean_si), sd_si = as.numeric(sd_si))
  if (nrow(rt) == 0) return(to_json(tibble::tibble()))
  rt$date <- as.character(s$periode[rt$t_end])
  to_json(rt)
}

#* @serializer contentType list(type="application/json; charset=utf-8")
#* @get /api/epidemio/farrington
function(req, res) {
  d <- DBI::dbGetQuery(.app_con,
    "SELECT date, cas_confirmes FROM cas_paludisme WHERE valide = TRUE")
  if (nrow(d) == 0) return(to_json(tibble::tibble()))
  d$date <- as.Date(d$date)
  far <- farrington(d, "cas_confirmes")
  to_json(far)
}

#* @serializer contentType list(type="application/json; charset=utf-8")
#* @get /api/districts
function(req, res) {
  d <- DBI::dbGetQuery(.app_con, "
    SELECT c.district_id, c.district_nom,
           COALESCE(c.region_nom, r.region_nom) AS region_nom,
           COALESCE(c.latitude, r.latitude) AS latitude,
           COALESCE(c.longitude, r.longitude) AS longitude,
           COALESCE(c.population_totale, r.population_totale) AS population_totale,
           SUM(c.cas_confirmes) AS cas,
           SUM(c.cas_testes) AS tests,
           SUM(c.deces) AS deces,
           SUM(c.cas_hospitalises) AS hop
    FROM cas_paludisme c
    LEFT JOIN ref_districts r ON c.district_id = r.district_id
    WHERE c.valide = TRUE
    GROUP BY c.district_id, c.district_nom,
             COALESCE(c.region_nom, r.region_nom),
             COALESCE(c.latitude, r.latitude),
             COALESCE(c.longitude, r.longitude),
             COALESCE(c.population_totale, r.population_totale)
    ORDER BY cas DESC")
  to_json(d)
}

#* @serializer contentType list(type="application/json; charset=utf-8")
#* @get /api/alertes
function(req, res) {
  d <- DBI::dbGetQuery(.app_con, "
    SELECT date, district_nom, cas_confirmes, deces,
           CASE WHEN cas_confirmes > 100 THEN 'critique'
                WHEN cas_confirmes > 50 THEN 'eleve'
                ELSE 'normal' END AS niveau
    FROM cas_paludisme
    WHERE valide = TRUE AND cas_confirmes > 50
    ORDER BY date DESC, cas_confirmes DESC
    LIMIT 50")
  to_json(d)
}

#* @serializer contentType list(type="application/json; charset=utf-8")
#* @get /api/etudes/tes
function(req, res) {
  if (!DBI::dbExistsTable(.app_con, "patients_tes")) {
    return(to_json(tibble::tibble()))
  }
  d <- DBI::dbGetQuery(.app_con, "
    SELECT p.bras_traitement, o.classification, o.jour_classification,
           COUNT(*) AS n
    FROM patients_tes p
    LEFT JOIN outcomes_tes o ON p.id = o.patient_id
    GROUP BY p.bras_traitement, o.classification, o.jour_classification
    ORDER BY p.bras_traitement, o.classification")
  to_json(d)
}

#* @serializer contentType list(type="application/json; charset=utf-8")
#* @get /api/comparaison
function(req, res) {
  d <- DBI::dbGetQuery(.app_con,
    "SELECT date, cas_confirmes, deces, cas_hospitalises, cas_testes
     FROM cas_paludisme WHERE valide = TRUE")
  if (nrow(d) == 0) return(to_json(list()))
  d$date <- as.Date(d$date)
  date_fin <- max(d$date)
  duree <- 90
  date_debut <- date_fin - duree

  cur <- d |> filter(date >= date_debut)
  prec <- d |> filter(date >= date_debut - duree - 1, date <= date_debut - 1)

  calc <- function(dd) {
    if (nrow(dd) == 0) return(list(cas = 0, deces = 0, hop = 0))
    list(cas = sum(dd$cas_confirmes, na.rm = TRUE),
         deces = sum(dd$deces, na.rm = TRUE),
         hop = sum(dd$cas_hospitalises, na.rm = TRUE))
  }
  cur_s <- calc(cur)
  prec_s <- calc(prec)
  pct <- function(a, b) if (b == 0) NA_real_ else round((a - b) / b * 100, 1)

  to_json(list(
    periode_cur = paste(date_debut, "-", date_fin),
    periode_prec = paste(date_debut - duree - 1, "-", date_debut - 1),
    cur = cur_s, prec = prec_s,
    cas_change = pct(cur_s$cas, prec_s$cas),
    deces_change = pct(cur_s$deces, prec_s$deces),
    hop_change = pct(cur_s$hop, prec_s$hop)
  ))
}

#* @serializer contentType list(type="application/json; charset=utf-8")
#* @get /api/inter_annees
function(req, res, n_annees = 3) {
  d <- DBI::dbGetQuery(.app_con,
    "SELECT date, cas_confirmes FROM cas_paludisme WHERE valide = TRUE")
  if (nrow(d) == 0) return(to_json(tibble::tibble()))
  d$date <- as.Date(d$date)
  annee_max <- max(lubridate::year(d$date))
  annees <- (annee_max - as.numeric(n_annees) + 1):annee_max
  d |>
    dplyr::filter(lubridate::year(date) %in% annees) |>
    dplyr::mutate(annee = lubridate::year(date),
                  semaine = lubridate::week(date)) |>
    dplyr::group_by(annee, semaine) |>
    dplyr::summarise(cas = sum(cas_confirmes, na.rm = TRUE), .groups = "drop") |>
    to_json()
}

#* @get /api/health
function(req, res) {
  list(status = "ok", version = "1.0.0", timestamp = as.character(Sys.time()))
}
