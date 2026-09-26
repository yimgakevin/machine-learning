# =============================================================================
# R/utils_test_data.R
# Génération et insertion automatique de données de démonstration
# Malaria AI Decision System
# =============================================================================

#' Peuple la base DuckDB avec des données de démonstration
#'
#' Insère des cas, données climatiques, districts de référence et alertes
#' réalistes si la base est vide. Idempotent — ne fait rien si des données
#' existent déjà.
#'
#' @param con Connexion DBI DuckDB
#' @param n_districts Nombre de districts (défaut: 15)
#' @param n_jours Nombre de jours d'historique (défaut: 730 — 2 ans)
#' @export
peupler_base_test <- function(con, n_districts = 15, n_jours = 730) {
  if (is.null(con) || !DBI::dbIsValid(con)) return(invisible(NULL))

  n_cas <- tryCatch(
    DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM cas_paludisme")$n,
    error = function(e) 0L
  )
  if (n_cas > 0L) return(invisible(NULL))

  set.seed(2847)

  # ── 1. Districts de référence ─────────────────────────────────────────────
  regions <- c("Nord", "Sud", "Est", "Ouest", "Centre")
  districts <- data.frame(
    district_id      = paste0("DIST_", sprintf("%02d", seq_len(n_districts))),
    district_nom     = paste("District", c(
      "Adamaoua-Nord","Adamaoua-Sud","Bénué","Centre-Urbain","Centre-Rural",
      "Est-Forêt","Extrême-Nord","Littoral-Côte","Littoral-Inland",
      "Nord-Montagne","Nord-Plaine","Ouest-Bamiléké","Ouest-Bafoussam",
      "Sud-Côtier","Sud-Forestier"
    )[seq_len(n_districts)]),
    region_nom       = sample(regions, n_districts, replace = TRUE),
    latitude         = runif(n_districts, 2.0, 12.5),
    longitude        = runif(n_districts, 8.5, 15.5),
    population_totale = as.integer(runif(n_districts, 50000, 600000)),
    superficie_km2   = runif(n_districts, 500, 15000),
    stringsAsFactors = FALSE
  )

  tryCatch(
    DBI::dbWriteTable(con, "ref_districts", districts,
                      append = TRUE, row.names = FALSE),
    error = function(e) logger::log_warn("ref_districts: {e$message}")
  )

  # ── 2. Cas de paludisme ───────────────────────────────────────────────────
  dates <- seq(Sys.Date() - n_jours, Sys.Date(), by = "day")
  mois  <- lubridate::month(dates)
  # Saisonnalité : pic pendant la saison des pluies (mars-octobre)
  saisonnalite <- 1 + 0.6 * sin((mois - 1) * pi / 6)

  cas_list <- vector("list", n_districts)
  for (i in seq_len(n_districts)) {
    d <- districts[i, ]
    tendance    <- 1 + seq_along(dates) / (n_jours * 8)
    base_cas    <- d$population_totale / 8000
    cas_conf    <- pmax(1L, round(
      base_cas * saisonnalite * tendance * runif(length(dates), 0.5, 1.8)
    ))
    cas_test    <- pmax(cas_conf, round(cas_conf * runif(length(dates), 2, 5)))
    tpr_v       <- cas_conf / cas_test
    deces_v     <- stats::rbinom(length(dates), cas_conf, runif(1, 0.008, 0.02))
    gueris      <- cas_conf - deces_v
    hosp        <- pmax(0L, round(cas_conf * runif(length(dates), 0.08, 0.25)))
    incid       <- cas_conf / d$population_totale * 1000

    cas_list[[i]] <- data.frame(
      id                = paste0("CAS_", d$district_id, "_", format(dates, "%Y%m%d")),
      date              = dates,
      district_id       = d$district_id,
      district_nom      = d$district_nom,
      region_nom        = d$region_nom,
      latitude          = d$latitude,
      longitude         = d$longitude,
      population_totale = d$population_totale,
      cas_confirmes     = cas_conf,
      cas_testes        = cas_test,
      cas_hospitalises  = hosp,
      deces             = deces_v,
      guerisons         = gueris,
      tpr               = tpr_v,
      incidence_pour_1000 = incid,
      sexe              = sample(c("M","F","Inconnu"), length(dates),
                                 replace = TRUE, prob = c(0.48, 0.48, 0.04)),
      age_groupe        = sample(c("0-4","5-14","15-24","25-49","50+"),
                                 length(dates), replace = TRUE,
                                 prob = c(0.32, 0.25, 0.18, 0.20, 0.05)),
      espece_plasmodium = sample(c("P.falciparum","P.vivax","P.malariae","Mixte"),
                                 length(dates), replace = TRUE,
                                 prob = c(0.84, 0.09, 0.05, 0.02)),
      source            = "demo",
      valide            = TRUE,
      stringsAsFactors  = FALSE
    )
  }

  df_cas <- do.call(rbind, cas_list)
  tryCatch({
    DBI::dbWriteTable(con, "cas_paludisme", df_cas, append = TRUE, row.names = FALSE)
    logger::log_info("{nrow(df_cas)} cas de démonstration insérés")
  }, error = function(e) logger::log_error("Insertion cas: {e$message}"))

  # ── 3. Données climatiques ────────────────────────────────────────────────
  climat_list <- vector("list", n_districts)
  for (i in seq_len(n_districts)) {
    d    <- districts[i, ]
    prec <- pmax(0, 80 * saisonnalite + rnorm(length(dates), 0, 15))
    temp <- 25 + 5 * sin((mois - 6) * pi / 6) + rnorm(length(dates), 0, 2)
    hum  <- pmin(100, pmax(30, 65 + 20 * saisonnalite + rnorm(length(dates), 0, 8)))

    climat_list[[i]] <- data.frame(
      id               = paste0("CLIM_", d$district_id, "_", format(dates, "%Y%m%d")),
      date             = dates,
      district_id      = d$district_id,
      precipitations_mm   = round(prec, 1),
      temperature_moy_c   = round(temp, 1),
      temperature_min_c   = round(temp - runif(length(dates), 3, 7), 1),
      temperature_max_c   = round(temp + runif(length(dates), 3, 7), 1),
      humidite_pct        = round(hum, 1),
      ndvi             = round(runif(length(dates), 0.2, 0.8), 3),
      stringsAsFactors = FALSE
    )
  }

  df_clim <- do.call(rbind, climat_list)
  tryCatch({
    DBI::dbWriteTable(con, "donnees_climat", df_clim, append = TRUE, row.names = FALSE)
    logger::log_info("{nrow(df_clim)} entrées climatiques insérées")
  }, error = function(e) logger::log_error("Insertion climat: {e$message}"))

  # ── 4. Alertes ────────────────────────────────────────────────────────────
  n_alertes <- 12L
  alertes_sample <- districts[sample(n_districts, min(n_alertes, n_districts)), ]
  niveaux <- sample(c("modéré","élevé","critique"), nrow(alertes_sample),
                    replace = TRUE, prob = c(0.5, 0.35, 0.15))
  dates_det <- sample(seq(Sys.Date() - 60, Sys.Date(), by = "day"),
                      nrow(alertes_sample), replace = FALSE)

  df_alertes <- data.frame(
    id              = paste0("ALERTE_", seq_len(nrow(alertes_sample))),
    date_detection  = dates_det,
    district_id     = alertes_sample$district_id,
    niveau          = niveaux,
    tpr             = round(runif(nrow(alertes_sample), 0.30, 0.85), 3),
    cas_semaine     = as.integer(runif(nrow(alertes_sample), 50, 800)),
    deces           = as.integer(runif(nrow(alertes_sample), 0, 15)),
    statut          = sample(c("active","résolue"), nrow(alertes_sample),
                             replace = TRUE, prob = c(0.6, 0.4)),
    date_resolution = as.Date(ifelse(
      sample(c(TRUE,FALSE), nrow(alertes_sample), replace = TRUE, prob = c(0.4, 0.6)),
      as.character(dates_det + sample(5:20, nrow(alertes_sample), replace = TRUE)),
      NA
    )),
    commentaire     = NA_character_,
    stringsAsFactors = FALSE
  )

  tryCatch({
    DBI::dbWriteTable(con, "alertes", df_alertes, append = TRUE, row.names = FALSE)
    logger::log_info("{nrow(df_alertes)} alertes de démonstration insérées")
  }, error = function(e) logger::log_error("Insertion alertes: {e$message}"))

  invisible(TRUE)
}
