# =============================================================================
# dev/generer_donnees_mondiales.R
# Générateur de données de simulation à échelle mondiale pour l'application
# Malaria AI Decision System.
#
# Volume :
#   - 12 pays couvrant 5 régions OMS, 5 districts par pays (60 districts)
#   - cas_paludisme    : agrégats mensuels 2016-01 → 2026-08 (~7 700 lignes)
#   - cas_individuels  : 100 000 sujets simulés
#   - donnees_climat   : mensuel par district (~7 700 lignes)
#   - alertes          : ~40 alertes actives
#
# Usage : arrêter l'application puis Rscript dev/generer_donnees_mondiales.R
# (DuckDB est mono-processus).
# =============================================================================

source("R/app_config.R")
source("R/db_utils.R")

set.seed(42)

# ── 1. Districts mondiaux ────────────────────────────────────────────────────
# Nom de pays = region_nom (l'app agrège par région) ; zone = région OMS.
pays <- list(
  list(nom = "Cameroun",     zone = "Afrique",            iso = "CMR",
       lat = c(5.7, 4.05, 9.7, 6.5, 2.9),  lon = c(10.4, 9.7, 13.1, 12.3, 11.5), pop = c(4.1, 3.2, 2.4, 1.8, 1.1)),
  list(nom = "RD Congo",     zone = "Afrique",            iso = "COD",
       lat = c(-4.3, -11.6, 0.5, -6.8, 3.9), lon = c(15.3, 27.5, 25.2, 23.6, 18.9), pop = c(17.1, 6.4, 5.3, 4.2, 3.1)),
  list(nom = "Nigeria",      zone = "Afrique",            iso = "NGA",
       lat = c(6.5, 9.1, 11.8, 7.4, 5.0),  lon = c(3.4, 7.4, 8.5, 4.6, 6.9), pop = c(21.0, 12.5, 8.3, 6.7, 5.2)),
  list(nom = "Ghana",        zone = "Afrique",            iso = "GHA",
       lat = c(5.6, 6.7, 9.4, 7.9, 4.9),   lon = c(-0.2, -1.6, -0.8, -2.1, -1.9), pop = c(5.5, 4.7, 2.9, 2.2, 1.8)),
  list(nom = "Kenya",        zone = "Afrique",            iso = "KEN",
       lat = c(-1.3, -4.0, 0.5, -0.1, -2.5), lon = c(36.8, 39.7, 34.8, 37.9, 38.0), pop = c(6.2, 4.3, 2.8, 2.1, 1.6)),
  list(nom = "Inde",         zone = "Asie du Sud-Est",    iso = "IND",
       lat = c(19.1, 26.8, 23.0, 15.3, 11.0), lon = c(72.9, 81.9, 76.0, 74.1, 76.9), pop = c(20.4, 15.6, 11.2, 7.8, 5.4)),
  list(nom = "Myanmar",      zone = "Asie du Sud-Est",    iso = "MMR",
       lat = c(16.8, 21.9, 19.7, 17.3, 20.1), lon = c(96.2, 96.1, 96.0, 94.7, 94.9), pop = c(5.6, 5.1, 3.9, 2.7, 1.9)),
  list(nom = "Indonésie",    zone = "Asie du Sud-Est",    iso = "IDN",
       lat = c(-6.2, -7.3, -2.5, 0.9, -8.6), lon = c(106.8, 112.7, 140.7, 100.3, 116.1), pop = c(10.6, 8.9, 3.3, 2.5, 1.7)),
  list(nom = "Brésil",       zone = "Amériques",          iso = "BRA",
       lat = c(-3.1, -9.9, -8.0, -12.9, -5.5), lon = c(-60.0, -67.8, -35.0, -38.5, -47.5), pop = c(4.2, 3.6, 2.8, 2.4, 1.5)),
  list(nom = "Haïti",        zone = "Amériques",          iso = "HTI",
       lat = c(18.5, 19.7, 18.2, 18.9, 19.4), lon = c(-72.3, -72.3, -73.5, -71.6, -72.7), pop = c(3.1, 2.6, 1.9, 1.4, 1.0)),
  list(nom = "Papouasie-Nlle-Guinée", zone = "Pacifique occidental", iso = "PNG",
       lat = c(-9.4, -6.3, -10.6, -5.8, -7.1), lon = c(147.2, 145.8, 150.5, 144.3, 146.9), pop = c(1.4, 1.1, 0.8, 0.6, 0.4)),
  list(nom = "Yémen",        zone = "Méditerranée orientale", iso = "YEM",
       lat = c(15.4, 14.5, 13.6, 15.9, 16.2), lon = c(44.2, 47.9, 43.9, 45.6, 48.5), pop = c(3.3, 2.9, 2.1, 1.6, 1.2))
)

# Transmission de base par zone (caractéristiques régionales réalistes)
transmission_pays <- list(
  CMR = 0.32, COD = 0.38, NGA = 0.40, GHA = 0.30, KEN = 0.14,
  IND = 0.045, MMR = 0.035, IDN = 0.025, BRA = 0.02, HTI = 0.09,
  PNG = 0.28, YEM = 0.07
)

districts <- do.call(rbind, lapply(pays, function(p) {
  noms <- sprintf("%s — District %d", p$nom, 1:5)
  data.frame(
    district_id     = sprintf("%s-D%02d", p$iso, 1:5),
    district_nom    = noms,
    region_nom      = p$nom,
    latitude        = p$lat + runif(5, -0.15, 0.15),
    longitude       = p$lon + runif(5, -0.15, 0.15),
    population_totale = as.integer(p$pop * 1e6),
    superficie_km2  = round(runif(5, 3000, 45000), 0)
  )
}))
cat("Districts générés :", nrow(districts), "\n")

# ── 2. Agrégats mensuels cas_paludisme ───────────────────────────────────────
mois <- seq(as.Date("2016-01-01"), as.Date("2026-08-01"), by = "month")
transmission <- function(t, base, pop, lat) {
  # saisonnalité tropicale (saisons des pluies), hypothénuse latitudinale
  saison  <- 1 + 0.35 * sin((2 * pi * (as.numeric(format(t, "%m")) - 3)) / 12) * cos(pi * abs(lat) / 60)
  tendance <- 1 - 0.35 * ((as.numeric(t) - as.numeric(mois[1])) /
                          (as.numeric(mois[length(mois)]) - as.numeric(mois[1]))) # progrès 2016→2026
  covid_spike <- ifelse(t >= as.Date("2020-03-01") & t <= as.Date("2021-06-01"), 1.18, 1)
  max(base * saison * tendance * covid_spike * runif(1, 0.85, 1.15) * (pop / 1e6) * 28, 0)
}

cas_lignes <- lapply(seq_len(nrow(districts)), function(i) {
  d <- districts[i, ]
  base <- transmission_pays[[substr(d$district_id, 1, 3)]]
  do.call(rbind, lapply(mois, function(m) {
    cas_confirmes <- round(transmission(m, base, d$population_totale, d$latitude))
    cas_testes    <- round(cas_confirmes / runif(1, 0.18, 0.42))
    hospitalises  <- round(cas_confirmes * runif(1, 0.12, 0.35))
    deces         <- rbinom(1, cas_confirmes, runif(1, 0.008, 0.045))
    guerisons     <- cas_confirmes - deces - round(cas_confirmes * 0.02)
    data.frame(
      id                = paste0("SIM-A-", format(m, "%Y%m"), "-", d$district_id),
      date              = m,
      district_id       = d$district_id,
      district_nom      = d$district_nom,
      region_nom        = d$region_nom,
      latitude          = d$latitude,
      longitude         = d$longitude,
      population_totale = d$population_totale,
      cas_confirmes     = cas_confirmes,
      cas_testes        = cas_testes,
      cas_hospitalises  = hospitalises,
      deces             = deces,
      guerisons         = max(guerisons, 0),
      tpr               = ifelse(cas_testes > 0, round(cas_confirmes / cas_testes, 4), NA),
      incidence_pour_1000 = round(cas_confirmes / d$population_totale * 1000, 3),
      sexe              = NA_character_,
      age_groupe        = NA_character_,
      espece_plasmodium = NA_character_,
      source            = "simulation_mondiale",
      valide            = TRUE
    )
  }))
})
cas_agrege <- do.call(rbind, cas_lignes)
cas_agrege$date_import <- Sys.time()
cat("Agrégats générés :", nrow(cas_agrege), "\n")

# ── 3. Cas individuels (100 000) ─────────────────────────────────────────────
N <- 100000
idx_dist  <- sample(nrow(districts), N, replace = TRUE, prob = districts$population_totale)
df_ind    <- districts[idx_dist, ]
iso_dist  <- substr(df_ind$district_id, 1, 3)
transm    <- unname(sapply(iso_dist, function(iso) transmission_pays[[iso]]))

dates_inc <- sample(seq(as.Date("2016-01-15"), as.Date("2026-07-31"), by = "day"), N, replace = TRUE)

age <- pmax(0, round(rgamma(N, shape = 2.2, scale = 12)))
age_groupe <- cut(age, c(-1, 4, 14, 49, 120),
                  labels = c("0-4", "5-14", "15-49", "50+"))
sexe <- sample(c("M", "F"), N, replace = TRUE, prob = c(0.48, 0.52))
positif <- rbinom(N, 1, pmin(transm * 1.6, 0.75))
espece <- ifelse(positif == 1,
                 sample(c("Plasmodium falciparum", "P. vivax", "P. malariae", "P. ovale"),
                        N, replace = TRUE, prob = c(0.86, 0.10, 0.025, 0.015)), "Négatif")
severe <- rbinom(N, 1, ifelse(positif == 1, 0.06 * (age < 5) + 0.02, 0.001))
dec <- rbinom(N, 1, ifelse(positif == 1, severe * 0.12, 0.002))

df_indiv <- data.frame(
  id                      = sprintf("SIM-I-%07d", 1:N),
  subject_id              = sprintf("SUB-%06d", 1:N),
  date                    = dates_inc,
  date_inclusion          = dates_inc,
  date_visite_1           = dates_inc + sample(1:7, N, replace = TRUE),
  date_visite_2           = dates_inc + sample(20:42, N, replace = TRUE),
  district_id             = df_ind$district_id,
  district_nom            = df_ind$district_nom,
  region_nom              = df_ind$region_nom,
  latitude                = df_ind$latitude,
  longitude               = df_ind$longitude,
  age                     = age,
  age_groupe              = as.character(age_groupe),
  sexe                    = sexe,
  grossesse               = ifelse(sexe == "F" & age >= 15 & age <= 49,
                                    sample(c("Oui", "Non"), N, replace = TRUE, prob = c(0.12, 0.88)), "Non"),
  test_TDR                = ifelse(positif == 1, "Positif", "Négatif"),
  goutte_epaisse          = ifelse(positif == 1, "Positif", "Négatif"),
  espece_plasmodium       = espece,
  densite_parasitaire_ul  = ifelse(positif == 1, round(runif(N, 200, 250000) ^ 0.85), 0),
  classification_oms      = ifelse(positif == 1,
                                    ifelse(severe == 1, "Paludisme grave", "Paludisme simple"), "Exposé non malade"),
  temperature_axillaire_c = round(ifelse(positif == 1, rnorm(N, 38.4, 0.9), rnorm(N, 36.8, 0.5)), 1),
  hemoglobine_g_dl        = round(ifelse(positif == 1, rnorm(N, 9.6, 1.8), rnorm(N, 12.1, 1.4)), 1),
  poids_kg                = round(pmax(6, 8 + age * 2.4 + rnorm(N, 0, 5)), 1),
  taille_cm               = round(pmax(70, 75 + age * 6.5 + rnorm(N, 0, 9)), 1),
  evolution_clinique      = ifelse(dec == 1, "Décès",
                                    sample(c("Guérison", "Guérison", "Guérison", "Échec", "Abandon"),
                                           N, replace = TRUE, prob = c(0.85, 0.05, 0.03, 0.04, 0.03))),
  hospitalisation_paludisme = ifelse(severe == 1, "Oui", "Non"),
  hospitalisation_duree_jours = ifelse(severe == 1, pmax(1, round(rnorm(N, 5, 2))), 0L),
  traitement_recu         = sample(c("ACT", "ACT", "ACT", "Quinine", "TPI"), N, replace = TRUE),
  voie_administration     = sample(c("Orale", "Orale", "IV"), N, replace = TRUE, prob = c(0.88, 0.09, 0.03)),
  duree_traitement_jours  = sample(c(3, 5, 7, 14), N, replace = TRUE),
  guerison_parasitologique_j28 = ifelse(positif == 1 & dec == 0,
                                         sample(c("Oui", "Non"), N, replace = TRUE, prob = c(0.92, 0.08)), "Non"),
  bras_etude              = sample(c("ACT", "Non-ACT"), N, replace = TRUE, prob = c(0.5, 0.5)),
  statut_suivi            = sample(c("Suivi complet", "Perdu de vue", "En cours", "Sortie d'étude"),
                                    N, replace = TRUE, prob = c(0.72, 0.12, 0.11, 0.05)),
  delai_suivi_jours       = pmax(0, round(rnorm(N, 26, 8))),
  utilisation_MII         = sample(c("Oui", "Non"), N, replace = TRUE, prob = c(0.63, 0.37)),
  nombre_moustiquaires    = sample(0:4, N, replace = TRUE, prob = c(0.1, 0.25, 0.35, 0.2, 0.1)),
  pulverisation_IRS       = sample(c("Oui", "Non"), N, replace = TRUE, prob = c(0.28, 0.72)),
  cas_positif             = positif,
  deces_bin               = dec,
  guerison_bin            = ifelse(positif == 1 & dec == 0, 1L, 0L),
  hospitalisation_bin     = severe,
  date_import             = Sys.time(),
  source                  = "simulation_mondiale",
  valide                  = TRUE,
  stringsAsFactors        = FALSE
)
cat("Individus générés :", nrow(df_indiv), "\n")

# ── 4. Climat mensuel par district ───────────────────────────────────────────
climat <- do.call(rbind, lapply(seq_len(nrow(districts)), function(i) {
  d <- districts[i, ]
  do.call(rbind, lapply(mois, function(m) {
    mm   <- as.numeric(format(m, "%m"))
    humide <- sin((2 * pi * (mm - 4)) / 12) > 0
    data.frame(
      id                  = paste0("SIM-C-", format(m, "%Y%m"), "-", d$district_id),
      date                = m,
      district_id         = d$district_id,
      precipitations_mm   = round(max(0, ifelse(humide, rnorm(1, 210, 60), rnorm(1, 30, 20))), 1),
      temperature_moy_c   = round(26 + 2.5 * sin((2 * pi * (mm - 1)) / 12) * cos(pi * d$latitude / 60) + rnorm(1, 0, 0.6), 1),
      temperature_min_c   = round(19 + rnorm(1, 0, 1.2), 1),
      temperature_max_c   = round(32 + rnorm(1, 0, 1.4), 1),
      humidite_pct        = round(ifelse(humide, rnorm(1, 82, 6), rnorm(1, 55, 10)), 1),
      ndvi                = round(runif(1, 0.25, 0.85), 3),
      date_import         = Sys.time()
    )
  }))
}))
cat("Lignes climat générées :", nrow(climat), "\n")

# ── 5. Alertes récentes ──────────────────────────────────────────────────────
n_alertes <- 40
dist_al   <- districts[sample(nrow(districts), n_alertes, replace = TRUE), ]
alertes <- data.frame(
  id             = sprintf("SIM-AL-%03d", 1:n_alertes),
  date_detection = sample(seq(Sys.Date() - 120, Sys.Date(), by = "day"), n_alertes),
  district_id    = dist_al$district_id,
  niveau         = sample(c("modéré", "élevé", "critique"), n_alertes, replace = TRUE, prob = c(0.5, 0.35, 0.15)),
  tpr            = round(runif(n_alertes, 0.08, 0.5), 3),
  cas_semaine    = sample(20:800, n_alertes, replace = TRUE),
  deces          = sample(0:25, n_alertes, replace = TRUE),
  statut         = sample(c("active", "résolue"), n_alertes, replace = TRUE, prob = c(0.7, 0.3)),
  date_resolution = as.Date(NA),
  commentaire    = "Alerte générée par la simulation mondiale",
  date_import    = Sys.time()
)

# ── 6. Insertion ─────────────────────────────────────────────────────────────
con <- open_db()
on.exit(close_db(con), add = TRUE)

# Dédoublonner les districts (la démo CMR existe déjà pour certains ids)
existants <- DBI::dbGetQuery(con, "SELECT district_id FROM ref_districts")$district_id
districts_new <- districts[!districts$district_id %in% existants, ]
if (nrow(districts_new) > 0) {
  DBI::dbWriteTable(con, "ref_districts", districts_new, append = TRUE, row.names = FALSE)
}
cat("Districts insérés :", nrow(districts_new), "\n")

ids_agr <- DBI::dbGetQuery(con, "SELECT id FROM cas_paludisme WHERE id LIKE 'SIM-A-%'")$id
cas_agrege <- cas_agrege[!cas_agrege$id %in% ids_agr, ]
DBI::dbWriteTable(con, "cas_paludisme", cas_agrege, append = TRUE, row.names = FALSE)
cat("Agrégats insérés :", nrow(cas_agrege), "\n")

ids_ind <- DBI::dbGetQuery(con, "SELECT id FROM cas_individuels WHERE id LIKE 'SIM-I-%'")$id
df_indiv <- df_indiv[!df_indiv$id %in% ids_ind, ]
DBI::dbWriteTable(con, "cas_individuels", df_indiv, append = TRUE, row.names = FALSE)
cat("Individus insérés :", nrow(df_indiv), "\n")

ids_cli <- DBI::dbGetQuery(con, "SELECT id FROM donnees_climat WHERE id LIKE 'SIM-C-%'")$id
climat <- climat[!climat$id %in% ids_cli, ]
DBI::dbWriteTable(con, "donnees_climat", climat, append = TRUE, row.names = FALSE)
cat("Climat inséré :", nrow(climat), "\n")

ids_al <- DBI::dbGetQuery(con, "SELECT id FROM alertes WHERE id LIKE 'SIM-AL-%'")$id
alertes <- alertes[!alertes$id %in% ids_al, ]
DBI::dbWriteTable(con, "alertes", alertes, append = TRUE, row.names = FALSE)
cat("Alertes insérées :", nrow(alertes), "\n")

cat("\nTerminé. Résumé de la base :\n")
print(DBI::dbGetQuery(con, "SELECT 'cas_paludisme' t, COUNT(*) n FROM cas_paludisme
                             UNION ALL SELECT 'cas_individuels', COUNT(*) FROM cas_individuels
                             UNION ALL SELECT 'ref_districts', COUNT(*) FROM ref_districts
                             UNION ALL SELECT 'donnees_climat', COUNT(*) FROM donnees_climat
                             UNION ALL SELECT 'alertes', COUNT(*) FROM alertes"))
