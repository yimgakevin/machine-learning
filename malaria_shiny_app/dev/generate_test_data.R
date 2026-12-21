# =============================================================================
# dev/generate_test_data.R
# Génération de données de test pour le développement
# Malaria AI Decision System
#
# Deux formats :
#   1. generer_donnees_individuelles() — format essai clinique (148 colonnes)
#   2. generer_donnees_agregees()      — format DHIS2/routine (20 colonnes)
# =============================================================================

#' Génère des données individuelles au format essai clinique
#'
#' Produit un jeu de données similaire à base_paludisme_rang_mondial.csv
#' avec des variables démographiques, cliniques, parasitologiques et de suivi.
#'
#' @param n Nombre d'individus (défaut: 3000)
#' @param n_districts Nombre de districts (défaut: 7)
#' @param date_debut Date de début (défaut: 2020-01-15)
#' @param date_fin Date de fin (défaut: 2023-06-30)
#' @return Tibble de données individuelles
#' @export
generer_donnees_individuelles <- function(
    n = 3000,
    n_districts = 7,
    date_debut = as.Date("2020-01-15"),
    date_fin   = as.Date("2023-06-30")
) {
  set.seed(7341)

  regions <- c("Extrême-Nord", "Adamaoua", "Nord")
  districts <- paste0("District_", seq_len(n_districts))

  # Assigner chaque district à une région fixe
  dist_region <- data.frame(
    district_sanitaire = districts,
    region = sample(regions, n_districts, replace = TRUE,
                    prob = c(0.45, 0.35, 0.20)),
    lat_base = runif(n_districts, 7, 12),
    lon_base = runif(n_districts, 12, 16),
    stringsAsFactors = FALSE
  )

  # Clusters et ménages
  n_clusters <- ceiling(n / 10)
  cluster_dist <- sample(seq_len(n_districts), n_clusters, replace = TRUE)

  # Assigner chaque individu à un cluster
  indiv_cluster <- sample(seq_len(n_clusters), n, replace = TRUE)

  # Construire le data frame
  d <- dist_region[cluster_dist[indiv_cluster], ]
  d$cluster_id <- indiv_cluster
  d$individu_id <- seq_len(n)

  # Aire de santé
  d$aire_sante <- paste0("Aire_", sample(1:20, n, replace = TRUE))
  d$milieu <- sample(c("Rural", "Urbain"), n, replace = TRUE, prob = c(0.7, 0.3))
  d$distance_csi_km <- round(runif(n, 0.5, 35), 1)
  d$pluviometrie_annuelle_mm <- round(runif(n, 400, 1500))
  d$altitude_m <- round(runif(n, 200, 1200))

  # Ménage
  d$menage_id <- paste0("C", d$cluster_id, "_M", sample(1:5, n, replace = TRUE))
  d$poids_menage <- round(runif(n, 0.5, 5), 2)
  d$revenu_mensuel_fcfa <- round(runif(n, 15000, 200000))
  d$niveau_education_chef <- sample(c("Aucun", "Primaire", "Secondaire", "Supérieur"),
                                     n, replace = TRUE, prob = c(0.3, 0.3, 0.25, 0.15))
  d$profession_chef <- sample(c("Agriculteur", "Commerçant", "Fonctionnaire", "Artisan", "Sans emploi"),
                               n, replace = TRUE)
  d$taille_menage <- sample(2:12, n, replace = TRUE)
  d$type_habitat <- sample(c("Dur", "Semi-dur", "Terre"), n, replace = TRUE, prob = c(0.2, 0.3, 0.5))
  d$acces_eau_potable <- sample(c("Oui", "Non"), n, replace = TRUE, prob = c(0.6, 0.4))
  d$presence_latrines <- sample(c("Oui", "Non"), n, replace = TRUE, prob = c(0.55, 0.45))
  d$nombre_moustiquaires <- sample(0:5, n, replace = TRUE, prob = c(0.1, 0.3, 0.3, 0.2, 0.07, 0.03))
  d$pulverisation_IRS <- sample(c("Oui", "Non"), n, replace = TRUE, prob = c(0.15, 0.85))

  # Individu démographie
  d$poids_individu <- round(runif(n, 0.5, 4), 3)
  d$age <- sample(0:85, n, replace = TRUE, prob = c(rep(3, 5), rep(2, 10), rep(1.5, 10), rep(1, 25), rep(0.5, 36)))
  d$sexe <- sample(c("M", "F"), n, replace = TRUE)
  d$statut_matrimonial <- sample(c("Célibataire", "Marié", "Veuf", "Divorcé"),
                                  n, replace = TRUE, prob = c(0.4, 0.4, 0.1, 0.1))
  d$niveau_education <- sample(c("Aucun", "Primaire", "Secondaire", "Supérieur"),
                                n, replace = TRUE, prob = c(0.25, 0.35, 0.25, 0.15))
  d$profession <- sample(c("Élève", "Agriculteur", "Commerçant", "Sans emploi", "Fonctionnaire"),
                          n, replace = TRUE)
  d$grossesse <- ifelse(d$sexe == "F" & d$age >= 15 & d$age <= 49,
                         sample(c("Oui", "Non"), sum(d$sexe == "F" & d$age >= 15 & d$age <= 49),
                                replace = TRUE, prob = c(0.15, 0.85)),
                         "Non")
  d$utilisation_MII <- sample(c("Toujours", "Parfois", "Jamais"),
                               n, replace = TRUE, prob = c(0.4, 0.35, 0.25))
  d$fievre_2sem <- rbinom(n, 1, 0.3)
  d$consultation_sante <- sample(c("Oui", "Non"), n, replace = TRUE, prob = c(0.7, 0.3))

  # Diagnostic
  # ~34% positifs (TDR)
  d$test_TDR <- sample(c("Positif", "Négatif"), n, replace = TRUE, prob = c(0.34, 0.66))
  d$hemoglobine_g_dl <- round(rnorm(n, mean = ifelse(d$test_TDR == "Positif", 9.5, 11.5), sd = 2), 1)
  d$hemoglobine_g_dl <- pmax(d$hemoglobine_g_dl, 3)
  d$parasitemie_par_ul <- ifelse(d$test_TDR == "Positif",
                                  round(rlnorm(n, meanlog = 7, sdlog = 1.5)),
                                  0)
  d$hospitalisation_paludisme <- ifelse(d$test_TDR == "Positif",
    sample(c("Oui", "Non"), n, replace = TRUE, prob = c(0.25, 0.75)),
    "Non")

  # Essai clinique
  d$protocol_id <- "CMR-MAL-2020-001"
  d$version_protocole <- "v3.2"
  d$site_id <- paste0("SITE-", cluster_dist[indiv_cluster])
  d$subject_id <- sprintf("CMR%05d", seq_len(n))
  d$randomisation_id <- paste0("RAND-", sample(10000:99999, n))
  d$bras_etude <- sample(c("Cohorte_Urbaine", "Cohorte_Rurale", "Contrôle"),
                          n, replace = TRUE, prob = c(0.3, 0.5, 0.2))
  d$strate_randomisation <- paste0(d$region, "_", d$milieu)

  # Dates
  d$date_naissance <- date_debut - d$age * 365 + sample(-180:180, n, replace = TRUE)
  d$date_inclusion <- sample(seq(date_debut, date_fin, by = "day"), n, replace = TRUE)
  d$date_visite_1 <- d$date_inclusion
  d$date_visite_2 <- d$date_inclusion + sample(c(7, 14, 28, 42), n, replace = TRUE)
  d$delai_suivi_jours <- as.integer(d$date_visite_2 - d$date_inclusion)
  d$statut_suivi <- sample(c("Complété", "Perdu_de_vue", "Retiré", "En_cours"),
                            n, replace = TRUE, prob = c(0.7, 0.1, 0.1, 0.1))

  # Anthropométrie
  d$taille_cm <- round(rnorm(n, mean = ifelse(d$age < 5, 80, ifelse(d$age < 15, 130, 165)), sd = 15))
  d$taille_cm <- pmax(d$taille_cm, 45)
  d$poids_kg <- round(rnorm(n, mean = ifelse(d$age < 5, 12, ifelse(d$age < 15, 30, 65)), sd = 12), 1)
  d$poids_kg <- pmax(d$poids_kg, 3)
  d$imc <- round(d$poids_kg / (d$taille_cm / 100)^2, 1)

  # Enfants < 5 ans : scores Z
  d$perimetre_brachial_mm <- ifelse(d$age < 5, round(rnorm(n, 140, 15)), NA_real_)
  d$z_score_poids_taille <- ifelse(d$age < 5, round(rnorm(n, -0.5, 1.2), 1), NA_real_)

  # Signes vitaux
  d$temperature_axillaire_c <- round(rnorm(n, mean = ifelse(d$test_TDR == "Positif", 38.2, 36.8), sd = 0.8), 1)
  d$fievre_objective <- ifelse(d$temperature_axillaire_c >= 37.5, "Oui", "Non")
  d$frequence_cardiaque_bpm <- round(rnorm(n, 80, 15))
  d$tension_arterielle_sys_mmhg <- ifelse(d$age >= 10, round(rnorm(n, 120, 15)), NA_real_)
  d$tension_arterielle_dia_mmhg <- ifelse(d$age >= 10, round(rnorm(n, 75, 12)), NA_real_)
  d$saturation_o2_pct <- pmin(100, round(rnorm(n, 97, 2)))
  d$frequence_respiratoire_rpm <- round(rnorm(n, 18, 4))

  # Symptômes cliniques
  prob_symptome <- ifelse(d$test_TDR == "Positif", 0.4, 0.1)
  for (symptome in c("cephalee", "frissons", "sueurs_nocturnes", "vomissements",
                      "diarrhee", "douleurs_articulaires", "asthenie")) {
    d[[symptome]] <- sample(c("Oui", "Non"), n, replace = TRUE,
                             prob = c(mean(prob_symptome), 1 - mean(prob_symptome)))
  }

  # Signes de gravité
  prob_grave <- ifelse(d$test_TDR == "Positif", 0.05, 0.01)
  for (signe in c("convulsions", "alteration_conscience", "ictere",
                   "detresse_respiratoire")) {
    d[[signe]] <- sample(c("Oui", "Non"), n, replace = TRUE,
                          prob = c(mean(prob_grave), 1 - mean(prob_grave)))
  }
  d$splenomegalie_clinique <- ifelse(d$test_TDR == "Positif",
    sample(c("Oui", "Non"), n, replace = TRUE, prob = c(0.3, 0.7)),
    sample(c("Oui", "Non"), n, replace = TRUE, prob = c(0.05, 0.95)))
  d$anemie_clinique <- ifelse(d$hemoglobine_g_dl < 8, "Oui", "Non")

  # Classification OMS
  d$nb_criteres_severite_oms <- ifelse(d$test_TDR == "Positif",
    sample(0:4, n, replace = TRUE, prob = c(0.5, 0.25, 0.15, 0.07, 0.03)),
    sample(0:1, n, replace = TRUE, prob = c(0.95, 0.05)))
  d$classification_oms <- ifelse(d$test_TDR == "Négatif", "Pas_de_paludisme",
    ifelse(d$nb_criteres_severite_oms >= 1, "Paludisme_grave", "Paludisme_simple"))

  # Parasitologie
  d$goutte_epaisse <- ifelse(d$test_TDR == "Positif",
    sample(c("Positif", "Négatif"), n, replace = TRUE, prob = c(0.9, 0.1)),
    sample(c("Positif", "Négatif"), n, replace = TRUE, prob = c(0.02, 0.98)))
  d$espece_plasmodium <- ifelse(d$goutte_epaisse == "Positif" | d$test_TDR == "Positif",
    sample(c("Plasmodium falciparum", "Plasmodium vivax", "Plasmodium malariae", "Mixte"),
           n, replace = TRUE, prob = c(0.85, 0.08, 0.05, 0.02)),
    NA_character_)
  d$stade_parasite <- ifelse(!is.na(d$espece_plasmodium),
    sample(c("Trophozoïtes", "Schizontes", "Gamétocytes"), n, replace = TRUE),
    NA_character_)
  d$densite_parasitaire_ul <- d$parasitemie_par_ul
  d$parasitemie_log10 <- ifelse(d$parasitemie_par_ul > 0,
                                 round(log10(d$parasitemie_par_ul + 1), 1), 0)
  d$indice_parasitaire <- ifelse(d$parasitemie_par_ul > 0,
                                  round(d$parasitemie_par_ul / 500, 2), 0)

  # Hématologie
  d$globules_rouges_10e12_l <- round(rnorm(n, 4.5, 0.6), 2)
  d$globules_blancs_10e9_l <- round(rnorm(n, 7, 3), 1)
  d$globules_blancs_10e9_l <- pmax(d$globules_blancs_10e9_l, 1)
  d$plaquettes_10e9_l <- round(rnorm(n, ifelse(d$test_TDR == "Positif", 150, 250), 80))
  d$plaquettes_10e9_l <- pmax(d$plaquettes_10e9_l, 10)
  d$thrombopenie <- ifelse(d$plaquettes_10e9_l < 150, "Oui", "Non")
  d$hematocrite_pct <- round(rnorm(n, 33, 5), 1)
  d$vgm_fl <- round(rnorm(n, 85, 7), 1)
  d$tcmh_pg <- round(rnorm(n, 27, 3), 1)
  d$reticulocytes_pct <- round(runif(n, 0.5, 4), 1)

  # Biochimie
  d$crp_mg_l <- round(pmax(0, rnorm(n, ifelse(d$test_TDR == "Positif", 25, 5), 20)), 1)
  d$procalcitonine_ng_ml <- round(pmax(0, rnorm(n, ifelse(d$test_TDR == "Positif", 0.8, 0.1), 0.5)), 2)
  d$ferritine_ng_ml <- round(pmax(5, rnorm(n, 150, 100)))
  d$creatinine_umol_l <- round(pmax(20, rnorm(n, 70, 25)))
  d$uree_mmol_l <- round(pmax(1, rnorm(n, 5, 2)), 1)
  d$glycemie_mmol_l <- round(pmax(2, rnorm(n, 5.5, 1.2)), 1)
  d$hypoglycemie <- ifelse(d$glycemie_mmol_l < 3, "Oui", "Non")
  d$bilirubine_totale_umol_l <- round(pmax(2, rnorm(n, 12, 8)), 1)
  d$alat_u_l <- round(pmax(5, rnorm(n, 25, 15)))
  d$asat_u_l <- round(pmax(5, rnorm(n, 30, 18)))
  d$lacticodeshydrogenase_u_l <- round(pmax(100, rnorm(n, 200, 50)))
  d$proteinurie_bandelette <- sample(c("Négatif", "Traces", "+", "++", "+++"),
                                      n, replace = TRUE, prob = c(0.7, 0.15, 0.1, 0.03, 0.02))

  # Comorbidités
  d$vih_statut <- sample(c("Négatif", "Positif", "Inconnu"), n, replace = TRUE, prob = c(0.9, 0.04, 0.06))
  d$tuberculose <- sample(c("Non", "Oui", "Inconnu"), n, replace = TRUE, prob = c(0.95, 0.02, 0.03))
  d$drepanocytose_trait <- sample(c("Non", "AS", "SS", "Inconnu"), n, replace = TRUE, prob = c(0.7, 0.2, 0.03, 0.07))
  d$diabete <- sample(c("Non", "Oui"), n, replace = TRUE, prob = c(0.95, 0.05))
  d$hypertension <- sample(c("Non", "Oui"), n, replace = TRUE, prob = c(0.85, 0.15))
  d$malnutrition_protocolaire <- sample(c("Non", "MAM", "MAS"), n, replace = TRUE, prob = c(0.85, 0.1, 0.05))
  d$vaccination_complete <- sample(c("Oui", "Non", "Partielle"), n, replace = TRUE, prob = c(0.6, 0.2, 0.2))

  # Grossesse
  d$test_grossesse_urines <- ifelse(d$grossesse == "Oui", "Positif",
    ifelse(d$sexe == "F", "Négatif", NA_character_))
  d$trimestre_grossesse <- ifelse(d$grossesse == "Oui",
    sample(c("T1", "T2", "T3"), n, replace = TRUE), NA_character_)
  d[["parité"]] <- ifelse(d$sexe == "F" & d$age >= 15, sample(0:8, n, replace = TRUE), NA_integer_)
  d$contraception <- ifelse(d$sexe == "F" & d$age >= 15,
    sample(c("Aucune", "Pilule", "Injectable", "Implant", "Préservatif"),
           n, replace = TRUE, prob = c(0.4, 0.15, 0.2, 0.15, 0.1)),
    NA_character_)

  # Traitement
  d$traitement_recu <- ifelse(d$test_TDR == "Positif",
    sample(c("ACT_AL", "ACT_ASAQ", "Quinine_IV", "Artésunate_IV", "SP"),
           n, replace = TRUE, prob = c(0.45, 0.25, 0.1, 0.15, 0.05)),
    sample(c("Aucun", "Paracétamol", "Antibiotique"), n, replace = TRUE, prob = c(0.6, 0.3, 0.1)))
  d$voie_administration <- ifelse(d$traitement_recu %in% c("Quinine_IV", "Artésunate_IV"),
    "Intraveineuse", ifelse(d$traitement_recu == "Aucun", NA_character_, "Orale"))
  d$duree_traitement_jours <- ifelse(d$test_TDR == "Positif", sample(3:7, n, replace = TRUE), NA_integer_)
  d$traitement_preventif_intermittent <- ifelse(d$grossesse == "Oui",
    sample(c("Oui", "Non"), n, replace = TRUE, prob = c(0.6, 0.4)), "Non")
  d$antipaludeen_prophylaxie <- sample(c("Non", "Oui"), n, replace = TRUE, prob = c(0.85, 0.15))
  d$antipyretique <- sample(c("Oui", "Non"), n, replace = TRUE, prob = c(0.5, 0.5))
  d$antibiotique_concomitant <- sample(c("Non", "Oui"), n, replace = TRUE, prob = c(0.8, 0.2))
  d$transfusion_sanguine <- ifelse(d$hemoglobine_g_dl < 5, "Oui", "Non")
  d$hospitalisation_duree_jours <- ifelse(d$hospitalisation_paludisme == "Oui",
    sample(1:14, n, replace = TRUE), NA_integer_)

  # Évolution clinique
  d$evolution_clinique <- ifelse(d$test_TDR == "Positif",
    sample(c("Guérison", "Amélioration", "Aggravation", "Décès"),
           n, replace = TRUE, prob = c(0.82, 0.12, 0.04, 0.02)),
    "Guérison")
  d$guerison_parasitologique_j28 <- ifelse(d$test_TDR == "Positif",
    sample(c("Oui", "Non", "Perdu"), n, replace = TRUE, prob = c(0.75, 0.15, 0.10)),
    NA_character_)

  # GPS et entomologie
  d$latitude_gps <- d$lat_base + rnorm(n, 0, 0.3)
  d$longitude_gps <- d$lon_base + rnorm(n, 0, 0.3)
  d$indice_entomologique_inoculation <- round(pmax(0, rnorm(n, 30, 20)), 1)
  d$densite_vecteur_anopheles_nuit <- round(pmax(0, rnorm(n, 5, 3)), 1)
  d$espece_vecteur_dominant <- sample(c("An. gambiae s.s.", "An. funestus", "An. arabiensis"),
                                       n, replace = TRUE, prob = c(0.6, 0.25, 0.15))
  d$saison_enquete <- sample(c("Sèche", "Pluies", "Transition"), n, replace = TRUE)
  d$indice_vegetation_ndvi <- round(runif(n, 0.1, 0.8), 2)
  d$proximite_eau_stagnante_m <- round(runif(n, 5, 2000))
  d$gite_larvaire_100m <- sample(c("Oui", "Non"), n, replace = TRUE, prob = c(0.4, 0.6))

  # Socioéconomique
  d$score_richesse_quintile <- sample(1:5, n, replace = TRUE)
  d$acces_electricite <- sample(c("Oui", "Non"), n, replace = TRUE, prob = c(0.4, 0.6))
  d$type_combustible_cuisine <- sample(c("Bois", "Charbon", "Gaz", "Autre"),
                                        n, replace = TRUE, prob = c(0.5, 0.2, 0.2, 0.1))
  d$moustiquaire_traitee_insecticide <- ifelse(d$nombre_moustiquaires > 0,
    sample(c("Oui", "Non"), n, replace = TRUE, prob = c(0.7, 0.3)), "Non")
  d$age_moustiquaire_mois <- ifelse(d$nombre_moustiquaires > 0,
    sample(1:36, n, replace = TRUE), NA_integer_)
  d$connaissance_paludisme_score <- sample(0:10, n, replace = TRUE)
  d$temps_trajet_csi_min <- round(d$distance_csi_km * runif(n, 2, 5))

  # Qualité des données
  d$nom_enqueteur_code <- paste0("ENQ", sample(1:20, n, replace = TRUE))
  d$superviseur_code <- paste0("SUP", sample(1:5, n, replace = TRUE))
  d$date_saisie <- d$date_visite_2 + sample(0:7, n, replace = TRUE)
  d$double_saisie_validee <- sample(c("Oui", "Non"), n, replace = TRUE, prob = c(0.85, 0.15))
  d$moniteur_visite_code <- paste0("MON", sample(1:3, n, replace = TRUE))
  d$source_donnees <- "Génération_test"
  d$consentement_eclaire <- "Oui"
  d$comite_ethique_ref <- "CE-FMSB-2020-042"
  d$declaration_helsinki <- "Oui"
  d$autorisation_ministerielle <- "AM-MSP-2020-016"

  # Nettoyer les colonnes temporaires
  d$lat_base <- NULL
  d$lon_base <- NULL

  tibble::as_tibble(d)
}


#' Génère des données agrégées au format routine/DHIS2
#'
#' @param n_districts Nombre de districts (défaut: 20)
#' @param n_jours Nombre de jours d'historique (défaut: 365)
#' @return Tibble de cas agrégés
#' @export
generer_donnees_agregees <- function(n_districts = 20, n_jours = 365) {

  set.seed(4287)

  districts <- data.frame(
    district_id = paste0("DIST_", seq_len(n_districts)),
    district_nom = paste0("District ", seq_len(n_districts)),
    region_nom = sample(c("Nord", "Sud", "Est", "Ouest", "Centre"),
                        n_districts, replace = TRUE),
    latitude = runif(n_districts, 2, 13),
    longitude = runif(n_districts, 8, 16),
    population_totale = round(runif(n_districts, 50000, 500000)),
    stringsAsFactors = FALSE
  )

  dates <- seq(Sys.Date() - n_jours, Sys.Date(), by = "day")

  cas_list <- lapply(seq_len(n_districts), function(i) {
    dist <- districts[i, ]
    mois <- lubridate::month(dates)
    saisonnalite <- 1 + 0.5 * sin((mois - 1) * pi / 6)
    tendance <- 1 + seq_along(dates) / (n_jours * 10)
    base_cas <- dist$population_totale / 10000

    cas_confirmes <- round(base_cas * saisonnalite * tendance * runif(length(dates), 0.5, 1.5))
    cas_testes <- round(cas_confirmes * runif(length(dates), 2, 5))
    deces <- rbinom(length(dates), cas_confirmes, runif(1, 0.01, 0.02))

    data.frame(
      id = paste0("CAS_", dist$district_id, "_", format(dates, "%Y%m%d")),
      date = dates,
      district_id = dist$district_id,
      district_nom = dist$district_nom,
      region_nom = dist$region_nom,
      latitude = dist$latitude,
      longitude = dist$longitude,
      population_totale = dist$population_totale,
      cas_confirmes = cas_confirmes,
      cas_testes = cas_testes,
      cas_hospitalises = round(cas_confirmes * runif(length(dates), 0.1, 0.3)),
      deces = deces,
      guerisons = cas_confirmes - deces,
      tpr = cas_confirmes / cas_testes,
      incidence_pour_1000 = cas_confirmes / dist$population_totale * 1000,
      sexe = sample(c("M", "F", "Inconnu"), length(dates), replace = TRUE, prob = c(0.48, 0.48, 0.04)),
      age_groupe = sample(c("0-4", "5-14", "15-24", "25-49", "50+"), length(dates),
                          replace = TRUE, prob = c(0.3, 0.25, 0.2, 0.2, 0.05)),
      espece_plasmodium = sample(c("P.falciparum", "P.vivax", "P.malariae", "Mixte"),
                                  length(dates), replace = TRUE, prob = c(0.85, 0.08, 0.05, 0.02)),
      valide = TRUE,
      stringsAsFactors = FALSE
    )
  })

  do.call(rbind, cas_list) |> tibble::as_tibble()
}


#' Insère les données de test dans la base (version individuelle)
#'
#' @param con Connexion DuckDB
#' @param n Nombre d'individus
#' @param format "individuel" ou "agrege"
#' @export
inserer_donnees_test <- function(con, n = 3000, format = "individuel") {

  if (format == "individuel") {
    df <- generer_donnees_individuelles(n = n)
    inserer_cas(con, df, source = "test_data_individuel", freq = "month")
    message(nrow(df), " individus générés et insérés (+ agrégation automatique)")
  } else {
    df <- generer_donnees_agregees()
    # Insérer les districts de référence
    districts_ref <- df |>
      dplyr::group_by(district_id, district_nom, region_nom) |>
      dplyr::summarise(
        latitude = dplyr::first(latitude),
        longitude = dplyr::first(longitude),
        population_totale = dplyr::first(population_totale),
        .groups = "drop"
      )
    DBI::dbWriteTable(con, "ref_districts", districts_ref, append = TRUE, row.names = FALSE)
    inserer_cas(con, df, source = "test_data_agrege")
    message(nrow(df), " lignes agrégées insérées")
  }

  invisible(df)
}


# Si exécuté directement
if (interactive()) {
  library(dplyr)
  library(lubridate)

  source("R/utils_data_adapter.R")
  source("R/db_utils.R")

  con <- open_db()
  initialize_schema(con)
  inserer_donnees_test(con, n = 3000, format = "individuel")
  close_db(con)

  message("Données de test générées avec succès!")
}
