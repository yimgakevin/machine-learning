# =============================================================================
# dev/generate_test_data.R
# Génération de données de test pour le développement
# Malaria AI Decision System
# =============================================================================

#' Génère des données de test pour le paludisme
#'
#' @param n_districts Nombre de districts (défaut: 20)
#' @param n_jours Nombre de jours d'historique (défaut: 365)
#' @return Tibble de cas générés
#' @export
generer_donnees_test <- function(n_districts = 20, n_jours = 365) {
  
  set.seed(42)
  
  # Créer les districts
  districts <- data.frame(
    district_id = paste0("DIST_", 1:n_districts),
    district_nom = paste0("District ", 1:n_districts),
    region_nom = sample(c("Nord", "Sud", "Est", "Ouest", "Centre"), n_districts, replace = TRUE),
    latitude = runif(n_districts, 2, 13),
    longitude = runif(n_districts, 8, 16),
    population_totale = round(runif(n_districts, 50000, 500000)),
    stringsAsFactors = FALSE
  )
  
  # Dates
  dates <- seq(Sys.Date() - n_jours, Sys.Date(), by = "day")
  
  # Générer les cas
  cas_list <- list()
  
  for (i in seq_len(n_districts)) {
    dist <- districts[i, ]
    
    # Saisonnalité (pic pendant la saison des pluies)
    mois <- lubridate::month(dates)
    saisonnalite <- 1 + 0.5 * sin((mois - 1) * pi / 6)
    
    # Tendance (légère augmentation)
    tendance <- 1 + seq_along(dates) / (n_jours * 10)
    
    # Base de cas selon la population
    base_cas <- dist$population_totale / 10000
    
    # Cas confirmés
    cas_confirmes <- round(base_cas * saisonnalite * tendance * runif(length(dates), 0.5, 1.5))
    
    # Cas testés (plus nombreux que les cas confirmés)
    cas_testes <- round(cas_confirmes * runif(length(dates), 2, 5))
    
    # TPR
    tpr <- cas_confirmes / cas_testes
    
    # Décès (taux de létalité ~1-2%)
    deces <- rbinom(length(dates), cas_confirmes, runif(1, 0.01, 0.02))
    
    # Guérisons
    guerisons <- cas_confirmes - deces
    
    # Hospitalisations
    cas_hospitalises <- round(cas_confirmes * runif(length(dates), 0.1, 0.3))
    
    # Incidence
    incidence_pour_1000 <- cas_confirmes / dist$population_totale * 1000
    
    df_dist <- data.frame(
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
      cas_hospitalises = cas_hospitalises,
      deces = deces,
      guerisons = guerisons,
      tpr = tpr,
      incidence_pour_1000 = incidence_pour_1000,
      sexe = sample(c("M", "F", "Inconnu"), length(dates), replace = TRUE, prob = c(0.48, 0.48, 0.04)),
      age_groupe = sample(c("0-4", "5-14", "15-24", "25-49", "50+"), length(dates), 
                          replace = TRUE, prob = c(0.3, 0.25, 0.2, 0.2, 0.05)),
      espece_plasmodium = sample(c("P.falciparum", "P.vivax", "P.malariae", "Mixte"), 
                                  length(dates), replace = TRUE, prob = c(0.85, 0.08, 0.05, 0.02)),
      valide = TRUE,
      stringsAsFactors = FALSE
    )
    
    cas_list[[i]] <- df_dist
  }
  
  do.call(rbind, cas_list) |> tibble::as_tibble()
}


#' Insère les données de test dans la base
#'
#' @param con Connexion DuckDB
#' @param n_districts Nombre de districts
#' @param n_jours Nombre de jours
#' @export
inserer_donnees_test <- function(con, n_districts = 20, n_jours = 365) {
  
  df <- generer_donnees_test(n_districts, n_jours)
  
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
  
  # Insérer les cas
  inserer_cas(con, df, source = "test_data")
  
  message(nrow(df), " lignes de données de test insérées")
  invisible(df)
}


# Si exécuté directement
if (interactive()) {
  library(dplyr)
  library(lubridate)
  
  con <- open_db()
  initialize_schema(con)
  inserer_donnees_test(con, n_districts = 10, n_jours = 180)
  close_db(con)
  
  message("Données de test générées avec succès!")
}
