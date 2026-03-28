# =============================================================================
# R/data_dictionary.R
# Dictionnaire de données - Standards OMS/DHIS2/PNLP/MIS
# Reconnaissance automatique des noms de variables terrain
# Malaria AI Decision System
# =============================================================================

#' Dictionnaire complet des variables de collecte paludisme
#'
#' Ce dictionnaire mappe les différentes formes de noms de variables
#' utilisées sur le terrain (OMS, DHIS2, PNLP, DHS/MIS, etc.)
#' vers les noms standardisés internes de l'application.
#'
#' @export
get_malaria_data_dictionary <- function() {
  list(
    # =========================================================================
    # 1. IDENTIFICATION GÉOGRAPHIQUE
    # =========================================================================
    district_id = list(
      standard = "district_id",
      synonyms = c(
        "district", "districtid", "district_id", "code_district",
        "dist_id", "id_district", "district_code", "codedistrict",
        "id_dist", "dist", "districtid", "district.code",
        "districtid", "district.id", "district_code", "districtid",
        "zone", "zone_sante", "zs", "code_zs", "zs_code",
        "health_district", "hdistrict", "district_name", "nom_district"
      ),
      description = "Identifiant unique du district sanitaire",
      source = "DHIS2/PNLP"
    ),
    
    district_nom = list(
      standard = "district_nom",
      synonyms = c(
        "district_name", "nom_district", "districtname", "district_nom",
        "nom_dist", "district_nom", "district", "nom_zone", "zone",
        "health_district_name", "districtname", "district.name",
        "nom_district_sanitaire", "district_sanitaire"
      ),
      description = "Nom du district sanitaire",
      source = "DHIS2/PNLP"
    ),
    
    region_nom = list(
      standard = "region_nom",
      synonyms = c(
        "region", "region_name", "nom_region", "regionname", "region_nom",
        "reg", "code_region", "region_code", "nom_region", "region",
        "health_region", "region.name", "region_name", "region_sanitaire"
      ),
      description = "Nom de la région sanitaire",
      source = "DHIS2/PNLP"
    ),
    
    # Coordonnées GPS
    latitude = list(
      standard = "latitude",
      synonyms = c(
        "lat", "latitude", "latitud", "lat_gps", "gps_lat",
        "y_coord", "ycoord", "y", "lat_coordinate", "coordonnee_y",
        "latitude_gps", "gps_latitude", "lat_gps", "lat_decimal"
      ),
      description = "Latitude en degrés décimaux",
      source = "GPS/DHIS2"
    ),
    
    longitude = list(
      standard = "longitude",
      synonyms = c(
        "long", "longitude", "longitud", "lon", "lng", "lon_gps", "gps_lon",
        "x_coord", "xcoord", "x", "long_coordinate", "coordonnee_x",
        "longitude_gps", "gps_longitude", "lon_gps", "long_decimal"
      ),
      description = "Longitude en degrés décimaux",
      source = "GPS/DHIS2"
    ),
    
    # =========================================================================
    # 2. DONNÉES TEMPORELLES
    # =========================================================================
    date = list(
      standard = "date",
      synonyms = c(
        "date", "date_report", "report_date", "date_rapport", "date_rapport",
        "date_reporting", "reporting_date", "date_notification", "date_notif",
        "period", "periode", "time", "temps", "date_debut", "date_fin",
        "date_visite", "visit_date", "consultation_date", "date_consultation",
        "date_admission", "admission_date", "date_sortie", "discharge_date",
        "date_deces", "death_date", "date_test", "test_date", "date_confirmation",
        "date", "date", "date", "date", "date"
      ),
      description = "Date de l'événement/rapport",
      source = "DHIS2/OMS"
    ),
    
    annee = list(
      standard = "annee",
      synonyms = c(
        "year", "annee", "yr", "an", "year_report", "annee_rapport",
        "report_year", "year_of_report", "annee_reporting", "reporting_year"
      ),
      description = "Année",
      source = "DHIS2"
    ),
    
    mois = list(
      standard = "mois",
      synonyms = c(
        "month", "mois", "mois_rapport", "report_month", "month_report",
        "month_of_report", "mois_reporting", "reporting_month", "mois_num"
      ),
      description = "Mois",
      source = "DHIS2"
    ),
    
    semaine = list(
      standard = "semaine",
      synonyms = c(
        "week", "semaine", "epi_week", "semaine_epi", "week_number",
        "num_semaine", "week_epi", "semaine_epidemiologique", "epiweek"
      ),
      description = "Semaine épidémiologique",
      source = "OMS"
    ),
    
    # =========================================================================
    # 3. CAS DE PALUDISME (STANDARDS DHIS2/PNLP)
    # =========================================================================
    cas_confirmes = list(
      standard = "cas_confirmes",
      synonyms = c(
        # DHIS2 / OMS
        "confirmed_malaria_cases", "mal_confirmed_cases", "mal_cases_confirmed",
        "malaria_confirmed", "confirmed_cases", "cas_paludisme_confirmes",
        "cas_confirmed", "cas_confirmes_paludisme", "cas_malaria_confirmes",
        "confirmed_malaria", "malaria_cases_confirmed", "cas_confirme",
        "cas_confirmes", "cas_conf", "conf_cases", "conf_cas",
        "total_confirmed", "total_cas_confirmes", "cas_conf_total",
        "MAL - Confirmed malaria cases", "MAL-Confirmed malaria cases",
        "malaria_confirmed_cases", "paludisme_cas_confirmes",
        # PNLP Francophone
        "cas_confirme", "casconfirme", "casconf", "cas_conf",
        "nombre_cas_confirmes", "nb_cas_confirmes", "n_cas_confirmes",
        "cas_confirmes_total", "total_cas_conf", "casconf_total",
        # Variantes abrégées
        "conf_cases", "conf_cas", "casconf", "cas_conf", "confirme",
        "casconfirme", "casconf", "cas_conf", "conf_cases", "conf_cas"
      ),
      description = "Nombre de cas de paludisme confirmés (microscopie + TDR)",
      source = "DHIS2 MAL - Confirmed malaria cases"
    ),
    
    cas_confirmes_u5 = list(
      standard = "cas_confirmes_u5",
      synonyms = c(
        "confirmed_malaria_u5", "mal_confirmed_u5", "malaria_confirmed_under5",
        "cas_confirmes_moins5", "cas_confirme_m5", "cas_confirmes_5ans",
        "confirmed_cases_under5", "cas_moins_5_ans", "cas_moins5",
        "cas_confirmes_u5", "casconf_u5", "conf_u5", "u5_confirmed",
        "malaria_under5_confirmed", "paludisme_moins5_confirme",
        "cas_paludisme_moins_5", "cas_palu_m5", "cas_palu_u5"
      ),
      description = "Cas confirmés chez les enfants de moins de 5 ans",
      source = "DHIS2/PNLP"
    ),
    
    cas_confirmes_5plus = list(
      standard = "cas_confirmes_5plus",
      synonyms = c(
        "confirmed_malaria_5plus", "mal_confirmed_5plus", "malaria_confirmed_5plus",
        "cas_confirmes_5_et_plus", "cas_confirme_5plus", "cas_5_plus",
        "confirmed_cases_5plus", "cas_5_ans_et_plus", "cas_5plus",
        "cas_confirmes_5+", "casconf_5plus", "conf_5plus", "5plus_confirmed",
        "malaria_5plus_confirmed", "paludisme_5plus_confirme"
      ),
      description = "Cas confirmés chez les personnes de 5 ans et plus",
      source = "DHIS2/PNLP"
    ),
    
    cas_confirmes_fe = list(
      standard = "cas_confirmes_fe",
      synonyms = c(
        "confirmed_malaria_pw", "mal_confirmed_pw", "malaria_confirmed_pregnant",
        "cas_confirmes_femme_enceinte", "cas_confirme_fe", "cas_fe",
        "confirmed_cases_pregnant", "cas_femmes_enceintes", "cas_enceintes",
        "cas_confirmes_pw", "casconf_fe", "conf_fe", "pw_confirmed",
        "malaria_pregnant_confirmed", "paludisme_enceinte_confirme",
        "cas_paludisme_fe", "cas_palu_fe", "cas_palu_enceinte"
      ),
      description = "Cas confirmés chez les femmes enceintes",
      source = "DHIS2/PNLP"
    ),
    
    # =========================================================================
    # 4. TESTS ET DIAGNOSTIC (STANDARDS OMS/DHIS2)
    # =========================================================================
    cas_testes = list(
      standard = "cas_testes",
      synonyms = c(
        "tested_cases", "cases_tested", "malaria_tested", "tested_malaria",
        "cas_testes", "cas_teste", "nombre_tests", "nb_tests", "n_tests",
        "total_tested", "total_tests", "tests_realises", "tests_effectues",
        "suspected_cases_tested", "cas_suspects_testes", "suspected_tested",
        "MAL - Suspected malaria cases tested", "mal_tested_cases",
        "cas_suspects_testes", "cassuspectstestes", "suspected_tested",
        "tested", "testes", "tests", "nb_test", "n_test", "test_total"
      ),
      description = "Nombre de cas suspects testés (microscopie + TDR)",
      source = "DHIS2 MAL - Suspected malaria cases tested"
    ),
    
    cas_testes_rdt = list(
      standard = "cas_testes_rdt",
      synonyms = c(
        "rdt_tests", "tests_rdt", "rdt_done", "rdt_performed",
        "test_rdt", "tdr_realises", "tests_tdr", "tdr_effectues",
        "malaria_rdt", "rdt_malaria", "cas_testes_rdt", "cas_tdr",
        "MAL - RDT done", "rdt_done", "rdt", "tdr", "test_rdt",
        "rapid_diagnostic_test", "test_diagnostic_rapide"
      ),
      description = "Nombre de tests RDT (TDR) réalisés",
      source = "DHIS2"
    ),
    
    cas_testes_micro = list(
      standard = "cas_testes_micro",
      synonyms = c(
        "microscopy_tests", "tests_microscopie", "micro_done", "micro_performed",
        "test_micro", "micro_realises", "tests_micro", "micro_effectues",
        "malaria_microscopy", "micro_malaria", "cas_testes_micro", "cas_micro",
        "MAL - Microscopy done", "micro_done", "micro", "test_micro",
        "microscopy", "microscopie", "examen_microscopique"
      ),
      description = "Nombre d'examens microscopiques réalisés",
      source = "DHIS2"
    ),
    
    tpr = list(
      standard = "tpr",
      synonyms = c(
        "test_positivity_rate", "positivity_rate", "taux_positivite",
        "taux_de_positivite", "test_positivity", "positivite_tests",
        "tpr", "taux_pos", "pos_rate", "positivity", "positivite",
        "malaria_tpr", "paludisme_tpr", "taux_positivite_paludisme",
        "spr", "slide_positivity_rate", "test_pos_rate"
      ),
      description = "Taux de positivité des tests (cas confirmés / cas testés)",
      source = "OMS"
    ),
    
    # =========================================================================
    # 5. DÉCÈS (STANDARDS OMS/DHIS2)
    # =========================================================================
    deces = list(
      standard = "deces",
      synonyms = c(
        "deaths", "malaria_deaths", "deaths_malaria", "deces_paludisme",
        "deces_palu", "deces_malaria", "malaria_mortality", "mortalite_paludisme",
        "nombre_deces", "nb_deces", "n_deces", "total_deaths", "total_deces",
        "MAL - Malaria deaths", "mal_deaths", "malaria_deaths",
        "deces_total", "deces_tous", "all_deaths", "deces"
      ),
      description = "Nombre de décès dus au paludisme",
      source = "DHIS2 MAL - Malaria deaths"
    ),
    
    deces_u5 = list(
      standard = "deces_u5",
      synonyms = c(
        "deaths_u5", "malaria_deaths_u5", "deaths_under5", "deces_moins5",
        "deces_moins_5_ans", "deces_u5", "deces_enfants", "child_deaths",
        "malaria_child_deaths", "deces_paludisme_enfants", "deces_enfant_m5"
      ),
      description = "Décès dus au paludisme chez les enfants de moins de 5 ans",
      source = "DHIS2/PNLP"
    ),
    
    deces_fe = list(
      standard = "deces_fe",
      synonyms = c(
        "deaths_pw", "malaria_deaths_pw", "deaths_pregnant", "deces_fe",
        "deces_femmes_enceintes", "deces_enceintes", "maternal_deaths",
        "malaria_maternal_deaths", "deces_paludisme_fe", "deces_maternel"
      ),
      description = "Décès dus au paludisme chez les femmes enceintes",
      source = "DHIS2/PNLP"
    ),
    
    # =========================================================================
    # 6. HOSPITALISATIONS
    # =========================================================================
    cas_hospitalises = list(
      standard = "cas_hospitalises",
      synonyms = c(
        "hospitalized_cases", "admissions", "malaria_admissions",
        "cas_hospitalises", "hospitalisations", "admissions_paludisme",
        "cas_admis", "admissions_malaria", "hospitalized_malaria",
        "nombre_admissions", "nb_admissions", "n_admissions",
        "total_admissions", "total_hospitalized", "total_hospitalises",
        "MAL - Malaria admissions", "mal_admissions", "malaria_admissions"
      ),
      description = "Nombre de cas hospitalisés pour paludisme",
      source = "DHIS2"
    ),
    
    # =========================================================================
    # 7. GUÉRISONS ET SORTIES
    # =========================================================================
    guerisons = list(
      standard = "guerisons",
      synonyms = c(
        "recovered", "cured", "recoveries", "malaria_recoveries",
        "guerisons", "gueris", "cas_gueris", "sorties_guerison",
        "cured_cases", "recovered_cases", "guerisons_paludisme",
        "nombre_guerisons", "nb_gueris", "n_gueris", "total_recovered"
      ),
      description = "Nombre de cas guéris",
      source = "PNLP"
    ),
    
    # =========================================================================
    # 8. DONNÉES DÉMOGRAPHIQUES (STANDARDS DHS/MIS)
    # =========================================================================
    sexe = list(
      standard = "sexe",
      synonyms = c(
        "sex", "sexe", "gender", "genre", "sex_code", "code_sexe",
        "hv27", "hc27",  # Codes DHS
        "sex_of_patient", "sexe_patient", "patient_sex",
        "m_f", "mf", "m/f", "h_f", "hf", "h/f"
      ),
      description = "Sexe du patient",
      source = "DHS/MIS"
    ),
    
    age = list(
      standard = "age",
      synonyms = c(
        "age", "age_years", "age_in_years", "age_yrs", "age_ans",
        "patient_age", "age_patient", "age_en_annees", "age_en_ans",
        "hc30", "hc31",  # Codes DHS
        "years", "annees", "ans", "yrs"
      ),
      description = "Âge en années",
      source = "DHS/MIS"
    ),
    
    age_mois = list(
      standard = "age_mois",
      synonyms = c(
        "age_months", "age_in_months", "age_mois", "age_mth",
        "patient_age_months", "age_patient_mois", "age_en_mois",
        "months", "mois_age"
      ),
      description = "Âge en mois",
      source = "DHS/MIS"
    ),
    
    age_groupe = list(
      standard = "age_groupe",
      synonyms = c(
        "age_group", "agegroup", "groupe_age", "age_groupe", "agegrp",
        "age_category", "categorie_age", "age_cat", "cat_age",
        "age_range", "tranche_age", "age_bracket", "classe_age",
        "u5", "under5", "moins5", "5plus", "5_et_plus", "5_14", "15_49", "50plus"
      ),
      description = "Groupe d'âge (catégoriel)",
      source = "OMS/PNLP"
    ),
    
    # =========================================================================
    # 9. ESPÈCES DE PLASMODIUM
    # =========================================================================
    espece_plasmodium = list(
      standard = "espece_plasmodium",
      synonyms = c(
        "plasmodium_species", "malaria_species", "species", "espece",
        "plasmodium_type", "type_paludisme", "type_malaria",
        "pfalciparum", "pvivax", "pmalariae", "povale", "pmixte",
        "p_falciparum", "p_vivax", "p_malariae", "p_ovale",
        "plasmodium_falciparum", "plasmodium_vivax",
        "plasmodium_malariae", "plasmodium_ovale", "mixed_infection",
        "infection_mixte", "pf", "pv", "pm", "po"
      ),
      description = "Espèce de Plasmodium identifiée",
      source = "OMS"
    ),
    
    # =========================================================================
    # 10. INTERVENTIONS (MIILD, TPI, etc.)
    # =========================================================================
    mii = list(
      standard = "mii",
      synonyms = c(
        "itn", "llin", "moustiquaire", "mosquito_net", "bed_net",
        "mii", "moustiquaire_impregnee", "insecticide_treated_net",
        "long_lastin_net", "moustiquaire_longue_duree",
        "hmlidx", "hml3", "hml4",  # Codes DHS MIS
        "net_observed", "net_observed_by_interviewer",
        "moustiquaire_vue", "moustiquaire_observed"
      ),
      description = "Moustiquaire imprégnée d'insecticide",
      source = "DHS MIS"
    ),
    
    tpig = list(
      standard = "tpig",
      synonyms = c(
        "iptp", "tpig", "ipt", "tpi", "intermittent_preventive_treatment",
        "traitement_preventif_intermittent", "preventive_treatment",
        "sp_dose", "fansidar_dose", "sp_doses", "fansidar_doses",
        "h37a",  # Code DHS pour SP/Fansidar
        "sp_taken", "fansidar_taken", "sp_received", "fansidar_received"
      ),
      description = "Traitement préventif intermittent chez la femme enceinte",
      source = "OMS/DHS"
    ),
    
    # =========================================================================
    # 11. DONNÉES CLIMATIQUES
    # =========================================================================
    precipitations_mm = list(
      standard = "precipitations_mm",
      synonyms = c(
        "rainfall", "precipitation", "rain", "pluie", "precipitations",
        "precip_mm", "rain_mm", "pluie_mm", "precipitations_mm",
        "mm_rain", "mm_pluie", "rainfall_mm", "precipitation_mm"
      ),
      description = "Précipitations en millimètres",
      source = "Climat"
    ),
    
    temperature_moy_c = list(
      standard = "temperature_moy_c",
      synonyms = c(
        "temperature", "temp", "temperature_avg", "avg_temperature",
        "temperature_moyenne", "temp_moy", "temperature_mean",
        "mean_temperature", "temp_c", "temperature_c", "temp_celsius",
        "temperature_celsius", "temperature_en_celsius"
      ),
      description = "Température moyenne en degrés Celsius",
      source = "Climat"
    ),
    
    humidite_pct = list(
      standard = "humidite_pct",
      synonyms = c(
        "humidity", "humidite", "humidity_percent", "humidite_pourcent",
        "humidity_pct", "humidite_pct", "relative_humidity", "humidite_relative",
        "rh", "hr", "humidity_relative"
      ),
      description = "Humidité relative en pourcentage",
      source = "Climat"
    ),
    
    ndvi = list(
      standard = "ndvi",
      synonyms = c(
        "ndvi", "vegetation_index", "indice_vegetation", "normalized_difference_vegetation_index",
        "indice_ndvi", "vegetation", "veg_index"
      ),
      description = "Indice de végétation normalisé (NDVI)",
      source = "Télédétection"
    ),
    
    # =========================================================================
    # 12. POPULATION
    # =========================================================================
    population_totale = list(
      standard = "population_totale",
      synonyms = c(
        "population", "total_population", "pop", "pop_total",
        "population_totale", "total_pop", "population_size",
        "taille_population", "pop_size", "denominator",
        "denominateur", "population_district", "district_population"
      ),
      description = "Population totale du district",
      source = "Recensement/DHIS2"
    ),
    
    # =========================================================================
    # 13. INDICATEURS CALCULÉS
    # =========================================================================
    incidence_pour_1000 = list(
      standard = "incidence_pour_1000",
      synonyms = c(
        "incidence_rate", "incidence", "taux_incidence", "incidence_1000",
        "incidence_per_1000", "incidence_par_1000", "incidence_rate_1000",
        "taux_incidence_pour_1000", "incidence_pour_mille", "incidence_pm"
      ),
      description = "Taux d'incidence pour 1000 habitants",
      source = "OMS"
    ),
    
    letalite = list(
      standard = "letalite",
      synonyms = c(
        "cfr", "case_fatality_rate", "case_fatality_ratio",
        "taux_letalite", "taux_de_letalite", "fatality_rate",
        "mortality_rate", "taux_mortalite", "death_rate",
        "cfr_percent", "cfr_pct", "letalite_pourcent"
      ),
      description = "Taux de létalité (CFR) - décès / cas confirmés",
      source = "OMS"
    )
  )
}


#' Normalise les noms de colonnes selon le dictionnaire
#'
#' @param df Dataframe avec les colonnes à normaliser
#' @return Dataframe avec les noms de colonnes standardisés
#' @export
normaliser_noms_colonnes <- function(df) {
  dict <- get_malaria_data_dictionary()
  
  # Créer un mapping inverse (synonyme -> standard)
  mapping <- list()
  for (var_name in names(dict)) {
    var_info <- dict[[var_name]]
    for (syn in var_info$synonyms) {
      mapping[[tolower(syn)]] <- var_info$standard
    }
  }
  
  # Normaliser les noms de colonnes
  new_names <- names(df)
  for (i in seq_along(new_names)) {
    col_lower <- tolower(new_names[i])
    # Nettoyer le nom (enlever espaces, accents, etc.)
    col_clean <- nettoyer_nom_colonne(col_lower)
    
    if (col_clean %in% names(mapping)) {
      new_names[i] <- mapping[[col_clean]]
    }
  }
  
  names(df) <- new_names
  df
}


#' Nettoie un nom de colonne pour la comparaison
#'
#' @param nom Nom de colonne à nettoyer
#' @return Nom nettoyé
#' @export
nettoyer_nom_colonne <- function(nom) {
  nom |>
    tolower() |>
    stringr::str_replace_all("[[:space:]]+", "_") |>  # Espaces -> underscores
    stringr::str_replace_all("[[:punct:]]", "_") |>   # Ponctuation -> underscores
    stringr::str_replace_all("_+", "_") |>            # Multiples underscores -> simple
    stringr::str_replace_all("^_+|_+$", "") |>        # Enlever underscores début/fin
    iconv(to = "ASCII//TRANSLIT")                     # Enlever accents
}


#' Détecte automatiquement le type de données importées
#'
#' @param df Dataframe importé
#' @return Liste avec les informations détectées
#' @export
detecter_type_donnees <- function(df) {
  noms <- tolower(names(df))
  
  # Détecter le type de données
  if (any(stringr::str_detect(noms, "hml|net|moustiquaire|mosquito_net"))) {
    type <- "mii"  # Données moustiquaires (DHS MIS)
  } else if (any(stringr::str_detect(noms, "h32|fever|fievre|treatment|traitement"))) {
    type <- "traitement"  # Données traitement (DHS MIS)
  } else if (any(stringr::str_detect(noms, "h37|sp|fansidar|ipt|tpig"))) {
    type <- "tpig"  # Données TPI (DHS MIS)
  } else if (any(stringr::str_detect(noms, "confirmed|confirme|cas_confirmes"))) {
    type <- "cas_paludisme"  # Données cas paludisme
  } else if (any(stringr::str_detect(noms, "rain|temp|humid|ndvi|climat"))) {
    type <- "climat"  # Données climatiques
  } else {
    type <- "inconnu"
  }
  
  # Compter les colonnes reconnues
  dict <- get_malaria_data_dictionary()
  noms_standard <- sapply(dict, function(x) x$standard)
  
  colonnes_reconnues <- intersect(noms, tolower(noms_standard))
  colonnes_inconnues <- setdiff(noms, tolower(noms_standard))
  
  list(
    type_detecte = type,
    n_colonnes = ncol(df),
    n_reconnues = length(colonnes_reconnues),
    n_inconnues = length(colonnes_inconnues),
    colonnes_reconnues = colonnes_reconnues,
    colonnes_inconnues = colonnes_inconnues,
    taux_reconnaissance = round(length(colonnes_reconnues) / ncol(df) * 100, 1)
  )
}


#' Génère un rapport de mapping des colonnes
#'
#' @param df_original Dataframe original
#' @param df_normalise Dataframe normalisé
#' @return Dataframe de rapport
#' @export
generer_rapport_mapping <- function(df_original, df_normalise) {
  noms_orig <- names(df_original)
  noms_norm <- names(df_normalise)
  
  dict <- get_malaria_data_dictionary()
  
  data.frame(
    colonne_originale = noms_orig,
    colonne_standardisee = noms_norm,
    a_ete_reconnue = noms_orig != noms_norm | noms_norm %in% sapply(dict, function(x) x$standard),
    description = sapply(noms_norm, function(nom) {
      for (var_name in names(dict)) {
        if (dict[[var_name]]$standard == nom) {
          return(dict[[var_name]]$description)
        }
      }
      return(NA)
    }),
    source = sapply(noms_norm, function(nom) {
      for (var_name in names(dict)) {
        if (dict[[var_name]]$standard == nom) {
          return(dict[[var_name]]$source)
        }
      }
      return(NA)
    }),
    stringsAsFactors = FALSE
  )
}
