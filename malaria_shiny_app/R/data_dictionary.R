# =============================================================================
# R/data_dictionary.R
# Dictionnaire de données — Standards OMS / DHIS2 / PNLP / MIS / TES
# Reconnaissance automatique des noms de variables terrain
# Enrichi à partir du jeu de données base_paludisme_rang_mondial
# Malaria AI Decision System
# =============================================================================

#' Dictionnaire complet des variables de collecte paludisme
#'
#' Mappe les différentes formes de noms de variables utilisées sur le terrain
#' vers les noms standardisés internes.
#'
#' @export
get_malaria_data_dictionary <- function() {
  list(

    # =========================================================================
    # 1. IDENTIFICATION GÉOGRAPHIQUE & CLUSTER
    # =========================================================================

    cluster_id = list(
      standard = "cluster_id",
      synonyms = c(
        "cluster_id", "cluster", "grappe", "id_grappe", "grappe_id",
        "cluster_number", "cluster_num", "clust_id", "psu",
        "primary_sampling_unit", "unite_primaire"
      ),
      description = "Identifiant du cluster / grappe d'enquête",
      source = "MIS/DHS"
    ),

    region_nom = list(
      standard = "region_nom",
      synonyms = c(
        "region", "region_name", "nom_region", "regionname", "region_nom",
        "reg", "region_code", "nom_region", "health_region", "region.name",
        "region_sanitaire", "province", "nom_province", "state", "etat"
      ),
      description = "Région sanitaire",
      source = "DHIS2/PNLP"
    ),

    district_id = list(
      standard = "district_id",
      synonyms = c(
        "district_id", "districtid", "dist_id", "id_district",
        "code_district", "district_code"
      ),
      description = "Identifiant du district sanitaire",
      source = "DHIS2/PNLP"
    ),

    # Nom standard = colonne du schema cas_paludisme / ref_districts
    # (`district_nom`). Le libelle historique « district_sanitaire » reste
    # accepte en synonyme, ainsi que « district » (DHIS2/PNLP).
    district_nom = list(
      standard = "district_nom",
      synonyms = c(
        "district_nom", "district_sanitaire", "district", "district_name",
        "nom_district", "nom_dist", "health_district", "hdistrict",
        "zone_sante", "zs", "code_zs"
      ),
      description = "District sanitaire",
      source = "DHIS2/PNLP"
    ),

    aire_sante = list(
      standard = "aire_sante",
      synonyms = c(
        "aire_sante", "aire_de_sante", "health_area", "as", "code_as",
        "aire", "health_facility_area", "zone_sante_locale", "sous_district",
        "sub_district", "health_zone", "facility_area"
      ),
      description = "Aire de santé",
      source = "DHIS2/PNLP"
    ),

    milieu = list(
      standard = "milieu",
      synonyms = c(
        "milieu", "type_milieu", "urbain_rural", "rural_urban", "urbanrural",
        "residence", "type_residence", "milieu_residence", "v025", "hv025",
        "area_type", "residence_type", "setting"
      ),
      description = "Milieu de résidence (Urbain / Rural)",
      source = "MIS/DHS"
    ),

    latitude = list(
      standard = "latitude",
      synonyms = c(
        "latitude", "lat", "latitude_gps", "gps_lat", "lat_gps",
        "y_coord", "coordonnee_y", "lat_decimal", "gps_latitude"
      ),
      description = "Latitude GPS en degrés décimaux",
      source = "GPS/DHIS2"
    ),

    longitude = list(
      standard = "longitude",
      synonyms = c(
        "longitude", "long", "lon", "lng", "longitude_gps", "gps_lon",
        "lon_gps", "x_coord", "coordonnee_x", "long_decimal", "gps_longitude"
      ),
      description = "Longitude GPS en degrés décimaux",
      source = "GPS/DHIS2"
    ),

    altitude_m = list(
      standard = "altitude_m",
      synonyms = c(
        "altitude_m", "altitude", "elevation", "elev", "alt",
        "altitude_metres", "height_m", "elevation_m"
      ),
      description = "Altitude en mètres",
      source = "GPS"
    ),

    distance_csi_km = list(
      standard = "distance_csi_km",
      synonyms = c(
        "distance_csi_km", "distance_csi", "dist_csi", "distance_formation_sanitaire",
        "distance_fs", "distance_health_facility", "dist_hf", "dist_facility_km",
        "distance_centre_sante"
      ),
      description = "Distance au centre de santé le plus proche (km)",
      source = "MIS/DHS"
    ),

    # =========================================================================
    # 2. ENVIRONNEMENT & CLIMAT
    # =========================================================================

    pluviometrie_annuelle_mm = list(
      standard = "pluviometrie_annuelle_mm",
      synonyms = c(
        "pluviometrie_annuelle_mm", "pluviometrie", "precipitation",
        "rainfall", "rain_mm", "precipitations_mm", "annual_rainfall",
        "pluviometrie_mm", "precipitation_mm", "rainfall_annual"
      ),
      description = "Pluviométrie annuelle (mm)",
      source = "Climat/DHIS2"
    ),

    saison_enquete = list(
      standard = "saison_enquete",
      synonyms = c(
        "saison_enquete", "saison", "season", "survey_season", "season_survey",
        "saison_collecte", "saison_transmission", "wet_dry_season",
        "saison_pluies", "saison_seche", "rainy_season", "dry_season"
      ),
      description = "Saison d'enquête (pluies / sèche)",
      source = "MIS/DHS"
    ),

    indice_vegetation_ndvi = list(
      standard = "indice_vegetation_ndvi",
      synonyms = c(
        "indice_vegetation_ndvi", "ndvi", "vegetation_index", "indice_ndvi",
        "normalized_difference_vegetation_index", "ndvi_value"
      ),
      description = "Indice de végétation NDVI",
      source = "Satellite"
    ),

    proximite_eau_stagnante_m = list(
      standard = "proximite_eau_stagnante_m",
      synonyms = c(
        "proximite_eau_stagnante_m", "distance_eau_stagnante", "dist_water",
        "distance_standing_water", "stagnant_water_distance"
      ),
      description = "Distance à l'eau stagnante la plus proche (m)",
      source = "Terrain"
    ),

    gite_larvaire_100m = list(
      standard = "gite_larvaire_100m",
      synonyms = c(
        "gite_larvaire_100m", "gite_larvaire", "breeding_site",
        "larval_site", "breeding_site_100m"
      ),
      description = "Présence de gîte larvaire à moins de 100m",
      source = "Entomologie"
    ),

    # =========================================================================
    # 3. MÉNAGE
    # =========================================================================

    menage_id = list(
      standard = "menage_id",
      synonyms = c(
        "menage_id", "hhid", "hh_id", "household_id", "id_menage",
        "household", "menage", "hh", "v001", "hv001", "cluster_menage"
      ),
      description = "Identifiant du ménage",
      source = "MIS/DHS"
    ),

    poids_menage = list(
      standard = "poids_menage",
      synonyms = c(
        "poids_menage", "hh_weight", "household_weight", "ponderation_menage",
        "hv005", "weight_household", "hhweight", "sample_weight_hh"
      ),
      description = "Poids de sondage du ménage",
      source = "MIS/DHS"
    ),

    revenu_mensuel_fcfa = list(
      standard = "revenu_mensuel_fcfa",
      synonyms = c(
        "revenu_mensuel_fcfa", "revenu", "income", "revenu_menage",
        "household_income", "monthly_income", "revenu_mensuel",
        "income_fcfa", "income_monthly"
      ),
      description = "Revenu mensuel du ménage (FCFA)",
      source = "MIS/DHS"
    ),

    niveau_education_chef = list(
      standard = "niveau_education_chef",
      synonyms = c(
        "niveau_education_chef", "education_chef", "head_education",
        "education_head", "hv106", "education_chef_menage",
        "head_education_level"
      ),
      description = "Niveau d'éducation du chef de ménage",
      source = "MIS/DHS"
    ),

    taille_menage = list(
      standard = "taille_menage",
      synonyms = c(
        "taille_menage", "hh_size", "household_size", "hv009",
        "menage_size", "nb_membres", "nombre_membres"
      ),
      description = "Taille du ménage",
      source = "MIS/DHS"
    ),

    type_habitat = list(
      standard = "type_habitat",
      synonyms = c(
        "type_habitat", "housing_type", "type_maison", "hv024",
        "type_logement", "housing", "dwelling_type"
      ),
      description = "Type d'habitat",
      source = "MIS/DHS"
    ),

    acces_eau_potable = list(
      standard = "acces_eau_potable",
      synonyms = c(
        "acces_eau_potable", "water_access", "eau_potable", "hv201",
        "source_eau", "water_source", "improved_water", "clean_water"
      ),
      description = "Accès à l'eau potable (Oui/Non)",
      source = "MIS/DHS"
    ),

    nombre_moustiquaires = list(
      standard = "nombre_moustiquaires",
      synonyms = c(
        "nombre_moustiquaires", "nb_moustiquaires", "net_count",
        "number_nets", "hml1", "mosquito_nets_count", "moustiquaires_total",
        "total_nets", "nombre_mii"
      ),
      description = "Nombre de moustiquaires dans le ménage",
      source = "MIS/DHS"
    ),

    pulverisation_IRS = list(
      standard = "pulverisation_IRS",
      synonyms = c(
        "pulverisation_irs", "irs", "indoor_residual_spraying", "hv253",
        "spray", "pulverisation", "sprayed", "pulverisation_intradomiciliaire",
        "irs_done", "irs_status"
      ),
      description = "Pulvérisation intradomiciliaire (IRS)",
      source = "MIS/DHS"
    ),

    score_richesse_quintile = list(
      standard = "score_richesse_quintile",
      synonyms = c(
        "score_richesse_quintile", "wealth_quintile", "wealth_index",
        "hv270", "quintile_richesse", "ses_quintile", "indice_richesse",
        "wealth_score", "socioeconomic_quintile"
      ),
      description = "Quintile de richesse (1=plus pauvre … 5=plus riche)",
      source = "MIS/DHS"
    ),

    # =========================================================================
    # 4. INDIVIDU — DÉMOGRAPHIE
    # =========================================================================

    individu_id = list(
      standard = "individu_id",
      synonyms = c(
        "individu_id", "individual_id", "id_individu", "person_id",
        "participant_id", "subject_id", "patient_id", "caseid", "pid"
      ),
      description = "Identifiant unique de l'individu",
      source = "MIS/DHS/TES"
    ),

    poids_individu = list(
      standard = "poids_individu",
      synonyms = c(
        "poids_individu", "individual_weight", "sample_weight",
        "v005", "hv005_ind", "ponderation", "survey_weight"
      ),
      description = "Poids de sondage individuel",
      source = "MIS/DHS"
    ),

    age = list(
      standard = "age",
      synonyms = c(
        "age", "age_ans", "age_years", "hv105", "hc1", "v012",
        "age_in_years", "ageyears", "patient_age"
      ),
      description = "Âge (en années)",
      source = "MIS/DHS/OMS"
    ),

    sexe = list(
      standard = "sexe",
      synonyms = c(
        "sexe", "sex", "gender", "hv104", "v151", "b4",
        "male_female", "homme_femme", "genre", "patient_sex"
      ),
      description = "Sexe (M / F)",
      source = "MIS/DHS/OMS"
    ),

    grossesse = list(
      standard = "grossesse",
      synonyms = c(
        "grossesse", "pregnant", "pregnancy", "enceinte", "v213",
        "is_pregnant", "pregnancy_status", "statut_grossesse",
        "femme_enceinte"
      ),
      description = "Statut de grossesse",
      source = "MIS/DHS"
    ),

    niveau_education = list(
      standard = "niveau_education",
      synonyms = c(
        "niveau_education", "education", "education_level", "v106",
        "hv106_ind", "schooling", "education_attained", "scolarite"
      ),
      description = "Niveau d'éducation de l'individu",
      source = "MIS/DHS"
    ),

    # =========================================================================
    # 5. ENQUÊTE MIS/DHS — PRÉVENTION & COMPORTEMENT
    # =========================================================================

    utilisation_MII = list(
      standard = "utilisation_MII",
      synonyms = c(
        "utilisation_mii", "net_use", "itn_use", "hml12", "hml20",
        "slept_under_net", "dormi_sous_moustiquaire", "mii_utilisation",
        "mosquito_net_use", "bed_net_use", "utilisation_moustiquaire"
      ),
      description = "Utilisation de moustiquaire imprégnée (Toujours/Parfois/Jamais)",
      source = "MIS/DHS"
    ),

    moustiquaire_traitee_insecticide = list(
      standard = "moustiquaire_traitee_insecticide",
      synonyms = c(
        "moustiquaire_traitee_insecticide", "itn", "llin", "treated_net",
        "insecticide_treated_net", "moustiquaire_impregnee", "hml4",
        "mii_traitee", "treated_mosquito_net"
      ),
      description = "Moustiquaire traitée à l'insecticide (MILDA)",
      source = "MIS/DHS"
    ),

    fievre_2sem = list(
      standard = "fievre_2sem",
      synonyms = c(
        "fievre_2sem", "fever_2weeks", "h22", "recent_fever",
        "fievre_recente", "fievre_2_semaines", "fever_last_2_weeks",
        "had_fever", "fever_2wk"
      ),
      description = "Fièvre dans les 2 dernières semaines",
      source = "MIS/DHS"
    ),

    consultation_sante = list(
      standard = "consultation_sante",
      synonyms = c(
        "consultation_sante", "sought_treatment", "health_seeking",
        "h32", "recours_soins", "consultation", "visited_health_facility",
        "treatment_seeking", "consultation_medicale"
      ),
      description = "A consulté un prestataire de santé",
      source = "MIS/DHS"
    ),

    connaissance_paludisme_score = list(
      standard = "connaissance_paludisme_score",
      synonyms = c(
        "connaissance_paludisme_score", "malaria_knowledge", "knowledge_score",
        "score_connaissance", "malaria_awareness"
      ),
      description = "Score de connaissance sur le paludisme (0-10)",
      source = "MIS/DHS"
    ),

    # =========================================================================
    # 6. DIAGNOSTIC — TESTS & PARASITOLOGIE
    # =========================================================================

    test_TDR = list(
      standard = "test_TDR",
      synonyms = c(
        "test_tdr", "rdt_result", "rdt", "tdr", "rapid_test",
        "test_diagnostic_rapide", "rdt_status", "malaria_rdt",
        "test_rapide", "hml35", "resultat_tdr"
      ),
      description = "Résultat du Test Diagnostique Rapide (TDR)",
      source = "MIS/DHS/OMS"
    ),

    goutte_epaisse = list(
      standard = "goutte_epaisse",
      synonyms = c(
        "goutte_epaisse", "thick_smear", "blood_smear", "microscopy",
        "microscopie", "hml32", "ge", "smear_result", "frottis",
        "goutte_epaisse_resultat"
      ),
      description = "Résultat de la goutte épaisse (microscopie)",
      source = "OMS/TES"
    ),

    espece_plasmodium = list(
      standard = "espece_plasmodium",
      synonyms = c(
        "espece_plasmodium", "species", "plasmodium_species", "parasite_species",
        "espece", "type_plasmodium", "pf_pv_pm_po", "malaria_species",
        "hml33", "species_identified"
      ),
      description = "Espèce de Plasmodium identifiée",
      source = "OMS/TES"
    ),

    stade_parasite = list(
      standard = "stade_parasite",
      synonyms = c(
        "stade_parasite", "parasite_stage", "stage", "tropho_gameto",
        "asexual_stage", "stade_asexue", "trophozoite_gametocyte"
      ),
      description = "Stade parasitaire (trophozoïte, gamétocyte, etc.)",
      source = "OMS/TES"
    ),

    densite_parasitaire_ul = list(
      standard = "densite_parasitaire_ul",
      synonyms = c(
        "densite_parasitaire_ul", "parasite_density", "parasitemia",
        "parasitaemia", "pd", "parasite_count", "densite_parasitaire",
        "parasitemie", "parasite_density_ul", "parasites_ul"
      ),
      description = "Densité parasitaire (parasites/µL)",
      source = "OMS/TES"
    ),

    parasitemie_par_ul = list(
      standard = "parasitemie_par_ul",
      synonyms = c(
        "parasitemie_par_ul", "parasitemia_ul", "parasite_ul"
      ),
      description = "Parasitémie (parasites/µL) — enquête",
      source = "MIS/DHS"
    ),

    classification_oms = list(
      standard = "classification_oms",
      synonyms = c(
        "classification_oms", "who_classification", "malaria_classification",
        "diagnostic_final", "classification_clinique", "case_classification",
        "severity", "severite", "paludisme_grave", "severe_malaria"
      ),
      description = "Classification OMS (Paludisme grave / Simple / Négatif)",
      source = "OMS"
    ),

    nb_criteres_severite_oms = list(
      standard = "nb_criteres_severite_oms",
      synonyms = c(
        "nb_criteres_severite_oms", "severity_criteria", "who_severity_score",
        "nombre_criteres_gravite", "criteres_severite"
      ),
      description = "Nombre de critères de sévérité OMS présents",
      source = "OMS"
    ),

    # =========================================================================
    # 7. CLINIQUE — SIGNES VITAUX & SYMPTÔMES
    # =========================================================================

    temperature_axillaire_c = list(
      standard = "temperature_axillaire_c",
      synonyms = c(
        "temperature_axillaire_c", "temperature", "temp", "temp_c",
        "axillary_temperature", "body_temperature", "temperature_corporelle",
        "temperature_moy_c"
      ),
      description = "Température axillaire (°C)",
      source = "Clinique/OMS"
    ),

    hemoglobine_g_dl = list(
      standard = "hemoglobine_g_dl",
      synonyms = c(
        "hemoglobine_g_dl", "hemoglobin", "hb", "hgb", "hemoglobine",
        "hb_g_dl", "haemoglobin", "hemoglobin_level", "taux_hemoglobine",
        "hml34", "hc53", "hc56"
      ),
      description = "Taux d'hémoglobine (g/dL)",
      source = "MIS/DHS/OMS"
    ),

    fievre_objective = list(
      standard = "fievre_objective",
      synonyms = c(
        "fievre_objective", "objective_fever", "fever_measured",
        "fievre_mesuree", "temp_above_37_5", "documented_fever"
      ),
      description = "Fièvre objectivée (température ≥ 37.5°C)",
      source = "OMS/TES"
    ),

    poids_kg = list(
      standard = "poids_kg",
      synonyms = c(
        "poids_kg", "weight", "weight_kg", "poids", "body_weight",
        "kg", "wt", "patient_weight"
      ),
      description = "Poids corporel (kg)",
      source = "Clinique"
    ),

    taille_cm = list(
      standard = "taille_cm",
      synonyms = c(
        "taille_cm", "height", "height_cm", "taille", "body_height",
        "stature", "ht_cm"
      ),
      description = "Taille (cm)",
      source = "Clinique"
    ),

    imc = list(
      standard = "imc",
      synonyms = c(
        "imc", "bmi", "body_mass_index", "indice_masse_corporelle",
        "bmi_value"
      ),
      description = "Indice de masse corporelle (kg/m²)",
      source = "Clinique"
    ),

    # Symptômes binaires
    cephalee = list(
      standard = "cephalee",
      synonyms = c("cephalee", "headache", "mal_tete", "cephalalgia"),
      description = "Céphalée (Oui/Non)", source = "Clinique"
    ),
    frissons = list(
      standard = "frissons",
      synonyms = c("frissons", "chills", "rigor", "rigors"),
      description = "Frissons (Oui/Non)", source = "Clinique"
    ),
    vomissements = list(
      standard = "vomissements",
      synonyms = c("vomissements", "vomiting", "vomit", "emesis"),
      description = "Vomissements (Oui/Non)", source = "Clinique"
    ),
    convulsions = list(
      standard = "convulsions",
      synonyms = c("convulsions", "seizures", "convulsion", "fits"),
      description = "Convulsions (Oui/Non)", source = "OMS sévérité"
    ),
    ictere = list(
      standard = "ictere",
      synonyms = c("ictere", "jaundice", "icterus", "jaunisse"),
      description = "Ictère (Oui/Non)", source = "OMS sévérité"
    ),
    splenomegalie_clinique = list(
      standard = "splenomegalie_clinique",
      synonyms = c("splenomegalie_clinique", "splenomegaly", "splenomegalie"),
      description = "Splénomégalie clinique (Oui/Non)", source = "Clinique"
    ),
    anemie_clinique = list(
      standard = "anemie_clinique",
      synonyms = c("anemie_clinique", "clinical_anemia", "anemie", "anemia"),
      description = "Anémie clinique (Oui/Non)", source = "Clinique"
    ),
    detresse_respiratoire = list(
      standard = "detresse_respiratoire",
      synonyms = c("detresse_respiratoire", "respiratory_distress", "dyspnea",
                    "detresse_resp"),
      description = "Détresse respiratoire (Oui/Non)", source = "OMS sévérité"
    ),

    # =========================================================================
    # 8. BIOLOGIE
    # =========================================================================

    hematocrite_pct = list(
      standard = "hematocrite_pct",
      synonyms = c("hematocrite_pct", "hematocrit", "hct", "hematocrite",
                    "packed_cell_volume"),
      description = "Hématocrite (%)", source = "Biologie"
    ),
    plaquettes = list(
      standard = "plaquettes",
      synonyms = c("plaquettes_10e9_l", "plaquettes", "platelets",
                    "platelet_count", "plt"),
      description = "Plaquettes (10⁹/L)", source = "Biologie"
    ),
    creatinine = list(
      standard = "creatinine",
      synonyms = c("creatinine_umol_l", "creatinine", "creat",
                    "serum_creatinine"),
      description = "Créatinine (µmol/L)", source = "Biologie"
    ),
    glycemie = list(
      standard = "glycemie",
      synonyms = c("glycemie_mmol_l", "glycemie", "glucose",
                    "blood_glucose", "glycemia", "blood_sugar"),
      description = "Glycémie (mmol/L)", source = "Biologie"
    ),
    crp = list(
      standard = "crp",
      synonyms = c("crp_mg_l", "crp", "c_reactive_protein", "proteine_c_reactive"),
      description = "CRP (mg/L)", source = "Biologie"
    ),

    # =========================================================================
    # 9. ESSAI CLINIQUE / TES
    # =========================================================================

    protocol_id = list(
      standard = "protocol_id",
      synonyms = c("protocol_id", "protocole", "protocol_number", "study_id",
                    "trial_id", "etude_id"),
      description = "Identifiant du protocole d'étude", source = "TES"
    ),

    site_id = list(
      standard = "site_id",
      synonyms = c("site_id", "study_site", "site_etude", "site", "centre",
                    "centre_id", "study_center"),
      description = "Identifiant du site d'étude", source = "TES"
    ),

    subject_id = list(
      standard = "subject_id",
      synonyms = c("subject_id", "sujet", "patient_no", "subject_number",
                    "enrollment_id", "subject_code"),
      description = "Identifiant du sujet dans l'étude", source = "TES"
    ),

    bras_etude = list(
      standard = "bras_etude",
      synonyms = c("bras_etude", "study_arm", "treatment_arm", "arm",
                    "bras_traitement", "group", "study_group",
                    "intervention_group", "bras"),
      description = "Bras d'étude / randomisation",
      source = "TES"
    ),

    date_inclusion = list(
      standard = "date_inclusion",
      synonyms = c(
        "date_inclusion", "enrollment_date", "date_enrollment",
        "date_enrolement", "inclusion_date", "date_recrutement",
        "screening_date", "date_screening"
      ),
      description = "Date d'inclusion dans l'étude",
      source = "TES"
    ),

    date_visite_1 = list(
      standard = "date_visite_1",
      synonyms = c("date_visite_1", "visit1_date", "j0_date", "baseline_date",
                    "date_j0", "date_baseline"),
      description = "Date de la visite 1 (J0)", source = "TES"
    ),

    date_visite_2 = list(
      standard = "date_visite_2",
      synonyms = c("date_visite_2", "visit2_date", "j28_date", "followup_date",
                    "date_j28", "date_followup"),
      description = "Date de la visite 2 (suivi)", source = "TES"
    ),

    statut_suivi = list(
      standard = "statut_suivi",
      synonyms = c("statut_suivi", "follow_up_status", "followup_status",
                    "status", "participant_status", "suivi_statut",
                    "lost_to_followup"),
      description = "Statut de suivi (Complété / Perdu de vue / Retiré)",
      source = "TES"
    ),

    # =========================================================================
    # 10. TRAITEMENT & ÉVOLUTION
    # =========================================================================

    traitement_recu = list(
      standard = "traitement_recu",
      synonyms = c(
        "traitement_recu", "treatment", "treatment_received", "medication",
        "drug", "antimalarial", "antipaludeen", "drug_received",
        "traitement_antipaludique", "medicament", "traitement"
      ),
      description = "Traitement antipaludique reçu",
      source = "TES/OMS"
    ),

    voie_administration = list(
      standard = "voie_administration",
      synonyms = c("voie_administration", "route", "administration_route",
                    "oral_iv", "voie", "route_of_administration"),
      description = "Voie d'administration (orale / IV)", source = "TES"
    ),

    evolution_clinique = list(
      standard = "evolution_clinique",
      synonyms = c(
        "evolution_clinique", "clinical_outcome", "outcome", "evolution",
        "patient_outcome", "resultat_clinique", "issue", "devenir"
      ),
      description = "Évolution clinique (Guérison / Amélioration / Aggravation / Décès)",
      source = "TES/OMS"
    ),

    guerison_parasitologique_j28 = list(
      standard = "guerison_parasitologique_j28",
      synonyms = c(
        "guerison_parasitologique_j28", "parasitological_cure_d28",
        "cure_day28", "clearance_d28", "guerison_j28",
        "adequate_clinical_parasitological_response", "acpr",
        "reponse_clinique_parasitologique_adequate"
      ),
      description = "Guérison parasitologique à J28 (ACPR)",
      source = "TES/OMS"
    ),

    hospitalisation_paludisme = list(
      standard = "hospitalisation_paludisme",
      synonyms = c(
        "hospitalisation_paludisme", "hospitalized", "admitted",
        "hospitalise", "admission", "inpatient", "hospitalisation"
      ),
      description = "Hospitalisation pour paludisme (Oui/Non)",
      source = "DHIS2/OMS"
    ),

    hospitalisation_duree_jours = list(
      standard = "hospitalisation_duree_jours",
      synonyms = c(
        "hospitalisation_duree_jours", "length_of_stay", "los",
        "duree_hospitalisation", "hospital_days", "stay_days",
        "duree_sejour"
      ),
      description = "Durée d'hospitalisation (jours)", source = "Clinique"
    ),

    # =========================================================================
    # 11. ENTOMOLOGIE
    # =========================================================================

    indice_entomologique_inoculation = list(
      standard = "indice_entomologique_inoculation",
      synonyms = c(
        "indice_entomologique_inoculation", "eir",
        "entomological_inoculation_rate", "taux_inoculation"
      ),
      description = "Taux d'inoculation entomologique (EIR)", source = "Entomologie"
    ),

    densite_vecteur_anopheles_nuit = list(
      standard = "densite_vecteur_anopheles_nuit",
      synonyms = c(
        "densite_vecteur_anopheles_nuit", "vector_density",
        "anopheles_density", "biting_rate", "human_biting_rate",
        "densite_anopheles"
      ),
      description = "Densité de piqûres d'anophèles / nuit", source = "Entomologie"
    ),

    espece_vecteur_dominant = list(
      standard = "espece_vecteur_dominant",
      synonyms = c(
        "espece_vecteur_dominant", "dominant_vector", "vector_species",
        "anopheles_species", "espece_anophele"
      ),
      description = "Espèce vectrice dominante", source = "Entomologie"
    ),

    # =========================================================================
    # 12. COMORBIDITÉS
    # =========================================================================

    vih_statut = list(
      standard = "vih_statut",
      synonyms = c("vih_statut", "hiv_status", "vih", "hiv", "hiv_positive"),
      description = "Statut VIH", source = "Clinique"
    ),

    drepanocytose_trait = list(
      standard = "drepanocytose_trait",
      synonyms = c("drepanocytose_trait", "sickle_cell", "drepanocytose",
                    "scd_trait", "hb_genotype"),
      description = "Trait drépanocytaire", source = "Clinique"
    ),

    malnutrition_protocolaire = list(
      standard = "malnutrition_protocolaire",
      synonyms = c("malnutrition_protocolaire", "malnutrition", "nutrition_status",
                    "sam", "mam", "acute_malnutrition"),
      description = "Statut nutritionnel protocolaire", source = "Clinique"
    ),

    # =========================================================================
    # 13. QUALITÉ DES DONNÉES
    # =========================================================================

    source_donnees = list(
      standard = "source_donnees",
      synonyms = c("source_donnees", "data_source", "source", "origin"),
      description = "Source des données", source = "Qualité"
    ),

    double_saisie_validee = list(
      standard = "double_saisie_validee",
      synonyms = c("double_saisie_validee", "double_entry", "verified",
                    "data_validated"),
      description = "Double saisie validée (Oui/Non)", source = "Qualité"
    ),

    # =========================================================================
    # 14. INDICATEURS AGRÉGÉS DHIS2 (variables calculées)
    # =========================================================================

    cas_confirmes = list(
      standard = "cas_confirmes",
      synonyms = c(
        "confirmed_malaria_cases", "mal_confirmed_cases", "cas_confirmes",
        "cas_paludisme_confirmes", "confirmed_cases", "cas_conf",
        "total_confirmed", "MAL - Confirmed malaria cases",
        "confirmed", "cas", "cases", "cas_positifs", "conf_case"
      ),
      description = "Nombre de cas de paludisme confirmés",
      source = "DHIS2"
    ),

    cas_testes = list(
      standard = "cas_testes",
      synonyms = c(
        "tested_cases", "cases_tested", "cas_testes", "total_tested",
        "tests_realises", "tested", "tests", "cas_examines", "cas_suspects",
        "suspected_cases", "total_tests", "nb_tests", "nb_teste",
        "MAL - Suspected malaria cases tested"
      ),
      description = "Nombre de cas suspects testés",
      source = "DHIS2"
    ),

    deces = list(
      standard = "deces",
      synonyms = c(
        "deces", "deaths", "malaria_deaths", "nombre_deces",
        "death_count", "deceased", "nb_deces", "mortality",
        "MAL - Malaria deaths"
      ),
      description = "Nombre de décès liés au paludisme",
      source = "DHIS2/OMS"
    ),

    tpr = list(
      standard = "tpr",
      synonyms = c(
        "tpr", "test_positivity_rate", "taux_positivite",
        "positivity_rate", "spr", "slide_positivity_rate"
      ),
      description = "Taux de positivité des tests (%)",
      source = "OMS"
    ),

    incidence_pour_1000 = list(
      standard = "incidence_pour_1000",
      synonyms = c(
        "incidence_pour_1000", "incidence", "malaria_incidence",
        "incidence_rate", "taux_incidence", "cases_per_1000",
        "incidence_per_1000"
      ),
      description = "Incidence pour 1000 habitants",
      source = "OMS"
    ),

    population_totale = list(
      standard = "population_totale",
      synonyms = c(
        "population_totale", "population", "pop", "total_population",
        "pop_totale", "population_total", "catchment_population"
      ),
      description = "Population totale",
      source = "DHIS2"
    ),

    # Dates génériques
    date = list(
      standard = "date",
      synonyms = c(
        "date", "dates", "date_report", "report_date", "date_rapport",
        "date_notification", "period", "periode", "date_visite", "visit_date",
        "date_consultation", "date_admission", "date_inclusion",
        "date_surveillance", "date_saisie"
      ),
      description = "Date de l'événement", source = "DHIS2/OMS"
    ),

    # =========================================================================
    # 15. GESTION D'ESSAI CLINIQUE (Trial Management)
    # =========================================================================

    version_protocole = list(
      standard = "version_protocole",
      synonyms = c("version_protocole", "protocol_version", "version_protocol",
                    "protocole_version", "pv", "protocol_ver"),
      description = "Version du protocole d'étude", source = "TES"
    ),
    randomisation_id = list(
      standard = "randomisation_id",
      synonyms = c("randomisation_id", "randomization_id", "rand_id",
                    "subject_rand_id", "id_randomisation", "randomization_number"),
      description = "Identifiant de randomisation du sujet", source = "TES"
    ),
    strate_randomisation = list(
      standard = "strate_randomisation",
      synonyms = c("strate_randomisation", "stratification_factor",
                    "strate", "strata", "randomization_strata",
                    "facteur_stratification"),
      description = "Facteur de stratification à la randomisation", source = "TES"
    ),
    moniteur_visite_code = list(
      standard = "moniteur_visite_code",
      synonyms = c("moniteur_visite_code", "cra_code", "monitor_code",
                    "cra", "clinical_research_associate"),
      description = "Code de l'attaché de recherche clinique (CRA)", source = "TES"
    ),
    nom_enqueteur_code = list(
      standard = "nom_enqueteur_code",
      synonyms = c("nom_enqueteur_code", "investigator_code", "enqueteur",
                    "investigator", "pi_code", "code_enqueteur"),
      description = "Code de l'investigateur", source = "TES"
    ),
    superviseur_code = list(
      standard = "superviseur_code",
      synonyms = c("superviseur_code", "supervisor_code", "superviseur",
                    "supervisor", "code_superviseur"),
      description = "Code du superviseur", source = "TES"
    ),

    # =========================================================================
    # 16. ÉTHIQUE & RÉGLEMENTAIRE (Ethics & Regulatory)
    # =========================================================================

    consentement_eclaire = list(
      standard = "consentement_eclaire",
      synonyms = c("consentement_eclaire", "informed_consent", "consent",
                    "consentement", "icf", "icf_signed", "consent_date"),
      description = "Consentement éclairé obtenu", source = "TES/Éthique"
    ),
    comite_ethique_ref = list(
      standard = "comite_ethique_ref",
      synonyms = c("comite_ethique_ref", "irb_reference", "irb_ref",
                    "ethics_committee", "comite_ethique", "irb_number",
                    "ethics_ref"),
      description = "Référence du comité d'éthique (IRB)", source = "TES/Éthique"
    ),
    declaration_helsinki = list(
      standard = "declaration_helsinki",
      synonyms = c("declaration_helsinki", "helsinki_compliance", "helsinki",
                    "declaration_of_helsinki"),
      description = "Conformité à la Déclaration d'Helsinki", source = "TES/Éthique"
    ),
    autorisation_ministerielle = list(
      standard = "autorisation_ministerielle",
      synonyms = c("autorisation_ministerielle", "moh_authorization",
                    "ministry_auth", "autorisation_moh", "moh_approval",
                    "autorisation_ministere"),
      description = "Autorisation du Ministère de la Santé", source = "TES/Éthique"
    ),

    # =========================================================================
    # 17. DÉMOGRAPHIE — COMPLÉMENTS
    # =========================================================================

    date_naissance = list(
      standard = "date_naissance",
      synonyms = c("date_naissance", "birth_date", "dob", "date_of_birth",
                    "naissance", "birthdate", "ddn"),
      description = "Date de naissance", source = "MIS/DHS/TES"
    ),
    statut_matrimonial = list(
      standard = "statut_matrimonial",
      synonyms = c("statut_matrimonial", "marital_status", "marriage_status",
                    "matrimonial", "etat_civil", "v501", "married",
                    "statut_marital"),
      description = "Statut matrimonial", source = "MIS/DHS"
    ),
    profession = list(
      standard = "profession",
      synonyms = c("profession", "occupation", "emploi", "job", "work",
                    "activite_professionnelle", "v717", "metier"),
      description = "Profession / occupation", source = "MIS/DHS"
    ),
    acces_electricite = list(
      standard = "acces_electricite",
      synonyms = c("acces_electricite", "electricity_access", "electricite",
                    "electricity", "hv206", "has_electricity"),
      description = "Accès à l'électricité", source = "MIS/DHS"
    ),
    type_combustible_cuisine = list(
      standard = "type_combustible_cuisine",
      synonyms = c("type_combustible_cuisine", "cooking_fuel", "combustible",
                    "hv226", "fuel_type", "type_combustible"),
      description = "Type de combustible de cuisine", source = "MIS/DHS"
    ),
    temps_trajet_csi_min = list(
      standard = "temps_trajet_csi_min",
      synonyms = c("temps_trajet_csi_min", "travel_time_clinic",
                    "travel_time", "temps_trajet", "time_to_facility",
                    "temps_acces_csi"),
      description = "Temps de trajet au centre de santé (minutes)", source = "MIS/DHS"
    ),

    # =========================================================================
    # 18. SIGNES VITAUX COMPLÉMENTAIRES (VS)
    # =========================================================================

    frequence_cardiaque_bpm = list(
      standard = "frequence_cardiaque_bpm",
      synonyms = c("frequence_cardiaque_bpm", "heart_rate", "hr", "pulse",
                    "bpm", "pouls", "frequence_cardiaque", "fc"),
      description = "Fréquence cardiaque (bpm)", source = "Clinique"
    ),
    tension_arterielle_sys = list(
      standard = "tension_arterielle_sys",
      synonyms = c("tension_arterielle_sys", "systolic_bp", "sbp",
                    "ta_sys", "systolic", "tension_systolique",
                    "pression_arterielle_systolique",
                    "tension_arterielle_sys_mmhg"),
      description = "Pression artérielle systolique (mmHg)", source = "Clinique"
    ),
    tension_arterielle_dia = list(
      standard = "tension_arterielle_dia",
      synonyms = c("tension_arterielle_dia", "diastolic_bp", "dbp",
                    "ta_dia", "diastolic", "tension_diastolique",
                    "pression_arterielle_diastolique",
                    "tension_arterielle_dia_mmhg"),
      description = "Pression artérielle diastolique (mmHg)", source = "Clinique"
    ),
    saturation_o2_pct = list(
      standard = "saturation_o2_pct",
      synonyms = c("saturation_o2_pct", "spo2", "oxygen_saturation",
                    "o2_sat", "sao2", "saturation_oxygene", "sat_o2"),
      description = "Saturation en oxygène SpO2 (%)", source = "Clinique"
    ),
    frequence_respiratoire_rpm = list(
      standard = "frequence_respiratoire_rpm",
      synonyms = c("frequence_respiratoire_rpm", "respiratory_rate", "rr",
                    "resp_rate", "frequence_respiratoire", "fr",
                    "breathing_rate"),
      description = "Fréquence respiratoire (cycles/min)", source = "Clinique"
    ),

    # =========================================================================
    # 19. ANTHROPOMÉTRIE
    # =========================================================================

    perimetre_brachial_mm = list(
      standard = "perimetre_brachial_mm",
      synonyms = c("perimetre_brachial_mm", "muac", "mid_upper_arm",
                    "pb", "perimetre_brachial", "muac_mm",
                    "brachial_circumference"),
      description = "Périmètre brachial (MUAC, mm)", source = "Clinique/Nutrition"
    ),
    z_score_poids_taille = list(
      standard = "z_score_poids_taille",
      synonyms = c("z_score_poids_taille", "whz", "wfh_z", "whz_score",
                    "weight_for_height_z", "z_score_wh", "zscore_pt"),
      description = "Z-score poids-pour-taille (WHZ)", source = "Clinique/Nutrition"
    ),

    # =========================================================================
    # 20. ÉVÉNEMENTS CLINIQUES COMPLÉMENTAIRES
    # =========================================================================

    sueurs_nocturnes = list(
      standard = "sueurs_nocturnes",
      synonyms = c("sueurs_nocturnes", "night_sweats", "sueurs",
                    "nocturnal_sweats"),
      description = "Sueurs nocturnes (Oui/Non)", source = "Clinique"
    ),
    asthenie = list(
      standard = "asthenie",
      synonyms = c("asthenie", "fatigue", "asthenia", "weakness",
                    "malaise", "lassitude"),
      description = "Asthénie / fatigue (Oui/Non)", source = "Clinique"
    ),
    alteration_conscience = list(
      standard = "alteration_conscience",
      synonyms = c("alteration_conscience", "altered_consciousness",
                    "confusion", "altered_mental_status", "ams",
                    "troubles_conscience", "glasgow"),
      description = "Altération de la conscience (Oui/Non)", source = "OMS sévérité"
    ),
    diarrhee = list(
      standard = "diarrhee",
      synonyms = c("diarrhee", "diarrhea", "diarrhoea", "loose_stools"),
      description = "Diarrhée (Oui/Non)", source = "Clinique"
    ),
    douleurs_articulaires = list(
      standard = "douleurs_articulaires",
      synonyms = c("douleurs_articulaires", "arthralgia", "joint_pain",
                    "arthralgies", "douleur_articulaire"),
      description = "Douleurs articulaires / arthralgies (Oui/Non)", source = "Clinique"
    ),

    # =========================================================================
    # 21. ANTÉCÉDENTS MÉDICAUX (Medical History)
    # =========================================================================

    tuberculose = list(
      standard = "tuberculose",
      synonyms = c("tuberculose", "tb", "tuberculosis", "tb_history",
                    "antecedent_tb"),
      description = "Antécédent de tuberculose", source = "Clinique"
    ),
    diabete = list(
      standard = "diabete",
      synonyms = c("diabete", "diabetes", "diabetic", "dm", "type2_dm",
                    "diabete_type2"),
      description = "Diabète", source = "Clinique"
    ),
    hypertension = list(
      standard = "hypertension",
      synonyms = c("hypertension", "hta", "high_blood_pressure",
                    "hypertensive", "htn"),
      description = "Hypertension artérielle", source = "Clinique"
    ),
    vaccination_complete = list(
      standard = "vaccination_complete",
      synonyms = c("vaccination_complete", "immunization_status",
                    "vaccination", "fully_immunized", "vaccin_complet",
                    "statut_vaccinal"),
      description = "Statut vaccinal complet", source = "Clinique"
    ),

    # =========================================================================
    # 22. BIOLOGIE COMPLÉMENTAIRE (Laboratory — LB)
    # =========================================================================

    parasitemie_log10 = list(
      standard = "parasitemie_log10",
      synonyms = c("parasitemie_log10", "parasite_density_log",
                    "log_parasitemia", "log10_parasitemia", "pd_log10"),
      description = "Densité parasitaire (log10)", source = "Biologie/TES"
    ),
    indice_parasitaire = list(
      standard = "indice_parasitaire",
      synonyms = c("indice_parasitaire", "parasite_index", "pi",
                    "parasitemia_index"),
      description = "Indice parasitaire", source = "Biologie"
    ),
    globules_rouges = list(
      standard = "globules_rouges",
      synonyms = c("globules_rouges", "rbc", "red_blood_cells",
                    "rbc_count", "erythrocytes", "gr",
                    "globules_rouges_10e12_l"),
      description = "Numération des globules rouges", source = "Biologie"
    ),
    globules_blancs = list(
      standard = "globules_blancs",
      synonyms = c("globules_blancs", "wbc", "white_blood_cells",
                    "wbc_count", "leucocytes", "gb",
                    "globules_blancs_10e9_l"),
      description = "Numération des globules blancs", source = "Biologie"
    ),
    thrombopenie = list(
      standard = "thrombopenie",
      synonyms = c("thrombopenie", "thrombocytopenia", "low_platelets",
                    "thrombopenia"),
      description = "Thrombopénie (Oui/Non)", source = "Biologie"
    ),
    alat = list(
      standard = "alat",
      synonyms = c("alat", "alt", "sgpt", "alanine_aminotransferase",
                    "alat_ui_l", "alat_u_l"),
      description = "ALAT / ALT (UI/L)", source = "Biologie"
    ),
    asat = list(
      standard = "asat",
      synonyms = c("asat", "ast", "sgot", "aspartate_aminotransferase",
                    "asat_ui_l", "asat_u_l"),
      description = "ASAT / AST (UI/L)", source = "Biologie"
    ),
    bilirubine_totale = list(
      standard = "bilirubine_totale",
      synonyms = c("bilirubine_totale", "total_bilirubin", "bilirubin",
                    "bilirubine", "tbil", "bilirubine_totale_umol_l"),
      description = "Bilirubine totale (µmol/L)", source = "Biologie"
    ),
    uree = list(
      standard = "uree",
      synonyms = c("uree", "blood_urea", "bun", "urea",
                    "uree_mmol_l", "blood_urea_nitrogen", "uree_mmol"),
      description = "Urée sanguine (mmol/L)", source = "Biologie"
    ),
    procalcitonine = list(
      standard = "procalcitonine",
      synonyms = c("procalcitonine", "procalcitonin", "pct",
                    "procalcitonine_ng_ml", "procalcitonine_ng"),
      description = "Procalcitonine (ng/mL)", source = "Biologie"
    ),
    ferritine = list(
      standard = "ferritine",
      synonyms = c("ferritine", "ferritin", "serum_ferritin",
                    "ferritine_ng_ml", "ferritine_ng"),
      description = "Ferritine (ng/mL)", source = "Biologie"
    ),
    lacticodeshydrogenase = list(
      standard = "lacticodeshydrogenase",
      synonyms = c("lacticodeshydrogenase", "ldh", "lactate_dehydrogenase",
                    "ldh_ui_l", "lacticodeshydrogenase_u_l", "ldh_u_l"),
      description = "Lacticodéshydrogénase / LDH (UI/L)", source = "Biologie"
    ),
    proteinurie = list(
      standard = "proteinurie",
      synonyms = c("proteinurie", "proteinuria", "urine_protein",
                    "protein_urine", "proteinurie_bandelette"),
      description = "Protéinurie", source = "Biologie"
    ),
    hypoglycemie = list(
      standard = "hypoglycemie",
      synonyms = c("hypoglycemie", "hypoglycemia", "low_blood_sugar",
                    "blood_glucose_status"),
      description = "Hypoglycémie (Oui/Non)", source = "Biologie/OMS sévérité"
    ),

    # =========================================================================
    # 23. SANTÉ REPRODUCTIVE (Reproductive Health)
    # =========================================================================

    test_grossesse_urine = list(
      standard = "test_grossesse_urine",
      synonyms = c("test_grossesse_urine", "pregnancy_test", "upt",
                    "urine_pregnancy_test", "test_grossesse",
                    "test_grossesse_urines"),
      description = "Test de grossesse urinaire", source = "TES/Clinique"
    ),
    trimestre_grossesse = list(
      standard = "trimestre_grossesse",
      synonyms = c("trimestre_grossesse", "gestational_age", "trimester",
                    "trimestre", "age_gestationnel", "pregnancy_trimester"),
      description = "Trimestre de grossesse / âge gestationnel", source = "TES/Clinique"
    ),
    parite = list(
      standard = "parite",
      synonyms = c("parite", "parity", "nb_accouchements", "gravidity",
                    "parite_gravidite", "para", "parité"),
      description = "Parité (nombre d'accouchements)", source = "MIS/DHS/Clinique"
    ),
    contraception = list(
      standard = "contraception",
      synonyms = c("contraception", "contraceptive_use", "family_planning",
                    "methode_contraceptive", "v312", "v313", "fp_method"),
      description = "Utilisation de contraception", source = "MIS/DHS"
    ),

    # =========================================================================
    # 24. INTERVENTIONS & MÉDICAMENTS (CM)
    # =========================================================================

    duree_traitement_jours = list(
      standard = "duree_traitement_jours",
      synonyms = c("duree_traitement_jours", "treatment_duration",
                    "duration_days", "duree_traitement", "tx_duration",
                    "jours_traitement"),
      description = "Durée du traitement (jours)", source = "TES"
    ),
    traitement_preventif_intermittent = list(
      standard = "traitement_preventif_intermittent",
      synonyms = c("traitement_preventif_intermittent", "ipt", "iptp",
                    "tpi", "tpig", "intermittent_preventive_treatment",
                    "sp_prophylaxis"),
      description = "Traitement préventif intermittent (TPI/TPIg)", source = "MIS/DHS/OMS"
    ),
    antipaludeen_prophylaxie = list(
      standard = "antipaludeen_prophylaxie",
      synonyms = c("antipaludeen_prophylaxie", "prophylaxis",
                    "malaria_prophylaxis", "chemoprophylaxis",
                    "prophylaxie", "chimioprophylaxie"),
      description = "Antipaludéen en prophylaxie", source = "TES/Clinique"
    ),
    antipyretique_concomitant = list(
      standard = "antipyretique_concomitant",
      synonyms = c("antipyretique_concomitant", "antipyretic",
                    "concomitant_antipyretic", "paracetamol",
                    "antipyretique", "antipyretique_admin"),
      description = "Antipyrétique concomitant", source = "TES"
    ),
    antibiotique_concomitant = list(
      standard = "antibiotique_concomitant",
      synonyms = c("antibiotique_concomitant", "concomitant_antibiotic",
                    "antibiotic", "antibiotique", "atb_concomitant"),
      description = "Antibiotique concomitant", source = "TES"
    ),
    transfusion_sanguine = list(
      standard = "transfusion_sanguine",
      synonyms = c("transfusion_sanguine", "blood_transfusion",
                    "transfusion", "packed_rbc", "transfuse"),
      description = "Transfusion sanguine (Oui/Non)", source = "Clinique/OMS sévérité"
    ),

    # =========================================================================
    # 25. VARIABLES COMPLÉMENTAIRES (détectées dans le jeu de données)
    # =========================================================================

    profession_chef = list(
      standard = "profession_chef",
      synonyms = c("profession_chef", "head_occupation",
                    "occupation_chef_menage", "chef_profession"),
      description = "Profession du chef de ménage", source = "MIS/DHS"
    ),
    presence_latrines = list(
      standard = "presence_latrines",
      synonyms = c("presence_latrines", "latrine", "latrines",
                    "toilet_facility", "hv205", "sanitation"),
      description = "Présence de latrines / assainissement", source = "MIS/DHS"
    ),
    delai_suivi_jours = list(
      standard = "delai_suivi_jours",
      synonyms = c("delai_suivi_jours", "followup_days", "follow_up_days",
                    "delai_suivi", "days_followup"),
      description = "Délai de suivi (jours)", source = "TES"
    ),
    vgm_fl = list(
      standard = "vgm_fl",
      synonyms = c("vgm_fl", "mcv", "mean_corpuscular_volume", "vgm",
                    "mcv_fl"),
      description = "Volume globulaire moyen (fL)", source = "Biologie"
    ),
    tcmh_pg = list(
      standard = "tcmh_pg",
      synonyms = c("tcmh_pg", "mch", "mean_corpuscular_hemoglobin",
                    "tcmh", "mch_pg"),
      description = "Teneur corpusculaire moyenne en hémoglobine (pg)", source = "Biologie"
    ),
    reticulocytes_pct = list(
      standard = "reticulocytes_pct",
      synonyms = c("reticulocytes_pct", "reticulocytes", "retic",
                    "reticulocyte_count", "retic_pct"),
      description = "Réticulocytes (%)", source = "Biologie"
    ),
    age_moustiquaire_mois = list(
      standard = "age_moustiquaire_mois",
      synonyms = c("age_moustiquaire_mois", "net_age_months", "net_age",
                    "age_moustiquaire", "mosquito_net_age"),
      description = "Âge de la moustiquaire (mois)", source = "MIS/DHS"
    ),
    date_saisie = list(
      standard = "date_saisie",
      synonyms = c("date_saisie", "data_entry_date", "entry_date",
                    "date_entry", "date_encodage"),
      description = "Date de saisie des données", source = "Qualité"
    )
  )
}


# =============================================================================
# FONCTIONS DE RECONNAISSANCE ET NORMALISATION
# =============================================================================

#' Normalise les noms de colonnes selon le dictionnaire
#' @param df Dataframe avec les colonnes à normaliser
#' @return Dataframe avec les noms de colonnes standardisés
#' @export
normaliser_noms_colonnes <- function(df) {
  dict <- get_malaria_data_dictionary()

  # Mapping inverse (synonyme nettoyé -> standard)
  mapping <- list()
  for (var_name in names(dict)) {
    var_info <- dict[[var_name]]
    for (syn in var_info$synonyms) {
      mapping[[nettoyer_nom_colonne(syn)]] <- var_info$standard
    }
  }

  new_names <- names(df)
  for (i in seq_along(new_names)) {
    col_clean <- nettoyer_nom_colonne(new_names[i])
    if (col_clean %in% names(mapping)) {
      new_names[i] <- mapping[[col_clean]]
    }
  }

  names(df) <- make.unique(new_names, sep = "_")
  df
}


#' Nettoie un nom de colonne pour la comparaison
#' @param nom Nom de colonne à nettoyer
#' @return Nom nettoyé
#' @export
nettoyer_nom_colonne <- function(nom) {
  nom |>
    tolower() |>
    stringr::str_replace_all("[[:space:]]+", "_") |>
    stringr::str_replace_all("[[:punct:]]", "_") |>
    stringr::str_replace_all("_+", "_") |>
    stringr::str_replace_all("^_+|_+$", "") |>
    iconv(to = "ASCII//TRANSLIT")
}


#' Détecte automatiquement le type de données importées
#' @param df Dataframe importé
#' @return Liste avec les informations détectées
#' @export
detecter_type_donnees <- function(df) {
  noms <- tolower(names(df))
  noms_clean <- vapply(noms, nettoyer_nom_colonne, character(1))

  # Détection par mots-clés présents (noms nettoyés : accents, espaces,
  # ponctuation et casse neutralisés).
  has <- function(pat) any(stringr::str_detect(noms_clean, pat))

  type <- if (has("protocol_id|bras_etude|randomisation|guerison_parasitologique")) {
    "essai_clinique_tes"
  } else if (has("cluster_id|menage_id|poids_menage|poids_individu")) {
    "enquete_mis_dhs"
  } else if (has("hml|moustiquaire|mosquito_net|itn|llin")) {
    "mii"
  } else if (has("h37|ipt|tpig|fansidar")) {
    "tpig"
  } else if (has("cas_confirmes|confirmed.*malaria|confirmed_cases|^confirmed$")) {
    "cas_paludisme"
  } else if (has("rain|precip|humid|ndvi|temp.*min|temp.*max")) {
    "climat"
  } else if (has("parasit|densite_parasitaire|goutte_epaisse|espece_plasmodium")) {
    "parasitologie"
  } else if (has("evolution_clinique|traitement_recu|hospitalisation")) {
    "clinique"
  } else {
    "inconnu"
  }

  # Compter les colonnes reconnues via le dictionnaire
  dict <- get_malaria_data_dictionary()
  all_synonyms <- unlist(lapply(dict, function(x) {
    nettoyer_nom_colonne(x$synonyms)
  }))

  reconnus <- noms_clean %in% all_synonyms
  colonnes_reconnues <- names(df)[reconnus]
  colonnes_inconnues <- names(df)[!reconnus]

  list(
    type_detecte        = type,
    n_colonnes          = ncol(df),
    n_reconnues         = sum(reconnus),
    n_inconnues         = sum(!reconnus),
    colonnes_reconnues  = colonnes_reconnues,
    colonnes_inconnues  = colonnes_inconnues,
    taux_reconnaissance = round(sum(reconnus) / ncol(df) * 100, 1)
  )
}


#' Génère un rapport de mapping des colonnes
#' @param df_original Dataframe original
#' @param df_normalise Dataframe normalisé
#' @return Dataframe de rapport
#' @export
generer_rapport_mapping <- function(df_original, df_normalise) {
  noms_orig <- names(df_original)
  noms_norm <- names(df_normalise)
  dict <- get_malaria_data_dictionary()

  data.frame(
    colonne_originale    = noms_orig,
    colonne_standardisee = noms_norm,
    a_ete_reconnue = noms_orig != noms_norm |
      noms_norm %in% sapply(dict, function(x) x$standard),
    description = sapply(noms_norm, function(nom) {
      for (v in dict) if (v$standard == nom) return(v$description)
      NA_character_
    }),
    source = sapply(noms_norm, function(nom) {
      for (v in dict) if (v$standard == nom) return(v$source)
      NA_character_
    }),
    stringsAsFactors = FALSE
  )
}
