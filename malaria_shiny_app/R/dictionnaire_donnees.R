# =============================================================================
# R/dictionnaire_donnees.R
# Dictionnaire de synonymes de colonnes + normalisation des valeurs
# catégorielles courantes (FR / EN / codes DHIS2-PNLP).
#
# Utilisé par :
#   - harmoniser_colonnes()   (utils_data_adapter.R) : renommage à l'import
#   - normaliser_valeurs_categorielles() : valeurs canoniques
#   - evaluer_compatibilite() (compatibilite_module.R) : rapport de modules
# =============================================================================

# Groupe d'alias → nom canonique
.groupe <- function(canonique, ...) {
  aliases <- c(...)
  setNames(rep(canonique, length(aliases)), aliases)
}

# ── 1. Synonymes de COLONNES → nom canonique de l'application ───────────────
DICO_SYNONYMES <- c(
  # ── Dates ──
  .groupe("date", "date", "dates", "periode", "mois", "month",
          "month_period", "date_consultation", "date_visite",
          "visit_date", "date_report", "report_date",
          "date_surveillance", "semaine", "week", "epi_week",
          "date_inclusion", "enrollment_date", "date_enrolement",
          "inclusion_date"),

  # ── Géographie ──
  .groupe("district_nom", "district", "district_name", "nom_district",
          "district_sanitaire", "health_district", "dist",
          "zone_sanitaire", "aire_sanitaire"),
  .groupe("region_nom", "region", "region_name", "nom_region",
          "province", "state", "zone"),
  .groupe("latitude", "lat", "latitude_gps", "lat_dd", "y_lat"),
  .groupe("longitude", "lon", "lng", "long", "longitude_gps",
          "lon_dd", "x_lon"),
  .groupe("population_totale", "pop", "population", "pop_total",
          "total_population", "habitants", "taille_population"),

  # ── Indicateurs agrégés (routine / DHIS2 / PNLP) ──
  .groupe("cas_confirmes", "confirmed_cases", "cases_confirmed", "cas",
          "cas_positifs", "cas_paludisme", "cases", "conf_case",
          "confirmed", "cas_positif"),
  .groupe("cas_testes", "tested", "tests", "cases_tested",
          "tests_performed", "cas_suspects", "suspected_cases",
          "cas_examines", "tested_cases", "consultations_palu"),
  .groupe("deces", "death", "deaths", "deces_paludisme", "deces_palu",
          "mortality", "deaths_malaria", "lctm"),
  .groupe("guerisons", "recoveries", "gueris", "guerisons_palu",
          "cured", "recovered"),
  .groupe("cas_hospitalises", "inpatient", "hospitalisations",
          "hospitalized_cases", "hospitalisation"),
  .groupe("tpr", "positivity_rate", "test_positivity_rate",
          "tx_positivite", "taux_positivite", "slide_positivity",
          "spr", "positivite"),
  .groupe("incidence_pour_1000", "incidence", "incidence_per_1000",
          "incidence_1000", "taux_incidence", "incid"),

  # ── Données individuelles (essais / enquêtes) ──
  .groupe("subject_id", "subject", "subjectid", "patient_id", "pid",
          "id_patient", "participant", "participant_id", "study_id",
          "id_sujet", "code_patient"),
  .groupe("age", "age_years", "age_ans", "age_yrs", "ages"),
  .groupe("sexe", "sex", "gender", "genre", "sexe_patient"),
  .groupe("test_TDR", "rdt", "malaria_rdt", "test_rapide",
          "tdr_paludisme", "malaria_test", "resultat_tdr", "rdt_result"),
  .groupe("goutte_epaisse", "thick_smear", "goutte_epaisse_resultat",
          "smear", "ge_resultat"),
  .groupe("espece_plasmodium", "plasmodium", "parasite_species",
          "espece", "specie", "pf_status"),
  .groupe("densite_parasitaire_ul", "parasite_density",
          "densite_parasitaire", "parasitemia", "parasitaemia"),
  .groupe("temperature_axillaire_c", "temp", "temperature",
          "body_temperature", "fever_temp"),
  .groupe("hemoglobine_g_dl", "hb", "hemoglobin", "haemoglobin",
          "hemo", "hb_g_dl"),
  .groupe("poids_kg", "weight", "poids_patient", "wt"),
  .groupe("taille_cm", "height", "taille_patient", "ht_cm"),
  .groupe("bras_etude", "arm", "treatment_arm", "bras", "study_arm",
          "groupe_traitement"),
  .groupe("evolution_clinique", "outcome", "issue",
          "resultat_clinique", "evolution"),
  .groupe("delai_suivi_jours", "follow_up_days", "days_followup",
          "duree_suivi"),
  .groupe("statut_suivi", "followup_status", "statut",
          "suivi_statut", "status_followup"),
  .groupe("utilisation_MII", "itn_use", "mii", "bednet",
          "moustiquaire", "used_itn", "mild_usage"),
  .groupe("pulverisation_IRS", "irs", "spray", "pulverisation",
          "indoor_spraying"),
  .groupe("grossesse", "pregnant", "grossesse_statut", "pregnancy")
)

# ── 2. Normalisation des VALEURS catégorielles ──────────────────────────────
DICO_VALEURS <- list(
  sexe = c(
    .groupe("M", "m", "male", "homme", "h", "masculin", "masculine", "1",
            "garcon", "boy"),
    .groupe("F", "f", "female", "femme", "feminin", "feminine", "2",
            "fille", "girl")
  ),
  test_TDR = c(
    .groupe("Positif", "positive", "positif", "pos", "+", "p", "1",
            "oui", "detected"),
    .groupe("Négatif", "negative", "negatif", "neg", "-", "n", "0",
            "non", "not_detected")
  ),
  goutte_epaisse = c(
    .groupe("Positif", "positive", "positif", "pos", "+", "p"),
    .groupe("Négatif", "negative", "negatif", "neg", "-", "n")
  ),
  oui_non = c(
    .groupe("Oui", "yes", "oui", "y", "o", "1", "true", "used",
            "utilise", "done"),
    .groupe("Non", "no", "non", "n", "0", "false", "not_used",
            "pas_utilise", "none")
  ),
  evolution_clinique = c(
    .groupe("Guérison", "cured", "gueri", "guerison", "recovered",
            "healed", "favorable"),
    .groupe("Décès", "death", "deces", "died", "deceased"),
    .groupe("Abandon", "lost", "lost_to_followup", "abandon",
            "defaulted"),
    .groupe("Échec", "failure", "echec", "failed", "treatment_failure")
  )
)

# Colonnes à normaliser + table applicable
COLONNES_NORMALISATION <- c(
  "sexe" = "sexe", "test_TDR" = "test_TDR",
  "goutte_epaisse" = "goutte_epaisse",
  "utilisation_MII" = "oui_non", "pulverisation_IRS" = "oui_non",
  "grossesse" = "oui_non", "hospitalisation_paludisme" = "oui_non",
  "evolution_clinique" = "evolution_clinique",
  "guerison_parasitologique_j28" = "oui_non"
)

# ── Helpers ──────────────────────────────────────────────────────────────────
.sans_accents <- function(x) {
  x <- tolower(trimws(x))
  x <- iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT", sub = "")
  x <- gsub("[^a-z0-9_]", "_", x)
  x <- gsub("_+", "_", x)
  x <- gsub("^_|_$", "", x)
  x
}

#' Renomme les colonnes d'un data frame selon le dictionnaire de synonymes
#'
#' Insensible à la casse, aux accents et aux séparateurs. Ne renomme que les
#' colonnes non déjà canoniques.
#' @param df Data frame brut
#' @return Data frame avec des noms de colonnes canoniques lorsque reconnus
#' @export
harmoniser_noms_colonnes <- function(df) {
  if (is.null(df) || ncol(df) == 0) return(df)
  nms <- names(df)
  cles <- .sans_accents(nms)
  # lookup : clé normalisée (alias) → nom canonique ; on écarte les clés
  # vides/NA et on ajoute les canoniques comme alias d'eux-mêmes (gestion
  # des différences de casse : SEXE → sexe).
  dico_norm <- setNames(unname(DICO_SYNONYMES), .sans_accents(names(DICO_SYNONYMES)))
  dico_norm <- dico_norm[!is.na(names(dico_norm)) & names(dico_norm) != ""]
  canoniques <- unique(unname(DICO_SYNONYMES))
  dico_norm[canoniques[!canoniques %in% names(dico_norm)]] <- canoniques[
    !canoniques %in% names(dico_norm)]
  for (i in seq_along(nms)) {
    idx <- match(cles[i], names(dico_norm))
    if (is.na(idx)) next
    canon <- unname(dico_norm[idx])
    if (!is.null(canon) && !canon %in% nms) {
      names(df)[i] <- canon
    }
  }
  df
}

#' Normalise les valeurs catégorielles connues (sexe, TDR, oui/non...)
#'
#' @param df Data frame (idéalement déjà harmonisé en noms canoniques)
#' @return Data frame avec valeurs catégorielles canoniques
#' @export
normaliser_valeurs_categorielles <- function(df) {
  if (is.null(df) || nrow(df) == 0) return(df)
  for (col in names(COLONNES_NORMALISATION)) {
    if (!col %in% names(df)) next
    table <- DICO_VALEURS[[COLONNES_NORMALISATION[[col]]]]
    if (is.null(table)) next
    vec <- df[[col]]
    if (!is.character(vec) && !is.factor(vec)) next
    cles <- .sans_accents(as.character(vec))
    trad <- unname(table[cles])
    df[[col]] <- ifelse(is.na(vec) | vec == "", as.character(vec),
                        ifelse(is.na(trad), as.character(vec), trad))
  }
  df
}
