# =============================================================================
# R/utils_data_adapter.R
# Couche d'adaptation : données individuelles ↔ format agrégé
# Malaria AI Decision System
# =============================================================================

#' Détecte le niveau de données (individuel vs agrégé)
#'
#' Différent de detecter_type_donnees() dans data_dictionary.R
#' qui retourne une liste détaillée pour l'import.
#'
#' @param df Data frame à analyser
#' @return "individuel", "agrege", ou "inconnu"
#' @export
detecter_niveau_donnees <- function(df) {
  if (is.null(df) || nrow(df) == 0) return("inconnu")
  nms <- tolower(names(df))

 # Marqueurs de données individuelles (essai clinique / enquête)
  marqueurs_individuel <- c(
    "subject_id", "individu_id", "menage_id", "randomisation_id",
    "protocol_id", "bras_etude", "test_tdr", "goutte_epaisse",
    "hemoglobine_g_dl", "temperature_axillaire_c", "evolution_clinique"
  )

  # Marqueurs de données agrégées (DHIS2 / routine)
  marqueurs_agrege <- c(
    "cas_confirmes", "cas_testes", "deces", "tpr",
    "incidence_pour_1000", "population_totale"
  )

  n_individuel <- sum(marqueurs_individuel %in% nms)
  n_agrege     <- sum(marqueurs_agrege %in% nms)

  if (n_individuel >= 3) return("individuel")
  if (n_agrege >= 3)     return("agrege")
  "inconnu"
}


#' Harmonise les colonnes d'un jeu de données individuel
#'
#' Renomme et crée les colonnes manquantes pour que le data frame
#' soit compatible avec le reste de l'application.
#'
#' @param df_raw Data frame brut (individuel)
#' @return Data frame harmonisé avec colonnes standardisées
#' @export
harmoniser_colonnes <- function(df_raw) {
  if (is.null(df_raw) || nrow(df_raw) == 0) return(tibble::tibble())
  # ── Dictionnaire de synonymes (FR/EN/DHIS2) + valeurs canoniques ────────
  df <- as.data.frame(harmoniser_noms_colonnes(df_raw))
  df <- as.data.frame(normaliser_valeurs_categorielles(df))
  df <- tibble::as_tibble(df)

 # ── Renommages directs ────────────────────────────────────────────────────
  renommages <- c(
    "region"              = "region_nom",
    "district_sanitaire"  = "district_nom",
    "latitude_gps"        = "latitude",
    "longitude_gps"       = "longitude"
  )
  for (ancien in names(renommages)) {
    nouveau <- renommages[[ancien]]
    if (ancien %in% names(df) && !nouveau %in% names(df)) {
      names(df)[names(df) == ancien] <- nouveau
    }
  }

  # ── district_id : générer si absent ──────────────────────────────────────
  if (!"district_id" %in% names(df) && "district_nom" %in% names(df)) {
    df$district_id <- paste0("DIST_", as.integer(factor(df$district_nom)))
  }

  # ── Stabiliser region_nom par district (mode = plus fréquent) ────────────
  if (all(c("district_nom", "region_nom") %in% names(df))) {
    region_mode <- df |>
      dplyr::count(district_nom, region_nom, sort = TRUE) |>
      dplyr::group_by(district_nom) |>
      dplyr::slice_head(n = 1) |>
      dplyr::ungroup() |>
      dplyr::select(district_nom, region_stable = region_nom)
    df <- df |>
      dplyr::left_join(region_mode, by = "district_nom") |>
      dplyr::mutate(region_nom = region_stable) |>
      dplyr::select(-region_stable)
  }

  # ── Date principale ──────────────────────────────────────────────────────
  if (!"date" %in% names(df)) {
    if ("date_visite_1" %in% names(df)) {
      df$date <- as.Date(df$date_visite_1)
    } else if ("date_inclusion" %in% names(df)) {
      df$date <- as.Date(df$date_inclusion)
    }
  }

  # ── Groupe d'âge ─────────────────────────────────────────────────────────
  if (!"age_groupe" %in% names(df) && "age" %in% names(df)) {
    df$age_groupe <- cut(
      df$age,
      breaks = c(0, 5, 15, 25, 50, Inf),
      labels = c("0-4", "5-14", "15-24", "25-49", "50+"),
      right  = FALSE,
      include.lowest = TRUE
    )
    df$age_groupe <- as.character(df$age_groupe)
  }

  # ── Espèce simplifiée ───────────────────────────────────────────────────
  if ("espece_plasmodium" %in% names(df)) {
    df$espece_plasmodium <- dplyr::case_when(
      grepl("falciparum", df$espece_plasmodium, ignore.case = TRUE) ~ "P.falciparum",
      grepl("vivax",      df$espece_plasmodium, ignore.case = TRUE) ~ "P.vivax",
      grepl("malariae",   df$espece_plasmodium, ignore.case = TRUE) ~ "P.malariae",
      grepl("ovale",      df$espece_plasmodium, ignore.case = TRUE) ~ "P.ovale",
      grepl("mixte|mixed",df$espece_plasmodium, ignore.case = TRUE) ~ "Mixte",
      is.na(df$espece_plasmodium)                                    ~ NA_character_,
      TRUE                                                           ~ df$espece_plasmodium
    )
  }

  # ── Indicateurs binaires dérivés ─────────────────────────────────────────
  # Cas positif (TDR ou goutte épaisse)
  if ("test_TDR" %in% names(df) || "goutte_epaisse" %in% names(df)) {
    tdr_pos <- if ("test_TDR" %in% names(df))
      grepl("positif", df$test_TDR, ignore.case = TRUE) else rep(FALSE, nrow(df))
    ge_pos  <- if ("goutte_epaisse" %in% names(df))
      grepl("positif", df$goutte_epaisse, ignore.case = TRUE) else rep(FALSE, nrow(df))
    df$cas_positif <- as.integer(tdr_pos | ge_pos)
  }

  # Décès binaire
  if ("evolution_clinique" %in% names(df) && !"deces_bin" %in% names(df)) {
    df$deces_bin <- as.integer(
      grepl("d[eé]c[eè]s", df$evolution_clinique, ignore.case = TRUE)
    )
  }

  # Guérison binaire
  if ("evolution_clinique" %in% names(df) && !"guerison_bin" %in% names(df)) {
    df$guerison_bin <- as.integer(
      grepl("gu[eé]rison", df$evolution_clinique, ignore.case = TRUE)
    )
  }

  # Hospitalisation binaire
  if ("hospitalisation_paludisme" %in% names(df) && !"hospitalisation_bin" %in% names(df)) {
    df$hospitalisation_bin <- as.integer(
      grepl("oui", df$hospitalisation_paludisme, ignore.case = TRUE)
    )
  }

  # ── valide ───────────────────────────────────────────────────────────────
  if (!"valide" %in% names(df)) {
    df$valide <- TRUE
  }

  df
}


#' Agrège des données individuelles par district et date
#'
#' Transforme un data frame individuel harmonisé en format agrégé
#' compatible avec les modules épidémiologiques.
#'
#' @param df Data frame harmonisé (sortie de harmoniser_colonnes)
#' @param freq Fréquence d'agrégation : "day", "week", "month"
#' @return Tibble agrégé avec cas_confirmes, deces, tpr, etc.
#' @export
agreger_par_district_date <- function(df, freq = "month") {
  if (is.null(df) || nrow(df) == 0) return(tibble::tibble())
  if (!"date" %in% names(df)) return(tibble::tibble())

  # Créer la colonne de période d'agrégation
  df$date_agg <- switch(freq,
    "day"   = df$date,
    "week"  = lubridate::floor_date(df$date, "week"),
    "month" = lubridate::floor_date(df$date, "month"),
    lubridate::floor_date(df$date, "month")
  )

  # Colonnes de regroupement disponibles
  grp_cols <- intersect(
    c("date_agg", "district_id", "district_nom", "region_nom"),
    names(df)
  )

  agg <- df |>
    dplyr::group_by(dplyr::across(dplyr::all_of(grp_cols))) |>
    dplyr::summarise(
      # Coordonnées (médiane pour stabilité)
      latitude  = if ("latitude"  %in% names(df)) stats::median(latitude,  na.rm = TRUE) else NA_real_,
      longitude = if ("longitude" %in% names(df)) stats::median(longitude, na.rm = TRUE) else NA_real_,

      # Population : nombre d'individus pondérés ou comptage brut
      population_totale = if ("poids_individu" %in% names(df))
        as.integer(round(sum(poids_individu, na.rm = TRUE))) else dplyr::n(),

      # Cas confirmés
      cas_confirmes = if ("cas_positif" %in% names(df))
        sum(cas_positif, na.rm = TRUE) else NA_integer_,

      # Total testés
      cas_testes = dplyr::n(),

      # Décès
      deces = if ("deces_bin" %in% names(df))
        sum(deces_bin, na.rm = TRUE) else 0L,

      # Guérisons
      guerisons = if ("guerison_bin" %in% names(df))
        sum(guerison_bin, na.rm = TRUE) else 0L,

      # Hospitalisations
      cas_hospitalises = if ("hospitalisation_bin" %in% names(df))
        sum(hospitalisation_bin, na.rm = TRUE) else 0L,

      # Sexe dominant (pour compatibilité)
      sexe = if ("sexe" %in% names(df)) {
        tbl <- sort(table(sexe), decreasing = TRUE)
        if (length(tbl) > 0) names(tbl)[1] else NA_character_
      } else NA_character_,

      # Espèce dominante
      espece_plasmodium = if ("espece_plasmodium" %in% names(df)) {
        sp <- na.omit(espece_plasmodium)
        if (length(sp) > 0) {
          tbl <- sort(table(sp), decreasing = TRUE)
          names(tbl)[1]
        } else NA_character_
      } else NA_character_,

      .groups = "drop"
    )

  # Renommer date_agg → date
  if ("date_agg" %in% names(agg)) {
    agg$date <- agg$date_agg
    agg$date_agg <- NULL
  }

  # Calculer le TPR
  agg$tpr <- ifelse(
    !is.na(agg$cas_confirmes) & agg$cas_testes > 0,
    agg$cas_confirmes / agg$cas_testes,
    NA_real_
  )

  # Calculer l'incidence pour 1000
  agg$incidence_pour_1000 <- ifelse(
    !is.na(agg$cas_confirmes) & !is.na(agg$population_totale) & agg$population_totale > 0,
    agg$cas_confirmes / agg$population_totale * 1000,
    NA_real_
  )

  # Ajouter les métadonnées
  agg$valide <- TRUE
  agg$source <- "csv_individuel_agrege"

  # Générer des IDs uniques (timestamp + hash pour éviter les doublons)
  ts <- format(Sys.time(), "%Y%m%d%H%M%S")
  agg$id <- paste0(
    "AGG_",
    ifelse("district_id" %in% names(agg), agg$district_id, "ALL"),
    "_",
    format(agg$date, "%Y%m%d"),
    "_", ts, "_", seq_len(nrow(agg))
  )

  # Ajouter age_groupe synthétique
  agg$age_groupe <- "Tous"

  agg
}


#' Agrège avec stratification par age_groupe et sexe
#'
#' Version étendue qui produit des lignes supplémentaires
#' stratifiées par âge et sexe.
#'
#' @param df Data frame harmonisé
#' @param freq Fréquence d'agrégation
#' @return Tibble agrégé avec stratifications
#' @export
agreger_stratifie <- function(df, freq = "month") {
  if (is.null(df) || nrow(df) == 0) return(tibble::tibble())

  # Agrégation globale
  agg_global <- agreger_par_district_date(df, freq = freq)

  # Agrégation par age_groupe
  agg_age <- NULL
  if ("age_groupe" %in% names(df)) {
    grp_cols <- intersect(
      c("district_id", "district_nom", "region_nom", "age_groupe"),
      names(df)
    )

    df$date_agg <- switch(freq,
      "day"   = df$date,
      "week"  = lubridate::floor_date(df$date, "week"),
      "month" = lubridate::floor_date(df$date, "month"),
      lubridate::floor_date(df$date, "month")
    )

    agg_age <- df |>
      dplyr::group_by(date_agg, dplyr::across(dplyr::all_of(grp_cols))) |>
      dplyr::summarise(
        latitude         = stats::median(latitude, na.rm = TRUE),
        longitude        = stats::median(longitude, na.rm = TRUE),
        population_totale = dplyr::n(),
        cas_confirmes    = if ("cas_positif" %in% names(df)) sum(cas_positif, na.rm = TRUE) else NA_integer_,
        cas_testes       = dplyr::n(),
        deces            = if ("deces_bin" %in% names(df)) sum(deces_bin, na.rm = TRUE) else 0L,
        guerisons        = if ("guerison_bin" %in% names(df)) sum(guerison_bin, na.rm = TRUE) else 0L,
        cas_hospitalises = if ("hospitalisation_bin" %in% names(df)) sum(hospitalisation_bin, na.rm = TRUE) else 0L,
        sexe             = "Tous",
        espece_plasmodium = NA_character_,
        .groups = "drop"
      ) |>
      dplyr::rename(date = date_agg) |>
      dplyr::mutate(
        tpr = ifelse(cas_testes > 0, cas_confirmes / cas_testes, NA_real_),
        incidence_pour_1000 = ifelse(
          population_totale > 0, cas_confirmes / population_totale * 1000, NA_real_
        ),
        valide = TRUE,
        source = "csv_individuel_stratifie",
        id = paste0("AGG_STRAT_",
          ifelse("district_id" %in% names(df), district_id, "ALL"),
          "_", age_groupe, "_", format(date, "%Y%m%d"))
      )
  }

  dplyr::bind_rows(agg_global, agg_age)
}


#' Pipeline complet : données brutes → format application
#'
#' @param df_raw Data frame brut (CSV importé)
#' @param freq Fréquence d'agrégation ("day", "week", "month")
#' @return Liste avec $agrege (pour modules épidémio) et $individuel (pour modules cliniques)
#' @export
adapter_donnees <- function(df_raw, freq = "month") {
  type <- detecter_niveau_donnees(df_raw)

  if (type == "individuel") {
    df_harm   <- harmoniser_colonnes(df_raw)
    df_agrege <- agreger_par_district_date(df_harm, freq = freq)
    list(
      type       = "individuel",
      individuel = df_harm,
      agrege     = df_agrege
    )
  } else if (type == "agrege") {
    # Données déjà agrégées : harmoniser les noms seulement
    df_harm <- harmoniser_colonnes(df_raw)
    list(
      type       = "agrege",
      individuel = NULL,
      agrege     = df_harm
    )
  } else {
    # Inconnu : tenter l'harmonisation simple
    df_harm <- harmoniser_colonnes(df_raw)
    list(
      type       = "inconnu",
      individuel = NULL,
      agrege     = df_harm
    )
  }
}


#' Extrait la table ref_districts depuis des données individuelles
#'
#' @param df Data frame harmonisé
#' @return Tibble de référence districts
#' @export
extraire_ref_districts <- function(df) {
  if (is.null(df) || nrow(df) == 0) return(tibble::tibble())
  if (!all(c("district_id", "district_nom") %in% names(df))) return(tibble::tibble())

  df |>
    dplyr::group_by(district_id, district_nom) |>
    dplyr::summarise(
      region_nom        = if ("region_nom" %in% names(df)) dplyr::first(na.omit(region_nom)) else NA_character_,
      latitude          = if ("latitude" %in% names(df)) stats::median(latitude, na.rm = TRUE) else NA_real_,
      longitude         = if ("longitude" %in% names(df)) stats::median(longitude, na.rm = TRUE) else NA_real_,
      population_totale = if ("poids_individu" %in% names(df))
        as.integer(round(sum(poids_individu, na.rm = TRUE))) else dplyr::n(),
      .groups = "drop"
    )
}
