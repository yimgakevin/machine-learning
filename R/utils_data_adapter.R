# =============================================================================
# R/utils_data_adapter.R
# Couche d'adaptation : données individuelles ↔ format agrégé
# Malaria AI Decision System
# =============================================================================

#' Somme d'une colonne en propageant l'absence totale de valeur
#'
#' Retourne NA_integer_ si la colonne est absente, vide ou entièrement NA :
#' une absence de saisie ne doit jamais être présentée comme un effectif nul.
#' @noRd
.somme_renseignee <- function(x) {
  if (is.null(x) || length(x) == 0 || all(is.na(x))) return(NA_integer_)
  as.integer(sum(x, na.rm = TRUE))
}

#' Binaire positif (1/0/NA) depuis un résultat de test textuel
#' @noRd
.binaire_positif_test <- function(x) {
  if (is.null(x)) return(NULL)
  s <- tolower(trimws(as.character(x)))
  out <- rep(NA_integer_, length(s))
  vide <- is.na(s) | s == ""
  pos <- !vide & grepl("positif|positive|^pos$|^p$|^1$", s)
  neg <- !vide & grepl("n[eé]gatif|negative|^neg$|^n$|^0$|^absent$|^non$", s)
  out[pos] <- 1L
  out[neg] <- 0L
  out
}

#' Binaire 1/0/NA depuis un texte (NA et vide restent NA)
#' @noRd
.binaire_grepl <- function(x, pattern) {
  if (is.null(x)) return(NULL)
  s <- trimws(as.character(x))
  out <- rep(NA_integer_, length(s))
  ok <- !is.na(s) & s != ""
  out[ok] <- as.integer(grepl(pattern, s[ok], ignore.case = TRUE))
  out
}

#' Médiane tolérante aux colonnes absentes ou entièrement vides
#' @noRd
.mediane_renseignee <- function(x) {
  if (is.null(x)) return(NA_real_)
  x <- suppressWarnings(as.numeric(x))
  if (length(x) == 0 || all(is.na(x))) return(NA_real_)
  stats::median(x, na.rm = TRUE)
}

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
    # Identifiant deterministe derive du nom (et non de l'ordre des lignes) :
    # deux imports du meme district produisent ainsi le meme district_id.
    df$district_id <- .id_depuis_nom_district(df$district_nom)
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
  # Cas positif (TDR ou goutte épaisse). Une valeur manquante reste NA :
  # seul un test renseigné permet de conclure positif (1) ou négatif (0).
  if ("test_TDR" %in% names(df) || "goutte_epaisse" %in% names(df)) {
    a_tdr <- "test_TDR" %in% names(df)
    a_ge  <- "goutte_epaisse" %in% names(df)
    tdr_pos <- if (a_tdr) .binaire_positif_test(df$test_TDR) else rep(NA_integer_, nrow(df))
    ge_pos  <- if (a_ge)  .binaire_positif_test(df$goutte_epaisse) else rep(NA_integer_, nrow(df))
    conclu_neg <- (if (a_tdr) !is.na(tdr_pos) else TRUE) &
                  (if (a_ge)  !is.na(ge_pos)  else TRUE)
    df$cas_positif <- dplyr::case_when(
      tdr_pos %in% 1L | ge_pos %in% 1L ~ 1L,
      conclu_neg                       ~ 0L,
      TRUE                             ~ NA_integer_
    )
  }

  # Décès binaire (NA si évolution non renseignée)
  if ("evolution_clinique" %in% names(df) && !"deces_bin" %in% names(df)) {
    df$deces_bin <- .binaire_grepl(
      df$evolution_clinique, "d[eé]c[eè]s|d[eé]c[eé]d|death"
    )
  }

  # Guérison binaire (NA si évolution non renseignée)
  if ("evolution_clinique" %in% names(df) && !"guerison_bin" %in% names(df)) {
    df$guerison_bin <- .binaire_grepl(df$evolution_clinique, "gu[eé]rison")
  }

  # Hospitalisation binaire (NA si colonne non renseignée)
  if ("hospitalisation_paludisme" %in% names(df) && !"hospitalisation_bin" %in% names(df)) {
    df$hospitalisation_bin <- .binaire_grepl(
      df$hospitalisation_paludisme, "\\boui\\b|^yes$|^true$|^1$"
    )
  }

  # ── valide ───────────────────────────────────────────────────────────────
  # Indicateur technique d'import (colonne valide de cas_paludisme, défaut
  # TRUE côté schéma DuckDB) : ce n'est pas une variable clinique observée.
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

  # Colonnes sources disponibles (calculs conditionnels sans valeur inventée)
  a_lat  <- "latitude"  %in% names(df)
  a_lon  <- "longitude" %in% names(df)
  a_pop  <- "poids_individu" %in% names(df)
  a_pos  <- "cas_positif" %in% names(df)
  a_dec  <- "deces_bin" %in% names(df)
  a_gue  <- "guerison_bin" %in% names(df)
  a_hosp <- "hospitalisation_bin" %in% names(df)
  a_sexe <- "sexe" %in% names(df)
  a_esp  <- "espece_plasmodium" %in% names(df)
  a_tdr  <- "test_TDR" %in% names(df)
  a_ge   <- "goutte_epaisse" %in% names(df)

  # Poids individuels : NA si absents ou tous manquants
  df$.poids <- if (a_pop) {
    p <- suppressWarnings(as.numeric(df$poids_individu))
    p[is.na(p) | p < 0] <- NA_real_
    p
  } else NA_real_

  # Tests réalisés : lignes avec au moins un résultat de test renseigné.
  # NA si aucune colonne de test ou aucun résultat renseigné (jamais 0 inventé).
  df$.test_renseigne <- if (a_tdr || a_ge) {
    r_tdr <- if (a_tdr) !is.na(df$test_TDR) & nzchar(trimws(as.character(df$test_TDR))) else rep(FALSE, nrow(df))
    r_ge  <- if (a_ge)  !is.na(df$goutte_epaisse) & nzchar(trimws(as.character(df$goutte_epaisse))) else rep(FALSE, nrow(df))
    ifelse(r_tdr | r_ge, 1L, NA_integer_)
  } else NA_integer_

  agg <- df |>
    dplyr::group_by(dplyr::across(dplyr::all_of(grp_cols))) |>
    dplyr::summarise(
      # Coordonnées (médiane pour stabilité)
      latitude  = if (a_lat) .mediane_renseignee(latitude)  else NA_real_,
      longitude = if (a_lon) .mediane_renseignee(longitude) else NA_real_,

      # Population : uniquement si des poids individuels sont renseignés
      # (jamais le nombre de lignes, qui n'est pas une population)
      population_totale = if (a_pop && any(!is.na(.poids)))
        as.integer(round(sum(.poids, na.rm = TRUE))) else NA_integer_,

      # Cas confirmés
      cas_confirmes = if (a_pos) .somme_renseignee(cas_positif) else NA_integer_,

      # Total testés (lignes avec un résultat de test renseigné)
      cas_testes = .somme_renseignee(.test_renseigne),

      # Décès
      deces = if (a_dec) .somme_renseignee(deces_bin) else NA_integer_,

      # Guérisons
      guerisons = if (a_gue) .somme_renseignee(guerison_bin) else NA_integer_,

      # Hospitalisations
      cas_hospitalises = if (a_hosp) .somme_renseignee(hospitalisation_bin) else NA_integer_,

      # Sexe dominant (pour compatibilité)
      sexe = if (a_sexe) {
        sx <- as.character(sexe)
        sx <- sx[!is.na(sx) & nzchar(trimws(sx))]
        if (length(sx) > 0) names(sort(table(sx), decreasing = TRUE))[1] else NA_character_
      } else NA_character_,

      # Espèce dominante
      espece_plasmodium = if (a_esp) {
        sp <- as.character(espece_plasmodium)
        sp <- sp[!is.na(sp) & nzchar(trimws(sp))]
        if (length(sp) > 0) names(sort(table(sp), decreasing = TRUE))[1] else NA_character_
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
    !is.na(agg$cas_confirmes) & !is.na(agg$cas_testes) & agg$cas_testes > 0,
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
    if ("district_id" %in% names(agg)) {
      ifelse(is.na(agg$district_id), "ALL", agg$district_id)
    } else "ALL",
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

    a_lat  <- "latitude"  %in% names(df)
    a_lon  <- "longitude" %in% names(df)
    a_pop  <- "poids_individu" %in% names(df)
    a_pos  <- "cas_positif" %in% names(df)
    a_dec  <- "deces_bin" %in% names(df)
    a_gue  <- "guerison_bin" %in% names(df)
    a_hosp <- "hospitalisation_bin" %in% names(df)
    a_tdr  <- "test_TDR" %in% names(df)
    a_ge   <- "goutte_epaisse" %in% names(df)

    df$.poids <- if (a_pop) {
      p <- suppressWarnings(as.numeric(df$poids_individu))
      p[is.na(p) | p < 0] <- NA_real_
      p
    } else NA_real_
    df$.test_renseigne <- if (a_tdr || a_ge) {
      r_tdr <- if (a_tdr) !is.na(df$test_TDR) & nzchar(trimws(as.character(df$test_TDR))) else rep(FALSE, nrow(df))
      r_ge  <- if (a_ge)  !is.na(df$goutte_epaisse) & nzchar(trimws(as.character(df$goutte_epaisse))) else rep(FALSE, nrow(df))
      ifelse(r_tdr | r_ge, 1L, NA_integer_)
    } else NA_integer_

    agg_age <- df |>
      dplyr::group_by(date_agg, dplyr::across(dplyr::all_of(grp_cols))) |>
      dplyr::summarise(
        latitude         = if (a_lat) .mediane_renseignee(latitude)  else NA_real_,
        longitude        = if (a_lon) .mediane_renseignee(longitude) else NA_real_,
        population_totale = if (a_pop && any(!is.na(.poids)))
          as.integer(round(sum(.poids, na.rm = TRUE))) else NA_integer_,
        cas_confirmes    = if (a_pos) .somme_renseignee(cas_positif) else NA_integer_,
        cas_testes       = .somme_renseignee(.test_renseigne),
        deces            = if (a_dec) .somme_renseignee(deces_bin) else NA_integer_,
        guerisons        = if (a_gue) .somme_renseignee(guerison_bin) else NA_integer_,
        cas_hospitalises = if (a_hosp) .somme_renseignee(hospitalisation_bin) else NA_integer_,
        sexe             = "Tous",
        espece_plasmodium = NA_character_,
        .groups = "drop"
      ) |>
      dplyr::rename(date = date_agg) |>
      dplyr::mutate(
        tpr = ifelse(!is.na(cas_testes) & cas_testes > 0,
                     cas_confirmes / cas_testes, NA_real_),
        incidence_pour_1000 = ifelse(
          !is.na(population_totale) & population_totale > 0,
          cas_confirmes / population_totale * 1000, NA_real_
        ),
        valide = TRUE,
        source = "csv_individuel_stratifie",
        id = paste0("AGG_STRAT_",
          if ("district_id" %in% names(df))
            ifelse(is.na(district_id), "ALL", district_id) else "ALL",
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
      region_nom = if ("region_nom" %in% names(df)) {
        r <- as.character(region_nom)
        r <- r[!is.na(r) & nzchar(trimws(r))]
        if (length(r) > 0) r[1] else NA_character_
      } else NA_character_,
      latitude  = if ("latitude"  %in% names(df)) .mediane_renseignee(latitude)  else NA_real_,
      longitude = if ("longitude" %in% names(df)) .mediane_renseignee(longitude) else NA_real_,
      population_totale = if ("poids_individu" %in% names(df)) {
        p <- suppressWarnings(as.numeric(poids_individu))
        p[p < 0] <- NA_real_
        if (all(is.na(p))) NA_integer_ else as.integer(round(sum(p, na.rm = TRUE)))
      } else NA_integer_,
      .groups = "drop"
    )
}

# =============================================================================
# Preparation des donnees pour les tables cibles d'import (DuckDB)
# =============================================================================

#' Cle de comparaison pour noms de colonnes (minuscule, sans accents)
#' @noRd
.import_cle <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x <- iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT", sub = "")
  x[is.na(x)] <- ""
  x <- gsub("[^a-z0-9]+", "_", x)
  gsub("^_+|_+$", "", x)
}

#' Identifiant de district deterministe et lisible derive du nom
#' @noRd
.id_depuis_nom_district <- function(nom) {
  cle <- .import_cle(nom)
  ifelse(is.na(nom) | cle == "", NA_character_, paste0("DIST_", toupper(cle)))
}

#' Convertit une colonne en Date (ISO, FR, YYYYMM, YYYYMMDD, serial Excel)
#' @noRd
.import_date <- function(x) {
  if (inherits(x, "Date")) return(x)
  if (inherits(x, c("POSIXct", "POSIXlt"))) return(as.Date(x))
  if (is.numeric(x)) {
    # Numero de serie Excel (plage plausible 1954..2064)
    out <- rep(as.Date(NA), length(x))
    ok <- !is.na(x) & x > 20000 & x < 60000
    out[ok] <- as.Date(x[ok], origin = "1899-12-30")
    return(out)
  }
  s <- trimws(as.character(x))
  s[s == ""] <- NA_character_
  out <- as.Date(rep(NA_character_, length(s)))
  # Periodes partielles : "202501" (DHIS2) et "2025-01" -> 1er du mois
  d6 <- grepl("^[0-9]{6}$", s) & !is.na(s)
  if (any(d6)) out[d6] <- as.Date(paste0(s[d6], "01"), format = "%Y%m%d")
  ym <- grepl("^[0-9]{4}-[0-9]{2}$", s) & !is.na(s)
  if (any(ym)) out[ym] <- as.Date(paste0(s[ym], "-01"), format = "%Y-%m-%d")
  formats <- c("%Y-%m-%d", "%Y/%m/%d", "%d/%m/%Y", "%d-%m-%Y",
               "%m/%d/%Y", "%Y%m%d", "%d/%m/%y")
  for (fmt in formats) {
    reste <- is.na(out) & !is.na(s)
    if (!any(reste)) break
    essai <- suppressWarnings(as.Date(s[reste], format = fmt))
    out[reste] <- essai
  }
  # Dernier recours : formats ISO horodates ("2024-01-15 00:00:00")
  reste <- is.na(out) & !is.na(s)
  iso <- reste & grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}", s)
  if (any(iso)) {
    out[iso] <- as.Date(substr(s[iso], 1L, 10L), format = "%Y-%m-%d")
  }
  out
}

#' Convertit une colonne en numerique (virgule decimale, symbole %, espaces)
#' @noRd
.import_numerique <- function(x) {
  if (is.numeric(x)) return(x)
  if (is.logical(x)) return(as.numeric(x))
  s <- trimws(as.character(x))
  s <- gsub("[[:space:]]|%|\u00a0", "", s)
  s[s == ""] <- NA_character_
  virgule <- grepl(",", s, fixed = TRUE)
  point <- grepl(".", s, fixed = TRUE)
  decimale <- virgule & !point
  s[decimale] <- sub(",", ".", s[decimale], fixed = TRUE)
  s[!decimale] <- gsub(",", "", s[!decimale], fixed = TRUE)
  suppressWarnings(as.numeric(s))
}

#' @noRd
.import_texte <- function(x) {
  s <- trimws(as.character(x))
  s[s == ""] <- NA_character_
  s
}

#' Alias de colonnes acceptes pour chaque table cible (ordre = priorite)
#' @noRd
.import_alias_cible <- list(
  donnees_climat = list(
    date = c("date", "dates", "date_mesure", "date_observation",
             "periode", "period", "mois", "month"),
    district_id = c("district_id", "districtid", "dist_id", "id_district",
                    "code_district", "district_code", "organisation_unit",
                    "org_unit", "orgunit"),
    district_nom = c("district_nom", "district_sanitaire", "district",
                     "nom_district", "district_name", "health_district"),
    precipitations_mm = c("precipitations_mm", "precipitation_mm",
                          "precipitations", "precipitation", "pluviometrie_mm",
                          "pluviometrie", "pluviometrie_annuelle_mm",
                          "rainfall", "rain_mm", "rain", "pluie_mm", "pluie"),
    temperature_moy_c = c("temperature_moy_c", "temperature_moyenne_c",
                          "temp_moy_c", "temp_moy", "temperature_moyenne",
                          "temperature_mean", "temp_mean", "temperature",
                          "temperature_c", "temp_c", "temp",
                          "temperature_axillaire_c"),
    temperature_min_c = c("temperature_min_c", "temp_min_c",
                          "temperature_min", "temp_min", "tmin"),
    temperature_max_c = c("temperature_max_c", "temp_max_c",
                          "temperature_max", "temp_max", "tmax"),
    humidite_pct = c("humidite_pct", "humidite", "humidite_relative",
                     "humidity", "relative_humidity", "humid", "humid_pct"),
    ndvi = c("ndvi", "indice_vegetation_ndvi", "indice_ndvi",
             "vegetation_index")
  ),
  ref_districts = list(
    district_id = c("district_id", "districtid", "dist_id", "id_district",
                    "code_district", "district_code"),
    district_nom = c("district_nom", "district_sanitaire", "district",
                     "nom_district", "district_name", "health_district"),
    region_nom = c("region_nom", "region", "region_name", "nom_region",
                   "province", "region_sanitaire"),
    latitude = c("latitude", "lat", "latitude_gps", "gps_lat", "y_coord"),
    longitude = c("longitude", "lon", "lng", "long", "longitude_gps",
                  "gps_lon", "x_coord"),
    population_totale = c("population_totale", "population", "pop",
                          "pop_total", "total_population", "habitants"),
    superficie_km2 = c("superficie_km2", "superficie", "surface_km2",
                       "area_km2", "superficie_km")
  ),
  interventions = list(
    date_debut = c("date_debut", "date_start", "start_date", "date",
                   "debut", "date_dintervention"),
    date_fin = c("date_fin", "date_end", "end_date", "fin"),
    district_id = c("district_id", "districtid", "dist_id", "id_district",
                    "code_district", "district_code"),
    district_nom = c("district_nom", "district_sanitaire", "district",
                     "nom_district", "district_name", "health_district"),
    type_intervention = c("type_intervention", "type", "intervention",
                          "type_interv", "categorie", "type_intervention_"),
    description = c("description", "details", "detail", "commentaire"),
    couverture_pct = c("couverture_pct", "couverture", "coverage",
                       "coverage_pct", "taux_couverture")
  ),
  alertes = list(
    date_detection = c("date_detection", "date", "date_alerte",
                       "date_creation"),
    district_id = c("district_id", "districtid", "dist_id", "id_district",
                    "code_district", "district_code"),
    district_nom = c("district_nom", "district_sanitaire", "district",
                     "nom_district", "district_name", "health_district"),
    niveau = c("niveau", "level", "severite", "gravite"),
    tpr = c("tpr", "taux_positivite", "positivity_rate"),
    cas_semaine = c("cas_semaine", "cas", "cas_confirmes", "cases"),
    deces = c("deces", "deaths", "deces_paludisme"),
    statut = c("statut", "status"),
    date_resolution = c("date_resolution", "resolution_date"),
    commentaire = c("commentaire", "comment", "notes", "note")
  )
)

#' Colonnes du schema DuckDB acceptees par chaque table cible
#' @noRd
.import_schema_cible <- list(
  donnees_climat = c("id", "date", "district_id", "precipitations_mm",
                     "temperature_moy_c", "temperature_min_c",
                     "temperature_max_c", "humidite_pct", "ndvi"),
  ref_districts = c("district_id", "district_nom", "region_nom", "latitude",
                    "longitude", "population_totale", "superficie_km2"),
  interventions = c("id", "date_debut", "date_fin", "district_id",
                    "type_intervention", "description", "couverture_pct"),
  alertes = c("id", "date_detection", "district_id", "niveau", "tpr",
              "cas_semaine", "deces", "statut", "date_resolution",
              "commentaire")
)

#' Recopie les colonnes reconnues vers leur nom canonique
#' @noRd
.import_basculer_colonnes <- function(df, alias) {
  cles <- .import_cle(names(df))
  for (canon in names(alias)) {
    if (canon %in% names(df)) next
    cibles <- .import_cle(alias[[canon]])
    idx <- which(cles %in% cibles)
    if (!length(idx)) next
    idx <- idx[order(match(cles[idx], cibles))][1]
    df[[canon]] <- df[[idx]]
  }
  df
}

#' Complete les district_id manquants (ref_districts puis nom normalise)
#' @noRd
.import_resoudre_district_id <- function(df, con = NULL) {
  ids <- if ("district_id" %in% names(df)) {
    .import_texte(df$district_id)
  } else {
    rep(NA_character_, nrow(df))
  }
  noms <- if ("district_nom" %in% names(df)) .import_texte(df$district_nom) else NULL
  manquant <- is.na(ids) | !nzchar(ids)
  if (any(manquant)) {
    remplies <- rep(NA_character_, nrow(df))
    if (!is.null(noms) && !is.null(con) && DBI::dbIsValid(con)) {
      ref <- tryCatch(
        DBI::dbGetQuery(con, "SELECT district_id, district_nom FROM ref_districts"),
        error = function(e) NULL
      )
      if (!is.null(ref) && nrow(ref) > 0) {
        m <- match(.import_cle(noms), .import_cle(ref$district_nom))
        remplies <- ref$district_id[m]
      }
    }
    if (!is.null(noms)) {
      encore <- is.na(remplies)
      remplies[encore] <- .id_depuis_nom_district(noms[encore])
    }
    ids[manquant] <- remplies[manquant]
  }
  df$district_id <- ids
  df
}

#' @noRd
.import_generer_id <- function(prefixe, n) {
  ts <- format(Sys.time(), "%Y%m%d%H%M%S")
  jeton <- sprintf("%04X", sample.int(65536L, 1L) - 1L)
  paste0(prefixe, "_", ts, "_", jeton, "_", seq_len(n))
}

#' Prepare un data.frame pour l'insertion dans une table cible DuckDB
#'
#' Harmonise les noms de colonnes (alias FR/EN/DHIS2), convertit les dates et
#' nombres, resout district_id/district_nom, genere les identifiants manquants
#' et ne conserve que les colonnes existant dans le schema de la table cible.
#'
#' @param df Data frame issu du mapping d'import
#' @param target Table cible : cas_paludisme, donnees_climat, ref_districts,
#'   interventions ou alertes
#' @param con Connexion DuckDB (optionnelle, pour resoudre district_id)
#' @return Data frame pret a inserer (ou erreur explicite si colonnes requises
#'   manquantes)
#' @export
preparer_import_cible <- function(df, target, con = NULL) {
  if (is.null(df) || nrow(df) == 0) {
    stop("Aucune ligne a importer.", call. = FALSE)
  }
  df <- as.data.frame(df, stringsAsFactors = FALSE)
  cibles_valides <- c("cas_paludisme", "donnees_climat", "ref_districts",
                      "interventions", "alertes")
  if (!target %in% cibles_valides) {
    stop("Table cible invalide : ", target, call. = FALSE)
  }

  if (target == "cas_paludisme") {
    out <- harmoniser_colonnes(df)
    requis <- c("date", "district_nom")
    manquants <- setdiff(requis, names(out))
    if (length(manquants)) {
      stop("Colonnes requises manquantes pour ", target, " : ",
           paste(manquants, collapse = ", "), call. = FALSE)
    }
    out$date <- .import_date(out$date)
    if (all(is.na(out$date))) {
      stop("La colonne date ne contient aucune date valide.", call. = FALSE)
    }
    out$district_nom <- .import_texte(out$district_nom)
    if (all(is.na(out$district_nom))) {
      stop("La colonne district_nom est vide.", call. = FALSE)
    }
    num_cols <- intersect(
      c("cas_confirmes", "cas_testes", "cas_hospitalises", "deces",
        "guerisons", "population_totale", "cas_confirmes_u5",
        "cas_confirmes_5plus", "deces_u5"),
      names(out)
    )
    for (col in num_cols) out[[col]] <- .import_numerique(out[[col]])
    cols_ent <- intersect(
      c("cas_confirmes", "cas_testes", "cas_hospitalises", "deces",
        "guerisons", "population_totale", "cas_confirmes_u5",
        "cas_confirmes_5plus", "deces_u5"),
      names(out)
    )
    for (col in cols_ent) {
      v <- out[[col]]
      if (!all(is.na(v))) out[[col]] <- as.integer(round(v))
    }
    out <- .import_resoudre_district_id(out, con)
    # Lignes inexploitables (date ou district manquant) : ecartees avant
    # ecriture (sinon violation NOT NULL et echec de tout l'import).
    out <- out[!is.na(out$date) & !is.na(out$district_nom), , drop = FALSE]
    if (nrow(out) == 0) {
      stop("Aucune ligne avec une date et un district valides.", call. = FALSE)
    }
    return(out)
  }

  alias <- .import_alias_cible[[target]]
  out <- .import_basculer_colonnes(df, alias)

  # Colonnes requises par table
  requis <- switch(target,
    donnees_climat = c("date"),
    ref_districts  = c("district_nom"),
    interventions  = c("date_debut", "type_intervention"),
    alertes        = c("date_detection", "niveau")
  )
  manquants <- setdiff(requis, names(out))
  if (length(manquants)) {
    stop("Colonnes requises manquantes pour ", target, " : ",
         paste(manquants, collapse = ", "), call. = FALSE)
  }

  # Resolution du district (district_id ou nom -> identifiant)
  if (!"district_id" %in% names(out) && !"district_nom" %in% names(out)) {
    stop("Colonne requise manquante pour ", target,
         " : district_id (ou district_nom)", call. = FALSE)
  }
  if ("district_id" %in% names(out) || "district_nom" %in% names(out)) {
    out <- .import_resoudre_district_id(out, con)
    if (all(is.na(out$district_id) | !nzchar(out$district_id))) {
      stop("Impossible de determiner district_id (district absent ou vide).",
           call. = FALSE)
    }
  }

  # Conversions de dates
  cols_date <- intersect(c("date", "date_debut", "date_fin", "date_detection",
                           "date_resolution"), names(out))
  for (col in cols_date) out[[col]] <- .import_date(out[[col]])
  date_principale <- setdiff(cols_date, "date_fin")
  if (length(date_principale) &&
      all(is.na(out[[date_principale[1]]]))) {
    stop("La colonne ", date_principale[1],
         " ne contient aucune date valide.", call. = FALSE)
  }

  # Conversions numeriques
  cols_num <- intersect(
    c("precipitations_mm", "temperature_moy_c", "temperature_min_c",
      "temperature_max_c", "humidite_pct", "ndvi", "latitude", "longitude",
      "population_totale", "superficie_km2", "couverture_pct", "tpr",
      "cas_semaine", "deces"),
    names(out)
  )
  for (col in cols_num) out[[col]] <- .import_numerique(out[[col]])
  cols_ent <- intersect(c("population_totale", "cas_semaine", "deces"),
                        names(out))
  for (col in cols_ent) {
    v <- out[[col]]
    if (!all(is.na(v))) out[[col]] <- as.integer(round(v))
  }

  # Conversions texte
  cols_texte <- intersect(
    c("district_nom", "region_nom", "type_intervention", "description",
      "niveau", "statut", "commentaire"),
    names(out)
  )
  for (col in cols_texte) out[[col]] <- .import_texte(out[[col]])

  # Lignes inexploitables : colonnes NOT NULL du schema cible. Les ecarter
  # evite qu'une seule ligne vide ne fasse echouer tout l'import.
  cols_obligatoires <- switch(target,
    donnees_climat = c("date", "district_id"),
    ref_districts  = c("district_id", "district_nom"),
    interventions  = c("date_debut", "district_id", "type_intervention"),
    alertes        = c("date_detection", "district_id", "niveau")
  )
  valide <- rep(TRUE, nrow(out))
  for (col in cols_obligatoires) {
    v <- out[[col]]
    valide <- valide & !is.na(v) & nzchar(as.character(v))
  }
  out <- out[valide, , drop = FALSE]
  if (nrow(out) == 0) {
    stop("Aucune ligne valide pour ", target,
         " : colonnes obligatoires manquantes (",
         paste(cols_obligatoires, collapse = ", "), ").", call. = FALSE)
  }
  # Cle primaire district_id : ne garder qu'une ligne par district
  if (target == "ref_districts") {
    out <- out[!duplicated(out$district_id), , drop = FALSE]
  }

  # Valeurs par defaut des colonnes NOT NULL / statut
  if (target == "alertes") {
    if ("statut" %in% names(out)) {
      out$statut[is.na(out$statut) | !nzchar(out$statut)] <- "active"
    } else {
      out$statut <- "active"
    }
  }

  # Identifiant unique pour les tables a cle primaire id
  if (target %in% c("donnees_climat", "interventions", "alertes")) {
    prefixe <- switch(target, donnees_climat = "CLIM",
                      interventions = "INT", alertes = "ALR")
    out$id <- .import_generer_id(prefixe, nrow(out))
  }

  schema <- .import_schema_cible[[target]]
  out <- out[, intersect(schema, names(out)), drop = FALSE]
  rownames(out) <- NULL
  out
}
