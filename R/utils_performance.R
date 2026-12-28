# =============================================================================
# R/utils_performance.R
# Infrastructure de cache, benchmarking et profiling
# Malaria AI Decision System
# =============================================================================
# Dépendances : cachem, digest, profvis (dev only)
# =============================================================================


# ── Cache mémoire global ──────────────────────────────────────────────────────
# TTL  = 5 min  (300 s)  — cohérent avec la fréquence de rafraîchissement
# Taille max = 128 MB    — ajuster selon RAM disponible (serveur: 256+)
.perf_cache <- cachem::cache_mem(
  max_size = 128 * 1024^2,
  max_age  = 300L
)


# =============================================================================
# Cache générique
# =============================================================================

#' Récupère ou calcule une valeur en cache
#'
#' Pattern read-through : si la clé est absente, évalue `expr`, stocke
#' le résultat et le retourne.
#'
#' @param key     Clé unique (character)
#' @param expr    Expression à évaluer en cas de cache miss
#' @param cache   Objet cache \code{cachem} (défaut : \code{.perf_cache})
#' @param force   Si TRUE, ignore le cache et recalcule toujours (défaut FALSE)
#' @return Valeur (depuis cache ou calculée)
#' @export
with_cache <- function(key, expr, cache = .perf_cache, force = FALSE) {
  if (!force) {
    val <- cache$get(key)
    if (!cachem::is.key_missing(val)) return(val)
  }
  val <- force(expr)
  cache$set(key, val)
  val
}


#' Vide le cache global de performance
#'
#' À appeler depuis le module admin ou après un import massif.
#'
#' @return Invisible NULL
#' @export
vider_cache <- function() {
  .perf_cache$reset()
  logger::log_info("Cache performance vidé ({format(Sys.time(), '%H:%M:%S')})")
  invisible(NULL)
}


#' Informations sur l'état du cache
#'
#' @return Liste : n_entrees, taille_mb, taux_remplissage_pct
#' @export
info_cache <- function() {
  keys    <- .perf_cache$keys()
  taille  <- tryCatch(.perf_cache$size(), error = function(e) 0L)
  max_b   <- 128 * 1024^2
  list(
    n_entrees            = length(keys),
    taille_mb            = round(taille / 1024^2, 2),
    max_mb               = 128L,
    taux_remplissage_pct = round(taille / max_b * 100, 1)
  )
}


# =============================================================================
# KPIs — version cachée (remplace le summarise inline dans mod_dashboard)
# =============================================================================

#' Calcule les KPIs globaux depuis un tibble de cas (avec cache)
#'
#' Correction du bug de \code{pop_couverte} : on déduplique par district avant
#' de sommer, afin de ne pas compter la population N fois par district.
#'
#' @param df Tibble de cas (sortie de \code{requeter_cas()})
#' @return Liste nommée de 9 indicateurs
#' @export
calculer_kpis <- function(df) {
  if (is.null(df) || nrow(df) == 0L) return(kpis_vides())

  # Clé de cache : hash MD5 du contenu (rapide sur tibbles < 100k lignes)
  cache_key <- paste0("kpis_", digest::digest(df, algo = "md5"))

  with_cache(cache_key, {
    somme <- function(x) {
      if (is.null(x)) return(NA_real_)
      x <- suppressWarnings(as.numeric(x))
      if (length(x) == 0 || all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
    }
    moy <- function(x) {
      if (is.null(x)) return(NA_real_)
      x <- suppressWarnings(as.numeric(x))
      if (length(x) == 0 || all(is.na(x))) NA_real_ else mean(x, na.rm = TRUE)
    }
    pop_par_district <- if (all(c("district_id", "population_totale") %in% names(df)))
      df |>
        dplyr::distinct(district_id, .keep_all = TRUE) |>
        dplyr::pull(population_totale) else NULL

    list(
      total_cas          = somme(df$cas_confirmes),
      total_testes       = somme(df$cas_testes),
      total_deces        = somme(df$deces),
      total_guerisons    = somme(df$guerisons),
      total_hospitalises = somme(df$cas_hospitalises),
      tpr_moyen          = moy(df$tpr),
      pop_couverte       = somme(pop_par_district),
      n_districts        = if ("district_id" %in% names(df))
        dplyr::n_distinct(df$district_id) else NA_integer_,
      incidence_moy      = moy(df$incidence_pour_1000)
    )
  })
}


#' Calcule la tendance récente (7j vs 7j précédents) — avec cache
#'
#' Version cachée de \code{calculer_tendance_recente()} — même signature,
#' peut être substituée directement.
#'
#' @param df Tibble de cas avec colonne \code{date}
#' @return Liste : label (character), couleur (hex), variation (numeric)
#' @export
calculer_tendance_recente_cached <- function(df) {
  if (is.null(df) || nrow(df) == 0L) {
    return(list(label = "N/A", couleur = "#7f8c8d", variation = 0))
  }
  cols_key <- intersect(c("date", "cas_confirmes"), names(df))
  cache_key <- paste0("tendance_", digest::digest(
    if (length(cols_key)) df[cols_key] else list(), algo = "md5"))
  with_cache(cache_key, calculer_tendance_recente(df))
}


#' Agrège les cas par district pour la cartographie — avec cache
#'
#' Extrait des 4 variables cartographiables en une seule passe,
#' indépendamment de la variable sélectionnée dans l'UI.
#'
#' @param df Tibble de cas (sortie de \code{requeter_cas()})
#' @return Tibble agrégé par district (tpr, incidence, cas, décès, coords)
#' @export
agreger_carte <- function(df) {
  if (is.null(df) || nrow(df) == 0L) return(tibble::tibble())
  if (!all(c("district_id", "latitude", "longitude") %in% names(df)))
    return(tibble::tibble())

  cache_key <- paste0("carte_", digest::digest(df, algo = "md5"))

  with_cache(cache_key, {
    if (!"district_nom" %in% names(df)) df$district_nom <- NA_character_
    if (!"population_totale" %in% names(df))
      df$population_totale <- NA_real_
    num <- function(nm) if (nm %in% names(df))
      suppressWarnings(as.numeric(df[[nm]])) else rep(NA_real_, nrow(df))
    df$.tpr   <- num("tpr")
    df$.inc   <- num("incidence_pour_1000")
    df$.cas   <- num("cas_confirmes")
    df$.dec   <- num("deces")
    df |>
      dplyr::group_by(district_id, district_nom, latitude, longitude) |>
      dplyr::summarise(
        tpr = if (all(is.na(.tpr))) NA_real_
              else mean(.tpr, na.rm = TRUE),
        incidence_pour_1000 = if (all(is.na(.inc))) NA_real_
              else mean(.inc, na.rm = TRUE),
        cas_confirmes = if (all(is.na(.cas))) NA_real_
              else sum(.cas, na.rm = TRUE),
        deces = if (all(is.na(.dec))) NA_real_
              else sum(.dec, na.rm = TRUE),
        population_totale   = dplyr::first(population_totale),
        .groups             = "drop"
      ) |>
      dplyr::filter(!is.na(latitude), !is.na(longitude))
  })
}


# =============================================================================
# Benchmarking
# =============================================================================

#' Chronomètre un appel et log si > seuil
#'
#' @param label   Libellé pour le log
#' @param expr    Expression à chronométrer
#' @param seuil_s Seuil (secondes) au-delà duquel un WARNING est émis (défaut 0.5)
#' @return Résultat de \code{expr} (transparent)
#' @export
bench_log <- function(label, expr, seuil_s = 0.5) {
  t0  <- proc.time()
  res <- force(expr)
  dt  <- (proc.time() - t0)[["elapsed"]]

  if (dt >= seuil_s) {
    logger::log_warn("PERF \u23f1 [{label}] {round(dt, 3)}s \u2014 > seuil ({seuil_s}s)")
  } else {
    logger::log_debug("PERF [{label}] {round(dt * 1000, 1)}ms")
  }
  res
}


#' Compare plusieurs expressions et retourne un tableau de timings
#'
#' Utile pour comparer deux implémentations (ex : requête DuckDB vs agrégation R).
#'
#' @param ...   Expressions nommées à comparer
#' @param n_rep Nombre de répétitions (défaut 5)
#' @return Tibble : expr, mediane_ms, min_ms, max_ms
#' @export
bench_compare <- function(..., n_rep = 5L) {
  exprs  <- rlang::enquos(...)
  labels <- names(exprs)
  if (is.null(labels) || any(labels == "")) {
    labels <- paste0("expr_", seq_along(exprs))
  }

  results <- purrr::map2_dfr(labels, exprs, function(lbl, q) {
    times <- purrr::map_dbl(seq_len(n_rep), function(i) {
      t0 <- proc.time()
      rlang::eval_tidy(q)
      (proc.time() - t0)[["elapsed"]] * 1000
    })
    tibble::tibble(
      expression = lbl,
      mediane_ms = round(stats::median(times), 1),
      min_ms     = round(min(times), 1),
      max_ms     = round(max(times), 1),
      n_rep      = n_rep
    )
  })
  results
}


# =============================================================================
# Profiling (dev only — profvis)
# =============================================================================

#' Lance un profil profvis et sauvegarde le rapport HTML
#'
#' Requiert le package \strong{profvis} (installation dev uniquement).
#' Le fichier HTML est enregistré dans \code{inst/profvis/}.
#'
#' @param expr     Expression à profiler
#' @param filename Nom du fichier de sortie (défaut : \code{"profile_<timestamp>.html"})
#' @param interval Intervalle d'échantillonnage en ms (défaut 10)
#' @return Objet profvis (invisible)
#' @export
profiler <- function(expr,
                     filename = NULL,
                     interval = 10L) {
  if (!requireNamespace("profvis",   quietly = TRUE)) {
    logger::log_warn("profvis non installé — profiling ignoré (install.packages('profvis'))")
    return(invisible(NULL))
  }
  if (!requireNamespace("htmlwidgets", quietly = TRUE)) {
    logger::log_warn("htmlwidgets non installé")
    return(invisible(NULL))
  }

  out_dir <- file.path("inst", "profvis")
  dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

  if (is.null(filename)) {
    filename <- paste0("profile_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".html")
  }
  out_path <- file.path(out_dir, filename)

  p <- profvis::profvis(expr, interval = interval)
  htmlwidgets::saveWidget(p, out_path, selfcontained = TRUE)
  logger::log_info("Profil enregistré : {out_path}")

  invisible(p)
}
