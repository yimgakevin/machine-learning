# =============================================================================
# R/map_gadm.R
# HIÉRARCHIE GÉOGRAPHIQUE MULTI-NIVEAUX (World → Admin 4)
#
# - lecture des fichiers GADM du cache local (gadm_cache/)
# - cache mémoire (évite les relectures à chaque interaction)
# - simplification géométrique pour l'affichage (performance)
# - niveaux disponibles par pays (L1/L2/L3)
# =============================================================================

.gadm_hi_env <- new.env(parent = emptyenv())

#' Liste les pays disponibles (Admin 0) à partir du cache GADM
#'
#' @return data.frame(gid0, pays, n_admin1)
#' @export
gadm_pays <- function() {
  if (!is.null(.gadm_hi_env$pays)) return(.gadm_hi_env$pays)

  # ── Index pré-construit (gadm_cache/_pays_index.rds) : lecture en ~1 s
  # au lieu de lire les 152 fichiers pays (~60 s de blocage au premier flush)
  idx <- file.path("gadm_cache", "_pays_index.rds")
  if (file.exists(idx)) {
    pays <- tryCatch(readRDS(idx), error = function(e) NULL)
    if (!is.null(pays) && nrow(pays) > 0) {
      .gadm_hi_env$pays <- pays
      return(pays)
    }
  }

  f1 <- list.files("gadm_cache", pattern = "_L1[.]rds$", full.names = TRUE)
  f1 <- f1[!startsWith(basename(f1), "_")]
  pays <- do.call(rbind, lapply(f1, function(f) {
    x <- tryCatch(readRDS(f), error = function(e) NULL)
    if (is.null(x) || nrow(x) == 0) return(NULL)
    data.frame(gid0 = x$GID_0[1], pays = x$COUNTRY[1], n_admin1 = nrow(x))
  }))
  if (is.null(pays) || nrow(pays) == 0) return(data.frame())
  pays <- pays[order(pays$pays), ]
  rownames(pays) <- NULL
  .gadm_hi_env$pays <- pays
  pays
}

#' Indique les niveaux administratifs disponibles pour un pays
#'
#' @return vecteur des niveaux disponibles ("admin1", "admin2", "admin3")
#' @export
gadm_niveaux_pays <- function(gid0) {
  nivs <- c("admin1")
  for (n in 2:4) {
    f <- file.path("gadm_cache", paste0(gid0, "_L", n, ".rds"))
    if (file.exists(f)) nivs <- c(nivs, paste0("admin", n))
  }
  nivs
}

#' Charge les polygones d'un niveau administratif d'un pays (avec cache)
#'
#' @param gid0 Code pays ISO3
#' @param niveau "admin1" | "admin2" | "admin3" | "admin4"
#' @param simplifier Tolérance de simplification en degrés (0 = aucun)
#' @return Objet sf (GID_x, NAME_x, ..., geometry) ou NULL
#' @export
gadm_polygones <- function(gid0, niveau = "admin1", simplifier = 0.01) {
  lv <- switch(niveau, admin1 = 1, admin2 = 2, admin3 = 3, admin4 = 4, 1)
  cle <- paste0(gid0, "_", niveau, "_s", simplifier)
  cache <- .gadm_hi_env[[cle]]
  if (!is.null(cache)) return(cache)

  f <- file.path("gadm_cache", paste0(gid0, "_L", lv, ".rds"))
  if (!file.exists(f)) return(NULL)
  x <- tryCatch(readRDS(f), error = function(e) NULL)
  if (is.null(x) || nrow(x) == 0) return(NULL)

  # normaliser la géométrie + réparer
  x <- tryCatch(sf::st_make_valid(x), error = function(e) x)
  # simplifier pour l'affichage (préserve le topology relatif par unité)
  if (simplifier > 0) {
    x <- tryCatch(sf::st_simplify(x, dTolerance = simplifier,
                                  preserveTopology = TRUE),
                  error = function(e) x)
  }
  if (!is.null(.gadm_hi_env$raw[[paste0(gid0, "_L", lv)]])) {
    # si une version non simplifiée existe, remplacer les géométries par les
    # versions simplifiées mais garder les attributs (déjà le cas)
  }
  rownames(x) <- NULL
  .gadm_hi_env[[cle]] <- x
  x
}

#' Version non simplifiée (pour export GeoJSON haute fidélité)
#' @export
gadm_polygones_bruts <- function(gid0, niveau = "admin1") {
  lv <- switch(niveau, admin1 = 1, admin2 = 2, admin3 = 3, admin4 = 4, 1)
  cle <- paste0(gid0, "_L", lv, "_raw")
  if (!is.null(.gadm_hi_env[[cle]])) return(.gadm_hi_env[[cle]])
  f <- file.path("gadm_cache", paste0(gid0, "_L", lv, ".rds"))
  if (!file.exists(f)) return(NULL)
  x <- tryCatch(readRDS(f), error = function(e) NULL)
  if (is.null(x)) return(NULL)
  rownames(x) <- NULL
  .gadm_hi_env[[cle]] <- x
  x
}

#' Nom de la colonne d'identifiant/nom selon le niveau
#' @export
gadm_colonnes_niveau <- function(niveau) {
  lv <- switch(niveau, admin1 = 1, admin2 = 2, admin3 = 3, admin4 = 4, 1)
  list(id = paste0("GID_", lv), nom = paste0("NAME_", lv))
}

#' Attribue chaque district à une unité administrative par son centroïde
#'
#' Jointure spatiale point-dans-polygone (moteur planaire, S2 désactivé
#' localement pour la robustesse GADM).
#'
#' @param districts data.frame avec latitude/longitude (+ colonnes de calcul)
#' @param polygone sf des unités administratives
#' @param cle_unité Nom de la colonne identifiant l'unité (ex : GID_2)
#' @return data.frame(district_id, cle_unité, nom_unité) — 1 ligne/district
#' @export
attribuer_districts_polygones <- function(districts, polygone, cle_unite) {
  if (is.null(districts) || nrow(districts) == 0 ||
      !all(c("latitude", "longitude") %in% names(districts))) return(NULL)

  dd <- districts[!is.na(districts$latitude) & !is.na(districts$longitude), ]
  dd$cle_pos <- paste(round(dd$longitude, 2), round(dd$latitude, 2))
  # centroïde par position arrondie
  agg <- stats::aggregate(cbind(longitude, latitude) ~ cle_pos,
                          data = dd, FUN = mean)
  pts <- tryCatch(
    sf::st_as_sf(agg, coords = c("longitude", "latitude"), crs = 4326,
                 remove = FALSE),
    error = function(e) NULL)
  if (is.null(pts) || nrow(pts) == 0) return(NULL)

  nom_geom <- attr(polygone, "sf_column")
  num_niv <- regmatches(cle_unite, regexpr("[0-9]+", cle_unite))
  nom_col <- paste0("NAME_", num_niv)

  l <- tryCatch(sf::st_intersects(pts, polygone), error = function(e) NULL)
  if (is.null(l)) return(NULL)

  idx <- vapply(l, function(x) if (length(x)) x[1] else NA_integer_,
                integer(1))
  res <- data.frame(
    cle_pos = agg$cle_pos,
    unite   = vapply(idx, function(i)
      if (is.na(i)) NA_character_ else
        as.character(polygone[[cle_unite]][i]), character(1)),
    nom     = vapply(idx, function(i)
      if (is.na(i)) NA_character_ else
        as.character(polygone[[nom_col]][i]), character(1)),
    stringsAsFactors = FALSE)
  res <- res[!is.na(res$unite), ]

  # position → district_id (dernier district par position)
  u <- !duplicated(dd$cle_pos, fromLast = TRUE)
  pos2dist <- stats::setNames(dd$district_id[u], dd$cle_pos[u])
  res$district_id <- unname(pos2dist[res$cle_pos])
  res[!is.na(res$district_id) & !is.na(res$nom), , drop = FALSE]
}



# clé position → district_id
dd_key <- function(districts) {
  dd <- districts[!is.na(districts$latitude) & !is.na(districts$longitude), ]
  dd$cle_pos <- paste(round(dd$longitude, 2), round(dd$latitude, 2))
  # dernier district par position (arbitraire mais stable)
  u <- !duplicated(dd$cle_pos, fromLast = TRUE)
  stats::setNames(dd$district_id[u], dd$cle_pos[u])
}
