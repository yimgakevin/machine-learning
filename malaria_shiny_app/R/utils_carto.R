# =============================================================================
# R/utils_carto.R
# Cartographie de rang mondial : polygones GADM (cache local), agrégats
# par pays, jointures géographiques.
# =============================================================================

.gadm_env <- new.env(parent = emptyenv())

#' Charge et fusionne les polygones GADM du cache local (gadm_cache/)
#'
#' @param niveau 1 (régions/provinces) ou 2 (districts)
#' @return Objet sf avec GID_0, COUNTRY, NAME_1 [, NAME_2], geometry
#' @export
charger_polygones_gadm <- function(niveau = 1L) {
  cle <- paste0("L", as.integer(niveau))
  if (!is.null(.gadm_env[[cle]])) return(.gadm_env[[cle]])

  chemin <- getOption("malaria.gadm_dir", "gadm_cache")

  # ── Cache fusionné pré-construit (gadm_cache/_all_L2.rds) : lecture en
  # ~1 s au lieu de ~60 s (le rbind des 152 fichiers pays bloquait le
  # thread principal au premier flush et tuait le websocket) ──
  fusion <- file.path(chemin, paste0("_all_", cle, ".rds"))
  if (file.exists(fusion)) {
    out <- tryCatch(readRDS(fusion), error = function(e) NULL)
    if (!is.null(out) && inherits(out, "sf") && nrow(out) > 0) {
      rownames(out) <- NULL
      .gadm_env[[cle]] <- out
      return(out)
    }
  }

  motifs  <- list.files(chemin, pattern = paste0("_", cle, "[.]rds$"),
                        full.names = TRUE)
  if (length(motifs) == 0) return(NULL)

  poly <- lapply(motifs, function(f) {
    x <- tryCatch(readRDS(f), error = function(e) NULL)
    if (is.null(x)) return(NULL)
    # réinitialiser les rownames du data.frame ET du sfc AVANT toute
    # sous-sélection — sinon sf lève « get1index » (rownames dupliqués
    # dans les fichiers GADM du cache)
    rownames(x) <- NULL
    g <- tryCatch(sf::st_geometry(x), error = function(e) NULL)
    if (!is.null(g)) {
      rownames(g) <- NULL
      x <- sf::st_set_geometry(x, g)
    }
    garder <- intersect(c("GID_0", "COUNTRY", "NAME_1", "NAME_2", "geometry"),
                        names(x))
    x[, garder, drop = FALSE]
  })
  poly <- Filter(Negate(is.null), poly)
  if (!length(poly)) return(NULL)
  out <- do.call(rbind, poly)
  # rbind crée des row names dupliqués (« 1.1 », « 1.2 »…) : ils cassent la
  # sous-indexation sf (get1index). On les réinitialise.
  rownames(out) <- NULL
  g <- tryCatch(sf::st_geometry(out), error = function(e) NULL)
  if (!is.null(g)) {
    rownames(g) <- NULL
    out <- sf::st_set_geometry(out, g)
  }
  # Réparer les géométries invalides + désactiver S2 (le moteur sphérique
  # rejette certains anneaux GADM : « Loop ... is not valid »). En planaire
  # (GEOS) les prédicats passent — précision largement suffisante ici.
  out <- tryCatch(sf::st_make_valid(out), error = function(e) out)
  tryCatch(sf::sf_use_s2(FALSE), error = function(e) NULL)
  .gadm_env[[cle]] <- out
  out
}

# Correspondance noms de pays FR (notre base) → ISO3
PAYS_FR_VERS_ISO3 <- c(
  "Cameroun" = "CMR", "RD Congo" = "COD",
  "République démocratique du Congo" = "COD",
  "Nigeria" = "NGA", "Nigéria" = "NGA", "Ghana" = "GHA", "Kenya" = "KEN",
  "Inde" = "IND", "Myanmar" = "MMR", "Indonésie" = "IDN",
  "Brésil" = "BRA", "Haïti" = "HTI",
  "Papouasie-Nlle-Guinée" = "PNG", "Papouasie-Nouvelle-Guinée" = "PNG",
  "Yémen" = "YEM"
)

#' Extrait le code ISO3 d'un identifiant de district (motif ISO3-Dxx)
#' @param ids Vecteur d'identifiants (ex : "CMR-D01", "DIST_4")
#' @return Vecteur ISO3 (NA si non détectable)
extraire_iso3 <- function(ids) {
  iso <- sub("^([A-Z]{3})-.*$", "\\1", as.character(ids))
  iso[!grepl("^[A-Z]{3}$", iso)] <- NA
  iso
}

#' Agrège les cas par pays pour les choroplèthes mondiaux
#'
#' Le pays est déterminé par le préfixe ISO3 de district_id, puis par
#' correspondance du nom français de région (PAYS_FR_VERS_ISO3).
#'
#' @param df Data frame avec district_id, region_nom, cas_confirmes, deces,
#'   cas_testes, tpr
#' @return Data frame par pays : iso3, pays, cas_confirmes, deces, cas_testes,
#'   tpr_moyen
#' @export
agreger_par_pays <- function(df) {
  if (is.null(df) || nrow(df) == 0) return(NULL)

  iso <- if (!is.null(df$district_id)) extraire_iso3(df$district_id) else rep(NA_character_, nrow(df))
  par_nom <- unname(PAYS_FR_VERS_ISO3[as.character(df$region_nom)])
  iso <- ifelse(is.na(iso), par_nom, iso)

  d <- df
  d$iso3 <- iso
  # ── Fallback : jointure spatiale point-dans-polygone (GADM) ──
  # Quand ni l'ISO3 ni le nom FR du pays ne permettent d'attribuer le pays
  # (ex : régions sous-nationales comme « Extrême-Nord »), on utilise les
  # centroïdes de districts. Intersection fichier GADM par fichier GADM :
  # l'objet fusionné global déclenche un bug interne de sf (get1index).
  if (all(is.na(d$iso3)) &&
      all(c("latitude", "longitude") %in% names(d))) {
    cents <- tryCatch({
      dd <- d[!is.na(d$latitude) & !is.na(d$longitude), ]
      dd$cle_pos <- paste(round(dd$longitude, 2), round(dd$latitude, 2))
      agg_pt <- stats::aggregate(cbind(longitude, latitude) ~ cle_pos,
                                 data = dd, FUN = mean)
      sf::st_as_sf(agg_pt, coords = c("longitude", "latitude"),
                   crs = 4326, remove = FALSE)
    }, error = function(e) NULL)

    if (!is.null(cents) && nrow(cents) > 0) {
      cle_vers_pays <- stats::setNames(rep(NA_character_, nrow(cents)),
                                       cents$cle_pos)
      fichiers <- list.files("gadm_cache", pattern = "_L1[.]rds$",
                             full.names = TRUE)
      for (f in fichiers) {
        encore <- is.na(cle_vers_pays)
        if (!any(encore)) break
        un_pays <- tryCatch(readRDS(f), error = function(e) NULL)
        if (is.null(un_pays) || nrow(un_pays) == 0) next
        gid_pays <- un_pays$GID_0[1]
        j <- tryCatch(sf::st_intersects(cents, un_pays),
                      error = function(e) NULL)
        if (is.null(j)) next
        pour <- vapply(j, function(x)
          if (length(x)) un_pays$GID_0[x[1]] else NA_character_,
          character(1))
        names(pour) <- cents$cle_pos
        a_remplir <- encore & !is.na(pour)
        cle_vers_pays[names(pour)[a_remplir]] <- pour[a_remplir]
      }
      manquants <- is.na(d$iso3)
      d$iso3[manquants] <- unname(
        cle_vers_pays[paste(round(d$longitude[manquants], 2),
                            round(d$latitude[manquants], 2))])
    }
  }
  d <- d[!is.na(d$iso3), ]
  if (nrow(d) == 0) return(NULL)

  agg <- d |>
    dplyr::group_by(iso3) |>
    dplyr::summarise(
      cas_confirmes = sum(cas_confirmes, na.rm = TRUE),
      cas_testes    = sum(cas_testes,    na.rm = TRUE),
      deces         = sum(deces,         na.rm = TRUE),
      tpr_moyen     = ifelse(sum(cas_testes, na.rm = TRUE) > 0,
                             sum(cas_confirmes, na.rm = TRUE) /
                               sum(cas_testes, na.rm = TRUE),
                             NA_real_),
      .groups = "drop"
    )
  agg
}

#' Joint une agrégation par pays aux polygones GADM
#'
#' @param agg Data frame issu de agreger_par_pays() (colonne iso3)
#' @param poly Objet sf issu de charger_polygones_gadm()
#' @return sf des pays présents dans les données, avec les valeurs agrégées
#' @export
joindre_pays_polygones <- function(agg, poly = NULL,
                                   dossier = "gadm_cache") {
  if (is.null(agg) || is.null(poly)) return(NULL)

  # L'objet sf fusionné (rbind de 61 fichiers) est cassé pour la
  # sous-indexation (row names dupliqués + géométries composites) :
  # on reconstruit le résultat fichier par fichier.
  fichiers <- list.files(dossier, pattern = "_L1[.]rds$", full.names = TRUE)
  morceaux <- list()
  for (f in fichiers) {
    un_pays <- tryCatch(readRDS(f), error = function(e) NULL)
    if (is.null(un_pays) || nrow(un_pays) == 0) next
    gid <- un_pays$GID_0[1]
    if (!gid %in% agg$iso3) next
    vals <- agg[agg$iso3 == gid, , drop = FALSE]
    for (col in names(vals)) {
      if (col == "iso3") next
      un_pays[[col]] <- vals[[col]][1]
    }
    rownames(un_pays) <- NULL
    morceaux[[length(morceaux) + 1]] <- un_pays
  }
  if (!length(morceaux)) return(NULL)
  out <- do.call(rbind, morceaux)
  rownames(out) <- NULL
  out
}


# =============================================================================
# Agrégation générique point-dans-polygone (districts)
#
# Joint chaque observation individuelle au polygone GADM L2 qui la contient
# (st_intersects planaire — S2 désactivé dans charger_polygones_gadm), puis
# agrège les indicateurs par polygone. Indépendante des noms de districts :
# fonctionne même quand district_nom ne correspond pas à NAME_2.
# =============================================================================

#' Agrège les observations individuelles dans les polygones GADM L2 (districts)
#'
#' @param df tibble individuel avec latitude/longitude (colonnes dérivées
#'   cas_positif/deces_bin utilisées si présentes)
#' @param poly objet sf GADM niveau 2 (charger_polygones_gadm(2))
#' @return sf polygones avec Consultations, Positifs, Testes, Deces, Tpr
#' @export
agreger_districts_polygones <- function(df, poly) {
  if (is.null(df) || nrow(df) == 0 || is.null(poly) || nrow(poly) == 0) {
    return(NULL)
  }
  if (!all(c("latitude", "longitude") %in% names(df))) return(NULL)

  pts <- df[!is.na(df$latitude) & !is.na(df$longitude), , drop = FALSE]
  if (nrow(pts) == 0) return(NULL)

  pts_sf <- sf::st_as_sf(pts, coords = c("longitude", "latitude"),
                         crs = sf::st_crs(4326), remove = FALSE)
  # polygones valides + planaire
  poly_v <- tryCatch(sf::st_make_valid(poly), error = function(e) poly)

  # ── Restriction géographique : ne garder que les polygones intersectant
  # la bbox des points (le cache GADM L2 contient tous les pays — plus de
  # 9 000 polygones — la jointure complète serait lourde et fragile).
  poly_v <- tryCatch({
    bb_pts <- sf::st_bbox(pts_sf)
    bb_zone <- sf::st_bbox(
      c(xmin = bb_pts[["xmin"]] - 2, ymin = bb_pts[["ymin"]] - 2,
        xmax = bb_pts[["xmax"]] + 2, ymax = bb_pts[["ymax"]] + 2),
      crs = sf::st_crs(4326))
    bbox_sf <- sf::st_as_sfc(bb_zone)
    sel <- lengths(sf::st_intersects(poly_v, bbox_sf)) > 0
    poly_v[sel, , drop = FALSE]
  }, error = function(e) poly_v)
  if (nrow(poly_v) == 0) return(NULL)

  # indicateurs par point — robuste aux colonnes absentes selon le niveau
  # de données (individuel : test_TDR/goutte_epaisse ; agrégé : cas_confirmes)
  col_tdr <- dash_col(pts, c("test_TDR", "tdr"))
  col_gg <- dash_col(pts, c("goutte_epaisse"))
  col_dec <- dash_col(pts, c("deces", "evolution_clinique", "statut_suivi"))

  pos <- if ("cas_positif" %in% names(pts)) {
    as.numeric(pts$cas_positif %in% 1)
  } else if ("cas_confirmes" %in% names(pts) && is.numeric(pts$cas_confirmes)) {
    as.numeric(pts$cas_confirmes)
  } else if (!is.null(col_tdr) || !is.null(col_gg)) {
    p1 <- if (!is.null(col_tdr)) dash_positif(pts[[col_tdr]]) else logical(0)
    p2 <- if (!is.null(col_gg)) dash_positif(pts[[col_gg]]) else logical(0)
    as.numeric(if (length(p1) == nrow(pts)) p1 | p2 else
      if (length(p2) == nrow(pts)) p2 else rep(FALSE, nrow(pts)))
  } else rep(1, nrow(pts))

  dec <- if ("deces_bin" %in% names(pts)) as.numeric(pts$deces_bin %in% 1) else
    if (!is.null(col_dec)) as.numeric(dash_deces(pts[[col_dec]])) else
      if ("deces" %in% names(pts) && is.numeric(pts$deces)) as.numeric(pts$deces) else
        rep(0, nrow(pts))

  testes <- if (!is.null(col_tdr)) {
    as.numeric(!is.na(pts[[col_tdr]]) & pts[[col_tdr]] != "")
  } else if ("cas_testes" %in% names(pts) && is.numeric(pts$cas_testes)) {
    as.numeric(pts$cas_testes)
  } else rep(1, nrow(pts))

  pts_sf$consult <- 1
  pts_sf$pos <- pos
  pts_sf$test <- testes
  pts_sf$dec <- dec

  # jointure spatiale point → polygone
  joins <- tryCatch(
    sf::st_intersects(pts_sf, poly_v, sparse = TRUE),
    error = function(e) NULL
  )
  if (is.null(joins)) return(NULL)
  idx <- vapply(joins, function(j) if (length(j) > 0) j[1] else NA_integer_,
                integer(1))
  pts_sf$poly_idx <- idx

  aggs <- lapply(seq_len(nrow(poly_v)), function(i) {
    sub <- pts_sf[!is.na(pts_sf$poly_idx) & pts_sf$poly_idx == i, , drop = FALSE]
    data.frame(
      Consultations = nrow(sub),
      Positifs = sum(sub$pos, na.rm = TRUE),
      Testes = sum(sub$test, na.rm = TRUE),
      Deces = sum(sub$dec, na.rm = TRUE)
    )
  })
  agg <- do.call(rbind, aggs)
  out <- poly_v
  out$Consultations <- agg$Consultations
  out$Positifs <- agg$Positifs
  out$Testes <- agg$Testes
  out$Deces <- agg$Deces
  out$Tpr <- ifelse(out$Testes > 0, round(100 * out$Positifs / out$Testes, 1), NA_real_)
  # conserver les polygones avec au moins une observation en premier
  out <- out[order(-out$Consultations), ]
  out
}
