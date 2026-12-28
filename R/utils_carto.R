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

  # Moteur planaire (GEOS) : les anneaux GADM sont parfois invalides pour S2
  # (« Loop ... is not valid »). Désactivé AVANT toute opération spatiale.
  tryCatch(suppressMessages(sf::sf_use_s2(FALSE)), error = function(e) NULL)

  chemin <- getOption("malaria.gadm_dir", "gadm_cache")

  # ── Cache fusionné pré-construit (gadm_cache/_all_L2.rds / _all_L1.rds) :
  # lecture en ~0,2–0,6 s au lieu de ~60 s (le rbind des 152 fichiers pays
  # bloquait le thread principal au premier flush et tuait le websocket).
  # Les objets fusionnés sont déjà réparés (st_make_valid) à la construction.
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
  # exclure les caches fusionnés/auxiliaires (_all_L*.rds, _pays_index.rds)
  motifs <- motifs[!startsWith(basename(motifs), "_")]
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
  # S2 a déjà été désactivé en tête de fonction.
  out <- tryCatch(sf::st_make_valid(out), error = function(e) out)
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

#' Dérive les indicateurs positifs / testés / décès selon le niveau de données
#'
#' Gère les jeux agrégés (cas_confirmes, cas_testes, deces numériques) et
#' individuels (cas_positif, test_TDR/goutte_epaisse, deces_bin,
#' evolution_clinique). Utilisé par les agrégations pays et districts.
#' @noRd
.indicateurs_points <- function(d) {
  n <- nrow(d)
  col_tdr <- dash_col(d, c("test_TDR", "tdr"))
  col_gg  <- dash_col(d, c("goutte_epaisse"))
  col_dec <- dash_col(d, c("deces", "evolution_clinique", "statut_suivi"))

  # Aucune valeur inventée : colonne absente / vide -> NA (jamais 1 ni 0).
  pos <- if ("cas_positif" %in% names(d)) {
    p <- as.numeric(dash_est_positif(d))
    if (all(is.na(p)) && "cas_confirmes" %in% names(d) &&
        is.numeric(d$cas_confirmes)) {
      as.numeric(d$cas_confirmes)
    } else p
  } else if (!is.null(col_tdr) || !is.null(col_gg)) {
    as.numeric(dash_est_positif(d))
  } else if ("cas_confirmes" %in% names(d) && is.numeric(d$cas_confirmes)) {
    as.numeric(d$cas_confirmes)
  } else rep(NA_real_, n)

  dec <- if ("deces_bin" %in% names(d)) {
    v <- suppressWarnings(as.numeric(d$deces_bin))
    ifelse(is.na(v), NA_real_, as.numeric(v == 1))
  } else if ("deces" %in% names(d) && is.numeric(d$deces)) {
    as.numeric(d$deces)
  } else if (!is.null(col_dec)) {
    as.numeric(dash_deces(d[[col_dec]]))
  } else rep(NA_real_, n)

  testes <- if ("cas_testes" %in% names(d) && is.numeric(d$cas_testes)) {
    as.numeric(d$cas_testes)
  } else if (!is.null(col_tdr) || !is.null(col_gg)) {
    as.numeric(dash_est_teste(d))
  } else rep(NA_real_, n)

  list(pos = pos, testes = testes, dec = dec)
}

# Somme NA-safe : NA_real_ si le vecteur est absent ou entièrement non renseigné
.carto_somme <- function(x) {
  if (is.null(x)) return(NA_real_)
  x <- suppressWarnings(as.numeric(x))
  if (length(x) == 0 || all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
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
      # Jointure sur le cache fusionné L1 (lu en ~0,2 s et mémorisé) au lieu
      # de relire séquentiellement les 61 fichiers pays (~10 s).
      poly1 <- tryCatch(charger_polygones_gadm(1), error = function(e) NULL)
      if (!is.null(poly1) && nrow(poly1) > 0 && "GID_0" %in% names(poly1)) {
        j <- tryCatch(suppressWarnings(sf::st_intersects(cents, poly1)),
                      error = function(e) NULL)
        if (!is.null(j)) {
          pour <- vapply(j, function(x)
            if (length(x)) poly1$GID_0[x[1]] else NA_character_,
            character(1))
          cle_vers_pays <- stats::setNames(pour, cents$cle_pos)
        }
      }
      manquants <- is.na(d$iso3)
      d$iso3[manquants] <- unname(
        cle_vers_pays[paste(round(d$longitude[manquants], 2),
                            round(d$latitude[manquants], 2))])
    }
  }
  d <- d[!is.na(d$iso3), ]
  if (nrow(d) == 0) return(NULL)

  ind <- .indicateurs_points(d)
  d$.carto_pos <- ind$pos
  d$.carto_test <- ind$testes
  d$.carto_dec <- ind$dec

  agg <- d |>
    dplyr::group_by(iso3) |>
    dplyr::summarise(
      cas_confirmes = .carto_somme(.carto_pos),
      cas_testes    = .carto_somme(.carto_test),
      deces         = .carto_somme(.carto_dec),
      consultations = dplyr::n(),
      tpr_moyen     = ifelse(!is.na(cas_testes) & cas_testes > 0 &
                               !is.na(cas_confirmes),
                             cas_confirmes / cas_testes, NA_real_),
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
  if (is.null(agg) || is.null(poly) || nrow(poly) == 0) return(NULL)
  if (!"GID_0" %in% names(poly)) return(NULL)

  # Le cache fusionné L1 est déjà réparé (rownames réinitialisés, géométries
  # valides) : plus besoin de relire les 61 fichiers pays un par un.
  sub <- poly[poly$GID_0 %in% agg$iso3, , drop = FALSE]
  if (nrow(sub) == 0) return(NULL)
  rownames(sub) <- NULL
  m <- match(sub$GID_0, agg$iso3)
  for (col in setdiff(names(agg), "iso3")) {
    sub[[col]] <- agg[[col]][m]
  }
  sub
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

  # Moteur planaire : indispensable sur les géométries GADM (S2 rejette
  # certains anneaux : « Loop ... is not valid »).
  tryCatch(suppressMessages(sf::sf_use_s2(FALSE)), error = function(e) NULL)

  pts_sf <- sf::st_as_sf(pts, coords = c("longitude", "latitude"),
                         crs = sf::st_crs(4326), remove = FALSE)

  # ── Restriction géographique AVANT st_make_valid : le cache GADM L2
  # contient tous les pays (9 300+ polygones). On ne répare (st_make_valid)
  # que la petite sélection intersectant la bbox des points (+0,25°) :
  # ~0,1 s au lieu de ~17 s sur le monde entier.
  poly_v <- tryCatch({
    bb_pts <- sf::st_bbox(pts_sf)
    bb_zone <- sf::st_bbox(
      c(xmin = bb_pts[["xmin"]] - 0.25, ymin = bb_pts[["ymin"]] - 0.25,
        xmax = bb_pts[["xmax"]] + 0.25, ymax = bb_pts[["ymax"]] + 0.25),
      crs = sf::st_crs(4326))
    bbox_sf <- sf::st_as_sfc(bb_zone)
    sel <- tryCatch(
      lengths(suppressWarnings(sf::st_intersects(poly, bbox_sf))) > 0,
      error = function(e) {
        # Repli si une géométrie invalide bloque le prédicat : réparer
        # l'ensemble (rare, coûteux) puis filtrer.
        pv <- sf::st_make_valid(poly)
        lengths(suppressWarnings(sf::st_intersects(pv, bbox_sf))) > 0
      })
    sub <- poly[sel, , drop = FALSE]
    if (nrow(sub) == 0) return(NULL)
    sf::st_make_valid(sub)
  }, error = function(e) NULL)
  if (is.null(poly_v) || nrow(poly_v) == 0) return(NULL)

  # indicateurs par point - robuste aux colonnes absentes selon le niveau
  # de données (individuel : test_TDR/goutte_epaisse ; agrégé : cas_confirmes)
  ind <- .indicateurs_points(pts)
  pos <- ind$pos
  testes <- ind$testes
  dec <- ind$dec

  pts_sf$consult <- 1
  pts_sf$pos <- pos
  pts_sf$test <- testes
  pts_sf$dec <- dec

  # jointure spatiale point → polygone (planaire)
  joins <- tryCatch(
    suppressWarnings(sf::st_intersects(pts_sf, poly_v, sparse = TRUE)),
    error = function(e) NULL
  )
  if (is.null(joins)) return(NULL)
  idx <- vapply(joins, function(j) if (length(j) > 0) j[1] else NA_integer_,
                integer(1))

  # agrégation vectorisée par polygone (évite n sous-data.frames)
  n_poly <- nrow(poly_v)
  ok <- !is.na(idx)
  grp <- factor(idx[ok], levels = seq_len(n_poly))
  sum_by_poly <- function(v) {
    out_v <- rep(NA_real_, n_poly)
    if (!any(ok)) return(out_v)
    rs <- rowsum(as.numeric(v[ok]), group = grp, reorder = TRUE,
                 na.rm = FALSE)
    out_v[as.integer(rownames(rs))] <- rs[, 1]
    out_v
  }
  out <- poly_v
  out$Consultations <- tabulate(idx[ok], nbins = n_poly)
  out$Positifs <- sum_by_poly(pos)
  out$Testes <- sum_by_poly(testes)
  out$Deces <- sum_by_poly(dec)
  out$Tpr <- ifelse(out$Testes > 0, round(100 * out$Positifs / out$Testes, 1), NA_real_)
  # conserver les polygones avec au moins une observation en premier
  out <- out[order(-out$Consultations), ]
  out
}
