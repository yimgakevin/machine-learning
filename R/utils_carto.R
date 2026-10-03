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
  motifs  <- list.files(chemin, pattern = paste0("_", cle, "[.]rds$"),
                        full.names = TRUE)
  if (length(motifs) == 0) return(NULL)

  poly <- lapply(motifs, function(f) {
    x <- tryCatch(readRDS(f), error = function(e) NULL)
    if (is.null(x)) return(NULL)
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

