# =============================================================================
# R/profil_regional_figure.R
# Rendu « infographie décideur » : choroplèthe régional (GADM Admin 1) +
# fiches régionales empilées (bandeau teinté, barres, badges de variables).
# Un seul ggplot en coordonnées canvas 0..100 x 0..H (unités homogènes).
# NA-safe : valeur absente -> gris + « N/D », jamais 0 inventé.
# =============================================================================

# Formate un vecteur de valeurs selon le type d'indicateur
profil_fmt_vec <- function(v, type = "num") {
  vapply(v, function(x) profil_fmt(x, type), character(1), USE.NAMES = FALSE)
}

# Pas « rond » pour la grille de coordonnées (1, 2 ou 5 x 10^k)
profil_pas_grille <- function(span, cible = 5) {
  if (!is.finite(span) || span <= 0) return(1)
  brut <- span / max(1, cible)
  mag <- 10^floor(log10(brut))
  m <- brut / mag
  pas <- if (m <= 1.5) 1 else if (m <= 3.5) 2 else if (m <= 7.5) 5 else 10
  pas * mag
}

# Distance « ronde » (en km) pour l'échelle : 1, 2 ou 5 x 10^k
profil_echelle_ronde <- function(km) {
  if (!is.finite(km) || km <= 0) return(100)
  mag <- 10^floor(log10(km))
  m <- km / mag
  mult <- if (m >= 5) 5 else if (m >= 2) 2 else 1
  mult * mag
}

# Formate un nombre de degrés sans décimale inutile
profil_degre <- function(x, pos = c("E", "O"), neg = c("N", "S")) {
  if (length(x) == 0 || is.na(x)) return("")
  v <- abs(x)
  txt <- trimws(formatC(v, format = "fg", digits = 6))
  # Retirer seulement les zéros décimaux (10 reste « 10 », 12.0 devient « 12 »)
  if (grepl(".", txt, fixed = TRUE)) {
    txt <- sub("0+$", "", txt)
    txt <- sub("[.]$", "", txt)
  }
  paste0(txt, "\u00b0", if (x >= 0) pos[1] else neg[1])
}

#' Construit la figure « Profil régional » complète
#'
#' @param prep Objet retourné par \code{profil_preparer()} (worker)
#' @param var_carte Identifiant catalogue de la variable choroplèthe
#' @param vars_fiches Vecteur d'identifiants catalogue pour les fiches
#' @param palette ylorrd | viridis | bleus | spectral
#' @param tri lat (Nord -> Sud) | nom | valeur
#' @param etiquettes Afficher les étiquettes de régions sur la carte
#' @param rappels Tracer les lignes de rappel carte -> fiches
#' @param max_fiches Nombre maximal de fiches affichées (défaut 12)
#' @return list(plot, height_unit, width_in, meta) ou NULL si non traçable
profil_construire_figure <- function(prep, var_carte, vars_fiches,
                                     palette = "ylorrd", tri = "lat",
                                     etiquettes = TRUE, rappels = TRUE,
                                     max_fiches = 12L) {
  if (is.null(prep) || !isTRUE(prep$ok)) return(NULL)
  cat_df <- prep$catalogue
  reg <- prep$regions
  if (is.null(cat_df) || !is.data.frame(cat_df) || nrow(cat_df) == 0 ||
      is.null(reg) || !is.data.frame(reg) || nrow(reg) == 0) return(NULL)
  reg <- reg[!is.na(reg$n_obs) & reg$n_obs > 0, , drop = FALSE]
  if (nrow(reg) == 0) return(NULL)

  ids_cat <- as.character(cat_df$id)
  if (is.null(var_carte) || length(var_carte) != 1 || !var_carte %in% ids_cat) {
    var_carte <- ids_cat[1]
  }
  if (!var_carte %in% names(reg) || all(is.na(reg[[var_carte]]))) return(NULL)

  vars_fiches <- as.character(vars_fiches %||% character(0))
  vars_fiches <- unique(vars_fiches[vars_fiches %in% ids_cat])
  # Ne garder que les variables ayant au moins une valeur
  vars_fiches <- vars_fiches[vapply(vars_fiches, function(v) {
    v %in% names(reg) && any(!is.na(reg[[v]]))
  }, logical(1))]
  if (length(vars_fiches) == 0) vars_fiches <- var_carte
  # La variable de la carte est toujours disponible dans les fiches
  if (!var_carte %in% vars_fiches) vars_fiches <- c(var_carte, vars_fiches)

  meta_de <- function(id) cat_df[ match(id, ids_cat), , drop = FALSE ]
  meta_carte <- meta_de(var_carte)

  # ── Tri et sélection des fiches ─────────────────────────────────────────
  if (identical(tri, "nom")) {
    ord <- order(reg$NAME_1)
  } else if (identical(tri, "valeur")) {
    ord <- order(-reg[[var_carte]], reg$NAME_1, na.last = TRUE)
  } else {
    ord <- order(-reg$lat, reg$NAME_1, na.last = TRUE)
  }
  reg <- reg[ord, , drop = FALSE]
  n_dispo <- nrow(reg)
  max_fiches <- max(1L, as.integer(max_fiches %||% 12L))
  cards <- utils::head(reg, max_fiches)
  n_autres <- max(0L, n_dispo - nrow(cards))
  n_cards <- nrow(cards)

  primary_id <- vars_fiches[1]
  chip_ids <- vars_fiches[-1]
  chip_max <- 8L
  shown_chips <- utils::head(chip_ids, chip_max)
  n_extra_vars <- max(0L, length(chip_ids) - length(shown_chips))

  cat_meta <- lapply(vars_fiches, meta_de)
  names(cat_meta) <- vars_fiches

  # ── Couleurs de la carte ────────────────────────────────────────────────
  pal_name <- if (is.character(palette) && length(palette) == 1) palette else "ylorrd"
  vals_carte <- as.numeric(reg[[var_carte]])
  rng <- suppressWarnings(range(vals_carte, na.rm = TRUE))
  if (!all(is.finite(rng))) return(NULL)
  if (rng[2] <= rng[1]) rng <- c(rng[1] - 1e-9, rng[2] + 1e-9)
  map_cols_pal <- profil_palette_fun(pal_name)
  norm_pos <- function(v) pmin(1, pmax(0, (v - rng[1]) / (rng[2] - rng[1])))
  col_de_val <- function(v) {
    out <- rep("#d9d9d9", length(v))
    ok <- !is.na(v)
    if (any(ok)) {
      out[ok] <- map_cols_pal[pmin(256, pmax(1, round(norm_pos(v[ok]) * 255) + 1))]
    }
    out
  }
  reg_cols <- col_de_val(vals_carte)
  names(reg_cols) <- reg$GID_1

  # ── Dimensions du canvas ────────────────────────────────────────────────
  n_rows_chips <- ceiling(length(shown_chips) / 2)
  header_h <- 2.4
  primary_h <- 2.2
  chip_h <- 1.5
  chip_gap <- 0.45
  card_h <- 2.4 + 2.2 + 0.15 + n_rows_chips * chip_h +
    max(0, n_rows_chips - 1) * chip_gap + 0.75
  card_h <- max(5.8, card_h)
  gap_cards <- 1.35
  top_cards <- 1.4
  bottom_res <- 3.4
  H <- max(74, top_cards + n_cards * card_h + (n_cards - 1) * gap_cards + bottom_res)

  xm_l <- 2; xm_r <- 59
  y_pb <- 2; p_top <- H - 4.6
  xc_l <- 61.2; xc_r <- 99.4

  # ── Projection du pays et des voisins dans le panneau carte ─────────────
  bb <- prep$bbox
  if (is.null(bb)) {
    bb <- c(xmin = min(prep$poly_df$lon, na.rm = TRUE),
            xmax = max(prep$poly_df$lon, na.rm = TRUE),
            ymin = min(prep$poly_df$lat, na.rm = TRUE),
            ymax = max(prep$poly_df$lat, na.rm = TRUE))
  }
  lon_c <- mean(c(bb[["xmin"]], bb[["xmax"]]))
  lat_c <- mean(c(bb[["ymin"]], bb[["ymax"]]))
  kx <- max(0.2, cos(lat_c * pi / 180))
  inner <- list(xmin = xm_l + 2.4, xmax = xm_r - 2.4,
                ymin = y_pb + 7.4, ymax = p_top - 1.8)
  if (inner$ymax <= inner$ymin) inner$ymax <- inner$ymin + 10
  px_poly <- (prep$poly_df$lon - lon_c) * kx
  py_poly <- (prep$poly_df$lat - lat_c)
  cx0 <- mean(range(px_poly, na.rm = TRUE))
  cy0 <- mean(range(py_poly, na.rm = TRUE))
  sx <- diff(range(px_poly, na.rm = TRUE))
  sy <- diff(range(py_poly, na.rm = TRUE))
  if (!is.finite(sx) || sx <= 0) sx <- 1
  if (!is.finite(sy) || sy <= 0) sy <- 1
  sc <- min((inner$xmax - inner$xmin) / sx,
            (inner$ymax - inner$ymin) / sy) * 0.95
  ox <- mean(c(inner$xmin, inner$xmax))
  oy <- mean(c(inner$ymin, inner$ymax)) + 0.4
  tx <- function(lon) ox + ((lon - lon_c) * kx - cx0) * sc
  ty <- function(lat) oy + ((lat - lat_c) - cy0) * sc

  poly_df <- prep$poly_df
  poly_df$x <- tx(poly_df$lon)
  poly_df$y <- ty(poly_df$lat)
  poly_df$fillmap <- reg_cols[as.character(poly_df$id)]
  poly_df$fillmap[is.na(poly_df$fillmap)] <- "#d9d9d9"

  boundary_df <- prep$boundary_df
  if (!is.null(boundary_df) && nrow(boundary_df) > 0) {
    boundary_df$x <- tx(boundary_df$lon)
    boundary_df$y <- ty(boundary_df$lat)
  }

  vois_df <- prep$voisins_df
  if (!is.null(vois_df) && nrow(vois_df) > 0) {
    vois_df$x <- tx(vois_df$lon)
    vois_df$y <- ty(vois_df$lat)
  } else {
    vois_df <- NULL
  }

  # ── Fond, grille, voisins, masques hors panneau ─────────────────────────
  layers <- list()
  layers[[length(layers) + 1L]] <- ggplot2::annotate(
    "rect", xmin = xm_l, xmax = xm_r, ymin = y_pb, ymax = p_top,
    fill = "#e6f0f4", colour = NA
  )

  # Grille de coordonnées (lon/lat) bornée au panneau
  lon_min_p <- lon_c + (xm_l + 0.6 - ox) / sc / kx + cx0 / kx
  lon_max_p <- lon_c + (xm_r - 0.6 - ox) / sc / kx + cx0 / kx
  lat_min_p <- lat_c + (y_pb + 0.6 - oy) / sc + cy0
  lat_max_p <- lat_c + (p_top - 0.6 - oy) / sc + cy0
  pas_lon <- profil_pas_grille(lon_max_p - lon_min_p, 5)
  pas_lat <- profil_pas_grille(lat_max_p - lat_min_p, 5)
  lons <- seq(ceiling(lon_min_p / pas_lon) * pas_lon, lon_max_p, by = pas_lon)
  lats <- seq(ceiling(lat_min_p / pas_lat) * pas_lat, lat_max_p, by = pas_lat)
  grille_seg <- rbind(
    if (length(lons)) data.frame(x = tx(lons), xend = tx(lons),
                                 y = y_pb + 0.15, yend = p_top - 0.15) else NULL,
    if (length(lats)) data.frame(x = xm_l + 0.15, xend = xm_r - 0.15,
                                 y = ty(lats), yend = ty(lats)) else NULL
  )
  if (!is.null(grille_seg) && nrow(grille_seg) > 0) {
    layers[[length(layers) + 1L]] <- ggplot2::geom_segment(
      data = grille_seg,
      ggplot2::aes(x = x, y = y, xend = xend, yend = yend),
      colour = "#c4d3da", linewidth = 0.22
    )
  }

  if (!is.null(vois_df)) {
    layers[[length(layers) + 1L]] <- ggplot2::geom_polygon(
      data = vois_df,
      ggplot2::aes(x = x, y = y, group = piece),
      fill = "#e9e5da", colour = "#c7c3b8", linewidth = 0.12
    )
  }

  # Masques blancs : le débordement des voisins est rogné au panneau
  masks <- data.frame(
    xmin = c(0, xm_r, xm_l, xm_l),
    xmax = c(xm_l, 100, xm_r, xm_r),
    ymin = c(0, 0, 0, p_top),
    ymax = c(H, H, y_pb, H)
  )
  layers[[length(layers) + 1L]] <- ggplot2::geom_rect(
    data = masks,
    ggplot2::aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
    fill = "#ffffff", colour = NA
  )
  layers[[length(layers) + 1L]] <- ggplot2::annotate(
    "rect", xmin = xm_l, xmax = xm_r, ymin = y_pb, ymax = p_top,
    fill = NA, colour = "#b4c3ca", linewidth = 0.35
  )
  # Libellés des degrés (longitudes en haut, latitudes à gauche)
  if (length(lons)) {
    lo <- lons[tx(lons) > xm_l + 3 & tx(lons) < xm_r - 4.5]
    if (length(lo)) {
      layers[[length(layers) + 1L]] <- ggplot2::annotate(
        "text", x = tx(lo), y = p_top - 1.05,
        label = vapply(lo, profil_degre, character(1), pos = "E", neg = "O"),
        size = 1.95, colour = "#7d939d"
      )
    }
  }
  if (length(lats)) {
    la <- lats[ty(lats) > y_pb + 1.2 & ty(lats) < p_top - 3.5]
    if (length(la)) {
      layers[[length(layers) + 1L]] <- ggplot2::annotate(
        "text", x = xm_l + 0.7, y = ty(la),
        label = vapply(la, profil_degre, character(1), pos = "N", neg = "S"),
        hjust = 0, size = 1.95, colour = "#7d939d"
      )
    }
  }

  # ── Polygones du pays (choroplèthe) ─────────────────────────────────────
  layers[[length(layers) + 1L]] <- ggplot2::geom_polygon(
    data = poly_df,
    ggplot2::aes(x = x, y = y, group = piece, fill = fillmap),
    colour = "#ffffff", linewidth = 0.32
  )
  if (!is.null(boundary_df) && nrow(boundary_df) > 0) {
    layers[[length(layers) + 1L]] <- ggplot2::geom_polygon(
      data = boundary_df,
      ggplot2::aes(x = x, y = y, group = piece),
      fill = NA, colour = "#3f3f3f", linewidth = 0.62
    )
  }

  # ── Fiches : géométrie (carte, bandeau, barre, badges) ──────────────────
  top_i <- H - top_cards - (seq_len(n_cards) - 1) * (card_h + gap_cards)
  bot_i <- top_i - card_h
  y_hdr <- top_i - 1.25
  y_prim <- top_i - header_h - primary_h / 2 - 0.05

  val_primary <- as.numeric(cards[[primary_id]])
  meta_primary <- cat_meta[[primary_id]]
  type_primary <- meta_primary$type[[1]][1]
  fmt_primary <- profil_fmt_vec(val_primary, type_primary)
  vmax_p <- suppressWarnings(max(val_primary, na.rm = TRUE))
  if (!is.finite(vmax_p)) vmax_p <- 1
  denom_primary <- if (identical(type_primary, "pct")) max(100, vmax_p) else max(vmax_p, 1e-9)
  prop_primary <- ifelse(is.na(val_primary), NA_real_,
                         pmin(1, pmax(0, val_primary / denom_primary)))

  cards_df <- data.frame(
    i = seq_len(n_cards),
    GID_1 = cards$GID_1, NAME_1 = cards$NAME_1,
    lon = cards$lon, lat = cards$lat, n_obs = cards$n_obs,
    col = reg_cols[cards$GID_1],
    stringsAsFactors = FALSE
  )
  cards_df$col[is.na(cards_df$col)] <- "#bdbdbd"
  cards_df$x <- tx(cards_df$lon); cards_df$y <- ty(cards_df$lat)
  cards_df$top <- top_i; cards_df$bot <- bot_i; cards_df$y_hdr <- y_hdr
  cards_df$y_prim <- y_prim
  cards_df$primary_val <- val_primary
  cards_df$primary_txt <- fmt_primary
  cards_df$primary_prop <- prop_primary
  cards_df$primary_col <- cards_df$col
  cards_df$primary_na <- is.na(val_primary)
  cards_df$primary_txt_col <- ifelse(cards_df$primary_na, "#8a8a8a",
                                     profil_melanger(cards_df$col, "#000000", 0.55))
  cards_df$header_fill <- profil_melanger(cards_df$col, "#ffffff", 0.80)
  cards_df$obs_txt <- paste0(profil_fmt_vec(cards_df$n_obs, "n"), " ", prep$unite_obs)

  # Lignes de rappel carte -> fiche
  if (isTRUE(rappels)) {
    layers[[length(layers) + 1L]] <- ggplot2::geom_segment(
      data = cards_df,
      ggplot2::aes(x = x, y = y, xend = xc_l, yend = y_hdr),
      colour = "#7f7f7f", linewidth = 0.32, alpha = 0.8
    )
    layers[[length(layers) + 1L]] <- ggplot2::geom_point(
      data = cards_df, ggplot2::aes(x = x, y = y),
      shape = 21, size = 1.5, fill = "#ffffff", colour = "#4d4d4d", stroke = 0.55
    )
  }

  # ── Étiquettes des régions sur la carte ─────────────────────────────────
  regions_all <- prep$regions_all
  if (isTRUE(etiquettes) && !is.null(regions_all) && nrow(regions_all) > 0) {
    ra <- regions_all
    ra$val <- reg[[var_carte]][match(ra$GID_1, reg$GID_1)]
    ra$val_txt <- profil_fmt_vec(ra$val, meta_carte$type[[1]][1])
    ra$col <- col_de_val(ra$val)
    ra$x <- tx(ra$lon); ra$y <- ty(ra$lat)
    ra$name_up <- toupper(as.character(ra$NAME_1))
    ra$txt_col <- ifelse(is.na(ra$val), "#8a8a8a",
                         profil_melanger(ra$col, "#000000", 0.45))
    ra$w <- pmax(nchar(ra$name_up) * 0.36, nchar(ra$val_txt) * 0.62) + 1.6
    ra$h <- 4.0
    layers[[length(layers) + 1L]] <- ggplot2::geom_rect(
      data = ra,
      ggplot2::aes(xmin = x - w / 2, xmax = x + w / 2,
                   ymin = y - h / 2, ymax = y + h / 2),
      fill = "#ffffff", colour = NA, alpha = 0.72
    )
    layers[[length(layers) + 1L]] <- ggplot2::geom_text(
      data = ra, ggplot2::aes(x = x, y = y + 0.95, label = name_up),
      size = 2.35, fontface = "bold", colour = "#3a3a3a"
    )
    layers[[length(layers) + 1L]] <- ggplot2::geom_text(
      data = ra, ggplot2::aes(x = x, y = y - 0.95, label = val_txt, colour = txt_col),
      size = 3.7, fontface = "bold"
    )
  }

  # États voisins (libellés discrets)
  lab_vois <- prep$voisins_labels
  if (!is.null(lab_vois) && nrow(lab_vois) > 0) {
    lab_vois$x <- tx(lab_vois$lon); lab_vois$y <- ty(lab_vois$lat)
    bb_x <- range(poly_df$x, na.rm = TRUE); bb_y <- range(poly_df$y, na.rm = TRUE)
    dedans_pays <- lab_vois$x > bb_x[1] & lab_vois$x < bb_x[2] &
      lab_vois$y > bb_y[1] & lab_vois$y < bb_y[2]
    lab_vois <- lab_vois[!dedans_pays &
                           lab_vois$x > xm_l + 1 & lab_vois$x < xm_r - 1 &
                           lab_vois$y > y_pb + 1 & lab_vois$y < p_top - 1, , drop = FALSE]
    if (nrow(lab_vois) > 0) {
      layers[[length(layers) + 1L]] <- ggplot2::geom_text(
        data = lab_vois,
        ggplot2::aes(x = x, y = y, label = toupper(as.character(nom))),
        size = 2.6, colour = "#96938b", fontface = "bold", alpha = 0.9
      )
    }
  }

  # ── Légende, échelle, flèche du nord ────────────────────────────────────
  lx0 <- 4.2; lx1 <- 27.2
  ly0 <- 4.9; ly1 <- 5.9
  n_tiles <- 72L
  leg <- data.frame(
    xmin = seq(lx0, lx1, length.out = n_tiles + 1)[-(n_tiles + 1)],
    xmax = seq(lx0, lx1, length.out = n_tiles + 1)[-1],
    fill = map_cols_pal[round(seq(1, 256, length.out = n_tiles))]
  )
  layers[[length(layers) + 1L]] <- ggplot2::geom_rect(
    data = leg,
    ggplot2::aes(xmin = xmin, xmax = xmax, ymin = ly0, ymax = ly1),
    fill = leg$fill, colour = NA
  )
  layers[[length(layers) + 1L]] <- ggplot2::annotate(
    "rect", xmin = lx0, xmax = lx1, ymin = ly0, ymax = ly1,
    fill = NA, colour = "#b8b8b8", linewidth = 0.3
  )
  layers[[length(layers) + 1L]] <- ggplot2::annotate(
    "text", x = lx0, y = ly1 + 1.05, label = profil_tronquer(meta_carte$libelle[[1]], 42),
    hjust = 0, size = 2.9, fontface = "bold", colour = "#3a3a3a"
  )
  layers[[length(layers) + 1L]] <- ggplot2::annotate(
    "text", x = lx0, y = ly0 - 0.9, label = profil_fmt_axe(rng[1], meta_carte$type[[1]][1]),
    hjust = 0, size = 2.4, colour = "#555555"
  )
  layers[[length(layers) + 1L]] <- ggplot2::annotate(
    "text", x = lx1, y = ly0 - 0.9, label = profil_fmt_axe(rng[2], meta_carte$type[[1]][1]),
    hjust = 1, size = 2.4, colour = "#555555"
  )

  # Pastille N/D si au moins une région sans valeur
  any_na <- FALSE
  if (!is.null(regions_all) && nrow(regions_all) > 0) {
    v_ra <- reg[[var_carte]][match(regions_all$GID_1, reg$GID_1)]
    any_na <- any(is.na(v_ra))
  }
  if (any_na) {
    nd_x <- lx1 + 2.4
    layers[[length(layers) + 1L]] <- ggplot2::annotate(
      "rect", xmin = nd_x, xmax = nd_x + 2.0, ymin = ly0, ymax = ly1,
      fill = "#d9d9d9", colour = "#b5b5b5", linewidth = 0.3
    )
    layers[[length(layers) + 1L]] <- ggplot2::annotate(
      "text", x = nd_x + 2.6, y = (ly0 + ly1) / 2, label = "N/D",
      hjust = 0, size = 2.6, colour = "#6f6f6f"
    )
  }

  # Échelle kilométrique
  span_km <- diff(range(c(bb[["ymin"]], bb[["ymax"]]))) * 111.32
  km_nice <- profil_echelle_ronde(span_km * 0.22)
  len_units <- (km_nice / 111.32) * sc
  max_len <- 15
  while (len_units > max_len && km_nice > 1) {
    km_nice <- profil_echelle_ronde(km_nice * 0.5)
    len_units <- (km_nice / 111.32) * sc
  }
  xs <- 40.8; ysb <- 5.1
  layers[[length(layers) + 1L]] <- ggplot2::annotate(
    "segment", x = xs, xend = xs + len_units, y = ysb, yend = ysb,
    colour = "#333333", linewidth = 0.65
  )
  ticks_x <- c(xs, xs + len_units / 2, xs + len_units)
  layers[[length(layers) + 1L]] <- ggplot2::annotate(
    "segment", x = ticks_x, xend = ticks_x,
    y = ysb - 0.35, yend = ysb + 0.45, colour = "#333333", linewidth = 0.5
  )
  layers[[length(layers) + 1L]] <- ggplot2::annotate(
    "text", x = ticks_x, y = ysb + 1.05,
    label = c("0", profil_fmt(km_nice / 2, "n"), paste0(profil_fmt(km_nice, "n"), " km")),
    size = 2.3, colour = "#444444"
  )
  layers[[length(layers) + 1L]] <- ggplot2::annotate(
    "text", x = xs + len_units / 2, y = ysb - 0.95, label = "kilomètres",
    size = 2.15, colour = "#777777"
  )

  # Flèche du nord
  nx <- xm_r - 2.1; ny <- p_top - 2.9
  layers[[length(layers) + 1L]] <- ggplot2::annotate(
    "text", x = nx, y = ny + 1.45, label = "N", size = 3.0, fontface = "bold",
    colour = "#2f2f2f"
  )
  fleche <- data.frame(
    x = c(nx, nx - 0.55, nx, nx + 0.55),
    y = c(ny + 0.85, ny - 0.75, ny - 0.25, ny - 0.75)
  )
  layers[[length(layers) + 1L]] <- ggplot2::geom_polygon(
    data = fleche, ggplot2::aes(x = x, y = y),
    fill = "#2f2f2f", colour = "#2f2f2f", linewidth = 0.2
  )

  # ── Cartes : fond, bandeau, textes, barre principale ────────────────────
  card_rects <- data.frame(
    xmin = xc_l, xmax = xc_r, ymin = bot_i, ymax = top_i
  )
  layers[[length(layers) + 1L]] <- ggplot2::geom_rect(
    data = card_rects,
    ggplot2::aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
    fill = "#ffffff", colour = "#c9c7c0", linewidth = 0.42
  )
  hdr <- data.frame(
    xmin = xc_l + 0.12, xmax = xc_r - 0.12,
    ymin = top_i - header_h + 0.1, ymax = top_i - 0.12,
    fill = cards_df$header_fill
  )
  layers[[length(layers) + 1L]] <- ggplot2::geom_rect(
    data = hdr,
    ggplot2::aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
    fill = hdr$fill, colour = NA
  )
  layers[[length(layers) + 1L]] <- ggplot2::geom_text(
    data = cards_df,
    ggplot2::aes(x = xc_l + 1.5, y = y_hdr, label = toupper(NAME_1)),
    hjust = 0, size = 3.55, fontface = "bold", colour = "#3b3b3b"
  )
  layers[[length(layers) + 1L]] <- ggplot2::geom_text(
    data = cards_df,
    ggplot2::aes(x = xc_r - 1.4, y = y_hdr, label = obs_txt),
    hjust = 1, size = 2.65, colour = "#6c6c6c"
  )

  # Barre principale
  bar_x0 <- 79.2; bar_x1 <- 88.9
  layers[[length(layers) + 1L]] <- ggplot2::geom_rect(
    data = cards_df,
    ggplot2::aes(xmin = bar_x0, xmax = bar_x1,
                 ymin = y_prim - 0.42, ymax = y_prim + 0.42),
    fill = "#efede8", colour = NA
  )
  barres <- cards_df[!is.na(cards_df$primary_prop) & cards_df$primary_prop > 0, , drop = FALSE]
  if (nrow(barres) > 0) {
    barres$xend <- bar_x0 + (bar_x1 - bar_x0) * barres$primary_prop
    layers[[length(layers) + 1L]] <- ggplot2::geom_rect(
      data = barres,
      ggplot2::aes(xmin = bar_x0, xmax = xend,
                   ymin = y_prim - 0.42, ymax = y_prim + 0.42),
      fill = barres$primary_col, colour = NA
    )
  }
  layers[[length(layers) + 1L]] <- ggplot2::geom_text(
    data = cards_df,
    ggplot2::aes(x = xc_l + 1.5, y = y_prim,
                 label = profil_tronquer_vec(cat_meta[[primary_id]]$libelle[[1]], 27, n_cards)),
    hjust = 0, size = 2.75, colour = "#444444"
  )
  layers[[length(layers) + 1L]] <- ggplot2::geom_text(
    data = cards_df,
    ggplot2::aes(x = xc_r - 1.4, y = y_prim, label = primary_txt,
                 colour = primary_txt_col),
    hjust = 1, size = 3.75, fontface = "bold"
  )

  # Badges (chips) des variables secondaires
  if (length(shown_chips) > 0) {
    chip_rects <- list(); chip_txts <- list()
    for (j in seq_along(shown_chips)) {
      vid <- shown_chips[j]
      m <- cat_meta[[vid]]
      vals <- as.numeric(cards[[vid]])
      txts <- profil_fmt_vec(vals, m$type[[1]][1])
      lib <- profil_tronquer(m$libelle[[1]], 28)
      r <- (j - 1L) %/% 2L
      cc <- (j - 1L) %% 2L
      x_l <- if (cc == 0L) xc_l + 1.4 else xc_l + 19.9
      x_r <- if (cc == 0L) xc_l + 18.9 else xc_r - 1.1
      y_top <- top_i - header_h - primary_h - 0.35 - r * (chip_h + chip_gap)
      y_bot <- y_top - chip_h
      cat_col <- profil_couleur_categorie(m$categorie[[1]])
      na_v <- is.na(vals)
      fill_v <- ifelse(na_v, "#f2f2f2", profil_melanger(cat_col, "#ffffff", 0.87))
      bord_v <- ifelse(na_v, "#c9c9c9", cat_col)
      txt_col <- ifelse(na_v, "#8c8c8c", profil_melanger(cat_col, "#000000", 0.55))
      chip_rects[[j]] <- data.frame(
        xmin = rep(x_l, n_cards), xmax = rep(x_r, n_cards),
        ymin = rep(y_bot, n_cards), ymax = rep(y_top, n_cards),
        fill = fill_v, border = bord_v, stringsAsFactors = FALSE
      )
      chip_txts[[j]] <- data.frame(
        x = rep(x_l + 0.75, n_cards), y = rep((y_top + y_bot) / 2, n_cards),
        label = paste0(lib, " \u00b7 ", txts),
        colour = txt_col, stringsAsFactors = FALSE
      )
    }
    cr <- do.call(rbind, chip_rects)
    ct <- do.call(rbind, chip_txts)
    layers[[length(layers) + 1L]] <- ggplot2::geom_rect(
      data = cr,
      ggplot2::aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
      fill = cr$fill, colour = cr$border, linewidth = 0.32
    )
    layers[[length(layers) + 1L]] <- ggplot2::geom_text(
      data = ct,
      ggplot2::aes(x = x, y = y, label = label, colour = colour),
      hjust = 0, size = 2.42
    )
  }

  # ── Titre, pied de page ─────────────────────────────────────────────────
  nom_pays <- prep$pays_nom_fr %||% prep$pays_nom %||% prep$pays_code
  n_reg_tot <- if (!is.null(regions_all)) length(unique(regions_all$GID_1)) else NA_integer_
  acc <- if (identical(prep$unite_obs, "observations")) "rattachées" else "rattachés"
  sous_titre <- paste0(
    "Variable carte : ", profil_tronquer(meta_carte$libelle[[1]], 44),
    "  \u00b7  ", n_dispo, " région", if (n_dispo > 1) "s" else "",
    " avec données", if (!is.na(n_reg_tot)) paste0(" / ", n_reg_tot) else "",
    "  \u00b7  ", profil_fmt(prep$n_ok, "n"), " ", prep$unite_obs, " ", acc
  )
  layers[[length(layers) + 1L]] <- ggplot2::annotate(
    "text", x = 2.2, y = H - 1.8,
    label = paste0("Profil de risque régional \u2014 ", nom_pays),
    hjust = 0, size = 4.3, fontface = "bold", colour = "#243746"
  )
  layers[[length(layers) + 1L]] <- ggplot2::annotate(
    "text", x = 2.2, y = H - 3.55, label = sous_titre,
    hjust = 0, size = 2.7, colour = "#5d7480"
  )

  # Note sous les fiches : régions non affichées / variables en trop / sans données
  notes <- character(0)
  if (n_autres > 0) {
    notes <- c(notes, paste0("+", n_autres, " autre", if (n_autres > 1) "s",
                             " région", if (n_autres > 1) "s", " (voir carte)"))
  }
  if (n_extra_vars > 0) {
    notes <- c(notes, paste0("+", n_extra_vars, " variable",
                             if (n_extra_vars > 1) "s", " non affichée",
                             if (n_extra_vars > 1) "s", " (9 max/fiche)"))
  }
  sans_donnees <- prep$regions_sans_donnees %||% character(0)
  if (length(sans_donnees) > 0) {
    notes <- c(notes, paste0("Sans données : ", paste(sans_donnees, collapse = ", ")))
  }
  if (length(notes) > 0) {
    layers[[length(layers) + 1L]] <- ggplot2::annotate(
      "text", x = xc_l, y = 1.55,
      label = profil_tronquer(paste(notes, collapse = "  \u00b7  "), 96),
      hjust = 0, size = 2.4, colour = "#7c7c7c"
    )
  }
  src <- paste0(
    "Source : ", prep$type_donnees, " \u2014 ", profil_fmt(prep$n_ok, "n"), " ",
    prep$unite_obs, " ", acc, " / ", profil_fmt(prep$n_total, "n"),
    if (!is.null(prep$n_ko) && prep$n_ko > 0) paste0(" (", profil_fmt(prep$n_ko, "n"), " non localisées)") else "",
    "  \u00b7  Malaria AI Decision System \u00b7 ",
    format(prep$date %||% Sys.Date(), "%d/%m/%Y")
  )
  layers[[length(layers) + 1L]] <- ggplot2::annotate(
    "text", x = 2.2, y = 0.85, label = src,
    hjust = 0, size = 2.25, colour = "#8a8a8a"
  )

  # ── Assemblage ──────────────────────────────────────────────────────────
  p <- ggplot2::ggplot() +
    layers +
    ggplot2::scale_fill_identity() +
    ggplot2::scale_colour_identity() +
    ggplot2::coord_fixed(xlim = c(0, 100), ylim = c(0, H), expand = FALSE,
                         clip = "on") +
    ggplot2::theme_void() +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = "#ffffff", colour = NA),
      panel.background = ggplot2::element_rect(fill = "#ffffff", colour = NA),
      plot.margin = ggplot2::margin(0, 0, 0, 0)
    )

  list(
    plot = p,
    height_unit = H,
    width_unit = 100,
    width_in = 15,
    meta = list(
      n_regions = n_dispo, n_cards = n_cards, n_autres = n_autres,
      n_extra_vars = n_extra_vars, var_carte = var_carte,
      vars_fiches = vars_fiches, palette = pal_name,
      n_sans_donnees = length(sans_donnees)
    )
  )
}

# Tronque un libellé unique en vecteur recyclé (pour geom_text data frame)
profil_tronquer_vec <- function(txt, max_chars, n) {
  rep(profil_tronquer(txt, max_chars), length.out = n)
}
