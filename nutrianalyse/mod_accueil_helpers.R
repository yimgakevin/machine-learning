# ╔══════════════════════════════════════════════════════════════════════════════╗
# ║  mod_accueil_helpers.R — Helpers purs du tableau de bord Accueil            ║
# ║  Tri des rounds, agrégation temporelle et palette des séries                ║
# ╚══════════════════════════════════════════════════════════════════════════════╝

# Tri « intelligent » des libellés de rounds : numérique quand c'est possible
# (R1, R2, round 10…), sinon ordre alphabétique des valeurs uniques.
accueil_sort_rounds <- function(rounds) {
  nums <- suppressWarnings(as.numeric(gsub("[^0-9\\.]+", "", rounds)))
  if (all(!is.na(nums))) rounds[order(nums)] else sort(unique(rounds))
}

# Agrège un score par round (et éventuellement par groupe) avec un IC 95 %
# normal. Conserve la colonne `.round_chr` ordonnée par `accueil_sort_rounds()`.
accueil_temporal_agg <- function(d, sv_col, score_col, grp_col = NULL) {
  groupes <- c(".round_chr", if (!is.null(grp_col)) grp_col)
  res <- d |>
    dplyr::filter(!is.na(.data[[score_col]]), !is.na(.data[[sv_col]])) |>
    dplyr::mutate(.round_chr = as.character(.data[[sv_col]])) |>
    dplyr::group_by(dplyr::across(dplyr::all_of(groupes))) |>
    dplyr::summarise(
      mean_val = mean(.data[[score_col]], na.rm = TRUE),
      sd_val   = sd(.data[[score_col]], na.rm = TRUE),
      n        = sum(!is.na(.data[[score_col]])),
      .groups  = "drop"
    ) |>
    dplyr::mutate(
      ci_lo = mean_val - 1.96 * sd_val / sqrt(pmax(n, 1)),
      ci_hi = mean_val + 1.96 * sd_val / sqrt(pmax(n, 1))
    )

  ordered_rounds <- accueil_sort_rounds(unique(res$.round_chr))
  res$.round_chr <- factor(res$.round_chr, levels = ordered_rounds)
  res
}

# Palette utilisée pour superposer plusieurs groupes sur les courbes temporelles.
accueil_temporal_palette <- function(n) {
  if (n == 1) return(c("#0077B6"))
  colorRampPalette(c("#0077B6", "#00838F", "#D98B14",
                     "#BF3636", "#6B3FA0", "#0B3954", "#D4A843"))(n)
}

# ── Tableau croisé rCSI × FCS ─────────────────────────────────────────────────

# Normalise un libellé géographique pour l'appariement GADM : minuscules,
# translittération ASCII et suppression de tout caractère non alphanumérique.
accueil_normalize_region <- function(x) {
  x <- tolower(trimws(as.character(x)))
  x <- iconv(x, "UTF-8", "ASCII//TRANSLIT")
  gsub("[^a-z0-9]", "", x)
}

# Apparie les noms d'unités enquête aux noms GADM : correspondance exacte,
# variantes VARNAME_x, inclusion réciproque puis approximation (agrep).
accueil_match_gadm_regions <- function(survey_names, sf_obj, name_col = "NAME_1") {
  gadm_names <- sf_obj[[name_col]]
  var_col    <- sub("^NAME_", "VARNAME_", name_col)
  varname    <- if (var_col %in% names(sf_obj)) {
    sf_obj[[var_col]]
  } else {
    rep(NA_character_, nrow(sf_obj))
  }
  norm_g <- accueil_normalize_region(gadm_names)

  vapply(survey_names, function(s) {
    ns <- accueil_normalize_region(s)

    # 1. Correspondance exacte.
    idx <- which(norm_g == ns)
    if (length(idx)) return(gadm_names[idx[1]])

    # 2. Variantes GADM (VARNAME_x, séparées par |, , ou ;).
    for (i in seq_along(varname)) {
      if (!is.na(varname[i]) && nzchar(varname[i])) {
        vn <- accueil_normalize_region(strsplit(varname[i], "[|,;]")[[1]])
        if (ns %in% vn) return(gadm_names[i])
      }
    }

    # 3. Inclusion réciproque (minimum 3 caractères).
    if (nchar(ns) >= 3) {
      ci <- which(vapply(norm_g, function(g) {
        nchar(g) >= 3 && (grepl(ns, g, fixed = TRUE) || grepl(g, ns, fixed = TRUE))
      }, logical(1)))
      if (length(ci)) return(gadm_names[ci[1]])
    }

    # 4. Correspondance approximative.
    fi <- agrep(ns, norm_g, max.distance = 0.25, value = FALSE)
    if (length(fi)) return(gadm_names[fi[1]])

    NA_character_
  }, character(1), USE.NAMES = FALSE)
}

# Construit le tableau croisé rCSI × FCS avec lignes de détail, sous-total par
# groupe et total général. `grp_col = NULL` produit un seul groupe « Ensemble ».
accueil_build_crosstab <- function(d, grp_col = NULL) {
  if (!all(c("rcsi_cat", "fcs_cat") %in% names(d))) return(NULL)
  if (!is.null(grp_col) && !grp_col %in% names(d)) grp_col <- NULL

  rcsi_lvls <- c("Pas/Peu de coping", "Coping moyen", "Coping élevé (≥19)")
  fcs_lvls  <- c("Pauvre (<21)", "Limite (21-35)", "Acceptable (>35)")

  d2 <- d |>
    dplyr::filter(!is.na(.data$rcsi_cat), !is.na(.data$fcs_cat)) |>
    dplyr::mutate(
      rcsi_cat = factor(as.character(.data$rcsi_cat), levels = rcsi_lvls),
      fcs_cat  = factor(as.character(.data$fcs_cat),  levels = fcs_lvls),
      .grp     = if (!is.null(grp_col)) as.character(.data[[grp_col]]) else "Ensemble"
    ) |>
    dplyr::filter(!is.na(.data$.grp))

  if (nrow(d2) == 0) return(NULL)

  grp_tot <- dplyr::count(d2, .data$.grp, name = "N_grp")

  ct <- d2 |>
    dplyr::count(.data$.grp, .data$rcsi_cat, .data$fcs_cat, name = "n") |>
    tidyr::complete(.data$.grp, .data$rcsi_cat, .data$fcs_cat,
                    fill = list(n = 0)) |>
    dplyr::left_join(grp_tot, by = ".grp")

  detail <- ct |>
    tidyr::pivot_wider(
      id_cols     = c(".grp", "rcsi_cat", "N_grp"),
      names_from  = "fcs_cat",
      values_from = "n",
      values_fill = 0
    ) |>
    dplyr::rename(n_P = `Pauvre (<21)`, n_L = `Limite (21-35)`,
                  n_A = `Acceptable (>35)`) |>
    dplyr::mutate(
      Total_n     = .data$n_P + .data$n_L + .data$n_A,
      is_subtotal = 0L,
      is_dblvuln  = dplyr::if_else(
        as.character(.data$rcsi_cat) == "Coping élevé (≥19)", 1L, 0L
      ),
      sort_order  = dplyr::case_when(
        .data$rcsi_cat == "Pas/Peu de coping"  ~ 1L,
        .data$rcsi_cat == "Coping moyen"       ~ 2L,
        .data$rcsi_cat == "Coping élevé (≥19)" ~ 3L,
        TRUE                                   ~ 4L
      )
    )

  sub <- ct |>
    dplyr::group_by(.data$.grp, .data$N_grp, .data$fcs_cat) |>
    dplyr::summarise(n = sum(.data$n), .groups = "drop") |>
    tidyr::pivot_wider(
      id_cols     = c(".grp", "N_grp"),
      names_from  = "fcs_cat",
      values_from = "n",
      values_fill = 0
    ) |>
    dplyr::rename(n_P = `Pauvre (<21)`, n_L = `Limite (21-35)`,
                  n_A = `Acceptable (>35)`) |>
    dplyr::mutate(
      rcsi_cat    = "— Sous-total",
      Total_n     = .data$N_grp,
      is_subtotal = 1L,
      is_dblvuln  = 0L,
      sort_order  = 5L
    )

  grand <- tibble::tibble(
    .grp        = "► TOTAL GÉNÉRAL",
    rcsi_cat    = "Tous",
    N_grp       = nrow(d2),
    n_P         = as.integer(sum(d2$fcs_cat == "Pauvre (<21)", na.rm = TRUE)),
    n_L         = as.integer(sum(d2$fcs_cat == "Limite (21-35)", na.rm = TRUE)),
    n_A         = as.integer(sum(d2$fcs_cat == "Acceptable (>35)", na.rm = TRUE)),
    Total_n     = nrow(d2),
    is_subtotal = 2L,
    is_dblvuln  = 0L,
    sort_order  = 6L
  )

  dplyr::bind_rows(detail, sub, grand) |>
    dplyr::arrange(.data$.grp == "► TOTAL GÉNÉRAL", .data$.grp, .data$sort_order) |>
    dplyr::mutate(
      pct_P = round(.data$n_P / .data$N_grp * 100, 1),
      pct_L = round(.data$n_L / .data$N_grp * 100, 1),
      pct_A = round(.data$n_A / .data$N_grp * 100, 1),
      pct_T = round(.data$Total_n / .data$N_grp * 100, 1)
    )
}

# Agrège une variable catégorielle par groupe : effectif et pourcentage.
accueil_agg_cat_by_grp <- function(d, cat_col, grp_col = NULL) {
  if (!cat_col %in% names(d)) return(NULL)
  if (is.null(grp_col) || !grp_col %in% names(d)) {
    tmp <- data.frame(grp = "Ensemble", cat = d[[cat_col]],
                      stringsAsFactors = FALSE)
  } else {
    tmp <- data.frame(grp = d[[grp_col]], cat = d[[cat_col]],
                      stringsAsFactors = FALSE)
  }
  tmp <- tmp[!is.na(tmp$grp) & !is.na(tmp$cat), , drop = FALSE]
  if (nrow(tmp) == 0) return(NULL)

  res <- tmp |>
    dplyr::count(.data$grp, .data$cat, name = "n") |>
    dplyr::group_by(.data$grp) |>
    dplyr::mutate(pct = .data$n / sum(.data$n) * 100) |>
    dplyr::ungroup()
  names(res)[names(res) == "cat"] <- cat_col
  res
}

# ── Rapport automatique ───────────────────────────────────────────────────────

# Prépare les données du rapport automatique (statistiques, graphiques,
# tableau croisé et tests d'association) à partir des données filtrées.
accueil_build_report_data <- function(d, m, pays = "") {
  if (is.null(d) || nrow(d) == 0) return(NULL)

  grp_col   <- m$region
  grp_label <- if (!is.null(grp_col) && grp_col %in% names(d)) grp_col else "Groupe"
  sv_col    <- m$survey

  has_fcs  <- ".fcs"  %in% names(d) && !all(is.na(d$.fcs))
  has_rcsi <- ".rcsi" %in% names(d) && !all(is.na(d$.rcsi))
  has_hdds <- ".hdds" %in% names(d) && !all(is.na(d$.hdds))
  has_hhs  <- ".hhs"  %in% names(d) && !all(is.na(d$.hhs))
  has_temporal <- !is.null(sv_col) && sv_col %in% names(d) &&
    (has_fcs || has_rcsi) &&
    length(unique(stats::na.omit(as.character(d[[sv_col]])))) >= 2

  fcs_mean <- fcs_sd <- fcs_median <- fcs_min <- fcs_max <- NA_real_
  pct_fcs_poor <- pct_fcs_limit <- pct_fcs_acceptable <- 0
  if (has_fcs) {
    fcs_v      <- d$.fcs[!is.na(d$.fcs)]
    fcs_mean   <- mean(fcs_v)
    fcs_sd     <- stats::sd(fcs_v)
    fcs_median <- stats::median(fcs_v)
    fcs_min    <- min(fcs_v)
    fcs_max    <- max(fcs_v)
    if ("fcs_cat" %in% names(d)) {
      fc   <- table(d$fcs_cat)
      tot  <- sum(fc)
      spct <- function(k) {
        v <- as.numeric(fc[k])
        if (is.na(v)) 0 else v / tot * 100
      }
      pct_fcs_poor       <- spct("Pauvre (<21)")
      pct_fcs_limit      <- spct("Limite (21-35)")
      pct_fcs_acceptable <- spct("Acceptable (>35)")
    }
  }

  rcsi_mean <- rcsi_sd <- rcsi_median <- rcsi_min <- rcsi_max <- NA_real_
  pct_rcsi_low <- pct_rcsi_mid <- pct_rcsi_high <- 0
  if (has_rcsi) {
    rv          <- d$.rcsi[!is.na(d$.rcsi)]
    rcsi_mean   <- mean(rv)
    rcsi_sd     <- stats::sd(rv)
    rcsi_median <- stats::median(rv)
    rcsi_min    <- min(rv)
    rcsi_max    <- max(rv)
    if ("rcsi_cat" %in% names(d)) {
      rc   <- table(d$rcsi_cat)
      tot  <- sum(rc)
      spct <- function(k) {
        v <- as.numeric(rc[k])
        if (is.na(v)) 0 else v / tot * 100
      }
      pct_rcsi_low  <- spct("Pas/Peu de coping")
      pct_rcsi_mid  <- spct("Coping moyen")
      pct_rcsi_high <- spct("Coping élevé (≥19)")
    }
  }

  hdds_mean <- hdds_sd <- hdds_median <- NA_real_
  pct_hdds_low <- pct_hdds_mid <- pct_hdds_high <- 0
  if (has_hdds) {
    hv          <- d$.hdds[!is.na(d$.hdds)]
    hdds_mean   <- mean(hv)
    hdds_sd     <- stats::sd(hv)
    hdds_median <- stats::median(hv)
    if ("hdds_cat" %in% names(d)) {
      hc   <- table(d$hdds_cat)
      tot  <- sum(hc)
      spct <- function(k) {
        v <- as.numeric(hc[k])
        if (is.na(v)) 0 else v / tot * 100
      }
      pct_hdds_low  <- spct("Faible diversité (≤3)")
      pct_hdds_mid  <- spct("Diversité moyenne (4-5)")
      pct_hdds_high <- spct("Bonne diversité (≥6)")
    }
  }

  hhs_mean <- hhs_sd <- NA_real_
  if (has_hhs) {
    hh       <- d$.hhs[!is.na(d$.hhs)]
    hhs_mean <- mean(hh)
    hhs_sd   <- stats::sd(hh)
  }

  n_valid <- if (all(c("rcsi_cat", "fcs_cat") %in% names(d))) {
    sum(!is.na(d$rcsi_cat) & !is.na(d$fcs_cat))
  } else 0L
  n_dv    <- if (all(c("rcsi_cat", "fcs_cat") %in% names(d))) {
    sum(
      !is.na(d$rcsi_cat) & !is.na(d$fcs_cat) &
        d$rcsi_cat == "Coping élevé (≥19)" &
        d$fcs_cat  == "Pauvre (<21)", na.rm = TRUE
    )
  } else 0L
  pct_dv <- if (n_valid > 0) round(n_dv / n_valid * 100, 1) else 0

  fcs_cat_by_grp  <- if (has_fcs && "fcs_cat" %in% names(d))
    accueil_agg_cat_by_grp(d, "fcs_cat", grp_col) else NULL
  rcsi_cat_by_grp <- if (has_rcsi && "rcsi_cat" %in% names(d))
    accueil_agg_cat_by_grp(d, "rcsi_cat", grp_col) else NULL
  hdds_cat_by_grp <- if (has_hdds && "hdds_cat" %in% names(d))
    accueil_agg_cat_by_grp(d, "hdds_cat", grp_col) else NULL

  scatter_data <- if (has_fcs && has_rcsi) {
    sc_cols <- intersect(c(".fcs", ".rcsi", "rcsi_cat", "fcs_cat"), names(d))
    sc <- d[stats::complete.cases(d[sc_cols]), sc_cols, drop = FALSE]
    if (nrow(sc) > 2000) sc[sample(nrow(sc), 2000), , drop = FALSE] else sc
  } else NULL

  temporal_fcs  <- if (has_temporal && has_fcs)
    accueil_temporal_agg(d, sv_col, ".fcs") else NULL
  temporal_rcsi <- if (has_temporal && has_rcsi)
    accueil_temporal_agg(d, sv_col, ".rcsi") else NULL
  rounds <- if (has_temporal)
    accueil_sort_rounds(unique(stats::na.omit(as.character(d[[sv_col]])))) else character(0)

  crosstab_disp <- if ("rcsi_cat" %in% names(d) && "fcs_cat" %in% names(d)) {
    ct <- accueil_build_crosstab(d, grp_col)
    if (!is.null(ct)) {
      ct |>
        dplyr::transmute(
          Groupe                 = .data$.grp,
          `Cat. rCSI`            = as.character(.data$rcsi_cat),
          `FCS Pauvre (<21)`     = paste0(.data$n_P, " (", .data$pct_P, "%)"),
          `FCS Limite (21-35)`   = paste0(.data$n_L, " (", .data$pct_L, "%)"),
          `FCS Acceptable (>35)` = paste0(.data$n_A, " (", .data$pct_A, "%)"),
          Total                  = paste0(.data$Total_n, " (", .data$pct_T, "%)")
        )
    } else NULL
  } else NULL

  chi2_stat <- chi2_df <- chi2_pval <- cramer_v <- fisher_pval <- min_exp <- NULL
  use_fisher <- FALSE
  concordant <- TRUE
  if ("rcsi_cat" %in% names(d) && "fcs_cat" %in% names(d)) {
    d_v    <- d[!is.na(d$rcsi_cat) & !is.na(d$fcs_cat), , drop = FALSE]
    ct_mat <- table(d_v$rcsi_cat, d_v$fcs_cat)
    chi2r  <- suppressWarnings(tryCatch(
      stats::chisq.test(ct_mat, correct = FALSE),
      error = function(e) NULL
    ))
    if (!is.null(chi2r)) {
      chi2_stat <- as.numeric(chi2r$statistic)
      chi2_df   <- as.integer(chi2r$parameter)
      chi2_pval <- chi2r$p.value
      n_ct      <- sum(ct_mat)
      cramer_v  <- sqrt(chi2_stat / (n_ct * (min(nrow(ct_mat), ncol(ct_mat)) - 1)))
      min_exp   <- round(min(chi2r$expected), 2)
      if (min_exp < 5) {
        fr <- suppressWarnings(tryCatch(
          stats::fisher.test(ct_mat, simulate.p.value = TRUE, B = 10000),
          error = function(e) NULL
        ))
        if (!is.null(fr)) {
          use_fisher  <- TRUE
          fisher_pval <- fr$p.value
          concordant  <- (chi2_pval < 0.05) == (fisher_pval < 0.05)
        }
      }
    }
  }

  list(
    pays = pays, n_total = nrow(d), date_rapport = format(Sys.Date(), "%d/%m/%Y"),
    grp_label = grp_label,
    has_fcs = has_fcs, has_rcsi = has_rcsi, has_hdds = has_hdds,
    has_hhs = has_hhs, has_temporal = has_temporal,
    fcs_mean = fcs_mean, fcs_sd = fcs_sd, fcs_median = fcs_median,
    fcs_min = fcs_min, fcs_max = fcs_max,
    pct_fcs_poor = pct_fcs_poor, pct_fcs_limit = pct_fcs_limit,
    pct_fcs_acceptable = pct_fcs_acceptable,
    rcsi_mean = rcsi_mean, rcsi_sd = rcsi_sd, rcsi_median = rcsi_median,
    rcsi_min = rcsi_min, rcsi_max = rcsi_max,
    pct_rcsi_low = pct_rcsi_low, pct_rcsi_mid = pct_rcsi_mid,
    pct_rcsi_high = pct_rcsi_high,
    hdds_mean = hdds_mean, hdds_sd = hdds_sd, hdds_median = hdds_median,
    pct_hdds_low = pct_hdds_low, pct_hdds_mid = pct_hdds_mid,
    pct_hdds_high = pct_hdds_high,
    hhs_mean = hhs_mean, hhs_sd = hhs_sd,
    n_dv = n_dv, pct_dv = pct_dv,
    fcs_cat_by_grp = fcs_cat_by_grp, rcsi_cat_by_grp = rcsi_cat_by_grp,
    hdds_cat_by_grp = hdds_cat_by_grp, scatter_data = scatter_data,
    temporal_fcs = temporal_fcs, temporal_rcsi = temporal_rcsi, rounds = rounds,
    crosstab_disp = crosstab_disp,
    chi2_stat = chi2_stat, chi2_df = chi2_df, chi2_pval = chi2_pval,
    cramer_v = cramer_v, fisher_pval = fisher_pval, min_exp = min_exp,
    use_fisher = use_fisher, concordant = concordant
  )
}

# ── Carte de double vulnérabilité ────────────────────────────────────────────

# Prépare les polygones GADM et les prévalences de double vulnérabilité par
# unité administrative. `load_gadm` est injectable pour les tests hors réseau.
accueil_build_dv_map <- function(d, m, geo, lvl_req = 1L,
                                 load_gadm = load_gadm_level,
                                 matcher = accueil_match_gadm_regions) {
  if (is.null(geo) || is.null(geo$country_code) || !nzchar(geo$country_code)) {
    return(NULL)
  }
  if (!all(c("rcsi_cat", "fcs_cat") %in% names(d))) return(NULL)

  if (is.null(lvl_req) || length(lvl_req) == 0 || is.na(lvl_req)) lvl_req <- 1L
  lvl_req <- as.integer(lvl_req)

  grp_col  <- if (lvl_req == 2L && !is.null(m$dept) && m$dept %in% names(d)) {
    m$dept
  } else {
    m$region
  }
  lvl      <- if (!is.null(m$dept) && identical(grp_col, m$dept) && lvl_req == 2L) 2L else 1L
  name_col <- paste0("NAME_", lvl)
  unit_lbl <- if (lvl == 2L) "départements" else "régions"

  if (is.null(grp_col) || !grp_col %in% names(d)) return(NULL)

  prev <- d |>
    dplyr::filter(!is.na(.data[[grp_col]]), !is.na(.data$rcsi_cat),
                  !is.na(.data$fcs_cat)) |>
    dplyr::group_by(unit_name = as.character(.data[[grp_col]])) |>
    dplyr::summarise(
      n_total = dplyr::n(),
      n_dv    = sum(
        .data$rcsi_cat == "Coping élevé (≥19)" & .data$fcs_cat == "Pauvre (<21)",
        na.rm = TRUE
      ),
      pct_dv  = round(.data$n_dv / .data$n_total * 100, 1),
      .groups = "drop"
    )

  if (nrow(prev) == 0) return(NULL)

  sf_adm <- tryCatch(load_gadm(geo$country_code, level = lvl),
                     error = function(e) NULL)
  if (is.null(sf_adm)) {
    return(list(prev = prev, sf = NULL, level = lvl, unit_lbl = unit_lbl,
                country = geo$country_name, error = "gadm_unavailable"))
  }

  sf_l1_borders <- if (lvl == 2L) {
    tryCatch(load_gadm(geo$country_code, level = 1L), error = function(e) NULL)
  } else NULL

  prev[[name_col]] <- matcher(prev$unit_name, sf_adm, name_col = name_col)
  n_matched        <- sum(!is.na(prev[[name_col]]))

  sf_joined <- sf_adm |>
    dplyr::left_join(
      dplyr::select(prev, dplyr::all_of(name_col), dplyr::all_of(c(
        "n_total", "n_dv", "pct_dv", "unit_name"
      ))),
      by = name_col
    )

  list(
    sf            = sf_joined,
    sf_l1_borders = sf_l1_borders,
    prev          = prev,
    name_col      = name_col,
    n_gadm        = nrow(sf_adm),
    n_survey      = nrow(prev),
    n_matched     = n_matched,
    country       = geo$country_name,
    level         = lvl,
    unit_lbl      = unit_lbl,
    error         = NULL
  )
}
