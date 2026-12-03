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
