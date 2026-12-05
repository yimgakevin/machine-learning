# Helpers purs du serveur cartographie, séparés des observeEvent pour être
# testables en isolation.

# ── Helper : agrégation rapide par zone (data.table si dispo) ──────────────
fast_agg_by_zone <- function(d, col_geo, ind_col = NULL) {
  if (is.null(col_geo) || !col_geo %in% names(d)) return(NULL)

  if (requireNamespace("data.table", quietly = TRUE)) {
    dt <- data.table::as.data.table(d)
    if (!is.null(ind_col) && ind_col %in% names(dt)) {
      res <- dt[!is.na(get(col_geo)) & get(col_geo) != "",
                .(value = mean(get(ind_col), na.rm = TRUE), n = .N),
                by = .(Zone = get(col_geo))]
    } else {
      res <- dt[!is.na(get(col_geo)) & get(col_geo) != "",
                .(n = .N),
                by = .(Zone = get(col_geo))]
    }
    as.data.frame(res)
  } else {
    # Fallback dplyr
    if (!is.null(ind_col) && ind_col %in% names(d)) {
      d |>
        dplyr::group_by(Zone = .data[[col_geo]]) |>
        dplyr::summarise(value = mean(.data[[ind_col]], na.rm = TRUE),
                         n = dplyr::n(), .groups = "drop") |>
        dplyr::filter(!is.na(Zone), Zone != "")
    } else {
      d |>
        dplyr::group_by(Zone = .data[[col_geo]]) |>
        dplyr::summarise(n = dplyr::n(), .groups = "drop") |>
        dplyr::filter(!is.na(Zone), Zone != "")
    }
  }
}

# ── Helper : résoudre la colonne géographique ──────────────────────────────
resolve_geo_col <- function(mc) {
  if (!is.null(mc) && !is.null(mc$region)) mc$region else "region"
}
