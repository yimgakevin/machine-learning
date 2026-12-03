# ╔══════════════════════════════════════════════════════════════════════════════╗
# ║  mod_rdim_helpers.R — Helpers purs de la réduction de dimension            ║
# ║  Bâton brisé, extraction variables/individus, AFC lignes + colonnes        ║
# ╚══════════════════════════════════════════════════════════════════════════════╝

# Critère du bâton brisé (Broken Stick) : part de variance attendue sous H0.
rdim_broken_stick <- function(n_vars) {
  rev(cumsum(rev(1 / seq_len(n_vars)))) / n_vars * 100
}

# Extraction robuste des coordonnées/cos2/contributions des variables selon la
# méthode (PCA, MCA, FAMD, CA). Retourne NULL en cas d'objet inattendu.
rdim_var_info <- function(r, method) {
  tryCatch({
    if (method == "famd") {
      qn <- r$quanti.var
      ql <- r$quali.var
      if (is.null(qn) && is.null(ql)) return(NULL)
      nc <- if (!is.null(qn)) min(ncol(qn$coord), 10)
            else min(ncol(ql$coord), 10)

      combine_typed <- function(a, b) {
        if (is.null(a) && is.null(b)) return(NULL)
        da <- if (!is.null(a)) {
          d <- as.data.frame(a[, 1:nc, drop = FALSE])
          d$.var_type <- "quanti"
          d
        }
        db <- if (!is.null(b)) {
          d <- as.data.frame(b[, 1:nc, drop = FALSE])
          d$.var_type <- "quali"
          d
        }
        if (is.null(da)) return(db)
        if (is.null(db)) return(da)
        rbind(da, db)
      }

      return(list(
        coord   = combine_typed(qn$coord,   ql$coord),
        cos2    = combine_typed(qn$cos2,    ql$cos2),
        contrib = combine_typed(qn$contrib, ql$contrib),
        quanti_coord   = if (!is.null(qn)) as.data.frame(qn$coord[, 1:nc, drop = FALSE]),
        quali_coord    = if (!is.null(ql)) as.data.frame(ql$coord[, 1:nc, drop = FALSE]),
        quanti_cos2    = if (!is.null(qn)) as.data.frame(qn$cos2[, 1:nc, drop = FALSE]),
        quali_cos2     = if (!is.null(ql)) as.data.frame(ql$cos2[, 1:nc, drop = FALSE]),
        quanti_contrib = if (!is.null(qn)) as.data.frame(qn$contrib[, 1:nc, drop = FALSE]),
        quali_contrib  = if (!is.null(ql)) as.data.frame(ql$contrib[, 1:nc, drop = FALSE])
      ))
    }
    obj <- switch(method,
      pca = r$var,
      mca = r$var,
      ca  = r$col,
      r$var
    )
    if (is.null(obj)) return(NULL)
    nc <- min(ncol(obj$coord), 10)
    list(
      coord   = as.data.frame(obj$coord[, 1:nc, drop = FALSE]),
      cos2    = as.data.frame(obj$cos2[,  1:nc, drop = FALSE]),
      contrib = as.data.frame(obj$contrib[, 1:nc, drop = FALSE])
    )
  }, error = function(e) {
    nutri_log_error("mod_rdim_helpers.R:rdim_var_info", e)
    NULL
  })
}

# Extraction robuste des coordonnées/cos2 des individus (ou lignes en AFC).
rdim_ind_info <- function(r, method) {
  tryCatch({
    obj <- switch(method,
      pca  = r$ind,
      mca  = r$ind,
      famd = r$ind,
      ca   = r$row,
      r$ind
    )
    if (is.null(obj)) return(NULL)
    nc <- min(ncol(obj$coord), 10)
    list(
      coord = as.data.frame(obj$coord[, 1:nc, drop = FALSE]),
      cos2  = as.data.frame(obj$cos2[,  1:nc, drop = FALSE])
    )
  }, error = function(e) {
    nutri_log_error("mod_rdim_helpers.R:rdim_ind_info", e)
    NULL
  })
}

# Pour l'AFC : coordonnées des lignes et des colonnes dans un même tableau.
rdim_ca_both <- function(r) {
  tryCatch({
    nc_r <- min(ncol(r$row$coord), 2)
    nc_c <- min(ncol(r$col$coord), 2)
    rows <- as.data.frame(r$row$coord[, 1:nc_r, drop = FALSE])
    cols <- as.data.frame(r$col$coord[, 1:nc_c, drop = FALSE])
    names(rows)[1:2] <- c("Dim.1", "Dim.2")
    names(cols)[1:2] <- c("Dim.1", "Dim.2")
    rows$Label <- rownames(rows); rows$Type <- "Ligne"
    cols$Label <- rownames(cols); cols$Type <- "Colonne"
    dplyr::bind_rows(rows, cols)
  }, error = function(e) {
    nutri_log_error("mod_rdim_helpers.R:rdim_ca_both", e)
    NULL
  })
}
