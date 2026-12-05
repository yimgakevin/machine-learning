# Vérifie le module réduction de dimension en isolation.
# Scénario A : ACP en mode plotly + analyse parallèle, HCPC, bootstrap,
# comparaison des méthodes et t-SNE/UMAP si les packages sont présents.
# Scénario B : rendu factoextra des 6 graphiques.
# Scénario C : FAMD sur variables mixtes.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(mod_rdim_ui("rdim"))
ids <- c(
  "rdim-rdim_method", "rdim-rdim_render_mode", "rdim-rdim_vars_ui",
  "rdim-run_rdim", "rdim-rdim_table", "rdim-rdim_scree_ui",
  "rdim-rdim_circle_ui", "rdim-rdim_biplot_ui", "rdim-rdim_contrib_ui",
  "rdim-dl_rdim_scree", "rdim-tsne_plot", "rdim-umap_plot",
  "rdim-hcpc_dendro", "rdim-cmp_methods_plot", "rdim-rdim_method_info",
  "rdim-run_parallel", "rdim-run_hcpc", "rdim-run_tsne", "rdim-run_umap",
  "rdim-run_boot", "rdim-run_cmp_methods"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_RDIM_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_RDIM_UI_OK |", length(ids), "IDs namespacés\n")

set.seed(51)
n <- 60
x1 <- rnorm(n)
d <- data.frame(
  x1 = x1,
  x2 = x1 + rnorm(n, 0, 0.4),
  x3 = x1 + rnorm(n, 0, 0.6),
  x4 = rnorm(n),
  sexe = rep(c("M", "F"), n / 2),
  region = rep(c("Nord", "Sud"), length.out = n),
  stringsAsFactors = FALSE
)

expect_out <- function(output, name, classes = NULL) {
  val <- output[[name]]
  if (is.null(val)) stop("Sortie vide : ", name)
  if (!is.null(classes) && !inherits(val, classes)) {
    stop("Classe inattendue pour ", name, " : ",
         paste(class(val), collapse = "/"))
  }
  invisible(val)
}

server_args <- list(
  df_f = shiny::reactive(d),
  vars_cat = shiny::reactive(c("sexe", "region")),
  vars_num = shiny::reactive(c("x1", "x2", "x3", "x4")),
  mapped_data = shiny::reactive(d),
  gpal = function(n, type = "cat") grDevices::rainbow(n),
  gprimary = function() "#0077B6"
)

# ── Scénario A : ACP plotly + workflows experts ────────────────────────────
ok1 <- tryCatch({
  shiny::testServer(mod_rdim_server, args = server_args, {
    session$setInputs(
      rdim_method = "pca",
      rdim_vars = c("x1", "x2", "x3", "x4"),
      rdim_ndim = 2,
      rdim_scale = TRUE,
      rdim_render_mode = "plotly",
      rdim_grp = "region",
      rdim_biplot_grp = "region",
      rdim_contrib_dim = 1,
      rdim_circle_color = "cos2",
      rdim_ind_color = "grp",
      rdim_axes_x = "Dim.1",
      rdim_axes_y = "Dim.2",
      rdim_contrib_thresh = TRUE,
      pa_nsim = 10,
      boot_nsim = 10,
      hcpc_nclust = 2,
      tsne_perp = 5,
      tsne_iter = 300,
      tsne_grp = "region",
      umap_nn = 5,
      umap_md = 0.1,
      umap_grp = "region",
      cmp_grp = "region",
      run_rdim = 1
    )
    session$flushReact()

    r <- rdim_res()
    if (is.null(r)) stop("Résultats ACP vides")
    if (r$method != "pca") stop("Méthode attendue pca, obtenue ", r$method)
    if (!inherits(r$res, "PCA")) stop("Objet FactoMineR::PCA attendu")

    # Sélecteurs et sorties de la section ACP
    for (nm in c(
      "rdim_vars_ui", "rdim_grp_ui", "rdim_biplot_grp_ui",
      "rdim_contrib_dim_ui", "rdim_scree_ui", "rdim_circle_ui",
      "rdim_biplot_ui", "rdim_contrib_ui", "rdim_cos2_ui",
      "rdim_heatmap_ui", "rdim_selec_auto", "rdim_kaiser_badge",
      "rdim_method_info"
    )) expect_out(output, nm)

    expect_out(output, "rdim_table", "json")
    expect_out(output, "rdim_scree", "json")
    expect_out(output, "rdim_circle", "json")
    expect_out(output, "rdim_biplot", "json")
    expect_out(output, "rdim_contrib", "json")
    expect_out(output, "rdim_cos2", "json")
    expect_out(output, "rdim_heatmap_contrib", "json")

    # Analyse parallèle (Horn)
    session$setInputs(run_parallel = 1)
    session$flushReact()
    pa <- rdim_pa_res()
    if (is.null(pa)) stop("Analyse parallèle vide")
    if (pa$n_sim != 10) stop("Analyse parallèle : ", pa$n_sim, " simulations")
    expect_out(output, "pa_plot", "json")
    expect_out(output, "pa_table", "json")

    # HCPC
    session$setInputs(run_hcpc = 1)
    session$flushReact()
    hcpc <- rdim_hcpc_res()
    if (is.null(hcpc)) stop("HCPC vide")
    expect_out(output, "hcpc_map", "json")
    expect_out(output, "hcpc_dendro", "json")
    expect_out(output, "hcpc_desc_table", "json")

    # Bootstrap des loadings
    session$setInputs(run_boot = 1)
    session$flushReact()
    bt <- rdim_boot_res()
    if (is.null(bt)) stop("Bootstrap vide")
    if (bt$n_boot != 10) stop("Bootstrap : ", bt$n_boot, " rééchantillonnages")
    session$setInputs(boot_dim = "Dim.1")
    session$flushReact()
    expect_out(output, "boot_dim_ui")
    expect_out(output, "boot_plot", "json")
    expect_out(output, "boot_table", "json")

    # t-SNE et UMAP : exécutés si les packages optionnels sont présents.
    has_tsne <- requireNamespace("Rtsne", quietly = TRUE)
    has_umap <- requireNamespace("uwot", quietly = TRUE)

    session$setInputs(run_tsne = 1)
    session$flushReact()
    if (has_tsne) {
      if (is.null(rdim_tsne_res())) stop("t-SNE vide alors que Rtsne est présent")
      expect_out(output, "tsne_grp_ui")
      expect_out(output, "tsne_plot", "json")
      cat("t-SNE             : Rtsne présent |", rdim_tsne_res()$n_obs, "observations\n")
    } else {
      if (!is.null(rdim_tsne_res())) stop("t-SNE calculé sans Rtsne")
      cat("t-SNE             : ignoré (Rtsne absent)\n")
    }

    session$setInputs(run_umap = 1)
    session$flushReact()
    if (has_umap) {
      if (is.null(rdim_umap_res())) stop("UMAP vide alors que uwot est présent")
      expect_out(output, "umap_grp_ui")
      expect_out(output, "umap_plot", "json")
      cat("UMAP              : uwot présent |", rdim_umap_res()$n_obs, "observations\n")
    } else {
      if (!is.null(rdim_umap_res())) stop("UMAP calculé sans uwot")
      cat("UMAP              : ignoré (uwot absent)\n")
    }

    # Comparaison des méthodes
    session$setInputs(run_cmp_methods = 1)
    session$flushReact()
    expect_out(output, "cmp_grp_ui")
    expect_out(output, "cmp_methods_plot", "json")

    cat("scénario A        : ACP plotly |",
        nrow(r$res$eig), "dimensions |",
        pa$n_retained, "axe(s) Horn | HCPC", hcpc$n_clust, "clusters\n")
  })
  TRUE
}, error = function(e) {
  cat("MOD_RDIM_FAIL (scénario A):", conditionMessage(e), "\n")
  FALSE
})

# ── Scénario B : rendu factoextra ──────────────────────────────────────────
ok2 <- if (ok1) tryCatch({
  shiny::testServer(mod_rdim_server, args = server_args, {
    session$setInputs(
      rdim_method = "pca",
      rdim_vars = c("x1", "x2", "x3", "x4"),
      rdim_ndim = 2,
      rdim_scale = TRUE,
      rdim_render_mode = "factoextra",
      rdim_grp = "region",
      rdim_biplot_grp = "region",
      rdim_contrib_dim = 1,
      rdim_circle_color = "cos2",
      rdim_ind_color = "grp",
      rdim_axes_x = "Dim.1",
      rdim_axes_y = "Dim.2",
      rdim_contrib_thresh = TRUE,
      run_rdim = 1
    )
    session$flushReact()

    if (is.null(rdim_res())) stop("Résultats ACP vides (factoextra)")
    for (nm in c("rdim_scree_fviz", "rdim_circle_fviz", "rdim_biplot_fviz",
                 "rdim_contrib_fviz", "rdim_cos2_fviz", "rdim_heatmap_fviz")) {
      expect_out(output, nm)
    }
    cat("scénario B        : 6 graphiques factoextra\n")
  })
  TRUE
}, error = function(e) {
  cat("MOD_RDIM_FAIL (scénario B):", conditionMessage(e), "\n")
  FALSE
}) else FALSE

# ── Scénario C : FAMD sur variables mixtes ─────────────────────────────────
ok3 <- if (ok1 && ok2) tryCatch({
  shiny::testServer(mod_rdim_server, args = server_args, {
    session$setInputs(
      rdim_method = "famd",
      rdim_vars = c("x1", "x2", "sexe", "region"),
      rdim_ndim = 2,
      rdim_scale = TRUE,
      rdim_render_mode = "plotly",
      rdim_grp = "region",
      rdim_biplot_grp = "region",
      rdim_contrib_dim = 1,
      rdim_circle_color = "cos2",
      rdim_ind_color = "grp",
      rdim_axes_x = "Dim.1",
      rdim_axes_y = "Dim.2",
      rdim_contrib_thresh = TRUE,
      run_rdim = 1
    )
    session$flushReact()

    r <- rdim_res()
    if (is.null(r)) stop("Résultats FAMD vides")
    if (r$method != "famd") stop("Méthode attendue famd, obtenue ", r$method)
    if (!inherits(r$res, "FAMD")) stop("Objet FactoMineR::FAMD attendu")
    expect_out(output, "rdim_table", "json")
    expect_out(output, "rdim_scree", "json")
    expect_out(output, "rdim_biplot", "json")
    expect_out(output, "rdim_contrib", "json")
    cat("scénario C        : FAMD", nrow(r$res$eig), "dimensions\n")
  })
  TRUE
}, error = function(e) {
  cat("MOD_RDIM_FAIL (scénario C):", conditionMessage(e), "\n")
  FALSE
}) else FALSE

if (ok1 && ok2 && ok3) {
  cat("CHECK_MOD_RDIM_OK | 3 scénarios, 40 sorties\n")
} else {
  quit(status = 1)
}
