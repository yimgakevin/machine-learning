# Vérifie le module clustering en isolation.
# Scénario A : K-means avec k automatique, stabilité bootstrap, comparaison,
# qualité et exports réels.
# Scénario B : CAH avec k fixé (dendrogramme réel).
# Scénario C : DBSCAN (epsilon et partition).
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(mod_clust_ui("clust"))
ids <- c(
  "clust-clust_method", "clust-clust_auto_k", "clust-run_clust",
  "clust-clust_summary", "clust-clust_plot2d", "clust-clust_optimal",
  "clust-clust_dendro", "clust-clust_profile", "clust-clust_table",
  "clust-clust_stab_note", "clust-run_stability", "clust-clust_stab_tbl",
  "clust-clust_stab_plot", "clust-clust_compare_tbl", "clust-clust_compare_note",
  "clust-clust_quality_tbl", "clust-clust_mask_small", "clust-clust_dl_csv",
  "clust-clust_dl_xlsx", "clust-clust_export_info"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_CLUST_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_CLUST_UI_OK |", length(ids), "IDs namespacés\n")

set.seed(42)
n <- 90
d <- data.frame(
  x = c(rnorm(30, -2), rnorm(30, 0), rnorm(30, 2)),
  y = c(rnorm(30, -1), rnorm(30, 1), rnorm(30, -1)),
  z = c(rnorm(30, 1), rnorm(30, -1), rnorm(30, 1)),
  groupe = rep(c("A", "B", "C"), each = 30),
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
  vars_num = shiny::reactive(c("x", "y", "z")),
  gpal = function(n, type = "cat") grDevices::hcl.colors(n, "viridis"),
  gprimary = function() "#0077B6"
)

# ── Scénario A : K-means, stabilité, exports ───────────────────────────────
ok1 <- tryCatch({
  shiny::testServer(mod_clust_server, args = server_args, {
    session$setInputs(
      clust_method = "kmeans",
      clust_auto_k = TRUE,
      clust_vars = c("x", "y", "z"),
      clust_mask_small = TRUE,
      run_clust = 1
    )
    session$flushReact()

    cr <- clust_res()
    if (is.null(cr)) stop("Résultats K-means vides")
    if (cr$res$k < 2) stop("K-means : k = ", cr$res$k)

    # Visualisation · k optimal · profil · tableau · résumé
    expect_out(output, "clust_plot2d", "json")
    expect_out(output, "clust_optimal", "json")
    expect_out(output, "clust_profile", "json")
    expect_out(output, "clust_table", "json")
    expect_out(output, "clust_summary")

    # Stabilité bootstrap (B = 30)
    session$setInputs(run_stability = 1)
    session$flushReact()
    st <- clust_stab()
    if (is.null(st)) stop("Stabilité bootstrap vide")
    if (length(st$aris) != 30) stop("Bootstrap : ", length(st$aris), " rééchantillonnages")
    expect_out(output, "clust_stab_note")
    expect_out(output, "clust_stab_tbl", "json")
    expect_out(output, "clust_stab_plot", "json")

    # Comparaison de méthodes et qualité
    expect_out(output, "clust_compare_tbl", "json")
    expect_out(output, "clust_compare_note")
    expect_out(output, "clust_quality_tbl", "json")

    # Exports réels
    expect_out(output, "clust_export_info")
    p_csv <- expect_out(output, "clust_dl_csv", "character")
    if (!file.exists(p_csv)) stop("Export CSV absent")
    csv <- utils::read.csv(p_csv, check.names = FALSE)
    if (!"Table" %in% names(csv)) stop("Colonne Table absente du CSV")
    if (!all(c("Profil clusters", "Stabilité", "Qualité") %in% unique(csv$Table)))
      stop("Tableaux manquants dans le CSV : ", paste(unique(csv$Table), collapse = ", "))

    p_xlsx <- expect_out(output, "clust_dl_xlsx", "character")
    if (!file.exists(p_xlsx)) stop("Export Excel absent")
    sheets <- openxlsx::getSheetNames(p_xlsx)
    if (!all(c("Profil clusters", "Stabilité", "Qualité") %in% sheets))
      stop("Feuilles Excel manquantes : ", paste(sheets, collapse = ", "))

    cat("scénario A        : K-means auto | k =", cr$res$k,
        "| ARI moyen =", round(st$mean_ari, 3), "\n")
    cat("exports           :", length(sheets), "feuille(s) Excel |",
        nrow(csv), "lignes CSV\n")
  })
  TRUE
}, error = function(e) {
  cat("MOD_CLUST_FAIL (scénario A):", conditionMessage(e), "\n")
  FALSE
})

# ── Scénario B : CAH avec k fixé (dendrogramme réel) ───────────────────────
ok2 <- if (ok1) tryCatch({
  shiny::testServer(mod_clust_server, args = server_args, {
    session$setInputs(
      clust_method = "hclust",
      clust_auto_k = FALSE,
      clust_k = 3,
      clust_vars = c("x", "y", "z"),
      run_clust = 1
    )
    session$flushReact()

    cr <- clust_res()
    if (is.null(cr)) stop("Résultats CAH vides")
    if (cr$res$method != "CAH (Ward.D2)") stop("Méthode CAH non utilisée")
    if (cr$res$k != 3) stop("CAH : k = ", cr$res$k)

    expect_out(output, "clust_k_ui")
    expect_out(output, "clust_dendro")
    expect_out(output, "clust_plot2d", "json")
    expect_out(output, "clust_table", "json")
    cat("scénario B        : CAH Ward.D2 | k = 3 | dendrogramme tracé\n")
  })
  TRUE
}, error = function(e) {
  cat("MOD_CLUST_FAIL (scénario B):", conditionMessage(e), "\n")
  FALSE
}) else FALSE

# ── Scénario C : DBSCAN ────────────────────────────────────────────────────
ok3 <- if (ok1 && ok2) tryCatch({
  shiny::testServer(mod_clust_server, args = server_args, {
    session$setInputs(
      clust_method = "dbscan",
      clust_auto_k = TRUE,
      clust_eps = 0.5,
      clust_vars = c("x", "y", "z"),
      run_clust = 1
    )
    session$flushReact()

    expect_out(output, "clust_eps_ui")
    cr <- clust_res()
    if (is.null(cr)) stop("Résultats DBSCAN vides")
    expect_out(output, "clust_plot2d", "json")
    expect_out(output, "clust_summary")
    cat("scénario C        : DBSCAN eps = 0.5 |",
        length(unique(cr$res$clusters)), "groupe(s)\n")
  })
  TRUE
}, error = function(e) {
  cat("MOD_CLUST_FAIL (scénario C):", conditionMessage(e), "\n")
  FALSE
}) else FALSE

if (ok1 && ok2 && ok3) {
  cat("CHECK_MOD_CLUST_OK | 3 scénarios, 18 sorties\n")
} else {
  quit(status = 1)
}
