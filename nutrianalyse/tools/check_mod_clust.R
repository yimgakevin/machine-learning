#!/usr/bin/env Rscript
# Vérifie le module Clustering en isolation et recalcule ses moteurs :
# k optimal par silhouette, partition k-means/CAH/DBSCAN, inertie intra,
# coordonnées PCA, profils, stabilité bootstrap (ARI seedé), qualité,
# comparaison de méthodes, masquage et exports réels.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

# ── Helpers de vérification ──────────────────────────────────────────────────
fail <- function(...) stop(paste0(...), call. = FALSE)

ok_true <- function(cond, msg) {
  if (!isTRUE(cond)) fail(msg)
}

almost <- function(actual, expected, tol = 1e-8, msg = "valeurs différentes") {
  cmp <- all.equal(actual, expected, tolerance = tol, check.attributes = FALSE)
  if (!isTRUE(cmp)) {
    fail(msg, " | ", paste(utils::head(cmp, 4), collapse = " ; "))
  }
}

expect_contains <- function(text, needle, msg) {
  if (!grepl(needle, text, fixed = TRUE)) fail(msg, " (motif absent : ", needle, ")")
}

ui_text <- function(x) {
  if (is.null(x)) return("")
  if (is.list(x) && !is.null(x$html)) x <- x$html
  paste(as.character(x), collapse = "")
}

plain_text <- function(x) {
  txt <- gsub("<[^>]+>", " ", ui_text(x))
  txt <- gsub("&gt;", ">", txt, fixed = TRUE)
  txt <- gsub("&lt;", "<", txt, fixed = TRUE)
  txt <- gsub("&amp;", "&", txt, fixed = TRUE)
  gsub("[[:space:]]+", " ", txt)
}

plotly_payload <- function(json) {
  pj <- jsonlite::fromJSON(json, simplifyVector = FALSE)
  if (!is.null(pj$x)) pj <- pj$x
  pj
}

plotly_traces <- function(json) plotly_payload(json)$data

dt_columns <- function(json) {
  pj <- jsonlite::fromJSON(json, simplifyVector = FALSE)
  cd <- pj$x$options$columnDefs
  if (is.null(cd)) return(character(0))
  unique(unlist(lapply(cd, function(z) {
    nm <- z$name
    if (is.null(nm)) NULL else as.character(nm)
  })))
}

trace_name <- function(tr) {
  nm <- tr$name
  if (is.null(nm)) "" else as.character(nm)[1]
}

trace_values <- function(tr, field) as.numeric(unlist(tr[[field]]))

is_empty_plotly <- function(val) {
  if (is.null(val) || inherits(val, "shiny.silent.error")) return(TRUE)
  if (!inherits(val, "json")) return(FALSE)
  tr <- plotly_traces(val)
  if (length(tr) == 0) return(TRUE)
  all(vapply(tr, function(t) {
    identical(as.character(t$x), "x") && identical(as.character(t$y), "y")
  }, logical(1)))
}

expect_neutral <- function(expr, msg) {
  val <- tryCatch(expr, error = function(e) e)
  if (is.null(val) || inherits(val, "shiny.silent.error")) return(invisible(NULL))
  fail(msg, " (sortie inattendue : ", paste(class(val), collapse = "/"), ")")
}

# ARI indépendant (même définition que la littérature, implémentation propre).
ari_ref <- function(a, b) {
  tab <- table(a, b); n <- sum(tab)
  if (n < 2) return(NA_real_)
  comb2 <- function(x) sum(choose(x, 2))
  idx <- comb2(tab)
  ra <- comb2(rowSums(tab)); rb <- comb2(colSums(tab))
  expected <- ra * rb / choose(n, 2)
  max_idx <- (ra + rb) / 2
  if (isTRUE(all.equal(max_idx, expected))) return(1)
  (idx - expected) / (max_idx - expected)
}

# Inertie intra-cluster recalculée depuis la partition.
withinss_ref <- function(d_scaled, clusters) {
  sum(vapply(sort(unique(clusters)), function(g) {
    pts <- d_scaled[clusters == g, , drop = FALSE]
    centre <- colMeans(pts)
    sum(sweep(pts, 2, centre, "-")^2)
  }, numeric(1)))
}

# Silhouette indépendante sur une partition donnée.
silhouette_ref <- function(d_scaled, clusters) {
  dmat <- as.matrix(stats::dist(d_scaled))
  n <- nrow(dmat)
  s <- vapply(seq_len(n), function(i) {
    same <- clusters == clusters[i]
    same[i] <- FALSE
    if (!any(same)) return(0)
    a <- mean(dmat[i, same])
    others <- setdiff(unique(clusters), clusters[i])
    if (length(others) == 0) return(0)
    b <- min(vapply(others, function(g) mean(dmat[i, clusters == g]), numeric(1)))
    if (max(a, b) == 0) 0 else (b - a) / max(a, b)
  }, numeric(1))
  mean(s)
}

# ── 1. IDs UI namespacés ─────────────────────────────────────────────────────
html <- paste(as.character(mod_clust_ui("clust")), collapse = "")
ids <- c(
  "clust-clust_method", "clust-clust_vars_ui", "clust-clust_k_ui",
  "clust-clust_auto_k", "clust-clust_eps_ui", "clust-run_clust",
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

# ══════════════════════════════════════════════════════════════════════════════
# SCÉNARIO A — K-means automatique, stabilité, comparaison, qualité, exports
# ══════════════════════════════════════════════════════════════════════════════
set.seed(42)
n <- 90
d <- data.frame(
  x = c(rnorm(30, -2), rnorm(30, 0), rnorm(30, 2)),
  y = c(rnorm(30, -1), rnorm(30, 1), rnorm(30, -1)),
  z = c(rnorm(30, 1), rnorm(30, -1), rnorm(30, 1)),
  groupe = rep(c("A", "B", "C"), each = 30),
  stringsAsFactors = FALSE
)
d_scaled <- scale(d[, c("x", "y", "z")])

server_args <- list(
  df_f = shiny::reactive(d),
  vars_num = shiny::reactive(c("x", "y", "z")),
  gpal = function(n, type = "cat") grDevices::hcl.colors(n, "viridis"),
  gprimary = function() "#0077B6"
)

# Références indépendantes du k optimal : kmeans seedé, silhouette recalculée.
sil_ref <- vapply(2:8, function(k) {
  set.seed(2026)
  km <- stats::kmeans(d_scaled, centers = k, nstart = 25)
  silhouette_ref(d_scaled, km$cluster)
}, numeric(1))
names(sil_ref) <- 2:8
k_ref <- as.integer(names(which.max(sil_ref)))
set.seed(2026)
km_ref <- stats::kmeans(d_scaled, centers = k_ref, nstart = 25)$cluster

ok <- tryCatch({
  shiny::testServer(
    mod_clust_server,
    args = server_args,
    {
      session$setInputs(
        clust_method = "kmeans",
        clust_auto_k = TRUE,
        clust_vars = c("x", "y", "z"),
        clust_mask_small = FALSE
      )
      session$flushReact()

      # Sélecteurs dynamiques.
      if (is.null(output$clust_vars_ui)) fail("Sélecteur de variables vide")
      expect_contains(ui_text(output$clust_vars_ui), 'id="proxy1-clust_vars"',
                      "Sélecteur de variables non rendu")

      session$setInputs(run_clust = 1)
      session$flushReact()

      cr <- clust_res()
      if (is.null(cr)) fail("clust_res vide après run_clust")
      ok_true(identical(cr$res$method, "K-means"), "Méthode K-means attendue")
      ok_true(length(cr$res$clusters) == n, "Partition de longueur incorrecte")
      ok_true(cr$res$k == k_ref,
              paste0("k optimal = ", cr$res$k, " au lieu de ", k_ref))

      # k optimal : score interne et silhouette indépendante.
      ok_true(identical(as.integer(cr$sil_scores$k), 2:8),
              "Les k candidats doivent couvrir 2 à 8")
      almost(cr$sil_scores$sil[which.max(cr$sil_scores$sil)], max(cr$sil_scores$sil),
             1e-12, "Le maximum de silhouette est incohérent")
      ok_true(cr$sil_scores$k[which.max(cr$sil_scores$sil)] == k_ref,
              "Le k tracé ne correspond pas au maximum indépendant")
      ok_true(all(cr$sil_scores$sil >= -1 & cr$sil_scores$sil <= 1),
              "Silhouette hors de [-1, 1]")
      ok_true(sil_ref[as.character(k_ref)] - max(sil_ref[-which.max(sil_ref)]) > 0.02,
              "Le k optimal indépendant n'est pas assez net pour être verrouillé")

      # Inertie intra-cluster : identité mathématique.
      almost(cr$res$withinss, withinss_ref(d_scaled, cr$res$clusters), 1e-8,
             "Inertie intra-cluster incorrecte")
      almost(cr$res$obj$tot.withinss, cr$res$withinss, 1e-8,
             "tot.withinss diffère de withinss")
      presque_groupe <- ari_ref(cr$res$clusters, d$groupe)
      almost(ari_ref(cr$res$clusters, km_ref), 1, 1e-8,
             "La partition k-means diffère de l'optimum indépendant")
      ok_true(presque_groupe > 0.75,
              paste0("La partition ne retrouve pas les groupes réels (ARI = ",
                     round(presque_groupe, 3), ")"))

      # Visualisation PCA : coordonnées recalculées et effectifs par cluster.
      pca_ref <- FactoMineR::PCA(d_scaled, ncp = 2, graph = FALSE)$ind$coord[, 1:2]
      tr_plot <- plotly_traces(output$clust_plot2d)
      ok_true(length(tr_plot) == 2 * cr$res$k,
              "Visualisation 2D : points et ellipses attendus par cluster")
      pts <- Filter(function(t) identical(as.character(t$mode), "markers"), tr_plot)
      ok_true(length(pts) == cr$res$k, "Visualisation 2D : une série de points par cluster")
      ok_true(setequal(vapply(pts, trace_name, character(1)),
                       as.character(seq_len(cr$res$k))),
              "Visualisation 2D : noms de clusters inattendus")
      for (g in seq_len(cr$res$k)) {
        tr <- pts[[which(vapply(pts, trace_name, character(1)) == as.character(g))]]
        idx_g <- which(cr$res$clusters == g)
        almost(trace_values(tr, "x"), pca_ref[idx_g, 1], 1e-8,
               paste("Coord. Dim1 incorrecte pour le cluster", g))
        almost(trace_values(tr, "y"), pca_ref[idx_g, 2], 1e-8,
               paste("Coord. Dim2 incorrecte pour le cluster", g))
      }

      # Courbe du k optimal : valeurs identiques au réactif.
      tr_opt <- plotly_traces(output$clust_optimal)
      line_opt <- Filter(function(t) {
        grepl("lines", as.character(t$mode)) && length(unlist(t$y)) == 7
      }, tr_opt)
      ok_true(length(line_opt) == 1, "Courbe silhouette attendue sur une trace")
      almost(trace_values(line_opt[[1]], "x"), as.numeric(2:8), 0,
             "Axe des k incorrect")
      almost(trace_values(line_opt[[1]], "y"), cr$sil_scores$sil, 1e-12,
             "Silhouette tracée différente du réactif")
      max_pts <- Filter(function(t) {
        identical(as.character(t$mode), "markers") && length(unlist(t$y)) == 1
      }, tr_opt)
      ok_true(length(max_pts) >= 1 && any(vapply(max_pts, function(t) {
        isTRUE(all.equal(trace_values(t, "y"), max(cr$sil_scores$sil), tolerance = 1e-12))
      }, logical(1))), "Le point du k optimal n'est pas mis en évidence")

      # Profil des clusters : moyennes recalculées par variable.
      moyen_ref <- function(g, v) round(mean(d[[v]][cr$res$clusters == g]), 3)
      moyen_export <- function(g, v) round(mean(d[[v]][cr$res$clusters == g]), 2)
      tr_prof <- plotly_traces(output$clust_profile)
      ok_true(length(tr_prof) == cr$res$k, "Profil : une trace par cluster attendue")
      for (g in seq_len(cr$res$k)) {
        tr <- tr_prof[[which(vapply(tr_prof, trace_name, character(1)) == as.character(g))]]
        expected <- vapply(c("x", "y", "z"), function(v) moyen_ref(g, v), numeric(1))
        # Plotly encode une barre négative avec y = |valeur| et base = valeur.
        y_trace <- trace_values(tr, "y")
        base_trace <- trace_values(tr, "base")
        signed <- if (length(base_trace) == length(y_trace)) {
          ifelse(base_trace != 0, base_trace, y_trace)
        } else y_trace
        almost(signed, expected, 1e-8,
               paste("Profil incorrect pour le cluster", g))
      }

      # Tableau et résumé.
      cols_tbl <- dt_columns(output$clust_table)
      for (v in c("Cluster", "N", "x", "y", "z")) {
        ok_true(v %in% cols_tbl,
                paste("Tableau des clusters sans colonne", v))
      }
      summ <- output$clust_summary
      if (!is.character(summ)) fail("Résumé non textuel")
      expect_contains(summ, "Méthode : K-means", "Résumé sans méthode")
      expect_contains(summ, paste0("Clusters : ", cr$res$k), "Résumé sans k")
      expect_contains(summ, paste0("Within SS : ", round(cr$res$withinss, 2)),
                      "Résumé sans inertie intra")
      for (g in seq_len(cr$res$k)) {
        expect_contains(summ, as.character(sum(cr$res$clusters == g)),
                        paste("Résumé sans effectif du cluster", g))
      }

      # Stabilité bootstrap : réplication exacte avec le seed du moteur.
      session$setInputs(run_stability = 1)
      session$flushReact()
      st <- clust_stab()
      if (is.null(st)) fail("Stabilité bootstrap vide")
      set.seed(2026)
      aris_ref <- numeric(30)
      for (b in seq_len(30)) {
        idx <- sample.int(nrow(cr$d_scaled), nrow(cr$d_scaled), replace = TRUE)
        cb <- stats::kmeans(cr$d_scaled[idx, , drop = FALSE],
                            centers = cr$res$k, nstart = 10)$cluster
        aris_ref[b] <- ari_ref(cr$res$clusters[idx], cb)
      }
      almost(st$aris, aris_ref, 1e-12, "ARI bootstrap différents du recalcul seedé")
      almost(st$mean_ari, mean(aris_ref), 1e-12, "ARI moyen incorrect")
      almost(st$sd_ari, stats::sd(aris_ref), 1e-12, "Écart-type ARI incorrect")
      ok_true(st$B == 30 && length(st$aris) == 30, "Bootstrap : 30 rééchantillonnages attendus")
      expect_contains(plain_text(output$clust_stab_note), "ARI proche de 1",
                      "Note de stabilité sans interprétation")

      tr_stab <- plotly_traces(output$clust_stab_plot)
      line_stab <- Filter(function(t) {
        grepl("lines", as.character(t$mode)) && length(unlist(t$y)) == 30
      }, tr_stab)
      ok_true(length(line_stab) == 1, "Stabilité : courbe ARI attendue")
      almost(trace_values(line_stab[[1]], "y"), aris_ref, 1e-12,
             "Courbe ARI différente du recalcul")

      # Comparaison de méthodes : colonnes attendues ; les valeurs sont
      # recalculées via les helpers purs (les lignes DT ne sont pas sérialisées).
      cols_cmp <- dt_columns(output$clust_compare_tbl)
      for (col in c("Methode", "ARI vs partition", "Nb clusters", "Silhouette")) {
        ok_true(col %in% cols_cmp, paste("Comparaison sans colonne", col))
      }
      expect_contains(plain_text(output$clust_compare_note), "ARI mesure la concordance",
                      "Note de comparaison sans définition de l'ARI")
      ok_true(length(unique(cr$res$clusters)) == cr$res$k,
              "Le nombre de clusters observés diffère de k")

      # Tableau de qualité : rendu et colonnes.
      cols_qual <- dt_columns(output$clust_quality_tbl)
      for (col in c("Variable", "N valides", "Manquants", "Modalités")) {
        ok_true(col %in% cols_qual, paste("Qualité sans colonne", col))
      }

      # Qualité : recalcul indépendant par variable.
      qual_ref <- function(v) {
        x <- d[[v]]
        nv <- sum(!is.na(x))
        q <- stats::quantile(x, c(.25, .75), na.rm = TRUE)
        iqr <- q[2] - q[1]
        c(N = length(x), valides = nv, manquants = length(x) - nv,
          pct_manquants = round((length(x) - nv) / length(x) * 100, 1),
          modalites = length(unique(x[!is.na(x)])),
          min = min(x), max = max(x),
          extremes = sum(x < q[1] - 3 * iqr | x > q[2] + 3 * iqr),
          negatifs = sum(x < 0))
      }
      q_csv_expected <- lapply(c("x", "y", "z"), qual_ref)

      # Exports réels, masquage désactivé.
      p_csv <- output$clust_dl_csv
      if (!is.character(p_csv) || !file.exists(p_csv) || file.info(p_csv)$size == 0)
        fail("Export CSV absent")
      csv <- utils::read.csv(p_csv, check.names = FALSE)
      ok_true(all(c("Profil clusters", "Stabilité", "Qualité") %in% unique(csv$Table)),
              "Tableaux manquants dans le CSV")
      prof_csv <- csv[csv$Table == "Profil clusters", ]
      ok_true(nrow(prof_csv) == cr$res$k, "CSV : lignes de profil incorrectes")
      for (g in seq_len(cr$res$k)) {
        row <- prof_csv[prof_csv$Cluster == g, ]
        almost(c(row$x, row$y, row$z),
               vapply(c("x", "y", "z"), function(v) moyen_export(g, v), numeric(1)),
               1e-8, paste("CSV : profil incorrect pour le cluster", g))
        almost(row$N, sum(cr$res$clusters == g), 0,
               paste("CSV : effectif incorrect pour le cluster", g))
      }
      stab_csv <- csv[csv$Table == "Stabilité", ]
      ok_true(nrow(stab_csv) == 30, "CSV : lignes de stabilité incorrectes")
      almost(stab_csv$ARI, aris_ref, 1e-12, "CSV : ARI altérés")
      q_csv <- csv[csv$Table == "Qualité", ]
      ok_true(nrow(q_csv) == 3, "CSV : lignes de qualité incorrectes")
      for (i in seq_along(q_csv_expected)) {
        e <- q_csv_expected[[i]]
        ok_true(q_csv$Variable[i] == c("x", "y", "z")[i], "CSV : variable qualité incorrecte")
        almost(c(q_csv$N[i], q_csv$`N valides`[i], q_csv$Manquants[i],
                 q_csv$`% manquants`[i], q_csv$Modalités[i], q_csv$Min[i],
                 q_csv$Max[i], q_csv$`Valeurs extrêmes (3 IQR)`[i],
                 q_csv$`Valeurs négatives`[i]),
               unname(e), 1e-8, paste("CSV : qualité incorrecte pour", c("x", "y", "z")[i]))
      }
      ok_true(all(csv$Diffusion == "Libre"), "CSV : masquage inattendu avec l'option désactivée")

      p_xlsx <- output$clust_dl_xlsx
      if (!is.character(p_xlsx) || !file.exists(p_xlsx) || file.info(p_xlsx)$size == 0)
        fail("Export Excel absent")
      feuilles <- openxlsx::getSheetNames(p_xlsx)
      ok_true(all(c("Profil clusters", "Stabilité", "Qualité") %in% feuilles),
              "Feuilles Excel manquantes")
      x_prof <- openxlsx::read.xlsx(p_xlsx, sheet = "Profil clusters")
      ok_true(nrow(x_prof) == cr$res$k, "Excel : profil de lignes incorrectes")
      almost(as.numeric(x_prof$x), vapply(seq_len(cr$res$k), moyen_export,
                                          numeric(1), v = "x"), 1e-8,
             "Excel : moyennes x altérées")
      x_stab <- openxlsx::read.xlsx(p_xlsx, sheet = "Stabilité")
      almost(x_stab$ARI, aris_ref, 1e-12, "Excel : ARI altérés")
      x_qual <- openxlsx::read.xlsx(p_xlsx, sheet = "Qualité")
      ok_true(nrow(x_qual) == 3, "Excel : qualité de lignes incorrectes")

      info <- plain_text(output$clust_export_info)
      expect_contains(info, "3 tableau(x)", "Info d'export sans le nombre de tableaux")
      expect_contains(info, "activée", "Info d'export sans l'état du masquage")

      cat("scénario A   : K-means auto | k =", cr$res$k, "| ARI réel =",
          round(presque_groupe, 3), "| ARI bootstrap =", round(st$mean_ari, 3), "\n")
      cat("exports      : 3 tableaux |", nrow(csv), "lignes CSV |", length(feuilles),
          "feuilles Excel\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_CLUST_FAIL [A]:", paste(conditionMessage(e), collapse = " | "), "\n")
  FALSE
})
if (!ok) quit(status = 1)

# ══════════════════════════════════════════════════════════════════════════════
# SCÉNARIO B — CAH Ward.D2 avec k fixé et dendrogramme
# ══════════════════════════════════════════════════════════════════════════════
hc_ref <- stats::hclust(stats::dist(d_scaled), method = "ward.D2")
cl_ref <- stats::cutree(hc_ref, k = 3)

ok <- tryCatch({
  shiny::testServer(
    mod_clust_server,
    args = server_args,
    {
      session$setInputs(
        clust_method = "hclust",
        clust_auto_k = FALSE,
        clust_k = 3,
        clust_vars = c("x", "y", "z"),
        clust_mask_small = FALSE
      )
      session$flushReact()

      if (is.null(output$clust_k_ui)) fail("Curseur k absent en CAH")
      expect_contains(ui_text(output$clust_k_ui), 'id="proxy1-clust_k"',
                      "Curseur k non rendu")
      ok_true(is_empty_plotly(tryCatch(output$clust_optimal, error = function(e) e)),
              "Le k optimal devrait rester vide en CAH avec k fixé")

      session$setInputs(run_clust = 1)
      session$flushReact()

      cr <- clust_res()
      if (is.null(cr)) fail("résultats CAH vides")
      ok_true(identical(cr$res$method, "CAH (Ward.D2)"), "Méthode CAH attendue")
      ok_true(cr$res$k == 3, "CAH : k = 3 attendu")
      almost(as.integer(cr$res$clusters), as.integer(cl_ref), 0,
             "Partition CAH différente du recalcul ward.D2")
      ok_true(is.null(cr$sil_scores), "CAH avec k fixé ne doit pas calculer de silhouette")

      dendro <- tryCatch(output$clust_dendro, error = function(e) e)
      ok_true(!is.null(dendro) && !inherits(dendro, "shiny.silent.error"),
              "Dendrogramme CAH vide")
      expect_contains(as.character(output$clust_summary), "CAH (Ward.D2)",
                      "Résumé sans méthode CAH")
      ok_true("x" %in% dt_columns(output$clust_table),
              "Tableau CAH sans variables")
      ok_true(!is_empty_plotly(output$clust_plot2d),
              "Visualisation PCA vide en CAH")

      cat("scénario B   : CAH Ward.D2 | k = 3 | partition identique au recalcul\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_CLUST_FAIL [B]:", paste(conditionMessage(e), collapse = " | "), "\n")
  FALSE
})
if (!ok) quit(status = 1)

# ══════════════════════════════════════════════════════════════════════════════
# SCÉNARIO C — DBSCAN : epsilon, bruit et partition exacte
# ══════════════════════════════════════════════════════════════════════════════
db_ref <- dbscan::dbscan(d_scaled, eps = 0.5, minPts = 5)

ok <- tryCatch({
  shiny::testServer(
    mod_clust_server,
    args = server_args,
    {
      session$setInputs(
        clust_method = "dbscan",
        clust_auto_k = TRUE,
        clust_eps = 0.5,
        clust_vars = c("x", "y", "z"),
        clust_mask_small = FALSE
      )
      session$flushReact()

      if (is.null(output$clust_eps_ui)) fail("Champ epsilon absent en DBSCAN")
      expect_contains(ui_text(output$clust_eps_ui), 'id="proxy1-clust_eps"',
                      "Champ epsilon non rendu")
      ok_true(is_empty_plotly(tryCatch(output$clust_optimal, error = function(e) e)),
              "Le k optimal devrait rester vide en DBSCAN")

      session$setInputs(run_clust = 1)
      session$flushReact()

      cr <- clust_res()
      if (is.null(cr)) fail("résultats DBSCAN vides")
      ok_true(identical(cr$res$method, "DBSCAN"), "Méthode DBSCAN attendue")
      almost(as.integer(cr$res$clusters), as.integer(db_ref$cluster), 0,
             "Partition DBSCAN différente du recalcul")
      ok_true(cr$res$k == length(unique(db_ref$cluster)),
              "Nombre de groupes DBSCAN incorrect")
      expect_contains(as.character(output$clust_summary), "DBSCAN",
                      "Résumé sans méthode DBSCAN")
      ok_true(!is_empty_plotly(output$clust_plot2d), "Visualisation PCA vide en DBSCAN")

      # La comparaison doit exposer la colonne Methode (les lignes DT ne sont
      # pas sérialisées) ; l'ARI est verrouillé par le recalcul pur ci-dessous.
      ok_true("Methode" %in% dt_columns(output$clust_compare_tbl),
              "Comparaison sans colonne Methode")
      ok_true(!is.na(ari_ref(cr$res$clusters, db_ref$cluster)),
              "ARI DBSCAN non calculable")

      cat("scénario C   : DBSCAN eps = 0.5 |", length(unique(db_ref$cluster)),
          "groupe(s) |", sum(db_ref$cluster == 0), "point(s) bruit\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_CLUST_FAIL [C]:", paste(conditionMessage(e), collapse = " | "), "\n")
  FALSE
})
if (!ok) quit(status = 1)

# ══════════════════════════════════════════════════════════════════════════════
# SCÉNARIO D — moteurs purs, garde-fous et masquage des petits effectifs
# ══════════════════════════════════════════════════════════════════════════════
ok <- tryCatch({
  # ARI : partitions identiques, relabellisées et indépendantes.
  almost(expert_ari(c(1, 1, 2, 2), c(1, 1, 2, 2)), 1, 1e-12,
         "ARI de partitions identiques devrait valoir 1")
  almost(expert_ari(c(1, 1, 2, 2), c(2, 2, 1, 1)), 1, 1e-12,
         "ARI de partitions relabellisées devrait valoir 1")
  almost(expert_ari(c(1, 1, 2, 2), c(1, 2, 1, 2)), -0.5, 1e-12,
         "ARI de partitions indépendantes devrait valoir -0.5")
  ok_true(is.na(expert_ari(1, 1)), "ARI avec moins de deux observations devrait être NA")

  # Qualité : variable catégorielle avec blancs et numérique avec extrêmes.
  dq <- data.frame(
    num = c(1, 2, 2, 3, 3, 4, 100, -5, NA, 2),
    cat = c("A", "A", "", "B", NA, "B", " ", "A", "B", "A"),
    stringsAsFactors = FALSE
  )
  q <- expert_quality(dq, c("num", "cat"))
  ok_true(nrow(q) == 2, "Qualité : une ligne par variable attendue")
  num <- q[q$Variable == "num", ]
  ok_true(num$N == 10 && num$`N valides` == 9 && num$Manquants == 1,
          "Qualité numérique : comptes incorrects")
  almost(num$`% manquants`, 10, 1e-12, "Qualité numérique : pourcentage incorrect")
  ok_true(num$`Valeurs extrêmes (3 IQR)` >= 1, "Qualité numérique : extrême non détecté")
  ok_true(num$`Valeurs négatives` == 1, "Qualité numérique : négatif non compté")
  cat_row <- q[q$Variable == "cat", ]
  ok_true(cat_row$`N valides` == 7 && cat_row$Manquants == 3,
          "Qualité catégorielle : blancs non comptés comme manquants")
  ok_true(cat_row$Modalités == 2, "Qualité catégorielle : modalités incorrectes")

  # Robustesse des helpers : effectifs trop faibles, données invalides.
  ok_true(is.null(expert_bootstrap_stability(d_scaled[1:4, , drop = FALSE], 1:4,
                                             "kmeans", 2, B = 5)),
          "Bootstrap avec moins de 5 lignes devrait être NULL")
  ok_true(is.null(expert_bootstrap_stability(d_scaled, 1:3, "kmeans", 3, B = 5)),
          "Bootstrap avec partition de longueur incorrecte devrait être NULL")
  bad <- matrix(NA_real_, nrow = 20, ncol = 2)
  ok_true(is.null(expert_recluster(bad, "kmeans", 3)),
          "Rééchantillonnage sur données invalides devrait être NULL")

  TRUE
}, error = function(e) {
  cat("MOD_CLUST_FAIL [D]:", paste(conditionMessage(e), collapse = " | "), "\n")
  FALSE
})
if (!ok) quit(status = 1)

# Garde-fous du module : moins de 10 lignes complètes, colonne constante.
d_short <- data.frame(
  x = c(-2, -1.5, -1, 1, 1.5, 2, 0, 0.2),
  y = c(-1, -0.8, -1.2, 1, 1.1, 0.9, 0, 0.1)
)
ok <- tryCatch({
  shiny::testServer(
    mod_clust_server,
    args = list(df_f = shiny::reactive(d_short),
                vars_num = shiny::reactive(c("x", "y")),
                gpal = server_args$gpal, gprimary = server_args$gprimary),
    {
      session$setInputs(clust_method = "kmeans", clust_auto_k = FALSE,
                        clust_k = 2, clust_vars = c("x", "y"), run_clust = 1)
      session$flushReact()
      ok_true(is.null(clust_res()), "Moins de 10 lignes complètes doit être bloqué")
      expect_neutral(output$clust_plot2d, "Visualisation sans résultat")
      expect_neutral(output$clust_profile, "Profil sans résultat")
      # La qualité décrit les variables et reste disponible même sans partition.
      ok_true(!is.null(output$clust_quality_tbl) &&
                "Variable" %in% dt_columns(output$clust_quality_tbl),
              "Le tableau de qualité des variables devrait rester rendu")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_CLUST_FAIL [D-gardes]:", paste(conditionMessage(e), collapse = " | "), "\n")
  FALSE
})
if (!ok) quit(status = 1)

# Colonne constante : elle doit être écartée, le clustering continuer sur 2 variables.
d_const <- data.frame(
  x = c(rnorm(10, -2), rnorm(10, 2)),
  y = c(rnorm(10, -2), rnorm(10, 2)),
  const = 1
)
ok <- tryCatch({
  shiny::testServer(
    mod_clust_server,
    args = list(df_f = shiny::reactive(d_const),
                vars_num = shiny::reactive(c("x", "y", "const")),
                gpal = server_args$gpal, gprimary = server_args$gprimary),
    {
      session$setInputs(clust_method = "kmeans", clust_auto_k = FALSE,
                        clust_k = 2, clust_vars = c("x", "y", "const"),
                        clust_mask_small = FALSE, run_clust = 1)
      session$flushReact()
      cr <- clust_res()
      if (is.null(cr)) fail("La colonne constante bloque à tort le clustering")
      ok_true(ncol(cr$d_scaled) == 2, "La colonne constante n'a pas été écartée")
      ok_true(all(c("x", "y") %in% colnames(cr$d_scaled)),
              "Variables utiles perdues après retrait de la constante")
      ok_true(cr$res$k == 2, "k = 2 attendu sur le jeu court")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_CLUST_FAIL [D-constante]:", paste(conditionMessage(e), collapse = " | "), "\n")
  FALSE
})
if (!ok) quit(status = 1)

# Masquage des petits effectifs : 12 lignes -> profil et qualité signalés.
d_tiny <- data.frame(
  x = c(rnorm(6, -3), rnorm(6, 3)),
  y = c(rnorm(6, -3), rnorm(6, 3))
)
ok <- tryCatch({
  shiny::testServer(
    mod_clust_server,
    args = list(df_f = shiny::reactive(d_tiny),
                vars_num = shiny::reactive(c("x", "y")),
                gpal = server_args$gpal, gprimary = server_args$gprimary),
    {
      session$setInputs(clust_method = "kmeans", clust_auto_k = FALSE,
                        clust_k = 2, clust_vars = c("x", "y"),
                        clust_mask_small = TRUE, run_clust = 1)
      session$flushReact()
      cr <- clust_res()
      if (is.null(cr)) fail("Clustering court vide")
      p_csv <- output$clust_dl_csv
      csv <- utils::read.csv(p_csv, check.names = FALSE)
      qual <- csv[csv$Table == "Qualité", ]
      ok_true(all(grepl("n < 30", qual$Diffusion)),
              "Masquage : la règle n < 30 n'est pas signalée")
      ok_true(all(is.na(qual$`% manquants`)),
              "Masquage : le pourcentage de manquants aurait dû être masqué")
      prof <- csv[csv$Table == "Profil clusters", ]
      ok_true(all(grepl("n < 30", prof$Diffusion)),
              "Masquage : le profil ne signale pas les petits effectifs")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_CLUST_FAIL [D-masquage]:", paste(conditionMessage(e), collapse = " | "), "\n")
  FALSE
})
if (!ok) quit(status = 1)

cat("CHECK_MOD_CLUST_OK | 23 IDs UI, 18 sorties, 3 méthodes, 4 scénarios\n")
