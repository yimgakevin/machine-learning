# Vérifie le module dplyr en isolation avec des données synthétiques.
# Scénario A : état initial, filtre (catégoriel et numérique), sélection, mutate,
#   tri, résumé, code R, export, statistiques rapides et 5 graphiques.
# Scénario B : renommage, distinct, slice, count/add_count, pivots, transmute,
#   gestion des NA et across (mutate, summarise, formule).
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(mod_dplyr_ui("dplyr"))
ids <- c(
  # Filtre
  "dplyr-dplyr_filter_ui", "dplyr-dplyr_apply_filter",
  # Sélection
  "dplyr-dplyr_select_ui", "dplyr-dplyr_apply_select",
  # Mutate
  "dplyr-dplyr_new_col", "dplyr-dplyr_expr", "dplyr-dplyr_apply_mutate",
  # Arranger
  "dplyr-dplyr_arrange_ui", "dplyr-dplyr_order", "dplyr-dplyr_apply_arrange",
  # Grouper & résumer
  "dplyr-dplyr_group_ui", "dplyr-dplyr_summarise_ui", "dplyr-dplyr_apply_summarise",
  # Renommer
  "dplyr-dplyr_rename_ui", "dplyr-dplyr_apply_rename",
  # Dédoublonner
  "dplyr-dplyr_distinct_ui", "dplyr-dplyr_keep_all", "dplyr-dplyr_apply_distinct",
  # Découper
  "dplyr-dplyr_slice_type", "dplyr-dplyr_slice_n", "dplyr-dplyr_slice_col_ui",
  "dplyr-dplyr_slice_with_ties", "dplyr-dplyr_apply_slice",
  # Compter
  "dplyr-dplyr_count_ui", "dplyr-dplyr_count_wt_ui", "dplyr-dplyr_count_sort",
  "dplyr-dplyr_count_mode", "dplyr-dplyr_apply_count",
  # Pivoter
  "dplyr-dplyr_pivot_dir", "dplyr-dplyr_pivot_names_from_ui",
  "dplyr-dplyr_pivot_values_from_ui", "dplyr-dplyr_pivot_longer_cols_ui",
  "dplyr-dplyr_pivot_names_to", "dplyr-dplyr_pivot_values_to",
  "dplyr-dplyr_apply_pivot",
  # Transmuter
  "dplyr-dplyr_transmute_ui", "dplyr-dplyr_add_transmute_row",
  "dplyr-dplyr_apply_transmute",
  # Gérer NA
  "dplyr-dplyr_na_op", "dplyr-dplyr_na_cols_ui", "dplyr-dplyr_na_val",
  "dplyr-dplyr_fill_dir", "dplyr-dplyr_apply_na",
  # Across
  "dplyr-dplyr_across_verb", "dplyr-dplyr_across_cols_ui", "dplyr-dplyr_across_fn",
  "dplyr-dplyr_across_grp_ui", "dplyr-dplyr_apply_across",
  # Code R
  "dplyr-dplyr_code", "dplyr-dplyr_run_code", "dplyr-dplyr_code_result",
  # Résultat, export et graphiques
  "dplyr-dplyr_nrow_ui", "dplyr-dplyr_dl", "dplyr-dplyr_result_tbl",
  "dplyr-dplyr_stats_quick_ui", "dplyr-dplyr_plot_x_ui", "dplyr-dplyr_plot_y_ui",
  "dplyr-dplyr_plot_type", "dplyr-dplyr_plot_btn", "dplyr-dplyr_plot_out"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_DPLYR_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_DPLYR_UI_OK |", length(ids), "IDs namespacés\n")

ui_text <- function(x) {
  if (is.list(x) && !is.null(x$html)) x <- x$html
  paste(as.character(x), collapse = "")
}

set.seed(41)
n <- 40
d <- data.frame(
  WHZ = round(rnorm(n, -0.2, 1.1), 2),
  age_mois = sample(6:59, n, replace = TRUE),
  poids = round(rnorm(n, 12, 3), 1),
  sexe = rep(c("M", "F"), n / 2),
  region = rep(c("Nord", "Sud"), length.out = n),
  stringsAsFactors = FALSE
)

server_args <- list(
  df_f = shiny::reactive(d),
  vars_cat = shiny::reactive(c("sexe", "region")),
  vars_num = shiny::reactive(c("WHZ", "age_mois", "poids")),
  gpal = function(n, type = "cat") grDevices::rainbow(n),
  gprimary = function() "#0077B6"
)

ok <- tryCatch({
  # ── Scénario A : état initial et verbes principaux ────────────────────────
  shiny::testServer(mod_dplyr_server, args = server_args, {
    expect_out <- function(name, classes = NULL) {
      val <- output[[name]]
      if (is.null(val)) stop("Sortie vide : ", name)
      if (!is.null(classes) && !inherits(val, classes)) {
        stop("Classe inattendue pour ", name, " : ",
             paste(class(val), collapse = "/"))
      }
      invisible(val)
    }
    reset <- function(i) {
      session$setInputs(dplyr_code = "df_f()", dplyr_run_code = i)
      session$flushReact()
      if (nrow(dplyr_data()) != n) stop("Réinitialisation : ", nrow(dplyr_data()), " lignes")
    }

    session$setInputs(
      dplyr_f_var = "sexe", dplyr_f_vals = "M",
      dplyr_sel_cols = c("WHZ", "sexe"),
      dplyr_new_col = "age_cat", dplyr_expr = "ifelse(age_mois < 24, 'jeune', 'ado')",
      dplyr_arr_col = "age_mois", dplyr_order = "desc",
      dplyr_grp_cols = "sexe", dplyr_sum_fns = c("n", "mean"),
      dplyr_sum_vars = "WHZ",
      dplyr_ren_old = "WHZ", dplyr_ren_new = "WHZ_renamed",
      dplyr_dist_cols = "sexe", dplyr_keep_all = TRUE,
      dplyr_slice_type = "head", dplyr_slice_n = 10, dplyr_slice_with_ties = FALSE,
      dplyr_cnt_cols = "sexe", dplyr_cnt_wt = "", dplyr_count_mode = "count",
      dplyr_count_sort = TRUE,
      dplyr_pivot_dir = "longer",
      dplyr_piv_long_cols = c("WHZ", "poids"),
      dplyr_pivot_names_to = "variable", dplyr_pivot_values_to = "valeur",
      dplyr_na_op = "drop", dplyr_na_cols = "poids",
      dplyr_across_verb = "summarise", dplyr_across_fn = "mean",
      dplyr_ac_cols = "WHZ", dplyr_ac_grp = "sexe",
      dplyr_px = "sexe", dplyr_py = "WHZ", dplyr_plot_type = "bar",
      dplyr_code = "df_f() |> head(5)"
    )
    session$flushReact()

    # UI dynamiques (7).
    for (nm in c("filter_ui", "select_ui", "arrange_ui", "group_ui",
                 "summarise_ui", "plot_x_ui", "plot_y_ui")) {
      if (!nzchar(ui_text(expect_out(paste0("dplyr_", nm)))))
        stop("UI vide : ", nm)
    }
    if (!grepl('<select id="proxy1-dplyr_f_var"', ui_text(output$dplyr_filter_ui),
                fixed = TRUE))
      stop("Sélecteur de filtre absent")

    # État initial : 40 lignes, pas de filtre.
    if (nrow(dplyr_data()) != n) stop("État initial : ", nrow(dplyr_data()), " lignes")
    expect_out("dplyr_result_tbl", "json")
    if (!grepl("40", ui_text(output$dplyr_nrow_ui), fixed = TRUE))
      stop("Compteur initial incorrect")
    expect_out("dplyr_stats_quick_ui")

    # Filtre catégoriel : 20 hommes.
    session$setInputs(dplyr_apply_filter = 1)
    session$flushReact()
    if (nrow(dplyr_data()) != 20) stop("Filtre sexe : ", nrow(dplyr_data()), " lignes")
    if (!all(dplyr_data()$sexe == "M")) stop("Filtre catégoriel incorrect")
    if (!grepl("20", ui_text(output$dplyr_nrow_ui), fixed = TRUE))
      stop("Compteur après filtre incorrect")

    # Filtre numérique : plage -1 à 1 sur WHZ.
    attendu <- sum(d$WHZ >= -1 & d$WHZ <= 1)
    session$setInputs(dplyr_f_var = "WHZ", dplyr_f_range = c(-1, 1),
                      dplyr_apply_filter = 2)
    session$flushReact()
    if (!grepl('id="proxy1-dplyr_f_range"', ui_text(output$dplyr_f_val_ui),
               fixed = TRUE))
      stop("Curseur numérique absent")
    if (nrow(dplyr_data()) != attendu)
      stop("Filtre numérique : ", nrow(dplyr_data()), " au lieu de ", attendu)

    # Mutate sur les données filtrées.
    session$setInputs(dplyr_apply_mutate = 1)
    session$flushReact()
    if (!"age_cat" %in% names(dplyr_data())) stop("Colonne mutate absente")
    if (!all(dplyr_data()$age_cat %in% c("jeune", "ado")))
      stop("Valeurs mutate incorrectes")

    # Tri décroissant.
    session$setInputs(dplyr_apply_arrange = 1)
    session$flushReact()
    if (is.unsorted(rev(dplyr_data()$age_mois))) stop("Tri décroissant incorrect")

    # Résumé groupé : deux groupes, colonnes N et mean_WHZ.
    avant <- nrow(dplyr_data())
    session$setInputs(dplyr_apply_summarise = 1)
    session$flushReact()
    res <- dplyr_data()
    if (nrow(res) != 2) stop("Résumé : ", nrow(res), " groupes")
    if (!all(c("N", "mean_WHZ") %in% names(res))) stop("Colonnes de résumé absentes")
    if (sum(res$N) != avant) stop("Effectif total du résumé incorrect")

    # Code R : exécution et résultat imprimé.
    session$setInputs(dplyr_run_code = 1)
    session$flushReact()
    if (nrow(dplyr_data()) != 5) stop("Code R : ", nrow(dplyr_data()), " lignes")
    code_txt <- ui_text(expect_out("dplyr_code_result"))
    if (!grepl("5 lignes", code_txt, fixed = TRUE)) stop("Résultat de code non imprimé")

    # Retour aux 40 lignes, export CSV réel.
    reset(2)
    p_csv <- expect_out("dplyr_dl", "character")
    if (!file.exists(p_csv)) stop("Export CSV absent")
    csv <- utils::read.csv(p_csv, check.names = FALSE)
    if (nrow(csv) != n || ncol(csv) != 5) stop("Export CSV incorrect")

    # Cinq types de graphiques.
    for (i in seq_along(c("bar", "hist", "box", "scatter", "density"))) {
      type <- c("bar", "hist", "box", "scatter", "density")[i]
      session$setInputs(dplyr_plot_type = type, dplyr_plot_btn = i)
      session$flushReact()
      expect_out("dplyr_plot_out")
    }

    cat("scénario A        : filtre cat/num | mutate | tri | résumé | code R\n")
    cat("états             : 40 → 20 →", attendu, "→ 2 groupes → 5 lignes → 40\n")
    cat("export et plots   :", nrow(csv), "lignes CSV | 5 types de graphiques\n")
  })

  # ── Scénario B : verbes complémentaires ──────────────────────────────────
  shiny::testServer(mod_dplyr_server, args = server_args, {
    expect_out <- function(name, classes = NULL) {
      val <- output[[name]]
      if (is.null(val)) stop("Sortie vide : ", name)
      if (!is.null(classes) && !inherits(val, classes)) {
        stop("Classe inattendue pour ", name, " : ",
             paste(class(val), collapse = "/"))
      }
      invisible(val)
    }
    reset <- function(i) {
      session$setInputs(dplyr_code = "df_f()", dplyr_run_code = i)
      session$flushReact()
      if (nrow(dplyr_data()) != n) stop("Réinitialisation : ", nrow(dplyr_data()), " lignes")
    }

    session$setInputs(
      dplyr_sel_cols = c("WHZ", "sexe"),
      dplyr_ren_old = "WHZ", dplyr_ren_new = "WHZ_renamed",
      dplyr_dist_cols = "sexe", dplyr_keep_all = TRUE,
      dplyr_slice_type = "min", dplyr_slice_n = 5, dplyr_slice_with_ties = FALSE,
      dplyr_slice_col = "WHZ",
      dplyr_cnt_cols = "sexe", dplyr_cnt_wt = "", dplyr_count_mode = "count",
      dplyr_count_sort = TRUE,
      dplyr_pivot_dir = "longer",
      dplyr_piv_long_cols = c("WHZ", "poids"),
      dplyr_pivot_names_to = "variable", dplyr_pivot_values_to = "valeur",
      dplyr_piv_nf = "variable", dplyr_piv_vf = "valeur",
      dplyr_na_op = "drop", dplyr_na_cols = "poids", dplyr_na_val = "0",
      dplyr_fill_dir = "down",
      dplyr_across_verb = "summarise", dplyr_across_fn = "mean",
      dplyr_ac_cols = c("WHZ", "poids"), dplyr_ac_grp = "sexe",
      dplyr_tr_col_1 = "log_poids", dplyr_tr_expr_1 = "log(poids)"
    )
    session$flushReact()

    # Les 12 UI dynamiques complémentaires.
    for (nm in c("rename_ui", "distinct_ui", "slice_col_ui", "count_ui",
                 "count_wt_ui", "pivot_names_from_ui", "pivot_values_from_ui",
                 "pivot_longer_cols_ui", "transmute_ui", "na_cols_ui",
                 "across_cols_ui", "across_grp_ui")) {
      if (!nzchar(ui_text(expect_out(paste0("dplyr_", nm)))))
        stop("UI vide : ", nm)
    }

    # Sélection de colonnes.
    session$setInputs(dplyr_apply_select = 1)
    session$flushReact()
    if (!identical(names(dplyr_data()), c("WHZ", "sexe")))
      stop("Sélection : ", paste(names(dplyr_data()), collapse = ", "))
    reset(10)

    # Renommage.
    session$setInputs(dplyr_apply_rename = 1)
    session$flushReact()
    if (!"WHZ_renamed" %in% names(dplyr_data()) || "WHZ" %in% names(dplyr_data()))
      stop("Renommage incorrect")
    reset(11)

    # Dédoublonnage sur la clé sexe.
    session$setInputs(dplyr_apply_distinct = 1)
    session$flushReact()
    if (nrow(dplyr_data()) != 2) stop("Distinct : ", nrow(dplyr_data()), " lignes")
    reset(12)

    # Slice head.
    session$setInputs(dplyr_slice_type = "head", dplyr_slice_n = 10,
                      dplyr_apply_slice = 1)
    session$flushReact()
    if (nrow(dplyr_data()) != 10) stop("slice_head : ", nrow(dplyr_data()), " lignes")
    reset(13)

    # Slice min sans ex-aequo.
    session$setInputs(dplyr_slice_type = "min", dplyr_slice_n = 5,
                      dplyr_slice_with_ties = FALSE, dplyr_apply_slice = 2)
    session$flushReact()
    if (nrow(dplyr_data()) != 5) stop("slice_min : ", nrow(dplyr_data()), " lignes")
    if (max(dplyr_data()$WHZ) > sort(d$WHZ)[5]) stop("slice_min valeurs incorrectes")
    reset(14)

    # count simple.
    session$setInputs(dplyr_count_mode = "count", dplyr_cnt_wt = "",
                      dplyr_apply_count = 1)
    session$flushReact()
    cnt <- dplyr_data()
    if (nrow(cnt) != 2 || !"n" %in% names(cnt)) stop("count incorrect")
    if (any(cnt$n != 20)) stop("Effectifs count incorrects")

    # count pondéré, reparti des 40 lignes d'origine.
    reset(15)
    session$setInputs(dplyr_cnt_wt = "poids", dplyr_apply_count = 2)
    session$flushReact()
    cnt_w <- dplyr_data()
    attendu_w <- tapply(d$poids, d$sexe, sum)
    if (any(abs(cnt_w$n - as.numeric(attendu_w[cnt_w$sexe])) > 1e-6))
      stop("count pondéré incorrect")
    reset(16)

    # add_count.
    session$setInputs(dplyr_count_mode = "add", dplyr_cnt_wt = "",
                      dplyr_apply_count = 3)
    session$flushReact()
    if (nrow(dplyr_data()) != n || !"n" %in% names(dplyr_data()))
      stop("add_count incorrect")
    reset(17)

    # pivot_longer.
    session$setInputs(dplyr_pivot_dir = "longer", dplyr_apply_pivot = 1)
    session$flushReact()
    if (nrow(dplyr_data()) != 2 * n) stop("pivot_longer : ", nrow(dplyr_data()), " lignes")
    if (!all(c("variable", "valeur") %in% names(dplyr_data())))
      stop("Colonnes pivot_longer absentes")

    # pivot_wider depuis un format long fabriqué par le code R.
    session$setInputs(
      dplyr_code = paste0("df_f() |> pivot_longer(cols = c(WHZ, poids), ",
                          "names_to = 'variable', values_to = 'valeur')"),
      dplyr_run_code = 18
    )
    session$flushReact()
    session$setInputs(dplyr_pivot_dir = "wider", dplyr_apply_pivot = 2)
    session$flushReact()
    if (!all(c("WHZ", "poids") %in% names(dplyr_data())))
      stop("pivot_wider : colonnes WHZ/poids absentes")
    reset(19)

    # Transmute.
    session$setInputs(dplyr_apply_transmute = 1)
    session$flushReact()
    if (!identical(names(dplyr_data()), "log_poids"))
      stop("Transmute : ", paste(names(dplyr_data()), collapse = ", "))
    reset(20)

    # Across mutate.
    session$setInputs(dplyr_across_verb = "mutate", dplyr_across_fn = "mean",
                      dplyr_apply_across = 1)
    session$flushReact()
    if (!all(c("WHZ_mean", "poids_mean") %in% names(dplyr_data())))
      stop("across mutate : colonnes absentes")
    reset(21)

    # Across summarise avec formule.
    session$setInputs(dplyr_across_verb = "summarise", dplyr_across_fn = "~median(.)",
                      dplyr_ac_cols = "WHZ", dplyr_ac_grp = "sexe",
                      dplyr_apply_across = 2)
    session$flushReact()
    if (nrow(dplyr_data()) != 2) stop("across summarise : ", nrow(dplyr_data()), " lignes")
    if (!"WHZ_median" %in% names(dplyr_data()))
      stop("Colonne across formule absente")

    # NA : drop.
    session$setInputs(
      dplyr_code = paste0("df_f() |> mutate(poids = ifelse(row_number() <= 5, ",
                          "NA, poids))"),
      dplyr_run_code = 22
    )
    session$flushReact()
    session$setInputs(dplyr_na_op = "drop", dplyr_na_cols = "poids",
                      dplyr_apply_na = 1)
    session$flushReact()
    if (nrow(dplyr_data()) != n - 5) stop("drop_na : ", nrow(dplyr_data()), " lignes")

    # NA : replace.
    session$setInputs(dplyr_run_code = 23)
    session$flushReact()
    session$setInputs(dplyr_na_op = "replace", dplyr_na_val = "0",
                      dplyr_apply_na = 2)
    session$flushReact()
    if (anyNA(dplyr_data()$poids)) stop("replace_na : NA restants")

    # NA : fill descendant.
    session$setInputs(
      dplyr_code = paste0("df_f() |> mutate(poids = ifelse(row_number() %in% ",
                          "c(2, 3), NA, poids))"),
      dplyr_run_code = 24
    )
    session$flushReact()
    session$setInputs(dplyr_na_op = "fill", dplyr_fill_dir = "down",
                      dplyr_apply_na = 3)
    session$flushReact()
    if (anyNA(dplyr_data()$poids)) stop("fill : NA restants")

    cat("scénario B        : sélection | rename | distinct | slice | count\n")
    cat("                  : pivots | transmute | across | drop/replace/fill\n")
  })

  TRUE
}, error = function(e) {
  cat("MOD_DPLYR_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_DPLYR_OK | 2 scénarios, 26 sorties\n") else quit(status = 1)
