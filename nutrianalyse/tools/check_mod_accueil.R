# Vérifie le module Accueil en isolation avec des données synthétiques.
# Couvre les 20 IDs statiques et 35 sorties : KPI, filtres, graphiques, tableau
# croisé, carte de double vulnérabilité, rapport et 7 exports réels.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(mod_accueil_ui("accueil"))
ids <- c(
  "accueil-accueil_badge", "accueil-dash_filter_counter", "accueil-btn_reset_filters",
  "accueil-dashboard_filters_label", "accueil-dashboard_filters",
  "accueil-accueil_score_bar", "accueil-accueil_kpi_premium",
  "accueil-accueil_kpi_qualite", "accueil-accueil_kpi_secu", "accueil-accueil_alertes",
  "accueil-accueil_prev_chart", "accueil-accueil_gauge", "accueil-accueil_seuil_badge",
  "accueil-accueil_zscore", "accueil-accueil_rapport_bar",
  "accueil-accueil_sa_charts_row", "accueil-accueil_fcs_rcsi_scatter",
  "accueil-accueil_temporal_row", "accueil-accueil_crosstab_row",
  "accueil-accueil_dv_map_row"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_ACCUEIL_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
if (!grepl('id="dashboard_filter_details"', html, fixed = TRUE)) {
  cat("MOD_ACCUEIL_UI_FAIL: crochet CSS dashboard_filter_details perdu\n")
  quit(status = 1)
}
cat("MOD_ACCUEIL_UI_OK |", length(ids), "IDs namespacés + crochet CSS conservé\n")

ui_text <- function(x) {
  if (is.list(x) && !is.null(x$html)) x <- x$html
  paste(as.character(x), collapse = "")
}

set.seed(19)
n <- 50
d <- data.frame(
  region = rep(c("Nord", "Sud"), each = n / 2),
  dept = rep(c("D1", "D2"), length.out = n),
  sexe = sample(c("M", "F"), n, replace = TRUE),
  GAM = sample(c(TRUE, FALSE), n, replace = TRUE),
  SAM = sample(c(TRUE, FALSE), n, replace = TRUE),
  Stunting = sample(c(TRUE, FALSE), n, replace = TRUE),
  Underweight = sample(c(TRUE, FALSE), n, replace = TRUE),
  .whz = rnorm(n), .haz = rnorm(n), .waz = rnorm(n),
  .fcs = sample(0:60, n, replace = TRUE),
  .rcsi = sample(0:30, n, replace = TRUE),
  .hdds = sample(0:12, n, replace = TRUE),
  .hhs = sample(0:6, n, replace = TRUE),
  round = rep(c("R1", "R2"), length.out = n),
  stringsAsFactors = FALSE
)
d$fcs_cat <- ifelse(d$.fcs < 21, "Pauvre (<21)",
                    ifelse(d$.fcs <= 35, "Limite (21-35)", "Acceptable (>35)"))
d$rcsi_cat <- ifelse(d$.rcsi < 5, "Pas/Peu de coping",
                     ifelse(d$.rcsi < 19, "Coping moyen", "Coping élevé (≥19)"))
d$hdds_cat <- ifelse(d$.hdds <= 3, "Faible diversité (≤3)",
                     ifelse(d$.hdds <= 5, "Diversité moyenne (4-5)",
                            "Bonne diversité (≥6)"))

m <- list(region = "region", dept = "dept", sexe = "sexe", whz = ".whz",
          haz = ".haz", waz = ".waz", fcs = ".fcs", rcsi = ".rcsi",
          hdds = ".hdds", hhs = ".hhs", survey = "round")

# Faux GADM : deux polygones nommés comme les régions du jeu de test.
fake_sf <- sf::st_sf(
  NAME_1 = c("Nord", "Sud"),
  geometry = sf::st_sfc(
    sf::st_polygon(list(rbind(c(0, 0), c(1, 0), c(1, 1), c(0, 1), c(0, 0)))),
    sf::st_polygon(list(rbind(c(2, 0), c(3, 0), c(3, 1), c(2, 1), c(2, 0)))),
    crs = 4326
  )
)
assign("load_gadm_level",
       function(country_code, level = 1L, ...) fake_sf,
       envir = globalenv())
assign("get_available_levels", function(country_code) 1L, envir = globalenv())

ok <- tryCatch({
  shiny::testServer(
    mod_accueil_server,
    args = list(
      df_f = shiny::reactive(d),
      mapped_data = shiny::reactive(d),
      map_cols = shiny::reactive(m),
      vars_num = shiny::reactive(c("GAM", "SAM", ".whz", ".fcs", ".rcsi", ".hdds")),
      vars_cat = shiny::reactive(c("region", "sexe")),
      filter_context = shiny::reactive(list(data = d, n = nrow(d), n_total = nrow(d))),
      has_oms = shiny::reactive(TRUE),
      f_region = shiny::reactive(NULL),
      accueil_click = shiny::reactive(NULL),
      selected_geo = shiny::reactive(list(
        country_code = "TST", country_name = "Testland", is_complete = TRUE
      )),
      parent_session = shiny::MockShinySession$new(),
      gpal = function(n, type = "cat") grDevices::hcl.colors(n, "viridis"),
      lang = shiny::reactive("fr")
    ),
    {
      expect_out <- function(name, classes = NULL) {
        val <- output[[name]]
        if (is.null(val)) stop("Sortie vide : ", name)
        if (!is.null(classes) && !inherits(val, classes)) {
          stop("Classe inattendue pour ", name, " : ",
               paste(class(val), collapse = "/"))
        }
        invisible(val)
      }

      session$setInputs(
        sa_grp_var = "region", fcs_rcsi_color_var = "fcs_cat",
        temporal_grp_var = "region", crosstab_grp_var = "region",
        dv_map_level = "1"
      )
      session$flushReact()

      # ── Filtres globaux et KPI (UI) ─────────────────────────────────────
      filters_html <- ui_text(expect_out("dashboard_filters"))
      if (!grepl('id="f_region"', filters_html, fixed = TRUE)) {
        stop("f_region n'est pas un ID global")
      }
      for (nm in c("accueil_badge", "dashboard_filters_label", "dash_filter_counter",
                   "accueil_score_bar", "accueil_kpi_premium", "accueil_kpi_qualite",
                   "accueil_kpi_secu", "accueil_alertes", "accueil_seuil_badge",
                   "accueil_rapport_bar", "accueil_sa_charts_row",
                   "accueil_fcs_rcsi_scatter", "accueil_temporal_row",
                   "accueil_crosstab_row", "accueil_dv_map_row",
                   "accueil_dv_map_note", "f_active_badge")) {
        if (!nzchar(ui_text(expect_out(nm)))) stop("Sortie UI vide : ", nm)
      }

      # ── Graphiques Plotly (8) ───────────────────────────────────────────
      for (nm in c("accueil_prev_chart", "accueil_gauge", "accueil_zscore",
                   "accueil_rcsi_chart", "accueil_hdds_chart",
                   "accueil_fcs_rcsi_plot", "accueil_fcs_temporal",
                   "accueil_rcsi_temporal")) {
        expect_out(nm, "json")
      }

      # ── Tableau croisé et carte (2) ─────────────────────────────────────
      expect_out("accueil_crosstab_table", "json")
      expect_out("accueil_dv_map", "json")

      # ── Réactifs experts ────────────────────────────────────────────────
      ct <- crosstab_data()
      if (is.null(ct) || nrow(ct) != 9)
        stop("Tableau croisé : ", if (is.null(ct)) "NULL" else nrow(ct), " lignes")
      if (sum(ct$is_subtotal == 2L) != 1L) stop("Total général absent")
      if (ct$N_grp[ct$is_subtotal == 2L] != n) stop("Effectif du total général incorrect")
      if (!all(c("n_P", "n_L", "n_A", "pct_P", "is_dblvuln") %in% names(ct)))
        stop("Colonnes du tableau croisé incomplètes")

      dv <- dv_map_data()
      if (is.null(dv) || is.null(dv$sf)) stop("Carte DV sans polygones")
      if (nrow(dv$sf) != 2) stop("Carte DV : ", nrow(dv$sf), " polygones")
      if (dv$n_matched != 2 || dv$n_survey != 2)
        stop("Appariement GADM : ", dv$n_matched, "/", dv$n_survey)

      note <- ui_text(expect_out("accueil_dv_map_note"))
      if (!grepl("2/2", note, fixed = TRUE)) stop("Note de matching incorrecte : ", note)

      rpt <- rapport_data()
      if (is.null(rpt)) stop("Rapport : données NULL")
      if (rpt$n_total != n) stop("Rapport : ", rpt$n_total, " ménages")
      for (nm in c("has_fcs", "has_rcsi", "has_hdds", "has_temporal",
                   "n_dv", "pct_dv", "fcs_cat_by_grp", "rcsi_cat_by_grp",
                   "crosstab_disp", "temporal_fcs", "temporal_rcsi")) {
        if (is.null(rpt[[nm]])) stop("Champ de rapport absent : ", nm)
      }
      if (!is.null(rpt$chi2_pval) && (rpt$chi2_pval < 0 || rpt$chi2_pval > 1))
        stop("p-value du Chi² invalide")

      # Les boutons Word/HTML sont bien câblés, même si pandoc est absent.
      rapport_html <- ui_text(output$accueil_rapport_bar)
      for (nm in c("dl_rapport_word", "dl_rapport_html")) {
        if (!grepl(paste0('id="proxy1-', nm, '"'), rapport_html, fixed = TRUE))
          stop("Bouton de rapport absent : ", nm)
      }

      # ── 7 exports réels ─────────────────────────────────────────────────
      p_rcsi <- expect_out("dl_rcsi_csv", "character")
      rcsi <- utils::read.csv(p_rcsi, check.names = FALSE, fileEncoding = "UTF-8")
      if (nrow(rcsi) == 0 || !"categorie_rcsi" %in% names(rcsi))
        stop("Export rCSI incorrect")

      p_hdds <- expect_out("dl_hdds_csv", "character")
      hdds <- utils::read.csv(p_hdds, check.names = FALSE, fileEncoding = "UTF-8")
      if (nrow(hdds) == 0 || !"categorie_hdds" %in% names(hdds))
        stop("Export HDDS incorrect")

      p_scatter <- expect_out("dl_fcs_rcsi_csv", "character")
      fcs_rcsi <- utils::read.csv(p_scatter, check.names = FALSE, fileEncoding = "UTF-8")
      if (nrow(fcs_rcsi) != n || !all(c("fcs_score", "rcsi_score") %in% names(fcs_rcsi)))
        stop("Export FCS × rCSI incorrect")

      p_temporal <- expect_out("dl_temporal_csv", "character")
      temp <- utils::read.csv(p_temporal, check.names = FALSE, fileEncoding = "UTF-8")
      if (nrow(temp) == 0 || !all(c("indicateur", "round", "moyenne") %in% names(temp)))
        stop("Export temporel incorrect")

      p_ct <- expect_out("dl_crosstab_csv", "character")
      ct_csv <- utils::read.csv(p_ct, check.names = FALSE, fileEncoding = "UTF-8")
      if (nrow(ct_csv) != 9 || !"Double_vulnerabilite" %in% names(ct_csv))
        stop("Export CSV du tableau croisé incorrect")

      p_xlsx <- expect_out("dl_crosstab_xlsx", "character")
      if (!file.exists(p_xlsx) || file.info(p_xlsx)$size == 0)
        stop("Export Excel du tableau croisé absent")
      feuilles <- readxl::excel_sheets(p_xlsx)
      if (length(feuilles) != 2) stop("Feuilles Excel : ", length(feuilles))

      p_dv <- expect_out("dl_dv_map_csv", "character")
      dv_csv <- utils::read.csv(p_dv, check.names = FALSE, fileEncoding = "UTF-8")
      if (nrow(dv_csv) != 2 || !"pct_double_vuln" %in% names(dv_csv))
        stop("Export CSV de la carte incorrect")

      cat("filtres et KPI  : 17 sorties UI |", nrow(d), "ménages\n")
      cat("graphiques      : 8 Plotly | tableau croisé :", nrow(ct), "lignes\n")
      cat("carte DV        :", nrow(dv$sf), "polygones |",
          dv$n_matched, "/", dv$n_survey, "régions appariées\n")
      cat("rapport         :", rpt$n_total, "ménages |",
          if (is.null(rpt$chi2_stat)) "Chi² absent" else "Chi² + V de Cramér", "\n")
      cat("exports         : rCSI", nrow(rcsi), "| HDDS", nrow(hdds),
          "| FCS×rCSI", nrow(fcs_rcsi), "| temporel", nrow(temp),
          "| croisé", nrow(ct_csv), "| carte", nrow(dv_csv), "| Excel 2 feuilles\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_ACCUEIL_FAIL:", paste(conditionMessage(e), collapse = " | "), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_ACCUEIL_OK | 20 IDs UI, 35 sorties, 7 exports réels\n") else quit(status = 1)
