# Vérifie le Dashboard exécutif en isolation : score global, alertes, KPI,
# jauges, graphiques, priorités, recommandations et mode sans OMS.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(dashboardExecUI("exec"))
ids <- c(
  "exec-exec_status_badge", "exec-refresh_dashboard", "exec-exec_score_global",
  "exec-exec_alertes_panel", "exec-exec_kpi_anthro", "exec-exec_kpi_muac_z",
  "exec-exec_kpi_secu_row", "exec-exec_prevalence_bars",
  "exec-exec_gauge_gam_html", "exec-exec_gauge_sam_html",
  "exec-exec_gauge_stunting_html", "exec-exec_gauge_muac_html",
  "exec-exec_heatmap_zones", "exec-exec_priority_table",
  "exec-exec_recommandations", "exec-exec_zscore_dist"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_DASHBOARD_EXEC_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_DASHBOARD_EXEC_UI_OK |", length(ids), "IDs namespacés\n")

ui_text <- function(x) {
  if (is.list(x) && !is.null(x$html)) x <- x$html
  gsub("[[:space:]]+", " ", paste(as.character(x), collapse = ""))
}

set.seed(59)
region <- rep(c("Nord", "Sud", "Est"), each = 30)
n <- length(region)
# Prévalences déterministes : 20 % GAM, 6,7 % SAM, 46,7 % Stunting.
binary_prev <- function(k) {
  x <- integer(n)
  for (g in unique(region)) x[region == g][seq_len(k)] <- 1L
  x
}
d <- data.frame(
  region = region,
  GAM = binary_prev(6),
  SAM = binary_prev(2),
  Stunting = binary_prev(14),
  Underweight = binary_prev(10),
  MUAC_GAM = binary_prev(3),
  MUAC_SAM = binary_prev(1),
  .whz = round(rnorm(n, -0.9, 1.55), 2),
  .haz = round(rnorm(n, -1.1, 1.2), 2),
  .waz = round(rnorm(n, -1.0, 1.1), 2),
  FCS = round(runif(n, 18, 58), 1),
  rCSI = round(runif(n, 4, 26), 1),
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

expect_neutral <- function(output, name) {
  val <- tryCatch(output[[name]], error = function(e) e)
  if (is.null(val) || inherits(val, "shiny.silent.error")) return(invisible(NULL))
  if (inherits(val, "error")) {
    stop("Erreur de lecture pour ", name, " [",
         paste(class(val), collapse = "/"), "] : ",
         conditionMessage(val))
  }
  stop("Sortie attendue vide : ", name, " (",
       paste(class(val), collapse = "/"), ")")
}

ok <- tryCatch({
  # ── Scénario A : OMS actif, données complètes ───────────────────────────
  audit_actions <- character()
  shiny::testServer(
    dashboardExecServer,
    args = list(
      df_f = shiny::reactive(d),
      map_cols = shiny::reactive(list(region = "region")),
      mapped_data = shiny::reactive(d),
      has_oms = shiny::reactive(TRUE),
      audit_log = function(x) {
        audit_actions <<- c(audit_actions, x$action)
        invisible(TRUE)
      },
      lang = shiny::reactive("fr"),
      filter_context = shiny::reactive(list(
        data = d, n = 90L, n_total = 120L
      ))
    ),
    {
      session$flushReact()

      badge <- ui_text(expect_out(output, "exec_status_badge"))
      for (motif in c("90 / 120", "obs. · OMS actif")) {
        if (!grepl(motif, badge, fixed = TRUE))
          stop("Badge de statut incomplet : ", motif)
      }

      score <- ui_text(expect_out(output, "exec_score_global"))
      for (motif in c("SCORE GLOBAL", "GAM :", "SAM :", "Stunting :")) {
        if (!grepl(motif, score, fixed = TRUE))
          stop("Score global incomplet : ", motif)
      }

      alertes <- ui_text(expect_out(output, "exec_alertes_panel"))
      for (motif in c("GAM :", "SAM :", "Retard de croissance :", "CRITIQUE",
                      "Intervention nutritionnelle d'urgence requise",
                      "centres de stabilisation nutritionnelle")) {
        if (!grepl(motif, alertes, fixed = TRUE))
          stop("Panneau d'alertes incomplet : ", motif)
      }

      anthro <- ui_text(expect_out(output, "exec_kpi_anthro"))
      for (motif in c("GAM (Malnutrition Aiguë Globale)",
                      "SAM (Malnutrition Aiguë Sévère)",
                      "Retard de croissance", "Insuffisance pondérale",
                      "IC 95%")) {
        if (!grepl(motif, anthro, fixed = TRUE))
          stop("KPI anthropométriques incomplets : ", motif)
      }

      muac <- ui_text(expect_out(output, "exec_kpi_muac_z"))
      for (motif in c("MUAC GAM", "MUAC SAM", "WHZ moyen", "HAZ moyen", "±")) {
        if (!grepl(motif, muac, fixed = TRUE))
          stop("KPI MUAC/z-scores incomplets : ", motif)
      }

      secu <- ui_text(expect_out(output, "exec_kpi_secu_row"))
      for (motif in c("Sécurité alimentaire", "FCS moyen",
                      "Consommation pauvre", "rCSI moyen", "Niveau élevé")) {
        if (!grepl(motif, secu, fixed = TRUE))
          stop("KPI sécurité alimentaire incomplets : ", motif)
      }

      gauges <- list(
        exec_gauge_gam_html = "GAM",
        exec_gauge_sam_html = "SAM",
        exec_gauge_stunting_html = "Stunting",
        exec_gauge_muac_html = "MUAC GAM"
      )
      for (nm in names(gauges)) {
        txt <- ui_text(expect_out(output, nm))
        if (!grepl(gauges[[nm]], txt, fixed = TRUE) ||
            !grepl("%", txt, fixed = TRUE))
          stop("Jauge incomplète : ", nm)
      }

      expect_out(output, "exec_prevalence_bars", "json")
      expect_out(output, "exec_heatmap_zones", "json")
      prio <- expect_out(output, "exec_priority_table", "json")
      for (motif in c("Zone", "Score", "Priorité")) {
        if (!grepl(motif, as.character(prio), fixed = TRUE))
          stop("Table de priorités incomplète : ", motif)
      }

      recs <- ui_text(expect_out(output, "exec_recommandations"))
      for (motif in c("urgence nutritionnelle", "centres de stabilisation",
                      "qualité des mesures")) {
        if (!grepl(motif, recs, fixed = TRUE))
          stop("Recommandations incomplètes : ", motif)
      }

      expect_out(output, "exec_zscore_dist", "json")

      session$setInputs(refresh_dashboard = 1)
      session$flushReact()
      if (!identical(audit_actions, "dashboard_refresh"))
        stop("Actualisation non journalisée : ",
             paste(audit_actions, collapse = ", "))

      cat("scénario A      : OMS actif | 90/120 obs. | 4 KPI + sécurité alim.\n")
      cat("sorties         : 1 score, 3 alertes, 4 jauges, 3 graphiques, 1 table\n")
      cat("audit           :", paste(audit_actions, collapse = ", "), "\n")
    }
  )

  # ── Scénario B : OMS absent, dégradation contrôlée ─────────────────────
  shiny::testServer(
    dashboardExecServer,
    args = list(
      df_f = shiny::reactive(d),
      map_cols = shiny::reactive(list(region = "region")),
      mapped_data = shiny::reactive(d),
      has_oms = shiny::reactive(FALSE),
      audit_log = NULL,
      lang = shiny::reactive("fr"),
      filter_context = shiny::reactive(list(
        data = d, n = 90L, n_total = 120L
      ))
    ),
    {
      session$flushReact()

      badge <- ui_text(expect_out(output, "exec_status_badge"))
      if (!grepl("Données OMS non mappées", badge, fixed = TRUE))
        stop("Badge sans OMS incomplet")

      for (nm in c("exec_score_global", "exec_alertes_panel",
                   "exec_kpi_muac_z", "exec_recommandations",
                   "exec_prevalence_bars", "exec_heatmap_zones",
                   "exec_priority_table")) {
        expect_neutral(output, nm)
      }

      anthro <- ui_text(expect_out(output, "exec_kpi_anthro"))
      if (!grepl("Mappez les colonnes OMS", anthro, fixed = TRUE))
        stop("État vide des KPI anthropométriques absent")

      secu <- ui_text(expect_out(output, "exec_kpi_secu_row"))
      if (!grepl("FCS moyen", secu, fixed = TRUE))
        stop("Sécurité alimentaire non calculée sans OMS")

      for (nm in c("exec_gauge_gam_html", "exec_gauge_sam_html",
                   "exec_gauge_stunting_html", "exec_gauge_muac_html")) {
        if (!grepl("N/A", ui_text(expect_out(output, nm)), fixed = TRUE))
          stop("Jauge non neutralisée : ", nm)
      }

      expect_out(output, "exec_zscore_dist", "json")

      cat("scénario B      : OMS absent | KPI et graphiques neutralisés\n")
      cat("sorties         : badge, état vide, sécurité alim., z-scores\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_DASHBOARD_EXEC_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_DASHBOARD_EXEC_OK | 16 IDs UI, 16 sorties, 2 scénarios\n") else quit(status = 1)
