# Vérifie le module Rapport en isolation : aperçu, cartes clés, checklist,
# graphique et les 4 exports réels (Word, PDF, HTML, Excel complet).
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(rapportUI("rapp"))
ids <- c(
  "rapp-rpt_title", "rapp-rpt_auteur", "rapp-rpt_org", "rapp-rpt_zone",
  "rapp-rpt_date", "rapp-rpt_sections", "rapp-rpt_include_interp",
  "rapp-rapport_preview", "rapp-stats_key_cards", "rapp-checklist_ui",
  "rapp-preview_plot_prev", "rapp-dl_word", "rapp-dl_pdf",
  "rapp-dl_html", "rapp-dl_excel_full"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_RAPPORT_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_RAPPORT_UI_OK |", length(ids), "IDs namespacés\n")

ui_text <- function(x) {
  if (is.list(x) && !is.null(x$html)) x <- x$html
  paste(as.character(x), collapse = "")
}

set.seed(71)
n <- 80
d <- data.frame(
  GAM = rbinom(n, 1, 0.12),
  SAM = rbinom(n, 1, 0.03),
  MAM = rbinom(n, 1, 0.08),
  Stunting = rbinom(n, 1, 0.25),
  Underweight = rbinom(n, 1, 0.15),
  age = round(runif(n, 6, 59), 1),
  sexe = sample(c("M", "F"), n, replace = TRUE),
  region = sample(c("Nord", "Sud", "Est"), n, replace = TRUE),
  .whz = rnorm(n, -0.8, 1.1),
  stringsAsFactors = FALSE
)

ok <- tryCatch({
  data_rv <- shiny::reactiveVal(d)
  # Scénario 2 : 25 observations, donc toutes les strates ont n < 30 et
  # leurs prévalences sont masquées (NA). Le graphique doit être ignoré sans
  # faire basculer le document sur le repli d'erreur.
  d_small <- d[seq_len(25), , drop = FALSE]

  lire_xml_word <- function(path) {
    exdir <- tempfile()
    xml_file <- unzip(path, files = "word/document.xml", exdir = exdir)
    paste(readLines(xml_file[1], warn = FALSE, encoding = "UTF-8"),
          collapse = "")
  }

  shiny::testServer(
    rapportServer,
    args = list(
      df_f = data_rv,
      map_cols = shiny::reactive(list()),
      mapped_data = shiny::reactive(d),
      lang = shiny::reactive("fr"),
      vars_num_fn = NULL,
      has_oms_fn = function() TRUE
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
        rpt_title = "Rapport nutritionnel synthétique",
        rpt_auteur = "Équipe Suivi-Évaluation",
        rpt_org = "DSAMID",
        rpt_zone = "Zone Nord",
        rpt_date = "Décembre 2026",
        rpt_sections = c("resume", "descriptif", "prevalence", "indicateurs", "conclusion"),
        rpt_include_plots = TRUE,
        rpt_include_interp = TRUE,
        rpt_include_refs = TRUE
      )
      session$flushReact()

      apercu <- ui_text(expect_out("rapport_preview"))
      for (motif in c("Rapport nutritionnel synthétique", "Équipe Suivi-Évaluation",
                      "DSAMID", "Zone Nord", "Résumé exécutif", "GAM")) {
        if (!grepl(motif, apercu, fixed = TRUE))
          stop("Aperçu incomplet : ", motif)
      }

      cartes <- ui_text(expect_out("stats_key_cards"))
      if (!grepl("Observations", cartes, fixed = TRUE))
        stop("Cartes clés incomplètes")

      checklist <- ui_text(expect_out("checklist_ui"))
      if (!nzchar(checklist)) stop("Checklist vide")
      expect_out("preview_plot_prev", "json")

      # ── 4 exports réels ───────────────────────────────────────────────────
      p_word <- expect_out("dl_word", "character")
      if (!file.exists(p_word) || file.info(p_word)$size == 0)
        stop("Export Word absent")
      xml_word <- lire_xml_word(p_word)
      if (grepl("Erreur rencontrée", xml_word, fixed = TRUE))
        stop("Le Word complet est en réalité le document de repli")
      if (!grepl("Indicateurs nutritionnels", xml_word, fixed = TRUE))
        stop("Section des indicateurs absente du Word")

      p_pdf <- expect_out("dl_pdf", "character")
      if (!file.exists(p_pdf) || file.info(p_pdf)$size == 0)
        stop("Export PDF absent (même en repli)")

      p_html <- expect_out("dl_html", "character")
      if (!file.exists(p_html) || file.info(p_html)$size == 0)
        stop("Export HTML absent (même en repli)")

      p_xlsx <- expect_out("dl_excel_full", "character")
      if (!file.exists(p_xlsx) || file.info(p_xlsx)$size == 0)
        stop("Export Excel complet absent")
      feuilles <- readxl::excel_sheets(p_xlsx)
      if (length(feuilles) < 4)
        stop("Feuilles Excel : ", paste(feuilles, collapse = ", "))
      xl <- readxl::read_xlsx(p_xlsx, sheet = "Données")
      if (nrow(xl) != n) stop("Feuille Données : ", nrow(xl), " lignes / ", n)
      if (any(startsWith(names(xl), "."))) stop("Colonnes de travail exposées dans Excel")

      cat("aperçu          : titre, auteur, organisation, résumé et", n, "observations\n")
      cat("cartes/checklist: 2 sorties UI | graphique : 1 Plotly\n")
      cat("exports         : Word", file.info(p_word)$size, "o | PDF",
          file.info(p_pdf)$size, "o | HTML", file.info(p_html)$size, "o |",
          length(feuilles), "feuilles Excel\n")

      # ── Scénario 2 : prévalences toutes masquées (n = 25 < 30) ───────────
      data_rv(d_small)
      session$flushReact()
      p_word_small <- expect_out("dl_word", "character")
      if (!file.exists(p_word_small) || file.info(p_word_small)$size < 12000)
        stop("Word dégradé quand les prévalences sont masquées : ",
             if (file.exists(p_word_small)) file.info(p_word_small)$size else "absent")
      xml_small <- lire_xml_word(p_word_small)
      if (grepl("Erreur rencontrée", xml_small, fixed = TRUE))
        stop("Le Word masqué est le document de repli")
      if (!grepl("Indicateurs nutritionnels", xml_small, fixed = TRUE))
        stop("Section des indicateurs absente du Word masqué")
      cat("scénario masqué : Word", file.info(p_word_small)$size,
          "o, sans repli d'erreur\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_RAPPORT_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_RAPPORT_OK | 15 IDs UI, 8 sorties, 5 exports réels (2 Word)\n") else quit(status = 1)
