# Vérifie le module Import & Mappeur en isolation avec des données synthétiques :
# mappeur, conformité OMS, application du mapping et import de fichier ODK/Kobo
# (sans aucun appel réseau).
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(mod_import_ui("import"))
ids <- c(
  "import-import_tabs", "import-mapper_col1", "import-mapper_col2",
  "import-dict_verification_table", "import-kobo_server", "import-kobo_custom_url",
  "import-kobo_token", "import-kobo_test", "import-kobo_list_forms",
  "import-kobo_connection_status", "import-kobo_form_select_ui", "import-kobo_download",
  "import-kobo_download_status", "import-kobo_forms_list", "import-kobo_mapping_html",
  "import-kobo_preview_table", "import-kobo_file_upload", "import-kobo_file_import",
  "import-kobo_file_status", "import-kobo_file_mapping", "import-kobo_file_preview",
  "import-oms_conform_score", "import-oms_conform_table", "import-oms_fix_col",
  "import-oms_fix_var", "import-oms_fix_apply", "import-oms_fix_reset",
  "import-dict_selected_aliases", "import-import_preview", "import-import_summary",
  "import-apply_map"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_IMPORT_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
if (!grepl('data-ns-prefix="import-"', html, fixed = TRUE)) {
  cat("MOD_IMPORT_UI_FAIL: conditionalPanel non namespacé\n")
  quit(status = 1)
}
cat("MOD_IMPORT_UI_OK |", length(ids), "IDs namespacés + conditionalPanel\n")

ui_text <- function(x) {
  if (is.list(x) && !is.null(x$html)) x <- x$html
  paste(as.character(x), collapse = "")
}

set.seed(18)
n <- 30
raw <- data.frame(
  whz_raw = round(rnorm(n, 0, 1), 2),
  age_mois = sample(6:59, n, replace = TRUE),
  sexe = sample(c("M", "F"), n, replace = TRUE),
  region = rep(c("Nord", "Sud"), length.out = n),
  poids = round(rnorm(n, 10, 2), 1),
  stringsAsFactors = FALSE
)

# Export ODK/Kobo simulé : colonnes système à supprimer + colonnes métier.
kobo_csv <- tempfile(fileext = ".csv")
write.csv(
  data.frame(
    `_id` = seq_len(n), `_uuid` = sprintf("uuid-%02d", seq_len(n)),
    start = "2026-01-01", end = "2026-01-01",
    whz_raw = round(rnorm(n, 0, 1), 2),
    age_mois = sample(6:59, n, replace = TRUE),
    sexe = sample(c("M", "F"), n, replace = TRUE),
    region = rep(c("Nord", "Sud"), length.out = n),
    poids = round(rnorm(n, 10, 2), 1),
    check.names = FALSE
  ),
  kobo_csv, row.names = FALSE
)

raw_data <- shiny::reactiveVal(raw)
mapped_data <- shiny::reactiveVal(NULL)
map_cols <- shiny::reactiveVal(list(
  whz = "whz_raw", age_m = "age_mois", sexe = "sexe"
))

ok <- tryCatch({
  shiny::testServer(
    mod_import_server,
    args = list(raw_data = raw_data, mapped_data = mapped_data, map_cols = map_cols),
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
        kobo_server = "https://kf.kobotoolbox.org",
        kobo_token = "",
        oms_fix_col = "",
        oms_fix_var = "",
        map_whz = "whz_raw"
      )
      session$flushReact()

      # ── Mappeur : 16 définitions réparties sur deux colonnes ─────────────
      col1 <- ui_text(expect_out("mapper_col1"))
      col2 <- ui_text(expect_out("mapper_col2"))
      for (id in c("map_whz", "map_haz", "map_age_m", "map_sexe", "map_region")) {
        if (!grepl(paste0('id="proxy1-', id, '"'), col1, fixed = TRUE))
          stop("Sélecteur absent de la colonne 1 : ", id)
      }
      for (id in c("map_dept", "map_lat", "map_lon", "map_poids", "map_fcs")) {
        if (!grepl(paste0('id="proxy1-', id, '"'), col2, fixed = TRUE))
          stop("Sélecteur absent de la colonne 2 : ", id)
      }
      if (!grepl("whz_raw", col1, fixed = TRUE))
        stop("Badge de détection whz_raw absent")
      if (!grepl("Non trouvé", col2, fixed = TRUE))
        stop("Badge « Non trouvé » absent pour les variables non mappées")

      expect_out("dict_verification_table", "json")
      expect_out("import_preview", "json")
      resume <- ui_text(expect_out("import_summary"))
      for (motif in c("30", "5", "Colonnes OMS détectées", "Num. :", "Catég.")) {
        if (!grepl(motif, resume, fixed = TRUE))
          stop("Résumé d'import incomplet : ", motif)
      }

      # ── Conformité OMS ───────────────────────────────────────────────────
      score <- ui_text(expect_out("oms_conform_score"))
      if (!grepl("Variables conformes OMS", score, fixed = TRUE))
        stop("Score de conformité OMS absent")
      expect_out("oms_conform_table", "json")

      # Clic sur la première ligne du tableau de conformité
      session$setInputs(oms_conform_table_rows_selected = 1)
      session$flushReact()
      detail <- ui_text(expect_out("dict_selected_aliases"))
      if (!grepl("whz", detail, ignore.case = TRUE))
        stop("Aperçu du dictionnaire incomplet pour whz")

      # ── Application du mapping ───────────────────────────────────────────
      session$setInputs(map_region = "region", apply_map = 1)
      session$flushReact()
      if (!identical(map_cols()[["region"]], "region"))
        stop("Le mappeur n'a pas enregistré région")
      if (is.null(mapped_data()) || nrow(mapped_data()) != n)
        stop("Données mappées absentes ou de mauvaise taille")
      if (!"region" %in% names(mapped_data()))
        stop("Colonne région absente des données mappées")

      # ── Correction manuelle OMS ──────────────────────────────────────────
      session$setInputs(
        oms_fix_col = "poids", oms_fix_var = "poids", oms_fix_apply = 1
      )
      session$flushReact()
      if (!identical(map_cols()[["poids"]], "poids"))
        stop("La correction manuelle n'a pas mis à jour le mapping")
      session$setInputs(oms_fix_reset = 1)
      session$flushReact()
      if (!is.null(shiny::isolate(raw_data())) && nrow(raw_data()) != n)
        stop("Réinitialisation des corrections : données altérées")

      # ── Onglet Kobo : états initiaux sans réseau ─────────────────────────
      forms <- ui_text(expect_out("kobo_forms_list"))
      if (!grepl("Connectez-vous", forms, fixed = TRUE))
        stop("Invite de connexion Kobo absente")
      route <- ui_text(expect_out("kobo_mapping_html"))
      if (!grepl("sera affiché après le téléchargement", route, fixed = TRUE))
        stop("Message de mapping Kobo absent")
      if (!is.null(output$kobo_form_select_ui))
        stop("Le sélecteur de formulaire doit rester vide sans connexion")
      if (!is.null(output$kobo_connection_status))
        stop("Le statut de connexion doit rester vide sans connexion")

      # ── Import d'un export ODK/Kobo (CSV local, zéro réseau) ─────────────
      session$setInputs(
        kobo_file_upload = list(datapath = kobo_csv, name = "kobo_export.csv"),
        kobo_file_import = 1
      )
      session$flushReact()

      statut <- ui_text(expect_out("kobo_file_status"))
      if (!grepl("×", statut, fixed = TRUE))
        stop("Statut d'import fichier incomplet")
      mapping <- ui_text(expect_out("kobo_file_mapping"))
      if (!grepl("Variables SMART détectées", mapping, fixed = TRUE))
        stop("Mapping automatique du fichier absent")
      expect_out("kobo_file_preview", "json")
      expect_out("kobo_preview_table", "json")
      mapping_kobo <- ui_text(expect_out("kobo_mapping_html"))
      if (!nzchar(mapping_kobo))
        stop("Table de mapping Kobo vide après import")

      clean <- raw_data()
      if (any(startsWith(names(clean), "_")))
        stop("Colonnes système Kobo non supprimées")
      if (nrow(clean) != n) stop("Import Kobo : ", nrow(clean), " lignes / ", n)

      cat("mappeur         : 2 colonnes, 16 sélecteurs namespacés\n")
      cat("conformité OMS  : score + tableau + détail dictionnaire\n")
      cat("mapping         : région et correction manuelle enregistrés\n")
      cat("import Kobo     :", nrow(clean), "lignes, colonnes système nettoyées\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_IMPORT_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_IMPORT_OK | 31 IDs UI, 16 sorties (2 états vides), 1 import réel\n") else quit(status = 1)
