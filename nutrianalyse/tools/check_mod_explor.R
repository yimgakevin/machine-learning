# Vérifie le module exploration en isolation avec des données synthétiques.
# Couvre les 8 IDs statiques, les 6 sorties, les deux branches statistiques
# (numérique et catégorielle) et les 2 exports réels.
args <- commandArgs(trailingOnly = FALSE)
file_arg <- grep("^--file=", args, value = TRUE)
root <- if (length(file_arg) > 0) dirname(dirname(normalizePath(sub("^--file=", "", file_arg[1])))) else getwd()
setwd(root)

source("app_v2_final.R", local = FALSE)

html <- as.character(mod_explor_ui("explor"))
ids <- c(
  "explor-explor_cols_ui", "explor-explor_n",
  "explor-dl_csv", "explor-dl_xlsx", "explor-explor_table",
  "explor-explor_var", "explor-explor_stats", "explor-explor_auto_plot"
)
for (id in ids) {
  if (!grepl(paste0('id="', id, '"'), html, fixed = TRUE)) {
    cat("MOD_EXPLOR_UI_FAIL: ID manquant", id, "\n")
    quit(status = 1)
  }
}
cat("MOD_EXPLOR_UI_OK |", length(ids), "IDs namespacés\n")

ui_text <- function(x) {
  if (is.list(x) && !is.null(x$html)) x <- x$html
  paste(as.character(x), collapse = "")
}

set.seed(31)
n <- 50
d <- data.frame(
  WHZ = rnorm(n, -0.3, 1.1),
  age_mois = sample(6:59, n, replace = TRUE),
  poids = round(rnorm(n, 12, 3), 1),
  sexe = rep(c("M", "F"), n / 2),
  region = rep(c("Nord", "Sud"), length.out = n),
  .secret = runif(n),
  stringsAsFactors = FALSE
)

ok <- tryCatch({
  shiny::testServer(
    mod_explor_server,
    args = list(
      df_f = shiny::reactive(d),
      vars_cat = shiny::reactive(c("sexe", "region")),
      vars_num = shiny::reactive(c("WHZ", "age_mois", "poids")),
      gpal = function(n, type = "cat") grDevices::rainbow(n),
      gprimary = function() "#0077B6",
      gsecondary = function() "#D98B14"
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
        explor_cols = c("WHZ", "sexe", "region"),
        explor_n = 15,
        explor_var = "WHZ"
      )
      session$flushReact()

      cols <- ui_text(expect_out("explor_cols_ui"))
      if (!grepl('id="proxy1-explor_cols"', cols, fixed = TRUE))
        stop("Sélecteur de colonnes non namespacé")
      if (grepl(".secret", cols, fixed = TRUE))
        stop("Les colonnes cachées .secret ne doivent pas être proposées")

      expect_out("explor_table", "json")
      expect_out("explor_auto_plot", "json")

      stats_num <- ui_text(expect_out("explor_stats", "character"))
      for (motif in c("Moyenne", "Écart-type", "IC 95% moyenne inf",
                      "N valides")) {
        if (!grepl(motif, stats_num, fixed = TRUE))
          stop("Statistique numérique absente : ", motif)
      }

      session$setInputs(explor_var = "sexe")
      session$flushReact()
      stats_cat <- ui_text(expect_out("explor_stats", "character"))
      for (motif in c("Modalité", "IC 95% inf", "IC 95% sup")) {
        if (!grepl(motif, stats_cat, fixed = TRUE))
          stop("Statistique catégorielle absente : ", motif)
      }
      expect_out("explor_auto_plot", "json")

      # Les deux exports réels excluent les colonnes de travail « . »
      p_csv <- expect_out("dl_csv", "character")
      csv <- utils::read.csv(p_csv, check.names = FALSE, fileEncoding = "UTF-8")
      if (nrow(csv) != n) stop("Export CSV : ", nrow(csv), " lignes / ", n)
      if (".secret" %in% names(csv)) stop("Export CSV : colonne .secret exposée")

      p_xlsx <- expect_out("dl_xlsx", "character")
      if (!file.exists(p_xlsx) || file.info(p_xlsx)$size == 0)
        stop("Export Excel absent")
      xlsx <- readxl::read_xlsx(p_xlsx)
      if (nrow(xlsx) != n) stop("Export Excel : ", nrow(xlsx), " lignes / ", n)
      if (".secret" %in% names(xlsx)) stop("Export Excel : colonne .secret exposée")

      cat("exploration     : 1 DT | 1 graphique | 2 branches statistiques\n")
      cat("exports         : CSV", nrow(csv), "lignes | Excel", nrow(xlsx),
          "lignes, colonnes . exclues\n")
    }
  )
  TRUE
}, error = function(e) {
  cat("MOD_EXPLOR_FAIL:", conditionMessage(e), "\n")
  FALSE
})

if (ok) cat("CHECK_MOD_EXPLOR_OK | 8 IDs UI, 6 sorties, 2 exports réels\n") else quit(status = 1)
