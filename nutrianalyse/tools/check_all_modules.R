# Vérifie les 38 checks en isolation, un processus R par module ou moteur expert.
# Utilisé en local et par la CI pour éviter les régressions d'UI ou de serveur.

root <- normalizePath(getwd(), winslash = "/", mustWork = TRUE)
if (!dir.exists(file.path(root, "tools"))) {
  stop("Lancer ce script depuis la racine de nutrianalyse/.")
}

rscript <- file.path(
  R.home("bin"),
  if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript"
)
if (!file.exists(rscript)) rscript <- Sys.which("Rscript")

files <- sort(list.files("tools", pattern = "^check_mod_.*\\.R$",
                         full.names = TRUE))
if (length(files) == 0) {
  stop("Aucun script tools/check_mod_*.R trouvé.")
}

echecs <- character(0)
for (f in files) {
  cat("\n── ", f, " ──\n", sep = "")
  out <- system2(rscript, args = shQuote(f), stdout = TRUE, stderr = TRUE)
  status <- attr(out, "status")
  if (is.null(status)) status <- 0L
  if (length(out) > 0) cat(paste(out, collapse = "\n"), "\n")
  if (!identical(as.integer(status), 0L)) {
    echecs <- c(echecs, f)
    cat("ECHEC:", f, "\n")
  }
}

if (length(echecs) > 0) {
  cat("\nMODULES_EN_ECHEC:", paste(echecs, collapse = ", "), "\n")
  quit(status = 1)
}

cat("\nCHECK_ALL_MODULES_OK |", length(files), "modules\n")
