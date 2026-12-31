# Lancement de l'API Plumber (port 8080) : Rscript api/run_api.R
.args <- commandArgs(trailingOnly = FALSE)
.script <- sub("^--file=", "", .args[grep("^--file=", .args)])
if (length(.script)) setwd(normalizePath(file.path(dirname(.script), "..")))

plumber::plumb("api/plumber_api.R") |>
  plumber::pr_run(port = 8080, host = "127.0.0.1")
