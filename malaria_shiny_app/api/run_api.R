# Lancement de l'API Plumber (port 8080)
.libPaths(c("renv/library/windows/R-4.5/x86_64-w64-mingw32", .libPaths()))
setwd("C:/Users/Yimga kevin/Documents/malaria_shiny")
source("R/mod_epidemio.R", local = FALSE)
plumber::plumb("api/plumber_api.R") |>
  plumber::pr_run(port = 8080, host = "127.0.0.1")
