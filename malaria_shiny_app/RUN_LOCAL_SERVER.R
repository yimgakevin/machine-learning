# Starts the application without relying on the Windows PATH or RStudio.
# Use R 4.5.x because the project's renv library is installed for that version.

.libPaths(c(
  "renv/library/windows/R-4.5/x86_64-w64-mingw32",
  .libPaths()
))

app <- source("app.R")[[1]]
shiny::runApp(app, host = "127.0.0.1", port = 3838, launch.browser = FALSE)
