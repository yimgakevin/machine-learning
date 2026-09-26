# Launch the application from RStudio or an R console.

app <- source("app.R")[[1]]
shiny::runApp(
  app,
  host = "127.0.0.1",
  # Let Shiny select an available local port. This avoids a failure when a
  # previous development session is still using port 3838.
  port = getOption("shiny.port", 0),
  launch.browser = TRUE
)
