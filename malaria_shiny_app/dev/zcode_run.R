# Lancement headless pour verification
options(shiny.port = 3838, launch.browser = FALSE)
app <- source("app.R")[[1]]
cat("APP_OBJECT_OK class:", paste(class(app), collapse = ","), "\n")
shiny::runApp(app, host = "127.0.0.1", port = 3838, launch.browser = FALSE)
