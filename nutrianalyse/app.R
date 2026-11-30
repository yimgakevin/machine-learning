# Point d'entrée Shiny unique — NutriAnalyse Pro v2
# Permet `shiny::runApp()` et le bouton "Run App" de RStudio sans argument.
# `app_v2_final.R` ne fait que définir `ui` et `server` ; l'objet shiny.appobj
# est construit ici, ce qui garantit un seul point d'entrée exécutable.
source("app_v2_final.R", local = TRUE)
shiny::shinyApp(ui = ui, server = server)
