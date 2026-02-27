# app.R
# Entry point for Skills Hub.
# Sources global.R, ui.R, server.R and launches the Shiny app.

source("global.R")
source("ui.R")
source("server.R")

shinyApp(ui = ui, server = server)
