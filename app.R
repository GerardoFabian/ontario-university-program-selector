library(shiny)

# Load user interface and server logic
source("ui.R")
source("server.R")

# Launch application
shinyApp(ui = ui, server = server)