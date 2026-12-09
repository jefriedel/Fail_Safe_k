options(shiny.autoload.r = FALSE)

source("global.R")
source("ui.R")
source("server.R")


shinyApp(ui = ui, server = server)
