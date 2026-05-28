library(shiny)
library(dplyr)
library(tibble)
library(Rcpp)

#Import C++ functions-----
sourceCpp("./scripts/theil_sen.cpp", cacheDir = "cache")
sourceCpp("./scripts/timesers_MC.cpp", cacheDir = "cache")
source("./R/Analysis.r", echo = FALSE)

.GlobalEnv$theil_sen_cpp <- theil_sen_cpp
.GlobalEnv$timesers_MC_cpp <- ts_MC

source("./R/ui.R", local = TRUE)
source("./R/server.R", local = TRUE)

shinyApp(ui = ui, server = server)
