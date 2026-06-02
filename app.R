library(shiny)
library(dplyr)
library(purrr)
library(tibble)
library(Rcpp)
library(ggplot2)
library(readr)

#Import C++ functions-----
sourceCpp("./scripts/theil_sen.cpp", cacheDir = "cache")
sourceCpp("./scripts/timesers_MC.cpp", cacheDir = "cache")

.GlobalEnv$theil_sen_cpp <- theil_sen_cpp
.GlobalEnv$timesers_MC_cpp <- ts_MC


source("./scripts/Analysis.r", echo = FALSE)


source("./R/ui.R", local = TRUE)
source("./R/server.R", local = TRUE)

shinyApp(ui = ui, server = server)
