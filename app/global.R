library(shiny)
library(bslib)
library(bsicons)
library(dplyr)
library(tibble)
library(readr)
library(readxl)
library(DT)
library(rhandsontable)
library(tools)
library(FailSafeKPak)

# #Import C++ functions-----
# sourceCpp("./scripts/theil_sen.cpp", cacheDir = "cache")
# sourceCpp("./scripts/timesers_MC.cpp", cacheDir = "cache")

# .GlobalEnv$theil_sen_cpp <- theil_sen_cpp
# .GlobalEnv$timesers_MC_cpp <- ts_MC

# source("./scripts/analysis.r", echo = FALSE)
