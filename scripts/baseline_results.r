#This script created data files for each of the original data sets
#to help check for errors as I built a more automated pipeline for
#publishing to posit connect and shinylive.

source("global.R")
library(here)

prep <- function(df) {
  df |> dplyr::mutate(Phase = LETTERS[match(Phase, unique(Phase))])
}

tarlow_dat <- tibble(
  Behavior = c(5, 8, 5, 4, 6, 3, 4, 9, 1, 0, 2, 0, 0),
  Phase = c(rep("A", times = 8), rep("B", times = 5))
)

tarlow_big <- tibble(
  Behavior = c(15, 18, 15, 14, 16, 13, 14, 19, 1, 0, 2, 0, 0),
  Phase = c(rep("A", times = 8), rep("B", times = 5))
)

falligant_dat <-
  tibble(
    Behavior = c(
      3.3,
      0.7,
      0.4,
      7.3,
      8.8,
      8,
      6.7,
      7.3,
      5.3,
      0.4,
      0,
      0.6,
      0.2,
      0.4,
      0.2
    ),
    Phase = c(rep("Baseline", times = 8), rep("Treatment", times = 7))
  )

third_dat <-
  tibble(
    Behavior = c(10, 11, 10, 11, 10, 4, 4, 10, 5, 3, 4, 3, 4, 5, 4),
    Phase = c(rep("A", times = 8), rep("B", times = "7"))
  )

baseline <- list(
  inputs = list(
    tarlow = tarlow_dat,
    tarlow_big = tarlow_big,
    third = third_dat,
    falligant = falligant_dat
  ),
  seed = 123,
  results = list(
    tarlow = ITTSIM(prep(tarlow_dat), 123),
    tarlow_big = ITTSIM(prep(tarlow_big), 123),
    third = ITTSIM(prep(third_dat), 123),
    falligant = ITTSIM(prep(falligant_dat), 123)
  ),
  session = sessionInfo()
)

saveRDS(baseline, here("data", "baseline_ittsim.rds"))
