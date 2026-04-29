library(tidyverse)
library(mblm)
library(Rcpp)

#Import C++ functions-----
sourceCpp("./scripts/theil_sen.cpp")

# # Prep for parallel processing----

# my_strategy <- if (.Platform$OS.type == "windows") {
#   future::multisession
# } else {
#   future::multicore
# }

# n_workers <- max(1, parallel::detectCores() - 1)

# future::plan(strategy = my_strategy, workers = n_workers)

# Define Fail Safe k Function -----

fail_safe_k <- function(kb, do, dc = -1.10) {
  kFS <- (kb * (do - dc)) / dc
  return(kFS)
}

# Create Test Tibble ----

observed_data <- tibble(
  scores = c(5, 8, 5, 4, 6, 3, 4, 9, 1, 0, 2, 0, 0),
  phase = c(rep("A", times = 8), rep("B", times = 5))
)

# Create Time Variable ----

# Create re-centred time variable for A and B phase data
# (see Step 1: Theil-Sen Regression; Tarlow, 2017)

observed_data <-
  observed_data %>%
  group_by(phase) %>%
  mutate(time_recentered = row_number())

# nA <-observed_data %>%
#   filter(phase == "A") %>%
#   NROW()
#
# observed_data <- observed_data %>%
#   mutate(time_recentered = ifelse(phase == "B", time - nA, time))

# Stage 1: Parameter Estimation ----

# # Define Theil-Sen Function for Slope and Intercept ----
#
# calculated_data <-
#   observed_data %>%
#   filter(phase == "A")

# Define Theil-Sen slope using mblm and intercept using Wilcox (2001)
# (see Step 1: Theil-Sen Regression; Tarlow, 2017)

theil_sen <- function(calculated_data) {
  score_sd <- calculated_data %>%
    pull(scores) %>%
    sd()

  if (score_sd == 0) {
    b = 0
    a = calculated_data %>%
      pluck("scores", 1)
  } else {
    theil_sen_model <-
      mblm(scores ~ time_recentered, data = calculated_data, repeated = FALSE)
    b <- as.numeric(coef(theil_sen_model)[2])

    a <- median(calculated_data$scores) -
      b * median(calculated_data$time_recentered)
  }

  return(c(intercept_point = a, slope_point = b))
}

# Estimate Theil-Sen slope and intercept coefficients for A and B phase data
# (see Step 1: Theil-Sen Regression; Tarlow, 2017)
#Based on speed of C++, calculates all slopes, not random with replacement

actual_ts <-
  observed_data %>%
  group_by(phase) %>%
  nest() %>%
  mutate(
    theil_sen = map(data, ~ theil_sen_cpp(.x$time_recentered, .x$scores))
  ) %>%
  unnest_wider(theil_sen) %>%
  select(-data) %>%
  rename("intercept_point" = "intercept", "slope_point" = "slope")

# Calculate Standard Error ----

# Resample a set of n coordinates from (Tt, Yt) with replacement
# (see Step 2: Theil-Sen Standard Errors; Tarlow, 2017)

observed_data <-
  observed_data %>%
  group_by(phase)

runs <- 10000

monte_data <-
  observed_data %>%
  group_by(phase) %>%
  nest() %>%
  mutate(n = map_int(data, ~ NROW(.)))

# Here are your random numbers
# 33812537
# Timestamp:2026 - 04 - 02 17:56:53UTC

set.seed(3381253)

#Note, naming scheme gets wonky so things can be pivoted and joined
#more easily below.

monte_data <-
  monte_data %>%
  mutate(
    simulation = map2(
      data,
      n,
      ~ slice_sample(.x, n = .y * runs, replace = TRUE)
    )
  ) %>%
  select(-data) %>% #removed for simplicity
  unnest(simulation) %>%
  mutate(run = ceiling(row_number() / n)) %>%
  group_by(phase, run) %>%
  nest()

# tic()
# # monte_data <-
# monte_data %>%
#   mutate(theil_sen = map(data, ~ theil_sen(.))) %>%
#   unnest_wider(theil_sen)
# toc() #~20 sec on battery

# tic()
monte_data <-
  monte_data %>%
  mutate(
    theil_sen = map(
      data,
      ~ theil_sen_cpp(
        as.numeric(.x$time_recentered),
        .x$scores
      )
    )
  ) %>%
  unnest_wider(theil_sen)
# toc() #1.4 sec on battery

# tic()
# monte_data_test2 <-
#   monte_data %>%
#   mutate(
#     model_fit = future_map(
#       data,
#       theil_sen
#     ),
#     .progress = TRUE
#   ) %>%
#   unnest_wider(model_fit)
# toc()

# plan(sequential)

# tic()
# test_seq <- monte_data %>%
#   head(2) %>% # Just 2 rows
#   mutate(model_fit = map(data, ~ theil_sen(.x)))
# toc()

error_variance <-
  monte_data %>%
  rename("intercept_point" = "intercept", "slope_point" = "slope") %>%
  group_by(phase) %>%
  summarize(slope_sd = sd(slope_point), intercept_sd = sd(intercept_point))

# Calculate Error Variance ----

# Extract error residuals from the observed data using the regression equation
# (see Step 3: Error Variance; Tarlow, 2017)

# Define function
calculate_residuals <- function(Yt, a, b, Tt) {
  residuals <- Yt - (a + (b * Tt))
  return(residuals)
}

# Extract error residuals from the observed data by phase
residuals_results <-
  observed_data %>%
  left_join(actual_ts, by = "phase") %>%
  group_by(phase) %>%
  nest(data = -c(phase, intercept_point, slope_point)) %>%
  mutate(
    residuals = map(
      data,
      ~ calculate_residuals(
        .x$scores,
        intercept_point,
        slope_point,
        .x$time_recentered
      )
    )
  )

# Calculate standard deviation of error residuals by phase
residuals_results <-
  residuals_results %>%
  mutate(
    residuals_sd = map_dbl(residuals, ~ sd(.)),
    residuals_n = map_dbl(residuals, ~ NROW(.))
  ) %>%
  # ungroup() %>%
  mutate(
    residuals_sem = residuals_sd /
      sqrt((sum(residuals_n) - 1) * 2)
  ) # Revisit

# Estimate Autocorrelation ----

autocorrelation_results <-
  residuals_results %>%
  select(-ends_with("point")) %>%
  unnest(c(data, residuals)) %>%
  mutate(residuals = (residuals / residuals_sd)) %>%
  select(-scores) %>%
  ungroup() %>%
  mutate(
    autocor_cov = residuals * lag(residuals),
    autocor_var = residuals^2
  ) %>%
  summarize(
    autocor_cov = sum(autocor_cov, na.rm = TRUE),
    autocor_var = sum(autocor_var),
    N = n()
  ) %>%
  mutate(autocor_point = (autocor_cov / autocor_var) + (4 / N)) %>%
  # 4 was used because it is number of estimated parameters in the model
  # (see Tarlow, 2017)
  # Calculate Autocorrelation Standard Error ----
  # (see Step 6: # Autocorrelation Standard Error; Tarlow, 2017)
  mutate(autocor_se = autocor_point / sqrt(((N - 2)^2) / ((N^2) * (N - 1))))

# Compile Stage 1: Parameter Estimation Results ----

stage_1_results <-
  actual_ts %>%
  pivot_longer(
    cols = -phase,
    names_to = "variable",
    values_to = "value"
  ) %>%
  bind_rows(
    error_variance %>%
      pivot_longer(
        cols = -phase,
        names_to = "variable",
        values_to = "value"
      )
  ) %>%
  bind_rows(
    autocorrelation_results %>%
      mutate(phase = "autocor") %>%
      pivot_longer(
        cols = -phase,
        names_to = "variable",
        values_to = "value"
      )
  ) %>%
  bind_rows(
    residuals_results %>%
      select(c(phase, residuals_sd, residuals_sem)) %>%
      pivot_longer(
        cols = -phase,
        names_to = "variable",
        values_to = "value"
      )
  )

# Stage 2: Time-Series Simulation ----

# # For testing function below
# params <- stage_1_results
# data <- observed_data

# rm(stage_1_results, observed_data)

#-------------------------------------------------
#Look at this whole thing as a C++ function-------
#-------------------------------------------------

# #Finding mean for each condition was wrapped in a function so
# #that it could be more easily looped in a MC
# sim_autots <- function(params, data) {
#   params <-
#     params %>%
#     separate_wider_delim(
#       variable,
#       "_",
#       names = c("variable", "data"),
#       too_few = "align_start"
#     ) %>%
#     filter(variable != "N") %>%
#     filter(!(data %in% c("var", "cov"))) %>%
#     mutate(
#       data = ifelse(variable == "residuals" & data == "sd", "point", data)
#     ) %>%
#     mutate(
#       data = case_match(data, "se" ~ "sd", "sem" ~ "sd", .default = data)
#     ) %>%
#     pivot_wider(names_from = c(variable, data), values_from = value) %>%
#     ungroup() %>%
#     fill(c(autocor_point, autocor_sd), .direction = "up") %>%
#     filter(phase != "autocor")

#   # Randomly Sample Model Coefficients and Simulate Autocorrelated Time-Series ----

#   # Draw seven coefficients randomly
#   # from each of the seven parameter estimates’ distributions
#   # (see Step 7: Randomly sample model coeffients; Tarlow, 2017)

#   data <-
#     data %>%
#     select(time_recentered, phase) %>%
#     left_join(
#       params,
#       by = "phase",
#       relationship = "many-to-many"
#     )

#   # Generate a time-series of length nB with lag-1 autoregressive error equal to
#   # the randomly sampled r1 value using Manolov and Solanos (2008, 2009, 2012, 2013)
#   # (see Step 8: Simulate autocorrelated time-series; Tarlow, 2017)

#   # Add Variance to Simulated Time-Series ----

#   # Calculate residuals for the null model and experimental model by multiplying
#   # the simulated time-series by the simulated standard deviation terms
#   # (see Step 9: Add variance to simulated time-series; Tarlow, 2017)

#   data <-
#     data %>%
#     ungroup() %>%
#     mutate(
#       autocor_resid = rnorm(
#         NROW(data),
#         mean = autocor_point,
#         sd = autocor_sd
#       )
#     ) %>%
#     group_by(phase) %>%
#     mutate(
#       auto_cor_vars = rnorm(
#         n = 1,
#         # n_group_rows()
#         mean = residuals_point,
#         sd = residuals_sd
#       ),
#       ts = autocor_resid * auto_cor_vars,
#       .after = phase
#     )

#   # Add Slope and Intercept to Simulated Time-Series ----

#   # Calculate simulated null model estimations and regression model estimations
#   # using the regression equation in Step 3 and the simulated intercept and slope terms
#   # (see Step 10: Add slope and intercept to simulated time-series; Tarlow, 2017)

#   data <-
#     data %>%
#     group_by(phase) %>%
#     mutate(
#       rand_slope = rnorm(
#         n = 1,
#         # n_group_rows()
#         mean = slope_point,
#         sd = slope_sd
#       ),
#       rand_intercept = rnorm(
#         n = 1,
#         # n_group_rows()
#         mean = intercept_point,
#         sd = intercept_sd
#       ),
#       ts_Y = rand_intercept +
#         rand_slope * ts,
#       .after = phase
#     )

#   # Calculate Means of Simulated Time-Series ----

#   # (see Step 11: Calculate means of simulated time-series; Tarlow, 2017)

#   output <-
#     data %>%
#     group_by(phase) %>%
#     summarise(
#       mean_ts_Y = mean(ts_Y)
#     ) %>%
#     pivot_wider(
#       names_from = phase,
#       values_from = mean_ts_Y,
#       names_prefix = "mean_TS_"
#     )

#   return(output)
# }

# #Test function works
# sim_autots(stage_1_results, observed_data)

# #Parallell processing of samples----

# effect_size_calc <-
#   observed_data %>%
#   group_by(phase) %>%
#   tally() %>%
#   mutate(phase = recode(phase, "A" = "null_n", "B" = "exp_n")) %>%
#   pivot_wider(names_from = phase, values_from = n)

# tibble(ts_MC = 1:1e1) %>%
#   group_by(ts_MC) %>%
#   mutate(
#     MC = map(ts_MC, ~ sim_autots(stage_1_results, observed_data))
#   ) %>%
#   unnest(MC) %>%
#   ungroup() %>%
#   summarise(
#     mean_null = mean(`mean_TS_A`),
#     mean_experimental = mean(`mean_TS_B`),
#     sd_null = sd(`mean_TS_A`),
#     sd_experimental = sd(`mean_TS_B`)
#   ) %>%
#   bind_cols(effect_size_calc) %>%
#   mutate(
#     unstan_d = mean_experimental - mean_null,
#     num_left = (null_n - 1) * (sd_null^2),
#     num_right = (exp_n - 1) * (sd_experimental^2),
#     denom = (null_n + exp_n - 2),
#     s_within = sqrt((num_left + num_right) / denom),
#     stan_d = (unstan_d / s_within)
#   ) %>%
#   select(-c(num_left, num_right, denom)) %>%
#   mutate(fail_safe_k = fail_safe_k(kb = exp_n, do = stan_d))
