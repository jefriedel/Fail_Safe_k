# library(tidyverse)
# library(mblm)
library(dplyr)
library(tibble)
library(Rcpp)

# # Prep for parallel processing----

# my_strategy <- if (.Platform$OS.type == "windows") {
#   future::multisession
# } else {
#   future::multicore
# }

# n_workers <- max(1, parallel::detectCores() - 1)

# future::plan(strategy = my_strategy, workers = n_workers)

# R Functions------

fail_safe_k <- function(kb, do, dc = -1.10) {
  kFS <- (kb * (do - dc)) / dc
  return(kFS)
}

# theil_sen <- function(calculated_data) {
#   score_sd <- calculated_data %>%
#     pull(Behavior) %>%
#     sd()
#   
#   if (score_sd == 0) {
#     b = 0
#     a = calculated_data %>%
#       pluck("Behavior", 1)
#   } else {
#     theil_sen_model <-
#       mblm(Behavior ~ time_recentered, data = calculated_data, repeated = FALSE)
#     b <- as.numeric(coef(theil_sen_model)[2])
#     
#     a <- median(calculated_data$scores) -
#       b * median(calculated_data$time_recentered)
#   }
#   
#   return(c(intercept_point = a, slope_point = b))
# }

calculate_residuals <- function(Yt, a, b, Tt) {
  residuals <- Yt - (a + (b * Tt))
  return(residuals)
}

# Create Test Data----

observed_data <- tibble(
  Behavior = c(5, 8, 5, 4, 6, 3, 4, 9, 1, 0, 2, 0, 0),
  Phase = c(rep("A", times = 8), rep("B", times = 5))
)

user_seed = 12345


ITTSIM <- function(observed_data,user_seed) {
  observed_data <-
    observed_data %>%
    group_by(Phase) %>%
    mutate(time_recentered = row_number())
  
  #Create Time Variable ----
    
  # Estimate Theil-Sen slope and intercept coefficients for A and B phase data
  # (see Step 1: Theil-Sen Regression; Tarlow, 2017)
  #Based on speed of C++, calculates all slopes, not random with replacement
  
  actual_ts <-
    observed_data %>%
    group_by(Phase) %>%
    nest() %>%
    mutate(
      theil_sen = map(data, function(df) theil_sen_cpp(df$time_recentered, df$Behavior))
    ) %>%
    unnest_wider(theil_sen) %>%
    select(-data) %>%
    rename("intercept_point" = "intercept", "slope_point" = "slope")
  
  # Calculate Parameters ----
  
  # Resample a set of n coordinates from (Tt, Yt) with replacement
  # (see Step 2: Theil-Sen Standard Errors; Tarlow, 2017)
  
  observed_data <-
    observed_data %>%
    group_by(Phase)
  
  runs <- 10000
  
  monte_data <-
    observed_data %>%
    group_by(Phase) %>%
    nest() %>%
    mutate(n = map_int(data, ~ NROW(.)))
  
  #Tested with seed of 33812537
  # Timestamp:2026 - 04 - 02 17:56:53UTC
  #Set to user defined value for app
  
  set.seed(user_seed)
  
  #Note, naming scheme gets wonky so things can be pivoted and joined
  #more easily below.
  
  #Create samples of data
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
    group_by(Phase, run) %>%
    nest()

  #Run Theil-Sen on all of the sampled data.
  #N based on Tarlow
  monte_data <-
    monte_data %>%
    mutate(
      theil_sen = map(
        data,
        function(df) theil_sen_cpp(df$time_recentered, df$Behavior)
      )
    ) %>%
    unnest_wider(theil_sen)
  
  error_variance <-
    monte_data %>%
    rename("intercept_point" = "intercept", "slope_point" = "slope") %>%
    group_by(Phase) %>%
    summarize(slope_sd = sd(slope_point), intercept_sd = sd(intercept_point))
  
  # Calculate Error Variance ----
  
  # Extract error residuals from the observed data by phase
  residuals_results <-
    observed_data %>%
    left_join(actual_ts, by = "Phase") %>%
    group_by(Phase) %>%
    nest(data = -c(Phase, intercept_point, slope_point)) %>%
    mutate(
      residuals = map(
        data,
        ~ calculate_residuals(
          .x$Behavior,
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
  
  #Piping is too long, but no need to change
  autocorrelation_results <-
    residuals_results %>%
    select(-ends_with("point")) %>%
    unnest(c(data, residuals)) %>%
    mutate(residuals = (residuals / residuals_sd)) %>%
    select(-Behavior) %>%
    ungroup() %>%
    mutate(residuals = residuals - mean(residuals)) %>%
    mutate(
      cross_prod = residuals * lead(residuals),
      sum_sq = residuals^2 #Added lag to delete last residual so n is the same
    ) %>%
    summarize(
      cross_prod = sum(cross_prod, na.rm = TRUE),
      sum_sq = sum(sum_sq, na.rm = TRUE),
      N = n(),
      correction = 4 / N
    ) %>%
    mutate(
      autocor_point = cross_prod / sum_sq + correction
    ) %>%
    # 4 was used because it is number of estimated parameters in the model
    # (see Tarlow, 2017)
    # Calculate Autocorrelation Standard Error ----
    # (see Step 6: # Autocorrelation Standard Error; Tarlow, 2017)
    mutate(autocor_se = sqrt(((N - 2)^2) / ((N^2) * (N - 1))))
  
  # Compile Stage 1: Parameter Estimation Results ----
  
  stage_1_results <-
    actual_ts %>%
    pivot_longer(
      cols = -Phase,
      names_to = "variable",
      values_to = "value"
    ) %>%
    bind_rows(
      error_variance %>%
        pivot_longer(
          cols = -Phase,
          names_to = "variable",
          values_to = "value"
        )
    ) %>%
    bind_rows(
      autocorrelation_results %>%
        mutate(Phase = "autocor") %>%
        pivot_longer(
          cols = -Phase,
          names_to = "variable",
          values_to = "value"
        )
    ) %>%
    bind_rows(
      residuals_results %>%
        select(c(Phase, residuals_sd, residuals_sem)) %>%
        pivot_longer(
          cols = -Phase,
          names_to = "variable",
          values_to = "value"
        )
    )
  
  #Stage 2: Time-Series Simulation -----
  
  # For testing function below
  params <- stage_1_results
  data <- observed_data
  
  rm(stage_1_results, observed_data)
  
  #Clean up param names and and group for simulations
  params <-
    params %>%
    separate_wider_delim(
      variable,
      "_",
      names = c("variable", "data"),
      too_few = "align_start"
    ) %>%
    filter(variable != "N") %>%
    filter(!(data %in% c("var", "cov"))) %>%
    mutate(
      data = ifelse(variable == "residuals" & data == "sd", "point", data)
    ) %>%
    mutate(
      data = recode(data, "se" = "sd", "sem" = "sd", .default = data),
      list_name = paste0(variable, "_", data),
      Phase = ifelse(Phase == "autocor", "A", Phase)
    ) %>%
    select(-c(variable, data)) %>%
    group_by(Phase) %>%
    arrange(Phase)
  
  params <-
    params %>%
    group_split() %>%
    setNames(unique(sort(params$Phase))) %>%
    #Take list, select list name and value, deframe, chunk into lists
    map(~ .x %>% select(list_name, value) %>% deframe() %>% as.list())
  
  n_condition <-
    data %>%
    group_by(Phase) %>%
    tally()
  
  n_a <- n_condition %>%
    filter(Phase == "A") %>%
    pull(n)
  
  n_b <- n_condition %>%
    filter(Phase == "B") %>%
    pull(n)
  
  rm(n_condition)
  
  ts_MC_output <-
    ts_MC(n_a = n_a, n_b = n_b, params[["A"]], params[["B"]], total_runs = 1e5)
  
  ts_MC_output <- as_tibble(ts_MC_output)
  
  unstan_effect <-
    mean(ts_MC_output$MC_mean_b) - mean(ts_MC_output$MC_mean_a)
  
  
  s_within_text <-
    sqrt(
      (((n_a - 1) *
        var(ts_MC_output$MC_mean_a)) +
        ((n_b - 1) * var(ts_MC_output$MC_mean_b))) /
        (n_a + n_b - 2)
    )
  
  s_within_app <-
    sqrt(
      (((n_a - 1) *
        var(ts_MC_output$MC_mean_a_app)) +
        ((n_b - 1) * var(ts_MC_output$MC_mean_b))) /
        (n_a + n_b - 2)
    )
  
  stan_effect_text <- unstan_effect / s_within_text
  
  stan_effect_app <- unstan_effect / s_within_app
  
  #Output----
  output <- list()
  
  output$stan_effect_text <- stan_effect_text
  output$stan_effect_app <- stan_effect_app
  output$unstan_effect <- unstan_effect
  output$params <- params
  
  output$n_a = n_a
  output$n_b = n_b
  
  return(output)
}
# For testing----
# out_test <-
#   ITTSIM(
#   tibble(
#     Behavior = c(5, 8, 5, 4, 6, 3, 4, 9, 1, 0, 2, 0, 0),
#     Phase = c(rep("A", times = 8), rep("B", times = 5))
#   ),
#   123456
# )
# 
# out_test
# 
# calculated_failsafe <-
#   fail_safe_k(n_b, do = stan_effect_app)
