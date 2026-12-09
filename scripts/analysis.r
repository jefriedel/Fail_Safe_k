# # library(tidyverse)
# # library(mblm)
# suppressPackageStartupMessages({
#   library(dplyr)
# library(purrr)
# library(tidyr)
# library(tibble)
# library(Rcpp)
# })

# # R Functions------

# fail_safe_k <- function(kb, do, dc = -1.10) {
#   kFS <- (kb * (do - dc)) / dc
#   return(kFS)
# }

# calculate_residuals <- function(Yt, a, b, Tt) {
#   residuals <- Yt - (a + (b * Tt))
#   return(residuals)
# }

# # Create Test Data

# # observed_data <- tibble(
# #   Behavior = c(5, 8, 5, 4, 6, 3, 4, 9, 1, 0, 2, 0, 0),
# #   Phase = c(rep("A", times = 8), rep("B", times = 5))
# # )
# #
# # user_seed = 12345

# ITTSIM <- function(observed_data, user_seed) {
#   observed_data <-
#     observed_data %>%
#     group_by(Phase) %>%
#     mutate(time_recentered = row_number())

#   #Create Time Variable ----

#   # Estimate Theil-Sen slope and intercept coefficients for A and B phase data
#   # (see Step 1: Theil-Sen Regression; Tarlow, 2017)
#   #Based on speed of C++, calculates all slopes, not random with replacement

#   actual_ts <-
#     observed_data %>%
#     group_by(Phase) %>%
#     nest() %>%
#     mutate(
#       theil_sen = map(data, function(df) {
#         theil_sen_cpp(df$time_recentered, df$Behavior)
#       })
#     ) %>%
#     unnest_wider(theil_sen) %>%
#     select(-data) %>%
#     rename("intercept_point" = "intercept", "slope_point" = "slope")

#   # Calculate Parameters ----

#   # Resample a set of n coordinates from (Tt, Yt) with replacement
#   # (see Step 2: Theil-Sen Standard Errors; Tarlow, 2017)

#   observed_data <-
#     observed_data %>%
#     group_by(Phase)

#   runs <- 10000

#   monte_data <-
#     observed_data %>%
#     group_by(Phase) %>%
#     nest() %>%
#     mutate(n = map_int(data, ~ NROW(.)))

#   #Tested with seed of 33812537
#   # Timestamp:2026 - 04 - 02 17:56:53UTC
#   #Set to user defined value for app

#   set.seed(user_seed)

#   #Note, naming scheme gets wonky so things can be pivoted and joined
#   #more easily below.

#   #Create samples of data
#   monte_data <-
#     monte_data %>%
#     mutate(
#       simulation = map2(
#         data,
#         n,
#         ~ slice_sample(.x, n = .y * runs, replace = TRUE)
#       )
#     ) %>%
#     select(-data) %>% #removed for simplicity
#     unnest(simulation) %>%
#     mutate(run = ceiling(row_number() / n)) %>%
#     group_by(Phase, run) %>%
#     nest()

#   #Run Theil-Sen on all of the sampled data.
#   #N based on Tarlow
#   monte_data <-
#     monte_data %>%
#     mutate(
#       theil_sen = map(
#         data,
#         function(df) theil_sen_cpp(df$time_recentered, df$Behavior)
#       )
#     ) %>%
#     unnest_wider(theil_sen)

#   error_variance <-
#     monte_data %>%
#     rename("intercept_point" = "intercept", "slope_point" = "slope") %>%
#     group_by(Phase) %>%
#     summarize(slope_sd = sd(slope_point), intercept_sd = sd(intercept_point))

#   # Calculate Error Variance ----

#   # Extract error residuals from the observed data by phase
#   residuals_results <-
#     observed_data %>%
#     left_join(actual_ts, by = "Phase") %>%
#     group_by(Phase) %>%
#     nest(data = -c(Phase, intercept_point, slope_point)) %>%
#     mutate(
#       residuals = map(
#         data,
#         ~ calculate_residuals(
#           .x$Behavior,
#           intercept_point,
#           slope_point,
#           .x$time_recentered
#         )
#       )
#     )

#   # Calculate standard deviation of error residuals by phase
#   residuals_results <-
#     residuals_results %>%
#     mutate(
#       residuals_sd = map_dbl(residuals, ~ sd(.)),
#       residuals_n = map_dbl(residuals, ~ NROW(.))
#     ) %>%
#     # ungroup() %>%
#     mutate(
#       residuals_sem = residuals_sd /
#         sqrt((sum(residuals_n) - 1) * 2)
#     ) # Revisit

#   # Estimate Autocorrelation ----

#   #Piping is too long, but no need to change
#   autocorrelation_results <-
#     residuals_results %>%
#     select(-ends_with("point")) %>%
#     unnest(c(data, residuals)) %>%
#     mutate(residuals = (residuals / residuals_sd)) %>%
#     select(-Behavior) %>%
#     ungroup() %>%
#     mutate(residuals = residuals - mean(residuals)) %>%
#     mutate(
#       cross_prod = residuals * lead(residuals),
#       sum_sq = residuals^2 #Added lag to delete last residual so n is the same
#     ) %>%
#     summarize(
#       cross_prod = sum(cross_prod, na.rm = TRUE),
#       sum_sq = sum(sum_sq, na.rm = TRUE),
#       N = n(),
#       correction = 4 / N
#     ) %>%
#     mutate(
#       autocor_point = cross_prod / sum_sq + correction
#     ) %>%
#     # 4 was used because it is number of estimated parameters in the model
#     # (see Tarlow, 2017)
#     # Calculate Autocorrelation Standard Error ----
#     # (see Step 6: # Autocorrelation Standard Error; Tarlow, 2017)
#     mutate(autocor_se = sqrt(((N - 2)^2) / ((N^2) * (N - 1))))

#   # Compile Stage 1: Parameter Estimation Results ----

#   stage_1_results <-
#     actual_ts %>%
#     pivot_longer(
#       cols = -Phase,
#       names_to = "variable",
#       values_to = "value"
#     ) %>%
#     bind_rows(
#       error_variance %>%
#         pivot_longer(
#           cols = -Phase,
#           names_to = "variable",
#           values_to = "value"
#         )
#     ) %>%
#     bind_rows(
#       autocorrelation_results %>%
#         mutate(Phase = "autocor") %>%
#         pivot_longer(
#           cols = -Phase,
#           names_to = "variable",
#           values_to = "value"
#         )
#     ) %>%
#     bind_rows(
#       residuals_results %>%
#         select(c(Phase, residuals_sd, residuals_sem)) %>%
#         pivot_longer(
#           cols = -Phase,
#           names_to = "variable",
#           values_to = "value"
#         )
#     )

#   #Stage 2: Time-Series Simulation -----

#   # For testing function below
#   params <- stage_1_results
#   data <- observed_data

#   rm(stage_1_results, observed_data)

#   #Clean up param names and and group for simulations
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
#       data = recode(data, "se" = "sd", "sem" = "sd", .default = data),
#       list_name = paste0(variable, "_", data),
#       Phase = ifelse(Phase == "autocor", "A", Phase)
#     ) %>%
#     select(-c(variable, data)) %>%
#     group_by(Phase) %>%
#     arrange(Phase)

#   params <-
#     params %>%
#     group_split() %>%
#     setNames(unique(sort(params$Phase))) %>%
#     #Take list, select list name and value, deframe, chunk into lists
#     map(~ .x %>% select(list_name, value) %>% deframe() %>% as.list())

#   n_condition <-
#     data %>%
#     group_by(Phase) %>%
#     tally()

#   n_a <- n_condition %>%
#     filter(Phase == "A") %>%
#     pull(n)

#   n_b <- n_condition %>%
#     filter(Phase == "B") %>%
#     pull(n)

#   rm(n_condition)

#   ts_MC_output <-
#     ts_MC(n_a = n_a, n_b = n_b, params[["A"]], params[["B"]], total_runs = 1e5)

#   ts_MC_output <- as_tibble(ts_MC_output)

#   unstan_effect <-
#     mean(ts_MC_output$MC_mean_b) - mean(ts_MC_output$MC_mean_a)

#   s_within_text <-
#     sqrt(
#       (((n_a - 1) *
#         var(ts_MC_output$MC_mean_a)) +
#         ((n_b - 1) * var(ts_MC_output$MC_mean_b))) /
#         (n_a + n_b - 2)
#     )

#   s_within_app <-
#     sqrt(
#       (((n_a - 1) *
#         var(ts_MC_output$MC_mean_a_app)) +
#         ((n_b - 1) * var(ts_MC_output$MC_mean_b))) /
#         (n_a + n_b - 2)
#     )

#   stan_effect_text <- unstan_effect / s_within_text

#   stan_effect_app <- unstan_effect / s_within_app

#   #Output----
#   output <- list()

#   output$stan_effect_text <- stan_effect_text
#   output$stan_effect_app <- stan_effect_app
#   output$unstan_effect <- unstan_effect
#   output$params <- params

#   output$n_a = n_a
#   output$n_b = n_b

#   return(output)
# }

# #Plot of results----
# #
# # observed_data <- tibble(
# #   Behavior = c(5, 8, 5, 4, 6, 3, 4, 9, 1, 0, 2, 0, 0),
# #   Phase = c(rep("A", times = 8), rep("B", times = 5))
# # )
# #
# # sourceCpp("./scripts/theil_sen.cpp", cacheDir = "cache")
# # sourceCpp("./scripts/timesers_MC.cpp", cacheDir = "cache")
# #
# # sim_result <- ITTSIM(observed_data, 1)
# #
# # dx = -1.1
# #
# # calc_app_k <-
# #   fail_safe_k(kb = sim_result$n_b, do = sim_result$stan_effect_app, dx)

# fail_safe_plot <- function(observed_data, dx, sim_result) {
#   calc_app_k <-
#     fail_safe_k(kb = sim_result$n_b, do = sim_result$stan_effect_app, dx)

#   plot_data <- observed_data %>%
#     ungroup() %>%
#     mutate(Session = row_number()) %>%
#     group_by(Phase) %>%
#     mutate(
#       # Map the intercept, slope, and slope_sd
#       a = ifelse(
#         Phase == "A",
#         sim_result$params$A$intercept_point,
#         sim_result$params$B$intercept_point
#       ),
#       b = ifelse(
#         Phase == "A",
#         sim_result$params$A$slope_point,
#         sim_result$params$B$slope_point
#       ),
#       b_sd = ifelse(
#         Phase == "A",
#         sim_result$params$A$slope_sd,
#         sim_result$params$B$slope_sd
#       ),

#       # Error plot flared out too much, should be residuals for modeling.
#       res_sem = ifelse(
#         Phase == "A",
#         sim_result$params$A$residuals_sd,
#         sim_result$params$B$residuals_sd
#       ),

#       time_recentered = row_number(),
#       y_hat = a + b * time_recentered,

#       #Find middle of phase
#       time_centered = time_recentered - median(time_recentered),

#       # This prevents the T=0 problem and maps data better
#       se_fit = sqrt(res_sem^2 + (time_centered * b_sd)^2),

#       # 95% Confidence Bounds (1.96)
#       y_min = y_hat - (1.96 * se_fit),
#       y_max = y_hat + (1.96 * se_fit)
#     )

#   plot_data <-
#     plot_data %>%
#     bind_rows(
#       tibble(
#         Session = seq(
#           plot_data %>% NROW() + 1,
#           plot_data %>% NROW() + ceiling(calc_app_k)
#         ),
#         Phase = "Fail-Safe",
#         y_hat = sim_result$params$A$intercept_point +
#           (sim_result$params$A$slope_point *
#             seq(
#               sim_result$n_a + sim_result$n_b + 1,
#               sim_result$n_a + sim_result$n_b + ceiling(calc_app_k)
#             ))
#       )
#     )
#   #Recalc for smooth ribbon
#   smooth_ribbon_data <- plot_data %>%
#     group_by(Phase) %>%
#     summarize(
#       min_session = min(Session),
#       max_session = max(Session),
#       a = first(a),
#       b = first(b),
#       b_sd = first(b_sd),
#       res_sem = first(res_sem),
#       median_time = median(time_recentered),
#       .groups = "drop"
#     ) %>%
#     group_by(Phase) %>%
#     reframe(
#       Session = seq(min_session, max_session, length.out = 100),
#       time_recentered = seq(1, max_session - min_session + 1, length.out = 100),
#       time_centered = time_recentered - median_time,
#       y_hat = a + b * time_recentered,
#       se_fit = sqrt(res_sem^2 + (time_centered * b_sd)^2),
#       y_min = y_hat - (1.96 * se_fit),
#       y_max = y_hat + (1.96 * se_fit)
#     )

#   ggplot(plot_data) +
#     geom_ribbon(
#       data = smooth_ribbon_data,
#       aes(x = Session, ymin = y_min, ymax = y_max, group = Phase),
#       fill = "lightgray",
#       show.legend = FALSE,
#       na.rm = TRUE
#     ) +
#     geom_point(
#       aes(x = Session, y = Behavior, group = Phase),
#       size = 2,
#       na.rm = TRUE
#     ) +
#     geom_line(
#       aes(x = Session, y = Behavior, group = Phase),
#       linewidth = 1.15,
#       na.rm = TRUE
#     ) +
#     theme_classic() +
#     geom_vline(xintercept = sim_result$n_a + 0.5, linetype = "dashed") +
#     # geom_point(
#     #   aes(x = Session, y = y_hat, group = Phase, shape = Phase),
#     #   size = 2,
#     #   na.rm = TRUE
#     # ) +
#     geom_line(
#       aes(x = Session, y = y_hat, group = Phase),
#       na.rm = TRUE,
#       linetype = "twodash",
#       linewidth = 0.85
#     ) +
#     # scale_shape_manual(
#     #   values = c(
#     #     "A" = 0, # Solid circle
#     #     "B" = 6#, # Solid triangle (visually distinguishes the B phase predictions)
#     #     # "Fail-Safe" = 0 # Solid circle (forces the visual link back to Phase A)
#     #   )
#     # ) +
#     theme(legend.position = "bottom")
#     # guides(shape = guide_legend(title = "Model Predicted"))
# }

# # test_dat <-
# #   tibble(
# #     Behavior = c(5, 8, 5, 4, 6, 3, 4, 9, 1, 0, 2, 0, 0),
# #     Phase = c(rep("A", times = 8), rep("B", times = 5))
# #   )
# #
# # fail_safe_plot(
# #   test_dat,
# #   -1.1,
# #   ITTSIM(test_dat, 1)
# # )

# #PND----
# #
# # dx = -1.1
# #
# # observed_data <- tibble(
# #   Behavior = c(5, 8, 5, 4, 6, 3, 4, 9, 1, 0, 2, 0, 0),
# #   Phase = c(rep("A", times = 8), rep("B", times = 5))
# # )
# #
# # existing_output <- ITTSIM(observed_data, 1)
# #
# # fs_k <- fail_safe_k(kb = existing_output$n_b,
# #                     do = existing_output$stan_effect_app,
# #                     -1.1)

# prob_fsk <- function(observed_data,
#                      existing_output,
#                      fs_k,
#                      dx = -1.1) {
#   cond_bounds <-
#     observed_data %>%
#     group_by(Phase) %>%
#     summarize(min_behavior = min(Behavior),
#               max_behavior = max(Behavior))

#   bound = ifelse(dx <= 0, cond_bounds[[1, 2]], cond_bounds[[1, 3]])

#   observed_data <-
#     observed_data %>%
#     mutate(bound_relation = case_when(Behavior < bound ~ -1, Behavior == bound ~ 0, Behavior > bound ~ 1))

#   non_overlap <-
#     observed_data %>%
#     filter((dx <= 0 & bound_relation < 0) |
#              (dx > 0 & bound_relation > 0)) %>%
#     tally() %>%
#     pull(n)

#   overlap <- existing_output$n_b - non_overlap

#   p_k_fs <- overlap / (existing_output$n_b + fs_k)

#   return(p_k_fs)
# }
# #
# #
# # rm(observed_data,existing_output,fs_k,dx)
# #
# # observed_data2 = tibble(
# #   Behavior = c(5, 8, 5, 4, 6, 3, 4, 9, 1, 0, 2, 0, 0),
# #   Phase = c(rep("A", times = 8), rep("B", times = 5))
# # )
# #
# # ITTSIM(observed_data2,1)
# #
# # prob_fsk(
# #   observed_data = observed_data2,
# #   existing_output = ITTSIM(observed_data2, 1),
# #   fs_k = 3.5,
# #   dx = -1.1)
# # )
# # # For testing
# # out_test <-
# #   ITTSIM(
# #   tibble(
# #     Behavior = c(5, 8, 5, 4, 6, 3, 4, 9, 1, 0, 2, 0, 0),
# #     Phase = c(rep("A", times = 8), rep("B", times = 5))
# #   ),
# #   123456
# # )
# #
# # out_test
# #
# # calculated_failsafe <-
# #   fail_safe_k(n_b, do = stan_effect_app)

# # # For testing
# # out_test <-
# #   ITTSIM(
# #   tibble(
# #     Behavior = c(15, 18, 15, 14, 16, 13, 14, 19, 1, 0, 2, 0, 0),
# #     Phase = c(rep("A", times = 8), rep("B", times = 5))
# #   ),
# #   123456
# # )
# #
# # out_test$stan_effect_app
# #
# # calculated_failsafe <-
# #   fail_safe_k(n_b, do = stan_effect_app)
