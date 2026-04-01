library(tidyverse)
library(mblm)

# Define Fail Safe k Function ----

fail_safe_k <- function(kb, do, dc = -1.10) {
  kFS <- (kb * (do - dc)) / dc
  return(kFS)
}

# Create Tibble ----

observed_data <- tibble(
  scores = c(5,8,5,4,6,3,4,9, 1,0,2,0,0),
  phase = c(rep("A",times = 8), rep("B", times = 5))
)

# Create Time Variable ----

# Create re-centred time variable for A and B phase data (see Step 1: Theil-Sen Regression; Tarlow, 2017)
observed_data <-
  observed_data %>%
  group_by(phase) %>%
  mutate(time_recentred = row_number())

# nA <-observed_data %>%
#   filter(phase == "A") %>%
#   NROW()
# 
# observed_data <- observed_data %>%
#   mutate(time_recentred = ifelse(phase == "B", time - nA, time))

# Stage 1: Parameter Estimation ----

# Define Theil-Sen Function for Slope and Intercept ----

calculated_data <-
observed_data %>%
     filter(phase == "A")

# Define Theil-Sen slope using mblm and intercept using Wilcox (2001) (see Step 1: Theil-Sen Regression; Tarlow, 2017)
theil_sen <- function(calculated_data) {
  
  score_sd <- calculated_data %>%
    pull(scores) %>%
    sd()
  
  if(score_sd == 0){
    b = 0
    a = calculated_data %>%
      pluck("scores", 1)
  }
  else{
  
   theil_sen_model <- 
    mblm(scores ~ time_recentred, data = calculated_data, repeated = FALSE)
  b <- as.numeric(coef(theil_sen_model)[2])
  
  a <- median(calculated_data$scores) - b * median(calculated_data$time_recentred)
  }
  
  return(c(Intercept = a, Slope = b))
}

# theil_sen(observed_data %>%
#             filter(phase == "A") )


# Estimate by Phase ----

# calculated_data <- observed_data %>%
#   group_split(phase) %>%
#   map_dfr(~{
#     stats <- theil_sen(.x)
#     
#     tibble(
#       phase = unique(.x$Phase), 
#       Intercept = stats["Intercept"], 
#       Slope = stats["Slope"]
#     )
#   })

# Estimate Theil-Sen slope and intercept coefficients for A and B phase data 
# (see Step 1: Theil-Sen Regression; Tarlow, 2017)

actual_ts <- observed_data %>%
  group_by(phase) %>%
  nest() %>%
  mutate(theil_sen =
           map(data, 
               ~ theil_sen(.))) %>%
  unnest_wider(theil_sen) %>%
  select(-data)

# Calculate Standard Error ----

# Resample a set of n coordinates from (Tt, Yt) with replacement 
# (see Step 2: Theil-Sen Standard Errors; Tarlow, 2017)

observed_data <- observed_data %>%
  group_by(phase)

runs <- 10000

monte_data <- observed_data %>%
  group_by(phase) %>%
  nest() %>%
  mutate(n = map_int(data, ~ NROW(.)))

set.seed(1)

monte_data <- monte_data %>%
  mutate(simulation = map2(data, n,
                           ~ slice_sample(.x, n = .y * runs, replace = TRUE))) %>%
  select(-data) %>%
  unnest(simulation) %>%
  mutate(run = ceiling(row_number()/n)) %>%
  group_by(phase, run) %>%
  nest() 
  
# monte_data %>%
#   filter(phase == "B", run == 1473) %>%
#   unnest(data)

monte_data <- monte_data %>%
  mutate(theil_sen =
           map(data, 
               ~ theil_sen(.))) %>%
  unnest_wider(theil_sen)

error_variance <-
monte_data %>%
  group_by(phase) %>%
  summarize(sd_slope = sd(Slope),
            sd_intercept = sd(Intercept))

# Calculate Error Variance ----

# Extract error residuals from the observed data using the regression equation 
# (see Step 3: Error Variance; Tarlow, 2017)

# Define function
calculate_error_residuals <- function(Yt, a, b, Tt) {
  error_residuals <- Yt - (a + (b * Tt))
  return(error_residuals)
}

# Extract error residuals from the observed data by phase
error_residuals_results <-
  observed_data %>%
  left_join(actual_ts, by = "phase") %>% 
  group_by(phase) %>%
  nest(data = -c(phase, Intercept, Slope)) %>%
  mutate(
    error_residuals = map(data,
                            ~ calculate_error_residuals(.x$scores, 
                                                        Intercept, 
                                                        Slope, 
                                                        .x$time_recentred))
                            ) 
  
# Calculate standard deviation of error residuals by phase

error_residuals_results <-
  error_residuals_results %>%
  mutate(
    sd_error_residuals = map_dbl(error_residuals, ~ sd(.)),
    N = map_dbl(error_residuals,
            ~ NROW(.))
  ) %>%
    # ungroup() %>%
  mutate(
    sem_error_residuals = sd_error_residuals / sqrt((sum(N) - 1) * 2)) # Revisit

# Estimate Autocorrelation ----

autocorrelation_results <- 
  error_residuals_results %>%
  select(-Intercept, -Slope) %>%
  unnest(c(data, error_residuals)) %>%
  mutate(error_residuals = (error_residuals / sd(error_residuals))) %>%
  select(-scores) %>%
  ungroup() %>%
  mutate(
    a_cov = error_residuals * lag(error_residuals),
    a_var = error_residuals^2) %>%
  summarize(a_cov = sum(a_cov, na.rm = TRUE),
            a_var = sum(a_var),
            N = n()) %>%
  mutate(r = (a_cov / a_var) + (4 / N)) %>% # 4 was used because it is number of 
                                              # estimated parameters in the model 
                                              # (see Tarlow, 2017)
  # Calculate Autocorrelation Standard Error ----
  # (see Step 6: # Autocorrelation Standard Error; Tarlow, 2017)
  mutate(se_r = r / sqrt( ((N - 2)^2) / ((N^2) * (N - 1)) )
  )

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
      mutate(phase = "autocorrelation") %>%
      pivot_longer(
        cols = -phase,
        names_to = "variable",
        values_to = "value"
      )
  ) %>%
  bind_rows(
error_residuals_results %>%
  select(c(phase, sd_error_residuals, sem_error_residuals)) %>%
  pivot_longer(
    cols = -phase,
    names_to = "variable",
    values_to = "value"
  ))

# Stage 2: Time-Series Simulation ----

stage_1_results %>%
  separate_wider_delim(cols = variable, delim = "_", too_few = "align_start", names = c("variable", "sd"), too_many = "drop")


