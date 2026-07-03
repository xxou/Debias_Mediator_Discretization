# *************************************************************
#     Check equal-frequency binning for mediator discretization
# *************************************************************

source("simulation/simu2_adv_data_dist/DGP/2_DGP_strongA_nonlinearM.R")
source("simulation/simu2_adv_data_dist/estimate/functions.R")

library(future)
library(furrr)
library(tidyr)
library(purrr)
library(gt)

# **************************************************
# 1. simulation to check equal frequency bins  ----
# **************************************************
# Example for K = 2 and K = 3
# ..................................................
# 1.1 simulation function

# seed = 1; n = 500; K = 3
check_equal_freq <- function(seed, n, K){
  
  set.seed(seed)
  
  # Simulate data
  data <- simulate_data2(n = n)
  
  M_breaks = discretize(data, K = K, equal = "freq", inf = F)
  
  bin_width = rep(NA, K)
  for ( k in 1:K) {
    bin_width[k] = M_breaks[k+1] - M_breaks[k]
  }
  
  prop_in_bins = 1/K
  
  out <- list(breaks_points = data.frame(seed, n, K, M_breaks = unname(M_breaks), points = c(0:K)*prop_in_bins), 
              bin_widths = data.frame(seed, n, K, bin_width, bins = 1:K)
              )
  
  
  
  return(out)
}


# ......................................
# 1.2 run simulation

#  Set parallel cores       
plan(multisession, workers = parallel::detectCores() - 1)

simu_cases <- expand_grid(seed = 1:1000,
                          n = c(500, 5000, 50000),
                          K = c(2, 3, 5, 10))


equal_freq_list <- future_pmap(
  simu_cases,
  ~ check_equal_freq(seed = ..1, n = ..2, K = ..3),
  .options = furrr_options(seed = TRUE),
  .progress = TRUE
)


breaks_points_results = map_dfr(equal_freq_list, "breaks_points")
bin_widths_results = map_dfr(equal_freq_list, "bin_widths")



save(breaks_points_results, bin_widths_results,
     file = "simulation/simu2_adv_data_dist/output/check/check_equal_freq_results.Rdata")


# *********************************************
# 2. summarize simulation results          ----
# *********************************************

load("simulation/simu2_adv_data_dist/output/check/check_equal_freq_results.Rdata")

breaks_points_summary <- breaks_points_results |>
  group_by(n, K, points) |>
  summarise(
    mean_points = mean(M_breaks),
    sd_points = sd(M_breaks),
    .groups = "drop"
  )
## Check cut points --------------
make_breaks_points_table <- function(K_input, data = breaks_points_summary, digits = 3) {
  
  fmt_mean_sd <- function(mean, sd) {
    sprintf(
      paste0("%.", digits, "f \u00B1 %.", digits, "f"),
      mean, sd
    )
  }
  
  tmp <- data |>
    filter(K == K_input) |>
    arrange(n, points) |>
    mutate(
      point_lab = scales::percent(points, accuracy = 0.1),
      mean_sd = fmt_mean_sd(mean_points, sd_points)
    ) |>
    select(n, point_lab, mean_sd) |>
    pivot_wider(
      id_cols = n,
      names_from = point_lab,
      values_from = mean_sd
    ) |>
    arrange(n)
  
  tmp |>
    gt(rowname_col = "n") |>
    tab_header(
      title = paste0("Break Points for K = ", K_input)
    ) |>
    tab_stubhead(label = "n") |>
    fmt_integer(
      columns = stub(),
      use_seps = TRUE
    )
}


make_breaks_points_table(2, digits = 2)
make_breaks_points_table(3, digits = 2)
make_breaks_points_table(5, digits = 2)
make_breaks_points_table(10, digits = 2)


## Check bin widths ---------
make_bin_width_table <- function(K_input, data = bin_widths_results, digits = 3) {
  
  tmp <- data |>
    filter(K == K_input) |>
    group_by(n, K, bins) |>
    summarise(
      mean_bin_width = mean(bin_width),
      .groups = "drop"
    ) |>
    arrange(n, bins) |>
    mutate(
      bin_lab = paste0("Bin ", bins)
    ) |>
    select(n, bin_lab, mean_bin_width) |>
    pivot_wider(
      id_cols = n,
      names_from = bin_lab,
      values_from = mean_bin_width
    ) |>
    arrange(n)
  
  tmp |>
    gt(rowname_col = "n") |>
    tab_header(
      title = paste0("Mean Bin Widths for K = ", K_input)
    ) |>
    tab_stubhead(label = "n") |>
    fmt_integer(
      columns = stub(),
      use_seps = TRUE
    ) |>
    fmt_number(
      columns = everything(),
      decimals = digits
    )
}


make_bin_width_table(2)
make_bin_width_table(3)
make_bin_width_table(5)
make_bin_width_table(10)

