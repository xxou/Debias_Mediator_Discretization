# ******************************************************
#     Check equal-width binning for mediator discretization
# ******************************************************

source("simulation/simu2_adv_data_dist/DGP/2_DGP_strongA_nonlinearM.R")
source("simulation/simu2_adv_data_dist/estimate/functions.R")

library(future)
library(furrr)
library(gt)

# *********************************************
# 1. simulation to check equal width bins  ----
# *********************************************

# ......................................
# 1.1 simulation function

# seed = 1; n = 500
check_equal_width <- function(seed, n){
  
  set.seed(seed)
  
  # Simulate data
  data <- simulate_data2(n = n)
  
  min_M = min(data$M)
  max_M = max(data$M)
  range_M = max_M - min_M
  
  out <- map_dfr(2:20, ~{
    
    K = .x
    M_breaks = discretize(data, K = K, equal = "width", inf = F)
    bin_width = M_breaks[2] - M_breaks[1]
    
    bin_counts = table(cut(data$M,
                           breaks = M_breaks,
                           include.lowest = T))
    prop_in_bins = as.numeric(bin_counts) / n
    
    data.frame(seed = seed, n = n, K = K,
               min_M = min_M,
               max_M = max_M,
               range_M = range_M,
               bin_width = bin_width,
               max_prop_in_bins = max(prop_in_bins),
               min_prop_in_bins = min(prop_in_bins))
  })
  
  
  return(out)
}


# ......................................
# 1.2 run simulation

#  Set parallel cores       
plan(multisession, workers = parallel::detectCores() - 1)

simu_cases <- expand_grid(seed = 1:1000,
                          n = c(500, 1000, 2000, 5000, 50000))

equal_width_results <- future_pmap_dfr(
  simu_cases,
  ~ check_equal_width(seed = ..1, n = ..2),
  .options = furrr_options(seed = T),
  .progress = T
)


save(equal_width_results,
     file = "simulation/simu2_adv_data_dist/output/check/check_equal_width_results.Rdata")


# *********************************************
# 2. summarize simulation results          ----
# *********************************************

load("simulation/simu2_adv_data_dist/output/check/check_equal_width_results.Rdata")

equal_width_results |>
  group_by(n) |>
  summarise(
    min_max = min(max_M, na.rm = TRUE),
    max_min = max(min_M, na.rm = TRUE),
  )


equal_width_summary <- equal_width_results |>
  group_by(n, K) |>
  summarise(
    mean_range = mean(range_M, na.rm = TRUE),
    sd_range   = sd(range_M, na.rm = TRUE),
    
    mean_width = mean(bin_width, na.rm = TRUE),
    sd_width   = sd(bin_width, na.rm = TRUE),
    
    mean_max_prop_in_bins = mean(max_prop_in_bins, na.rm = TRUE),
    sd_max_prop_in_bins   = sd(max_prop_in_bins, na.rm = TRUE),
    
    mean_min_prop_in_bins = mean(min_prop_in_bins, na.rm = TRUE),
    sd_min_prop_in_bins   = sd(min_prop_in_bins, na.rm = TRUE),
    
    .groups = "drop"
  )

# Show summary table
make_equal_width_summary_gt <- function(data = equal_width_summary,
                                        show_sd = TRUE,
                                        digits = 2,
                                        K_keep = c(2, 3, 5, 8, 10, 12, 15, 18, 20),
                                        n_keep = c(500, 5000, 50000)) {
  
  fmt_mean_sd <- function(mean, sd) {
    sprintf(
      paste0("%.", digits, "f \u00B1 %.", digits, "f"),
      mean, sd
    )
  }
  
  if (show_sd) {
    
    table_dt <- data |>
      filter(K %in% K_keep, n %in% n_keep) |>
      transmute(
        n, K,
        mean_range = fmt_mean_sd(mean_range, sd_range),
        mean_width = fmt_mean_sd(mean_width, sd_width),
        mean_max_prop_in_bins = fmt_mean_sd(mean_max_prop_in_bins, sd_max_prop_in_bins),
        mean_min_prop_in_bins = fmt_mean_sd(mean_min_prop_in_bins, sd_min_prop_in_bins)
      )
    
  } else {
    
    table_dt <- data |>
      filter(K %in% K_keep, n %in% n_keep) |>
      select(
        n, K,
        mean_range,
        mean_width,
        mean_max_prop_in_bins,
        mean_min_prop_in_bins
      )
  }
  
  gt_dt <- table_dt |>
    pivot_longer(
      cols = -c(n, K),
      names_to = "item",
      values_to = "value"
    ) |>
    mutate(
      item = factor(
        item,
        levels = c(
          "mean_range",
          "mean_width",
          "mean_max_prop_in_bins",
          "mean_min_prop_in_bins"
        ),
        labels = c(
          "Range",
          "Bin width",
          "Max prop. in bins",
          "Min prop. in bins"
        )
      )
    ) |>
    pivot_wider(
      names_from = K,
      values_from = value,
      names_prefix = "K = "
    ) |>
    arrange(item, n) |>
    gt(
      rowname_col = "n",
      groupname_col = "item"
    ) |>
    tab_stubhead(label = "n") |>
    fmt_integer(
      columns = stub(),
      use_seps = TRUE
    )
  
  if (!show_sd) {
    gt_dt <- gt_dt |>
      fmt_number(
        columns = starts_with("K = "),
        decimals = digits
      )
  }
  
  return(gt_dt)
}

make_equal_width_summary_gt(show_sd = TRUE, digits = 3)



