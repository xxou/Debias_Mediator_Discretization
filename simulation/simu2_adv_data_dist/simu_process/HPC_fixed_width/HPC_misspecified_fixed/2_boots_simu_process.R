# ******************************************************
#          HPC: run job                    -------------
# ******************************************************
# Simulation under misspecification 
# GLM
# For predefined fixed-width discretization 
# n = 5000, equal = "custom"
# ******************************************************


args = commandArgs(trailingOnly=T)
seed      = as.numeric(args[1])
K         = as.numeric(args[2])


source(here::here("simulation/simu2_adv_data_dist/DGP/2_DGP_strongA_nonlinearM.R"))
source(here::here("simulation/simu2_adv_data_dist/simu_process/HPC_fixed_width/define_fixed_points.R"))
source(here::here("simulation/simu2_adv_data_dist/estimate/functions.R"))
source(here::here("simulation/simu2_adv_data_dist/estimate/estimator.R"))
source(here::here("simulation/simu2_adv_data_dist/estimate/modeling.R"))

library(purrr)

# Simulate data
# seed = 1; K = 4
equal = "custom"
cutoffs = make_cutoffs(K)
n = 5000

set.seed(seed)
simulate_data = simulate_data2(n = n)



# Estimation
T_modeling = correct_modeling(simulate_data, K, equal = equal, points = cutoffs)
F_modeling = false_modeling(simulate_data, K, equal = equal, points = cutoffs)

est_all_theta_h <- mis_est_all(T_modeling, F_modeling, estimator = "theta_h", onestepFrom = "NA")
est_all_tilde_theta_h_From_theta_h <- mis_est_all(T_modeling, F_modeling, estimator = "tilde_theta_h", onestepFrom = "theta_h")
est_all_tilde_theta_h_From_theta <- mis_est_all(T_modeling, F_modeling, estimator = "tilde_theta_h", onestepFrom = "theta")


est = rbind(est_all_theta_h, est_all_tilde_theta_h_From_theta_h, est_all_tilde_theta_h_From_theta)

# Bootstrap
est_boot <- map_dfr(1:1000, function(b) {
  
  boots_data <- simulate_data[sample(n, n, replace = TRUE), ][order(index)] 
  
  boots_T_modeling <- correct_modeling(boots_data, K, equal = equal, points = cutoffs)
  boots_F_modeling <- false_modeling(boots_data, K, equal = equal, points = cutoffs)
  
  boots_est_all_theta_h <- mis_est_all(boots_T_modeling, boots_F_modeling, estimator = "theta_h", onestepFrom = "NA")
  boots_est_all_tilde_theta_h_From_theta_h <- mis_est_all(boots_T_modeling, boots_F_modeling, estimator = "tilde_theta_h", onestepFrom = "theta_h")
  boots_est_all_tilde_theta_h_From_theta <- mis_est_all(boots_T_modeling, boots_F_modeling, estimator = "tilde_theta_h", onestepFrom = "theta")
  
  re <- bind_rows(boots_est_all_theta_h,
                  boots_est_all_tilde_theta_h_From_theta_h,
                  boots_est_all_tilde_theta_h_From_theta)
  
  
  re$boot <- b
  return(re)
})


est_boot_summary <- est_boot |>
  group_by(estimator, onestepFrom, condition, method) |>
  summarise(
    boot_var = var(est),
    CI_low = quantile(est, 0.025), 
    CI_up = quantile(est, 0.975)
  )


out = est |> full_join(est_boot_summary, join_by(estimator, onestepFrom, condition, method)) |>  
  mutate(equal = equal, seed = seed, n = n, K = K)

out_dir <- here::here("simulation/simu2_adv_data_dist/output/hpc_data/simu_misspecification_fixed_width")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

save(out, file = paste0(out_dir, "/boot_mis_fixed_width_",
                        seed, "_n",  n, "_K", K, ".Rdata") )


