# ******************************************************
#          HPC: run job                    -------------
# ******************************************************
# Simulation under misspecification 
# GLM
# For predefined fixed-width discretization 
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
# seed = 1; n = 5000; K = 4
equal = "custom"
cutoffs = make_cutoffs(K)
n = 5000

set.seed(seed)
simulate_data = simulate_data2(n = n)



# Estimation
T_modeling = correct_modeling(simulate_data, K, equal = equal, points = cutoffs, one_step = F)

est_theta_h <- theta_h_est(T_modeling, method = "plug_in")
est_tilde_theta_h <- tilde_theta_h_est(T_modeling, method = "plug_in")

est = rbind(est_theta_h, est_tilde_theta_h)

# Bootstrap
est_boot <- map_dfr(1:1000, function(b) {
  
  boots_data <- simulate_data[sample(n, n, replace = TRUE), ][order(index)] 
  
  boots_T_modeling <- correct_modeling(boots_data, K, equal = equal, points = cutoffs, one_step = F)
  
  boots_est_theta_h <- theta_h_est(boots_T_modeling, method = "plug_in")
  boots_est_tilde_theta_h <- tilde_theta_h_est(boots_T_modeling, method = "plug_in")
  
  re <- bind_rows(boots_est_theta_h,
                  boots_est_tilde_theta_h)
  
  
  re$boot <- b
  return(re)
})


est_boot_summary <- est_boot |>
  group_by(estimator) |>
  summarise(
    boot_var = var(est),
    CI_low = quantile(est, 0.025), 
    CI_up = quantile(est, 0.975)
  )


out = est |> full_join(est_boot_summary, join_by(estimator)) |>  
  mutate(equal = equal, seed = seed, n = n, K = K)
save(out, file = paste0(here::here("simulation/simu2_adv_data_dist/output/hpc_data/simu_fixed_width/boot_est_fixed_width_"),
                        seed, "_n",  n, "_K", K, ".Rdata") )
