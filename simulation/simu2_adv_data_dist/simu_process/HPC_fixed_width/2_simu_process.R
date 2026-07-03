# ******************************************************
#          HPC: run job                    -------------
# ******************************************************
# For predefined fixed-width discretization 
# Compares the performance of the two estimators under correct specification 
# - When sample size increases.
# - When K increases


args = commandArgs(trailingOnly=T)
seed      = as.numeric(args[1])
n         = as.numeric(args[2])


source(here::here("simulation/simu2_adv_data_dist/DGP/2_DGP_strongA_nonlinearM.R"))
source(here::here("simulation/simu2_adv_data_dist/simu_process/HPC_fixed_width/define_fixed_points.R"))
source(here::here("simulation/simu2_adv_data_dist/estimate/functions.R"))
source(here::here("simulation/simu2_adv_data_dist/estimate/estimator.R"))
source(here::here("simulation/simu2_adv_data_dist/estimate/modeling.R"))

library(purrr)


# seed = 1; n = 500; equal = "custom"
# Simulate data
# The simulated data should include an index
set.seed(seed)
simulate_data = simulate_data2(n = n)


# *****************************
# simulation scenario
equal = "custom"
K = c(2:10, 20, 30, 40, 50)

est = map_dfr(K, function(k){
  
  cutoffs = make_cutoffs(k)
  T_modeling = correct_modeling(simulate_data, K = k, equal = equal, points = cutoffs, one_step = FALSE)
  
  est_theta_h <- theta_h_est(T_modeling, method = "plug_in")
  est_tilde_theta_h <- tilde_theta_h_est(T_modeling, method = "plug_in")
  
  re <- rbind(est_theta_h, est_tilde_theta_h)
  re$K = k
  
  return(re)
}) 


out = est |> mutate(equal = equal, seed = seed, n = n)
save(out,file = paste0(here::here("simulation/simu2_adv_data_dist/output/hpc_data/simu_fixed_width/est_fixed_width_"),
                       seed, "_n",  n, ".Rdata") )
