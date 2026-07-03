# ******************************************************
#                 Predefined Fixed Width      ----------
# ******************************************************


source(here::here("simulation/simu2_adv_data_dist/DGP/2_DGP_strongA_nonlinearM.R"))

# set.seed(617)
# Large_sample <- simulate_data2(n=1e6)

# quantile(Large_sample$M, probs = seq(0, 1, by = 0.01))
# hist(Large_sample$M)
#  -1.5 ~ 3.3

make_cutoffs <- function(K, lower = -1.5, upper = 3.3) {
  
  step <- (upper - lower) / K
  
  cutoffs <- lower + step * 0:K
  
  cutoffs[1] <- -Inf
  cutoffs[K + 1] <- Inf
  
  return(cutoffs)
}
