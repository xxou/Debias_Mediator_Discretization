# ************************************
#             functions          -----
# ************************************
# P(M|~M = k, A, C)
pacman::p_load(tidyverse, data.table, truncnorm, hpa)


# ..........................
## discretization      -----
discretize <- function(data, K = 3, equal = "freq", prop = NULL, points = NULL, inf = T){
  # equal = c("width", "freq", "custom")
  
  # equal width bins
  if(equal == "width"){
    rng <- range(data[, M], na.rm = TRUE)
    M_breaks <- seq(rng[1], rng[2], length.out = K + 1)
  }
  
  # equal frequency bins
  if(equal == "freq"){
    M_breaks = quantile(data[, M], probs = seq(0, 1, length.out = K + 1), na.rm = TRUE)
  }
  
  # custom quantiles
  if(equal == "custom"){
    if(!is.null(prop)){
    M_breaks = quantile(data[, M], probs = c(0, cumsum(prop)), na.rm = TRUE)}
    
    if(!is.null(points)){
      M_breaks = points}
  }
  
  
  if(inf == T){
    M_breaks[1] = -Inf; M_breaks[K+1] = Inf
  }
  return(M_breaks)
}


tildeM_Ci_est <- function(data, C_prob_C, fit_M, sigma_M_hat, M_breaks, K){
  
    
  stats_summary <- map_dfr(C_prob_C$C, ~{
    
    mean_M_given_A0_C <- predict(fit_M, data.frame(A = 0, C = .x))
    mean_M_given_A1_C <- predict(fit_M, data.frame(A = 1, C = .x))
    
    p_tilde_M_given_A0_C <- pnormal(mean_M_given_A0_C, sd = sigma_M_hat, M_breaks, K)
    p_tilde_M_given_A1_C <- pnormal(mean_M_given_A1_C, sd = sigma_M_hat, M_breaks, K)
    
    EM_given_tilde_M_A0_C <- Etruncnorm(mean_M_given_A0_C, sd = sigma_M_hat, M_breaks, K)
    EM_given_tilde_M_A1_C <- Etruncnorm(mean_M_given_A1_C, sd = sigma_M_hat, M_breaks, K)
    
    EM3_given_tilde_M_A0_C <- E3truncnorm(mean_M_given_A0_C, sd = sigma_M_hat, M_breaks, K)
    EM3_given_tilde_M_A1_C <- E3truncnorm(mean_M_given_A1_C, sd = sigma_M_hat, M_breaks, K)
    
    # wk_C <- data[C == .x, ][, .( wk_C= max(M) - min(M) ), by=.(tilde_M)][order(tilde_M)]
    
    out <- tibble(C = .x, 
                  prob_C = C_prob_C[C == .x, prob_C],
                  tilde_M = 1:K, 
                  p_tilde_M_given_A0_C, 
                  p_tilde_M_given_A1_C,
                  EM_given_tilde_M_A1_C, 
                  EM_given_tilde_M_A0_C,
                  EM3_given_tilde_M_A1_C,
                  EM3_given_tilde_M_A0_C)

    })
  
  return(as.data.table(stats_summary))
  
}



# .......................................
## Normal and truncated-normal helpers -----------
pnormal <- function(mean, sd, breaks, K){
  probs <- numeric(K)
  
  for (k in 1:K) {
    probs[k] <- pnorm(breaks[k+1], mean = mean, sd = sd) - pnorm(breaks[k], mean = mean, sd = sd)
  }
  return(probs)
}


# E(M|~M = k, .... )
Etruncnorm <- function(mean, sd, breaks, K){
  Expectation_trunc <- numeric(K)
  
  for (k in 1:K) {
    Expectation_trunc[k] = etruncnorm(a = breaks[k], b = breaks[k+1],
                                      mean = mean, sd = sd)
  }
  return(Expectation_trunc)
}


E3truncnorm <- function(mean, sd, breaks, K){
  
  EM3_trunc <- numeric(K)
  
  for (k in 1:K) {
    EM3_trunc[k] = truncatedNormalMoment(k = 3, x_lower = breaks[k], x_upper = breaks[k+1],
                                         mean = mean, sd = sd)
  }
  return(EM3_trunc)
}


