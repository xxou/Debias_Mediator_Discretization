# *************************************
# simu2_adv_data_dist
# *************************************
# Nov 10
# Direct-effect setting
# Alternative DGP
# Compare four estimators
# *************************************

pacman::p_load(data.table)


# Mediator M | A, C with nonlinear mean in A and C
m <- function(a, c) -0.6 * c + 2 * a + 0.5 * a * c

# Outcome surface mu(a, m, c), rich in interactions
mu <- function(a, m, c) {
  0.8 * c +
    1.5 * a +
    0.75 * a * m +
    0.20 * m * c^2 +
    0.1 * m^3 +
    0.55 * a * c
}

# Categorical covariate C
simulate_data2 <- function(n = 10000, 
                           C_level = c(-2, -1, 0, 1, 2), 
                           prob_C = c(0.15, 0.2, 0.18, 0.3, 0.17), 
                           sigma_M = 1, sigma_Y = 1) {
  C <- sample(x = C_level, n, replace = T, prob = prob_C)
  prob_C_lookup <- setNames(prob_C, C_level)
  prob_C_col <- prob_C_lookup[as.character(C)]
  
  A <- rbinom(n, 1, plogis(0.5*C)) 
  
  M <- rnorm(n, mean = m(A, C), sd = sigma_M) 
  
  Mu <- mu(A, M, C)
  Y <- Mu + rnorm(n, 0, sigma_Y)
  data.table(index = 1:n, A = A, C = C, M = M, Y = Y, prob_C = prob_C_col)
}

get_true <- function(n = 1e6, C_level = c(-2, -1, 0, 1, 2), 
                     prob_C = c(0.15, 0.2, 0.18, 0.3, 0.17), 
                     ay = 1, am = 0, sigma_M = 1, sigma_Y = 1){
  C <- sample(x = C_level, n, replace = T, prob = prob_C)
  
  M_am <- rnorm(n, mean = m(am, C), sd = sigma_M)
  
  Y_ay_M_am<- mu(ay, M_am, C) + rnorm(n, 0, sigma_Y)
  
  return(mean(Y_ay_M_am))
}
# get_true(2e7, ay = 1, am = 0)
# 1.56369, use 1.564 later
