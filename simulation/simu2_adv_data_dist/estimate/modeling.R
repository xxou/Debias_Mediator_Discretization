
correct_modeling <- function(data, K, equal = "width", prop = NULL, points = NULL, inf = T, one_step = T){
  
  C_prob_C <- data[, .(prob_C = .N / nrow(data)), by = C][order(C)]
  
  M_breaks = discretize(data, K, equal, prop, points, inf)
  data[ , tilde_M := cut(M, breaks = M_breaks, include.lowest = TRUE, right = TRUE, labels = FALSE)][order(index)]
  
  
  if(one_step){
    
  # *************************
  # propensity P(A|X)
  #  A <- rbinom(n, 1, plogis(0.5*C)) 
  fit_A <-  glm(A ~ C, data, family = binomial())
  p_A1_given_C <- fit_A$fitted.values
  p_A0_given_C <- 1 - p_A1_given_C
  
  # *************************
  # propensity P(A|M, X)  
  # A ~ C^2 + M*C
  fit_A_M <-  glm(A ~ I(C^2) + M*C, data, family = binomial())
  p_A1_given_M_C <- fit_A_M$fitted.values
  p_A0_given_M_C <- 1 - p_A1_given_M_C
  
  }
  
  # *************************
  # mediator k probability **
  # -0.6 * c + 2 * a + 0.5 * a * c
  # M ~ N(mean_M, 1)
  
  fit_M <- lm(M ~ A*C, data = data)
  sigma_M_hat <- summary(fit_M)$sigma
  
  
  # ***********************
  # outcome regression   **
  # 0.8 * c + 1.5 * a + 0.75 * a * m + 0.20 * m * c^2 + 0.1 * m^3 + 0.55 * a * c
  # E[Y∣~M=k, A=1,C=c] = E[E[Y|M, A=1, C=c] | ~M=k, A=1, C=c]
  ## = 0.8 * c + 1.5 + 0.55 * c + (0.75+0.20 * c^2) * E(M|~M=k, A=1, C) + 
  ##  + 0.1 * E(M^3|~M=k, A=1, C)
  
  fit_mu <- lm(Y ~ C + A + I(A*M) + I(M*C^2) + I(M^3) + I(A*C), data)
  coef_mu <- coef(fit_mu)
  
  # *****************************
  # combination： tilde_M
  
  combination <- tildeM_Ci_est(data, C_prob_C, fit_M, sigma_M_hat, M_breaks, K)
  
  combination[, out_reg_tilde_M := cbind(1, C, 1, EM_given_tilde_M_A1_C, C^2 * EM_given_tilde_M_A1_C, 
                                 EM3_given_tilde_M_A1_C, C) %*% coef_mu][
              , out_seq_tilde_M := out_reg_tilde_M*p_tilde_M_given_A0_C][
              , out_seq_over_tilde_M := sum(out_seq_tilde_M), by = C]
  
  combination[, out_reg_tilde_M_debias := cbind(1, C, 1, EM_given_tilde_M_A0_C, C^2 * EM_given_tilde_M_A0_C, 
                                                EM_given_tilde_M_A0_C^3, C)%*%coef_mu][
              , out_seq_tilde_M_debias := out_reg_tilde_M_debias*p_tilde_M_given_A0_C][
              , out_seq_over_tilde_M_debias := sum(out_seq_tilde_M_debias), by = C]
 
  
  # *****************************
  # all data
  
  match_dt = data |>  left_join(combination[, .(C, tilde_M, p_tilde_M_given_A0_C, p_tilde_M_given_A1_C, 
                                                out_reg_tilde_M, out_seq_tilde_M, out_seq_over_tilde_M,
                                                out_reg_tilde_M_debias, out_seq_tilde_M_debias, out_seq_over_tilde_M_debias)], 
                                by = c("C", "tilde_M")) |> arrange(index)
  setDT(match_dt)
  newdt <- data.table::copy(match_dt)[, A := 1]
  
  match_dt[, out_reg_M := predict(fit_mu, newdata = newdt)]
  
  if(one_step){
  match_dt[, `:=`(
    p_A1_given_C      = p_A1_given_C,
    p_A0_given_C      = p_A0_given_C,
    p_A1_given_M_C    = p_A1_given_M_C,
    p_A0_given_M_C    = p_A0_given_M_C
  )]
    }
  
  return(list(combination = combination, match_dt = match_dt) )
}





false_modeling <- function(data, K, equal = "width", prop = NULL, points = NULL, inf = T, one_step = T){
  
  C_prob_C <- data[, .(prob_C = .N / nrow(data)), by = C][order(C)]
  
  M_breaks = discretize(data, K, equal, prop, points, inf)
  data[ , tilde_M := cut(M, breaks = M_breaks, include.lowest = TRUE, right = TRUE, labels = FALSE)][order(index)]
  
  
  if(one_step){
    
  # *************************
  # propensity P(A|X)
  #  A <- rbinom(n, 1, plogis(0.5*C)) 
  fit_A <-  glm(A ~ I(1/(C+0.5)), data, family = binomial())
  p_A1_given_C <- fit_A$fitted.values
  p_A0_given_C <- 1 - p_A1_given_C
  
  # *************************
  # propensity P(A|M, X)  
  # correct: A ~ C^2 + M*C 
  fit_A_M <-  glm(A ~ M + C, data, family = binomial())
  p_A1_given_M_C <- fit_A_M$fitted.values
  p_A0_given_M_C <- 1 - p_A1_given_M_C
  
  }
  
  # *************************
  # mediator k probability **
  # -0.6 * c + 2 * a + 0.5 * a * c
  # M ~ N(mean_M, 1)
  fit_M <- lm(M ~ A + I(1/(C+0.5)) , data = data)
  sigma_M_hat <- summary(fit_M)$sigma
  
  
  # ***********************
  # outcome regression   **
  # E[Y∣~M=k, A=1,C=c] = E[E[Y|M, A=1, C=c] | ~M=k, A=1, C=c]
  ## = 0.8 * c + 1.5 + 0.55 * c + (0.75+0.20 * c^2) * E(M|~M=k, A=1, C) + 
  ##  + 0.1 * E(M^3|~M=k, A=1, C)
  
  fit_mu <- lm(Y ~ cos(C) + A*M + I(M^3), data)
  coef_mu <- coef(fit_mu)
  
  # *****************************
  # combination： tilde_M
  
  combination <- tildeM_Ci_est(data, C_prob_C, fit_M, sigma_M_hat, M_breaks, K)
  
  combination[, out_reg_tilde_M := cbind(1, cos(C), 1, EM_given_tilde_M_A1_C, EM3_given_tilde_M_A1_C, EM_given_tilde_M_A1_C)%*%coef_mu
              ][, out_seq_tilde_M := out_reg_tilde_M*p_tilde_M_given_A0_C][
                , out_seq_over_tilde_M := sum(out_seq_tilde_M), by = C]
  combination[, out_reg_tilde_M_debias := cbind(1, cos(C), 1, EM_given_tilde_M_A0_C, EM_given_tilde_M_A0_C^3, EM_given_tilde_M_A0_C)%*%coef_mu][
    , out_seq_tilde_M_debias := out_reg_tilde_M_debias*p_tilde_M_given_A0_C][
    , out_seq_over_tilde_M_debias := sum(out_seq_tilde_M_debias), by = C]
  
  
  # *****************************
  # all data
  
  match_dt = data |>  left_join(combination[, .(C, tilde_M, p_tilde_M_given_A0_C, p_tilde_M_given_A1_C, 
                                                out_reg_tilde_M, out_seq_tilde_M, out_seq_over_tilde_M, 
                                                out_reg_tilde_M_debias, out_seq_tilde_M_debias, out_seq_over_tilde_M_debias)], 
                                by = c("C", "tilde_M")) |> arrange(index)
  setDT(match_dt)
  newdt <- data.table::copy(match_dt)[, A := 1]
  match_dt[, out_reg_M := predict(fit_mu, newdata = newdt)]
  
  if(one_step){
  match_dt[, `:=`(
    p_A1_given_C      = p_A1_given_C,
    p_A0_given_C      = p_A0_given_C,
    p_A1_given_M_C    = p_A1_given_M_C,
    p_A0_given_M_C    = p_A0_given_M_C
  )]}
  
  return(list(combination = combination, match_dt = match_dt) )
}




