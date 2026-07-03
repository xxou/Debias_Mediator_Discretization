# ******************************************
#    correct specified nuisance functions 
# ******************************************
# E(Y(1, M(0)))
# (1) orignial - numerical
# (2) orignial -sequential regression
# (3) theta_h
# (4) debias theta_h

pacman::p_load(tidyverse, data.table)


# ************************************************
#     (1) correct specification    
# ************************************************
theta_h_est <- function(modeling, method = "plug_in"){
  
  match_dt = modeling$match_dt
  
  if(method == "plug_in") {
    est = mean(match_dt[ , out_seq_over_tilde_M])
    var = NA}
  if(method == "one_step"){
    
    match_dt[ , out_i := (A/p_A1_given_C) * (p_tilde_M_given_A0_C/p_tilde_M_given_A1_C) * (Y - out_reg_tilde_M) + 
                ((1-A)/p_A0_given_C) * (out_reg_tilde_M - out_seq_over_tilde_M) + out_seq_over_tilde_M]
    est = mean(match_dt[ , out_i])
    var = var(match_dt[ , out_i])/nrow(match_dt)
  }
  
  return(data.frame(estimator = "theta_h", method, est, var))
}




tilde_theta_h_est <- function(modeling, method = "plug_in"){
  
  match_dt = modeling$match_dt
  
  if(method == "plug_in") {
    est = mean(match_dt[ , out_seq_over_tilde_M_debias])
    var = NA}
  
  if(method == "one_step_debias_from_theta_h"){
    match_dt[ , out_i := (A/p_A1_given_C) * (p_tilde_M_given_A0_C/p_tilde_M_given_A1_C) * (Y - out_reg_tilde_M_debias) + 
                ((1-A)/p_A0_given_C) * (out_reg_tilde_M_debias - out_seq_over_tilde_M_debias) + out_seq_over_tilde_M_debias]
    est = mean(match_dt[ , out_i])
    var = var(match_dt[ , out_i])/nrow(match_dt)
  }
  
  if(method == "one_step_debias_from_theta"){
    
    match_dt[ , out_i := (A/p_A1_given_C) * (p_A0_given_M_C/p_A1_given_M_C) * (p_A1_given_C/p_A0_given_C) * (Y - out_reg_M) + 
                ((1-A)/p_A0_given_C) * (out_reg_M - out_seq_over_tilde_M_debias) + out_seq_over_tilde_M_debias]
    est = mean(match_dt[ , out_i])
    var = var(match_dt[ , out_i])/nrow(match_dt)
  }
  
  return(data.frame(estimator = "tilde_theta_h", method, est, var))
}



# ************************************************
#     (2) misspecification     
# ************************************************

# T_modeling = correct_modeling(data, K=5)
# F_modeling = false_modeling(data, K=5)

mis_est_all <- function(T_modeling, F_modeling, estimator = "theta_h", onestepFrom = "theta"){
  
  correct.match_dt = T_modeling$match_dt[order(index)]
  correct.combination = T_modeling$combination[order(C, tilde_M)]
  
  mis.match_dt = F_modeling$match_dt[order(index)]
  mis.combination = F_modeling$combination[order(C, tilde_M)]
  
  if(estimator == "theta_h"){
    correct.combination[, out_reg_p := out_reg_tilde_M]
    mis.combination[, out_reg_p := out_reg_tilde_M]
    
    correct.match_dt[, M_ratio := p_tilde_M_given_A0_C/p_tilde_M_given_A1_C][, out_reg := out_reg_tilde_M][, out_seq_over_M:= out_seq_over_tilde_M]
    mis.match_dt[, M_ratio := p_tilde_M_given_A0_C/p_tilde_M_given_A1_C][, out_reg := out_reg_tilde_M][, out_seq_over_M:= out_seq_over_tilde_M]
  }
  
  if(estimator == "tilde_theta_h"){
   
    correct.combination[, out_reg_p := out_reg_tilde_M_debias]
    mis.combination[, out_reg_p := out_reg_tilde_M_debias]
    
    
    if(onestepFrom == "theta_h"){
    correct.match_dt[, M_ratio := p_tilde_M_given_A0_C/p_tilde_M_given_A1_C][, out_reg := out_reg_tilde_M_debias][, out_seq_over_M:= out_seq_over_tilde_M_debias]
    mis.match_dt[, M_ratio := p_tilde_M_given_A0_C/p_tilde_M_given_A1_C][, out_reg := out_reg_tilde_M_debias][, out_seq_over_M:= out_seq_over_tilde_M_debias]
    }
    
    
    if(onestepFrom == "theta"){
    correct.match_dt[, M_ratio := (p_A0_given_M_C/p_A1_given_M_C)* (p_A1_given_C/p_A0_given_C)][, out_reg := out_reg_M][, out_seq_over_M:= out_seq_over_tilde_M_debias]
    mis.match_dt[, M_ratio := (p_A0_given_M_C/p_A1_given_M_C)* (p_A1_given_C/p_A0_given_C)][, out_reg := out_reg_M][, out_seq_over_M:= out_seq_over_tilde_M_debias]
    }
  }
  
  # ............................
  # partial correct sequence part
  partial_correct_seq <- data.table(correct.combination[, .(C, tilde_M)], 
                                    regT_pmF = correct.combination$out_reg_p*mis.combination$p_tilde_M_given_A0_C,
                                    regF_pmT = mis.combination$out_reg_p*correct.combination$p_tilde_M_given_A0_C)
  partial_correct_seq[ , regT_pmF_over_M := sum(regT_pmF), by = C][ , regF_pmT_over_M := sum(regF_pmT), by = C]
  
  mis.match_dt = mis.match_dt |>  left_join(partial_correct_seq[ , .(C, tilde_M, regT_pmF_over_M, regF_pmT_over_M)], by = c("C", "tilde_M"))
  setDT(mis.match_dt)
  
  # ******************************
  A = correct.match_dt$A
  Y = correct.match_dt$Y
  
  # ******************************
  ##     condition 1        ------
  # correct: p(A|X) P(~M|A, X)
  est_con1 <- mean( (A/correct.match_dt$p_A1_given_C) * correct.match_dt$M_ratio * (Y - mis.match_dt$out_reg) + 
                      ((1-A)/correct.match_dt$p_A0_given_C) * (mis.match_dt$out_reg - mis.match_dt$regF_pmT_over_M) + 
                      mis.match_dt$regF_pmT_over_M )
  
  est_con1_plug_in <- mean(mis.match_dt$regF_pmT_over_M)
  
  # ******************************
  ##     condition 2        ------
  # correct: p(A|X) E(Y|M, A, X)
  est_con2 <- mean( (A/correct.match_dt$p_A1_given_C) * (mis.match_dt$M_ratio) * (Y - correct.match_dt$out_reg) + 
                      ((1-A)/correct.match_dt$p_A0_given_C) * (correct.match_dt$out_reg - mis.match_dt$regT_pmF_over_M) + 
                      mis.match_dt$regT_pmF_over_M )
  
  est_con2_plug_in <- mean(mis.match_dt$regT_pmF_over_M)
  
  # ******************************
  ##     condition 3        ------
  # correct: p(M| A, X) E(Y|M, A, X)
  est_con3 <- mean( (A/mis.match_dt$p_A1_given_C) * (correct.match_dt$M_ratio) * (Y - correct.match_dt$out_reg) + 
                      ((1-A)/mis.match_dt$p_A0_given_C) * (correct.match_dt$out_reg - correct.match_dt$out_seq_over_M) + 
                      correct.match_dt$out_seq_over_M )
  
  est_con3_plug_in <- mean(correct.match_dt$out_seq_over_M)
  
  
  # ******************************
  ##     false              ------
  false <- mean( (A/mis.match_dt$p_A1_given_C) * (mis.match_dt$M_ratio) * (Y - mis.match_dt$out_reg) + 
                      ((1-A)/mis.match_dt$p_A0_given_C) * (mis.match_dt$out_reg - mis.match_dt$out_seq_over_M) + 
                   mis.match_dt$out_seq_over_M )
  
  false_plug_in <- mean(mis.match_dt$out_seq_over_M)
  
   
  
  # ******************************
  ##     correct              -----
  correct <- mean( (A/correct.match_dt$p_A1_given_C) * (correct.match_dt$M_ratio) * (Y - correct.match_dt$out_reg) + 
                   ((1-A)/correct.match_dt$p_A0_given_C) * (correct.match_dt$out_reg - correct.match_dt$out_seq_over_M) + 
                     correct.match_dt$out_seq_over_M )
  
  correct_plug_in <- mean(correct.match_dt$out_seq_over_M)
  
  # ******************************
  # Results
  out <- data.frame(estimator, 
                    onestepFrom, 
                    condition = c("correct", "correct", "false", "false", "con1",  "con1", "con2", "con2", "con3","con3"),
                    method = c(rep(c("one_step", "plugin"), 5)), 
                    est = c(correct, correct_plug_in,
                              false, false_plug_in,
                              est_con1, est_con1_plug_in,
                              est_con2, est_con2_plug_in,
                              est_con3, est_con3_plug_in)
                    )
  
  return(out)
}


# theta_h <- function(data, K = 10, equal = "width"){
#   
#   C_prob_C <- data[, .(prob_C = .N / nrow(data)), by = C][order(C)]
#   
#   M_breaks = discretize(data, K, equal)
#   data[ , tilde_M := cut(M, breaks = M_breaks, include.lowest = TRUE, right = TRUE, labels = FALSE)]
# 
#   # *************************
#   # mediator k probability **
#   # -0.6 * c + 2 * a + 0.5 * a * c
#   # M ~ N(mean_M, 1)
#   fit_M <- lm(M ~ A + C + I(A*C) , data = data)
#   sigma_M_hat <- summary(fit_M)$sigma
#   
#   
#   # ***********************
#   # outcome regression   **
#   # E[Y∣~M=k, A=1,C=c] = E[E[Y|M, A=1, C=c] | ~M=k, A=1, C=c]
#   ## = 0.8 * c + 1.5 + 0.55 * c + (0.75+0.20 * c^2) * E(M|~M=k, A=1, C) + 
#   ##  + 0.1 * E(M^3|~M=k, A=1, C)
# 
#   fit_mu <- lm(Y ~ C + A + I(A*M) + I(M*C^2) + I(M^3) + I(A*C), data)
#   coef_mu <- coef(fit_mu)
#   
#   # *****************************
#   # sum over
#   # raw
#   
#   combination <- tildeM_Ci_est(data, C_prob_C, fit_M, sigma_M_hat, M_breaks, K)
#   
#   combination[, out_reg := cbind(1, C, 1, EM_given_tilde_M_A1_C, C^2 * EM_given_tilde_M_A1_C, 
#                                  EM3_given_tilde_M_A1_C, C)%*%coef_mu]
#     
#   combination[ , out_seq := out_reg*p_tilde_M_given_A0_C][, out_i := out_seq*prob_C][ , out_seq_over_M := sum(out_seq), by = C]
#   
#   
#   
#   # *************************
#   # one-step estimator
#   
#   match_dt = data |>  left_join(combination[, .(C, tilde_M, p_tilde_M_given_A0_C, p_tilde_M_given_A1_C, out_reg, out_seq_over_M)], 
#                                 by = c("C", "tilde_M"))
#   setDT(match_dt)
#   
#   # propensity P(A|X) 
#   #  A <- rbinom(n, 1, plogis(0.5*C)) 
#   fit_A <-  glm(A ~ C, data, family = binomial())
#   
#   match_dt[ , p_A1_given_C := predict(fit_A, match_dt, type = "response")][, p_A0_given_C := 1 - p_A1_given_C]
#   match_dt[ , out_i := (A/p_A1_given_C) * (p_tilde_M_given_A0_C/p_tilde_M_given_A1_C) * (Y - out_reg) + 
#                       ((1-A)/p_A0_given_C) * (out_reg - out_seq_over_M) + out_seq_over_M]
#   
#   return(list(est = data.frame(est = sum(combination[ , out_i]), est_one_step = mean(match_dt[ , out_i]), K=K),
#               data = copy(match_dt),
#               combination = combination))
# }
# 
# 
# 
# 
# 
# 
# # ************************************************
# #     (2) debias theta_h
# # ************************************************
# tilde_theta_h <- function(data, K = 10, equal = "width"){
#   
#   C_prob_C <- data[, .(prob_C = .N / nrow(data)), by = C][order(C)]
#   
#   M_breaks = discretize(data, K, equal)
#   data[ , tilde_M := cut(M, breaks = M_breaks, include.lowest = TRUE, right = TRUE, labels = FALSE)]
#   
#   # *************************
#   # mediator k probability **
#   # -0.6 * c + 2 * a + 0.5 * a * c
#   
#   # M ~ N(mean_M, 1)
#   fit_M <- lm(M ~ A + C + I(A*C) , data = data)
#   sigma_M_hat <- summary(fit_M)$sigma
#   
#   
#   # ******************************
#   # outcome regression with mk  **
#   ## E(Y| M, A = 1, C)
#   ## E(Y| E[M∣~M=k,A=0,C=c], A = 1, C)
#   ## 0.8 * c + 1.5 * a + 0.75 * a * m + 0.20 * m * c^2 + 0.1 * m^3 + 0.55 * a * c
#   
#   fit_mu <- lm(Y ~ C + A + I(A*M) + I(M*C^2) + I(M^3) + I(A*C), data)
#   coef_mu <- coef(fit_mu)
# 
#   
#   # *********************
#   # sum over C
#   # plug-in estimator
#   
#   combination <- tildeM_Ci_est(data, C_prob_C, fit_M, sigma_M_hat, M_breaks, K)
#   
#   combination[, out_reg := cbind(1, C, 1, EM_given_tilde_M_A0_C, C^2 * EM_given_tilde_M_A0_C, 
#                                  EM_given_tilde_M_A0_C^3, C)%*%coef_mu]
#   
#   combination[ , out_seq := out_reg*p_tilde_M_given_A0_C][, out_i := out_seq*prob_C][ , out_seq_over_M := sum(out_seq), by = C]
#   
#   
#   
#   # *************************
#   # one-step estimator
#   
#   match_dt = data |>  left_join(combination[, .(C, tilde_M, p_tilde_M_given_A0_C, p_tilde_M_given_A1_C, out_reg, out_seq_over_M)], 
#                                 by = c("C", "tilde_M"))
#   setDT(match_dt)
#   
#   # propensity P(A|X) 
#   #  A <- rbinom(n, 1, plogis(0.5*C)) 
#   fit_A <-  glm(A ~ C, data, family = binomial())
#   
#   match_dt[ , p_A1_given_C := predict(fit_A, match_dt, type = "response")][, p_A0_given_C := 1 - p_A1_given_C]
#   match_dt[ , out_i := (A/p_A1_given_C) * (p_tilde_M_given_A0_C/p_tilde_M_given_A1_C) * (Y - out_reg) + 
#               ((1-A)/p_A0_given_C) * (out_reg - out_seq_over_M) + out_seq_over_M]
#   
#   return(list(est = data.frame(est = sum(combination[ , out_i]), est_one_step = mean(match_dt[ , out_i]), K=K),
#               data = copy(match_dt),
#               combination = combination))
#   
# }
# 
# 
