# ********************************************
#        Super Learner modeling
# ********************************************
# Used for B-PROUD data
# Front-door


library(SuperLearner)
library(tidyverse)


# SL modeling
SL_estimator <- function(data, K = 3, 
                         y.family = "gaussian",
                         PS.SL = c("SL.glm") , 
                         OUT.SL = c("SL.lm", "SL.mean")){
  
  # *********************
  # Variable settings
  cov = c("X1", "X2")
  data$tilde_M = data[, paste0("M_K", K)]
  data <- fastDummies::dummy_cols(
    data,
    select_columns = "tilde_M",
    remove_first_dummy = FALSE,
    remove_selected_columns = FALSE
  )
  
  K_level = paste0("tilde_M_", 1:K)
  
  data_a1 = transform(data, A = 1)
  data_a0 = transform(data, A = 0)
  
  if(y.family == "gaussian"){
    y.SL = OUT.SL
    y.method = "method.NNLS"
  }else{
    y.SL = PS.SL
    y.method = "method.AUC"
  }
  
  # **********************
  # propensity P(A|X)
    fit_A_given_X <-SuperLearner(Y = data$A,
                                 X = data[ , cov],
      family = binomial(),
      SL.library = PS.SL,
      method = "method.AUC")
    p_A1_given_C <- data.frame(index = data$index, p_A1_given_C = fit_A_given_X$SL.predict) 
    # p_A0_given_C <- 1 - p_A1_given_C

  
    # ***********************
    #  regression          **
    
    # E[M|~M, A, C]
    fit_M_given_tildeM_A_C <-     
      SuperLearner(Y = data[ , "M"],
                   X = data[ , c("A", cov, K_level[2:K])],
                   family = gaussian(),
                   SL.library = OUT.SL,
                   method = "method.NNLS")
    
    
    # E[Y∣~M, A, C] 
    fit_Y_given_tildeM_A_C <-     
      SuperLearner(Y = data[ , "Y"],
                   X = data[ , c("A", cov, K_level[2:K])],
                   family = y.family,
                   SL.library = y.SL,
                   method = y.method)
    
    # E[Y∣M, A, C] 
    fit_Y_given_M_A_C <-     
      SuperLearner(Y = data[ , "Y"],
                   X = data[ , c("A", cov, "M")],
                   family = y.family,
                   SL.library = y.SL,
                   method = y.method)
    

    #  sequential regression   **
    # E(Y| M, A = 1, C)
    mu_m_a1_c <- as.numeric(predict(fit_Y_given_M_A_C, cbind(data_a1[, c("A", cov, "M")] ))$pred) 
    
    # E{ E(Y| M, A = 1, C) | A = 0, C}
    fit_mu_given_A_C <-     
      SuperLearner(Y = mu_m_a1_c,
                   X = data[ , c("A", cov)],
                   family = gaussian(),
                   SL.library = OUT.SL,
                   method = "method.NNLS")
    seq_mu <- data.frame(index = data$index, 
                         seq_mu = as.numeric(predict(fit_mu_given_A_C, cbind(data_a0[, c("A", cov)] ))$pred) ) 
    
    
  # *************************
  # function for each k    **
  Mk_results <- map_dfr(K_level, function(k){
    
    dummy_tilde_Mk <- as.data.frame(
      matrix( 0, nrow = nrow(data), ncol = K,
              dimnames = list(NULL,  K_level)))
    
    dummy_tilde_Mk[ , k] = 1   # head(dummy_tilde_Mk)
    
    # ...............................
    # mediator k probability     ****
    # p(~M = k | A = 0, C = c )
    fit_tildeM_given_A_X <-
      SuperLearner(Y = data[ , k],
                   X = data[ , c("A", cov)],
                   family = binomial(),
                   SL.library = PS.SL,
                   method = "method.AUC")
    
    prob_tildeMk_given_A0_X <- as.numeric(predict(fit_tildeM_given_A_X, data_a0[, c("A", cov)])$pred) 
    
    # ...................................
    # mu_k(a1, c) = E[Y|~M, A = 1, C = c]
    mu_k_a1_c = as.numeric(predict(fit_Y_given_tildeM_A_C, cbind(data_a1[, c("A", cov)], dummy_tilde_Mk[, 2:K, drop = F]))$pred) 
    
    
    # ...................................
    # mk(a0, c) = E[M|~M, A = 0, C = c]
    mk_a0_c = as.numeric(predict(fit_M_given_tildeM_A_C, cbind(data_a0[, c("A", cov)], dummy_tilde_Mk[, 2:K, drop = F]))$pred) 
    mk_a1_c = as.numeric(predict(fit_M_given_tildeM_A_C, cbind(data_a1[, c("A", cov)], dummy_tilde_Mk[, 2:K, drop = F]))$pred) 
    
    
    # ...................................
    # mu( mk(a0, c), a1, c) = E[ Y | mk(a0, c), A = 1, C = c]
    mu_mk_a0_c_a1_c = as.numeric(predict(fit_Y_given_M_A_C, cbind(data_a1[, c("A", cov)], "M" = mk_a0_c ))$pred) 
    
    
    # ...................................
    # Results
    out = data.frame(index = data$index, k, prob_tildeMk_given_A0_X, mu_k_a1_c, mk_a1_c, mk_a0_c, mu_mk_a0_c_a1_c)
  })

  
  
  # ***********************************
  # Sum over
  
  # ...................................
  # Sum over k
  Mk_results  <- Mk_results |> mutate(
    theta_h_c_k = mu_k_a1_c*prob_tildeMk_given_A0_X,
    theta_tilde_h_c_k = mu_mk_a0_c_a1_c*prob_tildeMk_given_A0_X )
  
  
  theta_c <- Mk_results |> 
    group_by(index) |> 
    summarise(theta_h_c = sum(theta_h_c_k),
              theta_tilde_h_c = sum(theta_tilde_h_c_k))
  
  # ...................................
  # Sum over c
  theta_c_all = theta_c |> 
    full_join(p_A1_given_C, by = join_by('index')) |> 
    full_join(seq_mu, by = join_by('index')) |> 
    full_join(data, by = join_by('index'))
  
  estimate_i = theta_c_all |> mutate(
    gamma_h_i = (1 - A)*Y + theta_h_c * p_A1_given_C,
    gamma_tilde_h_i = (1 - A)*Y + theta_tilde_h_c * p_A1_given_C,
    gamma_seq_i = (1 - A)*Y + seq_mu * p_A1_given_C
  )
  
  results = list(out = data.frame(estimator = c("gamma_h", "gamma_tilde_h", "gamma_seq"),
                                  est = c(mean(estimate_i$gamma_h_i), mean(estimate_i$gamma_tilde_h_i), mean(estimate_i$gamma_seq_i)),
                                  K = K,
                                  y.family = y.family),
                 Mk_results = Mk_results
  
  )
  return(results)
}

