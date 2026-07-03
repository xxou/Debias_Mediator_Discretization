# ************************************
# correct nuisance functions
# ************************************
# E(Y(1, M(0)))
# (3) theta_h
# (4) debias theta_h


source(here::here("simulation/simu2_adv_data_dist/estimate/functions.R"))

# mediator k probability **
# m <- function(a, c) -0.6 * c + 2 * a + 0.5 * a * c
# p(~M | A=0, C)
# E[M∣~M=k,A=1,C=c]

tildeM_stats_Ci_true <- function(data, M_breaks, K){
  
  C_prob_C <- unique(data[, .(C, prob_C)])
  
  stats_summary <- map_dfr(C_prob_C$C, ~{
    p_tilde_M_given_A0_C <- pnormal(-0.6 * .x, sd = 1, M_breaks, K)
    
    EM_given_tilde_M_A0_C <- Etruncnorm(-0.6*.x, sd = 1, M_breaks, K)
    EM_given_tilde_M_A1_C <- Etruncnorm(-0.6*.x+2+0.5*.x, sd = 1, M_breaks, K)
    
    EM3_given_tilde_M_A0_C <-  E3truncnorm(-0.6*.x, sd = 1, M_breaks, K)
    EM3_given_tilde_M_A1_C <-  E3truncnorm(-0.6*.x+2+0.5*.x, sd = 1, M_breaks, K)
    
    wk_C <- data[C == .x, ][, .( wk_C= max(M) - min(M) ), by=.(tilde_M)][order(tilde_M)]
    
    out <- data.table(C = .x, 
                      prob_C = C_prob_C[C == .x, prob_C], 
                      tilde_M = 1:K, 
                      p_tilde_M_given_A0_C, 
                      EM_given_tilde_M_A1_C, 
                      EM_given_tilde_M_A0_C,
                      EM3_given_tilde_M_A1_C,
                      EM3_given_tilde_M_A0_C)
    
    out[wk_C, on = .(tilde_M), wk_C := wk_C]
    
  }) 
  
  return(as.data.table(stats_summary))
}



# ************************************************
#    True Target                              ----
# ************************************************

 
# ************************************************
##     (1) theta_h                            ----


theta_h <- function(data, K = 10, equal = "width"){
  
  M_breaks = discretize(data, K, equal)
  data[ , tilde_M := cut(M, breaks = M_breaks, include.lowest = TRUE, right = TRUE, labels = FALSE)]
  
  combination = tildeM_stats_Ci_true(data, M_breaks, K)
  
  # ***********************
  # outcome regression   **
  # uk(a1, c) = E[Y∣~M=k, A=1,C=c] = E[E[Y|M, A=1, C=c] | ~M=k, A=1, C=c]
  ## = 0.8 * c + 1.5 + 0.55 * c + (0.75+0.20 * c^2) * E(M|~M=k, A=1, C) + 
  ##  + 0.1 * E(M^3|~M=k, A=1, C)
  
  combination[, out_reg := 0.8*C+1.5+0.55*C+(0.75+0.20*C^2)*EM_given_tilde_M_A1_C+0.1*EM3_given_tilde_M_A1_C]
 
  # ***********************
  ## 0.8 * c + 1.5 * a + 0.75 * a * m + 0.20 * m * c^2 + 0.1 * m^3 + 0.55 * a * c
  ## uk,a1(a0, c) = E(E(Y|M, A=1, C)|~M, A=0, C)
  ## = 0.8 * c + 1.5 + 0.55 * c + 0.75 * E(M|~M, A=0, C) + 
  ## 0.20 * c^2 * E(M|~M, A=0, C) + 0.1 * E(M^3|~M, A=0, C) 
  
  combination[, seq_reg := 0.8*C+1.5+0.55*C+(0.75+0.20*C^2)*EM_given_tilde_M_A0_C+0.1*EM3_given_tilde_M_A0_C]
  
  # *********************
  # sum over 
  combination[, out_i := out_reg*p_tilde_M_given_A0_C*prob_C]
  
  return(list(est = data.frame(est = sum(combination[ , out_i]), K=K),
              data = copy(data),
              combination = combination,
              M_breaks = M_breaks))
}


# ************************************************
##    (2) debias theta_h                      ----

tilde_theta_h <- function(data, K = 10, equal = "width"){

  M_breaks = discretize(data, K, equal)
  data[ , tilde_M := cut(M, breaks = M_breaks, include.lowest = TRUE, right = TRUE, labels = FALSE)]
  
  combination = tildeM_stats_Ci_true(data, M_breaks, K)

  # ******************************
  # outcome regression with mk  **
  ## E(Y| M, A = 1, C)
  ## E(Y| E[M∣~M=k,A=0,C=c], A = 1, C)
  ## 0.8 * c + 1.5 * a + 0.75 * a * m + 0.20 * m * c^2 + 0.1 * m^3 + 0.55 * a * c
  
  combination[, out_reg := 0.8*C+1.5+0.55*C+(0.75+0.20*C^2)*EM_given_tilde_M_A0_C+0.1*EM_given_tilde_M_A0_C^3
  ][, out_i := out_reg*p_tilde_M_given_A0_C*prob_C]
  
  
  # ******************************
  # delta_h_tilde_P             **
  ## 0.8 * c + 1.5 * a + 0.75 * a * m + 0.20 * m * c^2 + 0.1 * m^3 + 0.55 * a * c
  ## uk,a1(a0) = E(E(Y|M, A=1, C)|~M, A=0, C)
  ## = 0.8 * c + 1.5 + 0.55 * c + 0.75 * E(M|~M, A=0, C) + 
  ## 0.20 * c^2 * E(M|~M, A=0, C) + 0.1 * E(M^3|~M, A=0, C) 
  
  combination[, seq_reg := 0.8*C+1.5+0.55*C+(0.75+0.20*C^2)*EM_given_tilde_M_A0_C+0.1*EM3_given_tilde_M_A0_C
  ][, R_C := 0.1*EM_given_tilde_M_A0_C^3 - 0.1*EM3_given_tilde_M_A0_C][
    , diff_i := R_C*p_tilde_M_given_A0_C*prob_C][
    , true_i := seq_reg*p_tilde_M_given_A0_C*prob_C
    ]
  
  
  # *********************
  # sum over 
  return(list(est = data.frame(est = sum(combination[ , out_i]), K=K, 
                               delta_h_tilde_P =sum(combination[ , diff_i]),
                               true_K = sum(combination[, true_i])), 
              data = copy(data), 
              combination = combination,
              M_breaks = M_breaks))
}



# ************************************************
#    Details for specific quantities         ----
# ************************************************

# build_bin_quantities_true: build the true bin-specific quantities for the given data and K, including:
# - bin cutpoints
# - bin assignments and bounds
# - outcome regression μ(M,a1,c)
# - truncated densities p_k_a1 and p_k_a0
# - density ratio r_k_m_c
build_bin_quantities_true <- function(data, equal = "width", K){
  
  dt = copy(data)
  # 1. Compute bin cutpoints
  M_breaks <- discretize(dt, K = K, equal = equal, inf = FALSE)
  
  # 2. Assign bins and bounds
  dt[, tilde_M :=
       cut(M,
           breaks = M_breaks,
           include.lowest = TRUE,
           right = TRUE,
           labels = FALSE)]
  
  dt[, `:=`(
    M_low  = M_breaks[tilde_M],
    M_high = M_breaks[tilde_M + 1]
  )]
  
  
  # 3. Outcome regression μ(M,a1,c)
  dt[, mu_m_a1_c :=
       0.8 * C +
       1.5 * 1 +
       0.75 * 1 * M +
       0.20 * M * C^2 +
       0.1 * M^3 +
       0.55 * 1 * C
  ]
  
  # 4. Truncated densities
  dt[, `:=`(
    p_k_a1 = dtruncnorm(
      M,
      a = M_low,
      b = M_high,
      mean = -0.6 * C + 2 * 1 + 0.5 * 1 * C,
      sd = 1
    ),
    p_k_a0 = dtruncnorm(
      M,
      a = M_low,
      b = M_high,
      mean = -0.6 * C + 2 * 0 + 0.5 * 0 * C,
      sd = 1
    )
  )]
  
  # 5. Density ratio
  dt[, r_k_m_c := p_k_a0 / p_k_a1]
  
  setorder(dt, M)
  
  return(dt)
}



# compare_M_K <- function(list, N1, N2){
#   
#   K1 <- list[[N1]]$est$K
#   K2 <- list[[N2]]$est$K
#   
#   K1_dt <- list[[N1]]$combination
#   K1_dt[, K := K1]
#   
#   K2_dt <- list[[N2]]$combination
#   K2_dt[, K := K2]
#   
#   compare_m <- rbind(K1_dt, K2_dt)
#   
#   DT <- compare_m[, .(
#     C,
#     tilde_M,
#     K,
#     diff = EM_given_tilde_M_A1_C - EM_given_tilde_M_A0_C
#   )]
#   
#   DT[, `:=`(
#     x0 = fifelse(K == K2, tilde_M - 1, (tilde_M - 1) * (K2 / K1)),
#     x1 = fifelse(K == K2, tilde_M,      tilde_M       * (K2 / K1)),
#     grp = factor(
#       K,
#       levels = c(K1, K2),
#       labels = paste0("K=", c(K1, K2))
#     )
#   )]
#   
#   ## ⭐ KEY FIX: ordered facet variable
#   DT[, C_fac := factor(
#     C,
#     levels = c(-2, -1, 0, 1, 2),
#     labels = paste0("C = ", c(-2, -1, 0, 1, 2))
#   )]
#   
#   cols <- setNames(c("red", "blue"), paste0("K=", c(K1, K2)))
#   
#   ggplot(DT, aes(y = diff, color = grp)) +
#     geom_segment(
#       aes(x = x0, xend = x1, yend = diff),
#       linewidth = 1.2
#     ) +
#     facet_wrap(~ C_fac, ncol = 1, scales = "fixed") +
#     scale_color_manual(values = cols) +
#     scale_x_continuous(
#       limits = c(0, K2),
#       breaks = (1:K2) - 0.5,
#       labels = as.character(1:K2),
#       name = bquote(tilde(M)~"bins (K ="~.(K2)~")"),
#       sec.axis = sec_axis(
#         ~ . / (K2 / K1),
#         breaks = (1:K1) - 0.5,
#         labels = as.character(1:K1),
#         name = bquote(tilde(M)~"bins (K ="~.(K1)~")")
#       )
#     ) +
#     labs(
#       y = expression(m[k](a[1], c) - m[k](a[0], c)),
#       color = "K"
#     ) +
#     theme_bw(base_size = 22)+
#     theme(panel.grid = element_blank())
# }

compare_M_K <- function(list, N1, N2){
  
  K1 <- list[[N1]]$est$K
  K2 <- list[[N2]]$est$K
  
  K1_dt <- list[[N1]]$combination
  K1_dt[, K := K1]
  
  K2_dt <- list[[N2]]$combination
  K2_dt[, K := K2]
  
  compare_m <- rbind(K1_dt, K2_dt)
  
  DT <- compare_m[, .(
    C,
    tilde_M,
    K,
    diff = EM_given_tilde_M_A1_C - EM_given_tilde_M_A0_C
  )]
  
  DT[, `:=`(
    x0 = fifelse(K == K2, tilde_M - 1, (tilde_M - 1) * (K2 / K1)),
    x1 = fifelse(K == K2, tilde_M,      tilde_M       * (K2 / K1)),
    grp = factor(
      K,
      levels = c(K1, K2),
      labels = paste0("K=", c(K1, K2))
    )
  )]
  
  DT[, C_fac := factor(
    C,
    levels = c(-2, -1, 0, 1, 2),
    labels = paste0("C = ", c(-2, -1, 0, 1, 2))
  )]
  
  cols <- setNames(c("red", "blue"), paste0("K=", c(K1, K2)))
  
  # labels: B_1, B_2, ...
  # labels: calligraphic B_1, B_2, ...
  B_labs <- function(K) {
    as.expression(lapply(seq_len(K), function(i) {
      bquote(B[.(i)])
    }))
  }
  
  ggplot(DT, aes(y = diff, color = grp)) +
    geom_segment(
      aes(x = x0, xend = x1, yend = diff),
      linewidth = 1.2
    ) +
    facet_wrap(~ C_fac, ncol = 1, scales = "fixed") +
    scale_color_manual(values = cols) +
    scale_x_continuous(
      limits = c(0, K2),
      breaks = (1:K2) - 0.5,
      labels = B_labs(K2),
      name = bquote(tilde(M) ~ "bins" ~ "(" * K == .(K2) * ")"),
      sec.axis = sec_axis(
        ~ . / (K2 / K1),
        breaks = (1:K1) - 0.5,
        labels = B_labs(K1),
        name = bquote(tilde(M) ~ "bins" ~ "(" * K == .(K1) * ")")
      )
    ) +
    labs(
      y = expression(m[k](a[1], c) - m[k](a[0], c)),
      color = "K"
    ) +
    theme_bw(base_size = 22) +
    theme(panel.grid = element_blank())
}
