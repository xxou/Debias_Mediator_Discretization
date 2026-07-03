# ************************************
#             Analyze            -----
# ************************************
# Explore the source of bias for the coarsened estimator theta_h 
# Correct nuisance functions
# Large sample to approximate the population
# Compare mk(a0, c) vs mk(a1, c) for different K
# Covariance between μ(mk(a0, c), a1, c) and r_k(mk(a0, c) | c)

freshr::freshr()

pacman::p_load(ggpubr, ggrepel, gt, purrr, data.table)
source(here::here("simulation/simu2_adv_data_dist/DGP/2_DGP_strongA_nonlinearM.R"))
source(here::here("simulation/simu2_adv_data_dist/estimate/DGP2_true_target.R"))

set.seed(617)
Large_sample <- simulate_data2(n=10e5)
# 
# Large_sample <- simulate_data2(n=1e5)
# Large_sample2 <- simulate_data2(n=2e5)
# Large_sample3 <- simulate_data2(n=3e5)



tilde_theta_h.freq.list <- map(2:50, ~{ tilde_theta_h(Large_sample, K = .x, equal = "freq")})
theta_h.freq.list <- map(2:50, ~{ theta_h(Large_sample, K = .x, equal = "freq")})


theta_h.width.list <- map(2:50, ~{ theta_h(Large_sample, K = .x, equal = "width")})
tilde_theta_h.width.list <- map(2:50, ~{ tilde_theta_h(Large_sample, K = .x, equal = "width")})


# ******************************
## (1) data, K bins plot   -----
discretize(Large_sample, K=2, equal = "freq"); discretize(Large_sample, K=6, equal = "freq")
discretize(Large_sample, K=2, equal = "width"); discretize(Large_sample, K=6, equal = "width")

M_vec <- Large_sample$M

desc_M <- psych::describe(M_vec)
skew_M <- desc_M$skew
kurt_M <- desc_M$kurtosis

note_lab <- paste0(
  "Skewness = ", sprintf("%.2f", skew_M), "\n",
  "Kurtosis = ", sprintf("%.2f", kurt_M)
)

p_M_hist_density <- ggplot(Large_sample, aes(x = M)) +
  geom_histogram(
    aes(y = after_stat(density)),
    bins = 35,
    fill = "grey85",
    color = "black",
    linewidth = 0.25,
    alpha = 0.8
  ) +
  geom_density(linewidth = 1.2, color = "black") +
  annotate(
    "label",
    x = Inf,
    y = Inf,
    label = note_lab,
    hjust = 1.05,
    vjust = 1.1,
    size = 5,
    label.size = 0.3
  ) +
  labs(
    x = "M",
    y = "Density"
  ) +
  theme_bw(base_size = 18) +
  theme(
    panel.grid = element_blank()
  )

ggsave(
  filename = "simulation/simu2_adv_data_dist/output/pictures/M_hist_density.png",
  plot = p_M_hist_density,
  width = 6,
  height = 5.5,
  units = "in",
  dpi = 1000
)
# equal freq
# K=2
ggplot(tilde_theta_h.freq.list[[1]]$data, aes(x = M, fill = as.factor(tilde_M) )) +
  geom_histogram(bins = 30, color = "white", alpha = 0.7, position = "identity") +
  facet_grid(rows = vars(A), cols = vars(C)) +
  scale_fill_brewer(palette = "Set2", name = "~M group")+theme_bw()

# K=3
ggplot(tilde_theta_h.freq.list[[2]]$data, aes(x = M, fill = as.factor(tilde_M) )) +
  geom_histogram(bins = 30, color = "white", alpha = 0.7, position = "identity") +
#  facet_grid(rows = vars(A), cols = vars(C)) +
  scale_fill_brewer(palette = "Set2", name = "~M group")+theme_bw()


# equal width
# K=2
ggplot(tilde_theta_h.width.list[[1]]$data, aes(x = M, fill = as.factor(tilde_M) )) +
  geom_histogram(bins = 30, color = "white", alpha = 0.7, position = "identity") +
  facet_grid(rows = vars(A), cols = vars(C)) +
  scale_fill_brewer(palette = "Set2", name = "~M group")+theme_bw() -> fig_M_density_width_K2

# K=3
ggplot(tilde_theta_h.width.list[[2]]$data, aes(x = M, fill = as.factor(tilde_M) )) +
  geom_histogram(bins = 30, color = "white", alpha = 0.7, position = "identity") +
  facet_grid(rows = vars(A), cols = vars(C)) +
  scale_fill_brewer(palette = "Set2", name = "~M group")+theme_bw() -> fig_M_density_width_K3

ggarrange(fig_M_density_width_K2, fig_M_density_width_K3, 
          nrow = 2, common.legend = TRUE, legend = "top")

# ******************************
## (2) error plot          ----- 

# equal freq
theta_h.freq <- map_dfr(theta_h.freq.list, ~.x$est) |> mutate(method = "theta_h")
tilde_theta_h.freq <- map_dfr(tilde_theta_h.freq.list, ~.x$est) |> mutate(method = "tilde_theta_h") 
results.freq <- rbind(theta_h.freq, tilde_theta_h.freq[,-c(3,4)]) |> 
  mutate(error = abs(est - 1.564))  # true value is 1.564

results.freq |> 
  ggplot() +
  # zero line (optional)
  geom_hline(yintercept = 0, linetype = "dashed") +
  # bias vs K for theta_h and tilde_theta_h
  geom_line(
    aes(x = K, y = error, group = method)
  ) +
  geom_point(
    aes(x = K, y = error, shape = method)
  ) +
  labs(x = "K", y = "Error", title = "Frequency Equal Bins") +
  theme_bw()


# equal width
theta_h.width <- map_dfr(theta_h.width.list, ~.x$est) |> mutate(method = "theta_h")
tilde_theta_h.width <- map_dfr(tilde_theta_h.width.list, ~.x$est) |> mutate(method = "tilde_theta_h") 
results.width <- rbind(theta_h.width, tilde_theta_h.width[,-c(3,4)])|> 
  mutate(error = abs(est - 1.564))  # true value is 1.564

results.width |> 
  ggplot() +
  # zero line (optional)
  geom_hline(yintercept = 0, linetype = "dashed") +
  # bias vs K for theta_h and tilde_theta_h
  geom_line(
    aes(x = K, y = error, group = method)
  ) +
  geom_point(
    aes(x = K, y = error, shape = method)
  ) +
  labs(x = "K", y = "Error", title = "Width Equal Bins" ) +
  theme_bw()




# ***********************************
##   (3) mk(a1,C) vs mk(a0,C)   ----- 

# mk(a0,C) = E(M | ~M = k, A=0, C=c)
# .........................
# equal freq        .......

# mk(a0,C) vs mk(a1,C)
theta_h.freq.K2_K6 <- map(c(2, 6), ~{ theta_h(Large_sample, K = .x, equal = "freq")})
compare_mk_K2_K6_freq <- compare_M_K(theta_h.freq.K2_K6, 1, 2)

theta_h.freq.K2_K6_part <- map(c(2, 6), ~{ theta_h(Large_sample[1:1000,], K = .x, equal = "freq")})
compare_mk_K2_K6_freq_part <- compare_M_K(theta_h.freq.K2_K6_part, 1, 2)


compare_mk_K2_K6_freq <- compare_mk_K2_K6_freq +
  scale_y_continuous(limits = c(0,2))

compare_mk_K2_K6_freq_part <- compare_mk_K2_K6_freq_part +
  scale_y_continuous(limits = c(0,2))

ggarrange(
  compare_mk_K2_K6_freq,
  compare_mk_K2_K6_freq_part,
  nrow = 1,
  labels = c("Full sample: n = 1e6", "Part sample: n = 1000"),
  label.x = c(0.02, 0.02),
  label.y = c(1.02, 1.02),
  font.label = list(size = 12, face = "bold")
)

ggsave(
  filename = "simulation/simu2_adv_data_dist/output/pictures/compare_mk_K2_K6_freq.png",
  plot     = compare_mk_K2_K6_freq,
  width    = 11,
  height   = 11,
  units    = "in",
  dpi      = 1000
)

# delta_h(P)(c)
delta_h_Pc_K2.freq <- theta_h.freq.K2_K6[[1]]$combination[, .( weighted_sum = sum((out_reg - seq_reg) * p_tilde_M_given_A0_C) ), by = C][order(C)]
delta_h_Pc_K6.freq <- theta_h.freq.K2_K6[[2]]$combination[, .( weighted_sum = sum((out_reg - seq_reg) * p_tilde_M_given_A0_C) ), by = C][order(C)]

# transpose so rows are quantities, columns are C
delta_h_Pc_tab_wide.freq <- data.table( row = c( "K = 2", "K = 6"),
  rbind(delta_h_Pc_K2.freq$weighted_sum, delta_h_Pc_K6.freq$weighted_sum)
)
setnames(delta_h_Pc_tab_wide.freq, c("row", paste0("C = ", delta_h_Pc_K2.freq$C)))

gt_tbl <- delta_h_Pc_tab_wide.freq |>
  gt::gt(rowname_col = "row") |>
  gt::fmt_number(
    columns = everything(),
    decimals = 3
  )|> gt::as_latex()
cat(gt_tbl)



# .........................
# equal width        ......

# mk(a0,C) vs mk(a1,C)
theta_h.width.K2_K3_K6_K10 <- map(c(2, 3, 6, 10), ~{ theta_h(Large_sample, K = .x, equal = "width")})

compare_mk_K2_K3_width <- compare_M_K(theta_h.width.K2_K3_K6_K10, 1, 2)
compare_mk_K2_K6_width <- compare_M_K(theta_h.width.K2_K3_K6_K10, 1, 3)
compare_mk_K3_K6_width <- compare_M_K(theta_h.width.K2_K3_K6_K10, 2, 3)
compare_mk_K6_K10_width <- compare_M_K(theta_h.width.K2_K3_K6_K10, 3, 4)
compare_mk_K3_K10_width <- compare_M_K(theta_h.width.K2_K3_K6_K10, 2, 4)


theta_h.width.K2_K3_K6_K10_part <- map(c(2, 3, 6, 10), ~{ theta_h(Large_sample[1:1000,], K = .x, equal = "width")})
compare_mk_K3_K6_width_part <- compare_M_K(theta_h.width.K2_K3_K6_K10_part, 2, 3)


compare_mk_K3_K6_width <- compare_mk_K3_K6_width +
  scale_y_continuous(limits = c(0,2))

compare_mk_K3_K6_width_part <- compare_mk_K3_K6_width_part +
  scale_y_continuous(limits = c(0,2))

ggarrange(
  compare_mk_K3_K6_width,
  compare_mk_K3_K6_width_part,
  nrow = 1,
  labels = c("Full sample: n = 1e6", "Part sample: n = 1000"),
  label.x = c(0.02, 0.02),
  label.y = c(1.02, 1.02),
  font.label = list(size = 12, face = "bold")
)

ggsave(
  filename = "simulation/simu2_adv_data_dist/output/pictures/compare_mk_K2_K6_width.png",
  plot     = compare_mk_K2_K6_width,
  width    = 11,
  height   = 11,
  units    = "in",
  dpi      = 1000
)

# delta_h(P)(c)
delta_h_Pc_K2.width <- theta_h.width.K2_K3_K6[[1]]$combination[, .( weighted_sum = sum((out_reg - seq_reg) * p_tilde_M_given_A0_C) ), by = C][order(C)]
delta_h_Pc_K3.width <- theta_h.width.K2_K3_K6[[2]]$combination[, .( weighted_sum = sum((out_reg - seq_reg) * p_tilde_M_given_A0_C) ), by = C][order(C)]
delta_h_Pc_K6.width <- theta_h.width.K2_K3_K6[[3]]$combination[, .( weighted_sum = sum((out_reg - seq_reg) * p_tilde_M_given_A0_C) ), by = C][order(C)]

# transpose so rows are quantities, columns are C
delta_h_Pc_tab_wide.width <- data.table( row = c( "K = 2", "K = 3", "K = 6"),
                                   rbind(delta_h_Pc_K2.width$weighted_sum, delta_h_Pc_K3.width$weighted_sum, delta_h_Pc_K6.width$weighted_sum)
)
setnames(delta_h_Pc_tab_wide.width, c("row", paste0("C = ", delta_h_Pc_K2.width$C)))

gt_tbl <- delta_h_Pc_tab_wide.width |>
  gt::gt(rowname_col = "row") |>
  gt::fmt_number(
    columns = everything(),
    decimals = 3
  )|> gt::as_latex()
cat(gt_tbl)






# *********************************
## (4) covariance              ----- 

# .........................
# equal freq        .......

Large_sample_C0_K2.freq <- build_bin_quantities_true(Large_sample, equal = "freq", K = 2)[C == 0,][, K:= 2]
Large_sample_C0_K6.freq <- build_bin_quantities_true(Large_sample, equal = "freq", K = 6)[C == 0,][, K:= 6]

all_dt.freq <- rbind(Large_sample_C0_K2.freq, Large_sample_C0_K6.freq)

stats_dt_C0_K2.freq <- Large_sample_C0_K2.freq[ , .( cov_val = cov(mu_m_a1_c, r_k_m_c),
                                           rho_val = cor(mu_m_a1_c, r_k_m_c) ), 
                                           by = .(tilde_M, C, K)]
stats_dt_C0_K6.freq <- Large_sample_C0_K6.freq[ , .( cov_val = cov(mu_m_a1_c, r_k_m_c),
                                           rho_val = cor(mu_m_a1_c, r_k_m_c) ),
                                      by = .(tilde_M, C, K)]

stats_dt.freq <- rbind(
  stats_dt_C0_K2.freq,
  stats_dt_C0_K6.freq
)[, lab := paste0("cov", tilde_M, " = ", sprintf("%.2f", cov_val))]

pos_dt.freq <- all_dt.freq[
  ,
  .(
    x = median(mu_m_a1_c),
    y = pmin(quantile(r_k_m_c, 0.90), 28)
  ),
  by = .(K, tilde_M)
]

pos_dt.freq <- merge(
  pos_dt.freq,
  stats_dt.freq,
  by = c("K", "tilde_M")
)

ggplot(
    all_dt.freq,
    aes(
      x = mu_m_a1_c,
      y = r_k_m_c,
      color = factor(tilde_M)
    )
  ) +
  ylim(c(0,30)) +
  geom_point(size = 1.2, alpha = 0.7) +
  geom_label_repel(
    data = pos_dt.freq,
    aes(
      x = x,
      y = y,
      label = lab,
      color = factor(tilde_M)
    ),
    inherit.aes = FALSE,
    show.legend = FALSE,
    fill = "white",
    size = 4.5,
    fontface = "bold",
    box.padding = 0.7,
    point.padding = 0.4,
    min.segment.length = 0,
    max.overlaps = Inf,
    force = 8,
    seed = 617,
    segment.color = "grey40",
    segment.linewidth = 0.4
  ) +
  facet_wrap(
    ~ K,
    scales = "fixed",
    nrow = 1,
    labeller = labeller(K = function(x) paste0("K = ", x))
  ) +
  coord_cartesian(ylim = c(0, 30), clip = "off") +
  labs(
    x = expression(mu(M, a[1], c)),
    y = expression(r[k](M ~ "|" ~ c)),
    color = bquote(tilde(M) ~ "bins")
  ) +
  theme_bw(base_size = 22) +
  theme(
    legend.position = "top",
    panel.grid = element_blank(),
    plot.margin = margin(10, 25, 10, 10)
  ) +
  guides(
    color = guide_legend(
      nrow = 1,
      override.aes = list(size = 6, alpha = 1)
    )
  ) -> fig_covariance_C0.freq

ggsave(
  filename = "simulation/simu2_adv_data_dist/output/pictures/fig_covariance_C0.freq.png",
  plot = fig_covariance_C0.freq,
  width = 10,
  height = 6.5,
  units = "in",
  dpi = 1000
)


# .........................
# equal width        ......

Large_sample_C0_K2.width <- build_bin_quantities_true(Large_sample, equal = "width", K = 2)[C == 0,][, K:= 2]
Large_sample_C0_K6.width <- build_bin_quantities_true(Large_sample, equal = "width", K = 6)[C == 0,][, K:= 6]

all_dt.width <- rbind(Large_sample_C0_K2.width, Large_sample_C0_K6.width)

stats_dt_C0_K2.width <- Large_sample_C0_K2.width[ , .( cov_val = cov(mu_m_a1_c, r_k_m_c),
                                                     rho_val = cor(mu_m_a1_c, r_k_m_c) ), 
                                                by = .(tilde_M, C, K)]
stats_dt_C0_K6.width <- Large_sample_C0_K6.width[ , .( cov_val = cov(mu_m_a1_c, r_k_m_c),
                                                     rho_val = cor(mu_m_a1_c, r_k_m_c) ),
                                                by = .(tilde_M, C, K)]

stats_dt.width <- rbind(
  stats_dt_C0_K2.width,
  stats_dt_C0_K6.width
)[, lab := paste0("cov", tilde_M, " = ", sprintf("%.2f", cov_val))]

pos_dt.width <- all_dt.width[
  ,
  .(
    x = median(mu_m_a1_c),
    y = pmin(quantile(r_k_m_c, 0.90), 28)
  ),
  by = .(K, tilde_M)
]

pos_dt.width <- merge(
  pos_dt.width,
  stats_dt.width,
  by = c("K", "tilde_M")
)

ggplot(
    all_dt.width,
    aes(
      x = mu_m_a1_c,
      y = r_k_m_c,
      color = factor(tilde_M)
    )
  ) +
  ylim(c(0,30)) +
  geom_point(size = 1.2, alpha = 0.7) +
  geom_label_repel(
    data = pos_dt.width,
    aes(
      x = x,
      y = y,
      label = lab,
      color = factor(tilde_M)
    ),
    inherit.aes = FALSE,
    show.legend = FALSE,
    fill = "white",
    size = 4.5,
    fontface = "bold",
    box.padding = 0.7,
    point.padding = 0.4,
    min.segment.length = 0,
    max.overlaps = Inf,
    force = 8,
    seed = 617,
    segment.color = "grey40",
    segment.linewidth = 0.4
  ) +
  facet_wrap(
    ~ K,
    scales = "fixed",
    nrow = 1,
    labeller = labeller(K = function(x) paste0("K = ", x))
  ) +
  coord_cartesian(ylim = c(0, 30), clip = "off") +
  labs(
    x = expression(mu(M, a[1], c)),
    y = expression(r[k](M ~ "|" ~ c)),
    color = bquote(tilde(M) ~ "bins")
  ) +
  theme_bw(base_size = 22) +
  theme(
    legend.position = "top",
    panel.grid = element_blank(),
    plot.margin = margin(10, 25, 10, 10)
  ) +
  guides(
    color = guide_legend(
      nrow = 1,
      override.aes = list(size = 6, alpha = 1)
    )
  ) -> fig_covariance_C0.width

ggsave(
  filename = "simulation/simu2_adv_data_dist/output/pictures/fig_covariance_C0.width.png",
  plot = fig_covariance_C0.width,
  width = 10,
  height = 9.8,
  units = "in",
  dpi = 1000
)



# # *********************************
# ## (5) wk(C)                  -----
# 
# wk_C_square_max <- map_dfr(tilde_theta_h.list, ~{
#   
#   wk_C_square_dt <- .x$combination[ , .(C,  wk_C)][ , wk_C_square := wk_C^2]
#   wk_C_square_max <- wk_C_square_dt[, .(wk_C_square_max = max(wk_C_square)), by=C]
#   
#   out <- wk_C_square_max[, K:=.x$est$K]
#   return(out)
# })
# 
# ggplot(wk_C_square_max, aes(x = K, y = wk_C_square_max)) +
#   geom_line(color = "black", linewidth = 1) +
#   facet_wrap(~ C, nrow = 1) +
#   labs(
#     x = "K",
#     y = "wk_C_square",
#     title = "max wk_C_square as K increases"
#   ) +
#   scale_y_continuous(n.breaks = 50) + 
#   theme_bw() 
# 
# 
# 
# # ************************************************
# ## (6) RkC.                      ----
# 
# 
# Rk_C <- function(list, N1, N2){
#   K1 = list[[N1]]$est$K
#   K2 = list[[N2]]$est$K
#   K1_dt <- list[[N1]]$combination; K1_dt[, K:= K1]
#   K2_dt <- list[[N2]]$combination; K2_dt[, K:= K2]
#   
#   compare_R <- rbind(K1_dt, K2_dt) 
#   DT <- compare_R[, .(C, tilde_M, K, abs_R_C = abs(R_C) )]
#   
#   DT[, `:=`(
#     x0 = fifelse(K == K2, tilde_M - 1, (tilde_M - 1) * (K2 / K1)),
#     x1 = fifelse(K == K2, tilde_M,      tilde_M       * (K2 / K1)),
#     grp = factor(K,
#                  levels = c(K1, K2),
#                  labels = paste0("K=", c(K1, K2))))]
#   
#   # draw: K=10 (black dashed), K=3 (red solid), facet by C
#   cols <- setNames(c("red", "blue"), paste0("K=", c(K1, K2)))  # red = K1 (top), blue = K2 (bottom)
#   
#   ggplot(DT, aes(y = abs_R_C, color = grp)) +
#     geom_segment(aes(x = x0, xend = x1, yend = abs_R_C), linewidth = 0.8) +
#     facet_wrap(~ C, ncol = 1, scales = "free_y") +
#     scale_color_manual(values = cols) +
#     scale_x_continuous(
#       name   = paste0("tilde_M bins (K = ", K2, ")"),
#       breaks = 0:K2,
#       limits = c(0, K2),
#       sec.axis = sec_axis(
#         ~ . / (K2 / K1),
#         breaks = 0:K1,
#         name   = paste0("tilde_M bins (K = ", K1, ")")
#       )
#     ) +
#     labs(y = "R_C") +
#     theme_bw(base_size = 13) 
# }
# 
# 
# Rk_C(tilde_theta_h.list, 2, 10)
