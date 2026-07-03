# ***********************************************************
#      Summarize and analyze simulation results        ----
# ***********************************************************
# Correct-specification scenario
# Figure 3
# performance when n increases
# ***********************************************************
freshr::freshr()

# Packages
pacman::p_load(tidyverse, gt)
# Load data
load(here::here("simulation/simu2_adv_data_dist/output/hpc_data/simu_correct_specification/simu.correct.results.Rdata"))

# 
simu.results$true <- 1.564
simu.summary <- 
  simu.results |> 
  mutate(error = est - true) |> 
  group_by(estimator, K, equal, n) |>  
  summarise(
    mean = mean(est),
    
    bias = mean(error),
    sd_error = sd(error),
    
    var_est = var(est)
    ) |> 
  ungroup()


simu.summary.width <- simu.summary |> filter(equal == "width") 
simu.summary.freq <- simu.summary |> filter(equal == "freq")


# ************************************
#           trends with n        -----
# ************************************

# Overall check 
simu.summary |> filter(K %in% c(2, 3, 5, 10), 
                       n %in% c(500, 5000, 50000)) |>
  ggplot( aes(x = n, y = bias, color = estimator)) +
  geom_errorbar(aes(ymin = bias - sd_error,
                    ymax = bias + sd_error),
                width = 0.3,     # width of caps
                linewidth  = 1.8)+
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_line(linewidth  = 1.8) +
  geom_point() +
  scale_x_log10(
    breaks = c(500, 5000, 50000),
    labels = c("500", "5,000", "50,000")
  ) +
  facet_wrap(~ equal + K, nrow = 2, scales = "fixed") +
  scale_color_manual(
    name = "Estimator",
    values = c( theta_h = "#F8766D",
                tilde_theta_h = "#00BFC4"),
    labels = c(expression(psi[h](hat(Q)) ),
               expression(tilde(psi)[h](hat(Q)))) ) +
  labs(x = "n", y = "Bias") +
  theme_bw(base_size = 30) + 
  theme(legend.position = "top",
        panel.grid = element_blank(),
        legend.title  = element_text(size = 35),
        legend.text  = element_text(size = 35))+
  guides(color = guide_legend( override.aes = list(linewidth = 5, size = 6)))  



# ..............................
##   1. equal frequency    -----
simu.summary.freq |> filter(K %in% c(2, 3, 5, 10), 
                            n %in% c(500, 5000, 50000)) |>
  ggplot( aes(x = n, y = bias, color = estimator)) +
  geom_errorbar(aes(ymin = bias - sd_error,
                    ymax = bias + sd_error),
                width = 0.3,     # width of caps
                linewidth  = 1.8)+
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_line(linewidth  = 1.8) +
  geom_point() +
  scale_x_log10(
    breaks = c(500, 5000, 50000),
    labels = c("500", "5,000", "50,000")
  ) +
  facet_wrap(~ K, nrow = 1, scales = "fixed") +
  scale_color_manual(
    name = "Estimator",
    values = c( theta_h = "#F8766D",
                tilde_theta_h = "#00BFC4"),
    labels = c(expression(psi[h](hat(Q)) ),
               expression(tilde(psi)[h](hat(Q)))) ) +
  labs(x = "n", y = "Bias") +
  theme_bw(base_size = 30) + 
  theme(legend.position = "top",
        panel.grid = element_blank(),
        legend.title  = element_text(size = 35),
        legend.text  = element_text(size = 35))+
  guides(color = guide_legend( override.aes = list(linewidth = 5, size = 6)))  -> fig_plugin_trends_n_freq

fig_plugin_trends_n_freq


ggsave(filename = "simulation/simu2_adv_data_dist/output/pictures/fig_plugin_trends_n_freq.png",
       plot     = fig_plugin_trends_n_freq,
       width    = 15,
       height   = 8,
       units    = "in",
       dpi      = 300)



# ..............................
##   2. equal width        -----
simu.summary.width |> filter(K %in% c(2, 3, 5, 10), 
                             n %in% c(500, 5000, 50000)) |>
  ggplot(aes(x = n, y = bias, color = estimator)) +
  geom_errorbar(aes(ymin = bias - sd_error,
                    ymax = bias + sd_error),
                width = 0.3,     # width of caps
                linewidth  = 1.8)+
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_line(linewidth  = 1.8) +
  geom_point() +
  scale_x_log10(
    breaks = c(500, 5000, 50000),
    labels = c("500", "5,000", "50,000")
  ) +
  facet_wrap(~ K, nrow = 1, scales = "fixed") +
  scale_color_manual(
    name = "Estimator",
    values = c( theta_h = "#F8766D",
                tilde_theta_h = "#00BFC4"),
    labels = c(expression(psi[h](hat(Q)) ),
               expression(tilde(psi)[h](hat(Q)))) ) +
  labs(x = "n", y = "Bias") +
  theme_bw(base_size = 30) + 
  theme(legend.position = "top",
        panel.grid = element_blank(),
        legend.title  = element_text(size = 35),
        legend.text  = element_text(size = 35))+
  guides(color = guide_legend( override.aes = list(linewidth = 5, size = 6))) -> fig_plugin_trends_n_width
fig_plugin_trends_n_width

ggsave(filename = "simulation/simu2_adv_data_dist/output/pictures/fig_plugin_trends_n_width.png",
       plot     = fig_plugin_trends_n_width,
       width    = 15,
       height   = 8,
       units    = "in",
       dpi      = 300)



