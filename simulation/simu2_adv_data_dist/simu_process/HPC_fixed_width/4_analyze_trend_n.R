# ***********************************************************
#      Summarize and analyze simulation results        ----
# ***********************************************************
# For predefined fixed-width and fixed-frequency scenarios, we want to check the bias of the two plug-in estimators when n increases. 
# Correct-specification scenario
# performance when n increases
# ***********************************************************
freshr::freshr()

# Packages
pacman::p_load(tidyverse, gt)
# Load data
load(here::here("simulation/simu2_adv_data_dist/output/hpc_data/simu_fixed_width/fixed_width.simu.correct.results.Rdata"))

# 
fixed_width.simu.results$true <- 1.564
simu.summary <- 
  fixed_width.simu.results |> 
  mutate(error = est - true) |> 
  group_by(estimator, K, n) |>  
  summarise(
    mean = mean(est),
    
    bias = mean(error),
    sd_error = sd(error)
  ) |> 
  ungroup()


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
  facet_wrap(~   K, nrow = 1, scales = "fixed") +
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
  guides(color = guide_legend( override.aes = list(linewidth = 5, size = 6)))  -> fig_plugin_trends_n_fixed_width




ggsave(filename = "simulation/simu2_adv_data_dist/output/pictures/fig_plugin_trends_n_fixed_width.png",
       plot     = fig_plugin_trends_n_fixed_width,
       width    = 15,
       height   = 8,
       units    = "in",
       dpi      = 300)



