# ***********************************************************
#      Summarize and analyze simulation results        ----
# ***********************************************************
# Correct-specification scenario
# Figure 4
# performance when K increases
# ***********************************************************
freshr::freshr()
# Packages
pacman::p_load(tidyverse, gt, ggpubr)

# ***********************************************************
# Scenario parameters
# Case 1
n     = 5000
equal = "freq"

# Case 2
n     = 5000
equal = "width"


# Case 3
n     = 500
equal = "freq"

# ***********************************************************


# Load data
load(paste0(here::here("simulation/simu2_adv_data_dist/output/hpc_data/simu_correct_specification/boots.simu.results"),
            ".n", n, ".", equal, ".Rdata"))

# 
boots.simu.results$true <- 1.564
boots.simu.summary <- 
  boots.simu.results |> 
  mutate(error = est - true,
         coverage = ifelse( (CI_low <= true) & (CI_up >= true), 1, 0)) |> 
  group_by(estimator, K, n) |>  
  summarise(
    valid_n = n(),
    
    mean = mean(est),
    
    # E(\hat{theta} - theta)
    bias = mean(error),
    sd_error = sd(error),
    # E(\hat{theta} - theta)^2
    mse = mean(error^2),
    # var(\hat{theta})
    mean_boot_var = mean(boot_var),
    var_est = var(est),
    # Coverage rate
    coverage_rate = mean(coverage)
  ) |> ungroup() |> filter(valid_n >= 999)  
# When (K > 60), it may be difficult for (n = 500) to consistently provide enough samples in each bin

if(equal == "width"){
  boots.simu.summary <- boots.simu.summary |> filter(K <= 50)
} 
# ************************************
#        trends with n        -----
# ************************************

estimator_scale <-
  scale_color_manual(
    name = "Estimator",
    values = c(
      theta_h = "#F8766D",
      tilde_theta_h = "#00BFC4"
    ),
    labels = c(
      expression(psi[h](hat(Q))),
      expression(tilde(psi)[h](hat(Q)))
    )
  )


boots.simu.summary |> 
  ggplot( aes(x = K, y = abs(bias), color = estimator) ) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_line(linewidth = 1.2) +
  geom_point() +
  labs(x = "K", y = "Absolute Bias", color = "Estimator") +
  estimator_scale + 
  theme_bw(base_size = 18) +
  theme( legend.position = "top",
         panel.grid = element_blank(),
         legend.title = element_text(size = 22),
         legend.text  = element_text(size = 22))+
  guides(color = guide_legend( override.aes = list(linewidth = 2, size = 4)))-> plugin.bias



boots.simu.summary |> 
  ggplot( aes( x = K, y = var_est, color = estimator)) +
  geom_line(linewidth = 1.2) +
  geom_point() +
  labs(x = "K", y = "Variance", color = "Estimator") +
  estimator_scale +
  theme_bw(base_size = 18) +
  theme( legend.position = "top",
         panel.grid = element_blank(),
         legend.title = element_text(size = 22),
         legend.text  = element_text(size = 22))+
  guides(color = guide_legend( override.aes = list(linewidth = 2, size = 4))) -> plugin.var


boots.simu.summary |> 
  ggplot( aes( x = K, y = mse, color = estimator )) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_line(linewidth = 1.2) +
  geom_point() +
  labs(x = "K", y = "MSE", color = "Estimator") +
  estimator_scale +
  theme_bw(base_size = 18) +
  theme( legend.position = "top",
         panel.grid = element_blank(),
         legend.title = element_text(size = 22),
         legend.text  = element_text(size = 22))+
  guides(color = guide_legend( override.aes = list(linewidth = 2, size = 4))) -> plugin.mse


boots.simu.summary |>  
  ggplot( aes( x = K, y = coverage_rate, color = estimator)) +
  geom_hline(yintercept = 0.95, linetype = "dashed", color = "red") +
  geom_line(linewidth = 1.2) +
  geom_point() +
  theme_bw(base_size = 15) + 
  theme(legend.position = "top", 
        legend.text = element_text(size = 14)) + 
  labs(x = "K", y = "Coverage", color = "Estimator") +
  estimator_scale + 
  theme_bw(base_size = 18) +
  theme( legend.position = "top",
         panel.grid = element_blank(),
         legend.title = element_text(size = 22),
         legend.text  = element_text(size = 22))+
  guides(color = guide_legend( override.aes = list(linewidth = 2, size = 4))) -> plugin.coverage


ggarrange(
  plugin.bias, plugin.var,
  plugin.mse, plugin.coverage,
  ncol = 2, nrow = 2,
  common.legend = TRUE,
  legend = "top") -> fig.plugin.summary


ggsave(filename = paste0("simulation/simu2_adv_data_dist/output/pictures/fig.plugin.summary", ".n", n, ".", equal,".png"),
       plot     = fig.plugin.summary,
       width    = 10,
       height   = 8,
       units    = "in",
       dpi      = 300)



