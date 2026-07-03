# ***********************************************************
#      Summarize and analyze simulation results        ----
# ***********************************************************
# # Misspecification under different conditions
# Figure 5
# ***********************************************************

freshr::freshr()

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

pacman::p_load(tidyverse, gt, ggpubr)
# Load data
load(paste0(here::here("simulation/simu2_adv_data_dist/output/hpc_data/simu_misspecification/boots.mis.simu.results"),
            ".n", n, ".", equal, ".Rdata"))

# 
boots.mis.simu.results$true <- 1.564

boots.mis.simu.results <- boots.mis.simu.results |> mutate(
  condition = case_when(condition == "con1" ~ "condition1",
                        condition == "con2" ~ "condition2",
                        condition == "con3" ~ "condition3",
                        T ~ condition)
  )


boots.mis.simu.results.summary <- 
  boots.mis.simu.results |> 
  mutate(error = est - true,
         coverage = ifelse( (CI_low <= true) & (CI_up >= true), 1, 0)) |> 
  group_by(n, estimator, onestepFrom, condition, method, K, equal) |> 
  summarise(
    valid_n = n(),
    
    # E(\hat{theta} - theta)
    bias = mean(error),
    sd_error = sd(error),
    # E(\hat{theta} - theta)^2
    mse = mean(error^2),
    # var(\hat{theta})
    var_est = var(est),
    # Coverage rate
    coverage_rate = mean(coverage)
    ) |> ungroup()|> filter(valid_n >= 999)  



# *************************************************
#    Compare one-step and plug-in estimators    ----
# *************************************************

all.summary <- boots.mis.simu.results.summary |>
  mutate(type2 = paste0(estimator,"_", method, "_", onestepFrom)) |> 
  filter(type2 != "tilde_theta_h_plugin_theta_h") 

table(all.summary$type2)
# Desired legend order
ord <- c(
  "theta_h_plugin_NA",
  "theta_h_one_step_NA",
  "tilde_theta_h_plugin_theta",
  "tilde_theta_h_one_step_theta_h",
  "tilde_theta_h_one_step_theta"
)

# Set colors: 2 reds + 3 blues (feel free to tweak shades)
cols <- c(
  theta_h_plugin_NA            = "#F8766D",  # red-ish
  theta_h_one_step_NA          = "#D95F02",  # red-ish (darker)
  tilde_theta_h_plugin_theta   = "#2C7FB8",  # blue/cyan-ish
  tilde_theta_h_one_step_theta_h = "#00BFC4",   # blue (darker) 
  tilde_theta_h_one_step_theta = "#3333FF" # blue
)

# Shapes for the type2 mapping
shps <- c(
  theta_h_plugin_NA              = 16,  # solid circle
  theta_h_one_step_NA            = 1,    # open circle
  tilde_theta_h_plugin_theta     = 3,  # square
  tilde_theta_h_one_step_theta_h = 15,   # plus
  tilde_theta_h_one_step_theta   = 17  # triangle
)

# Legend labels in plotmath syntax
labs_expr <- c(
  theta_h_plugin_NA              = expression(psi[h](hat(Q))),
  theta_h_one_step_NA            = expression(bgroup("", psi[h]^"+", "")(hat(Q))),
  tilde_theta_h_plugin_theta     = expression(tilde(psi)[h](hat(Q))),
  tilde_theta_h_one_step_theta_h = expression(bgroup("", tilde(psi)[h[1]]^"+", "")(hat(Q))),
  tilde_theta_h_one_step_theta   = expression(bgroup("", tilde(psi)[h[2]]^"+", "")(hat(Q)))
)


all.summary |>
  ggplot(aes(x = K, y = abs(bias), color = type2, shape = type2, group = type2)) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_line() +
  geom_point() +
  facet_wrap(~ condition, scales = "fixed", nrow = 1) +
  labs(x = "K", y = "Absolute Bias", color = "Estimator", shape = "Estimator") +
  scale_color_manual(breaks = ord, values = cols, labels = labs_expr) +
  scale_shape_manual(breaks = ord, values = shps, labels = labs_expr) +
  theme_bw(base_size = 18) +
  theme( legend.position = "top",
         panel.grid = element_blank(),
         legend.title = element_text(size = 22),
         legend.text  = element_text(size = 22))+
  guides(color = guide_legend( override.aes = list(linewidth = 2, size = 4))) -> all.bias



all.summary |>
  ggplot(aes(x = K, y = var_est, color = type2, shape = type2, group = type2)) +
  geom_line() +
  geom_point() +
  facet_wrap(~ condition, scales = "free", nrow = 1) +
  labs(x = "K", y = "Variance", color = "Estimator", shape = "Estimator") +
  scale_color_manual(breaks = ord, values = cols, labels = labs_expr) +
  scale_shape_manual(breaks = ord, values = shps, labels = labs_expr) +
  theme_bw(base_size = 18) +
  theme( legend.position = "top",
         panel.grid = element_blank(),
         legend.title = element_text(size = 22),
         legend.text  = element_text(size = 22))+
  guides(color = guide_legend( override.aes = list(linewidth = 2, size = 4))) -> all.var



all.summary |>
  ggplot(aes(x = K, y = mse, color = type2, shape = type2, group = type2)) +
  geom_line() +
  geom_hline(yintercept = 0, linetype = "dashed", color = "red") +
  geom_point() +
  facet_wrap(~ condition, scales = "free", nrow = 1) +
  labs(x = "K", y = "MSE", color = "Estimator", shape = "Estimator") +
  scale_color_manual(breaks = ord, values = cols, labels = labs_expr) +
  scale_shape_manual(breaks = ord, values = shps, labels = labs_expr) +
  theme_bw(base_size = 18) +
  theme( legend.position = "top",
         panel.grid = element_blank(),
         legend.title = element_text(size = 22),
         legend.text  = element_text(size = 22))+
  guides(color = guide_legend( override.aes = list(linewidth = 2, size = 4)))-> all.mse


all.summary |>
  ggplot(aes(x = K, y = coverage_rate, color = type2, shape = type2, group = type2)) +
  geom_hline(yintercept = 0.95, linetype = "dashed", color = "red") +
  geom_line() +
  geom_point() +
  facet_wrap(~ condition, scales = "fixed", nrow = 1) +
  labs(x = "K", y = "Coverage", color = "Estimator", shape = "Estimator") +
  scale_color_manual(breaks = ord, values = cols, labels = labs_expr) +
  scale_shape_manual(breaks = ord, values = shps, labels = labs_expr) +
  theme_bw(base_size = 18) +
  theme( legend.position = "top",
         panel.grid = element_blank(),
         legend.title = element_text(size = 22),
         legend.text  = element_text(size = 22))+
  guides(color = guide_legend( override.aes = list(linewidth = 2, size = 4))) -> all.coverage



ggarrange(
  all.bias, all.var,
  all.mse, all.coverage,
  ncol = 1, nrow = 4,
  common.legend = TRUE,
  legend = "top"
) -> fig.all.summary


       
ggsave(filename = paste0("simulation/simu2_adv_data_dist/output/pictures/fig.all.summary", ".n", n, ".", equal,".png"),
       plot     = fig.all.summary,
       width    = 18,
       height   = 13,
       units    = "in",
       dpi      = 300)

