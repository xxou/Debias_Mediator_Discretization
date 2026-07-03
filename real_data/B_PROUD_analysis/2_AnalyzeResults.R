# **********************************
# Analyze results from HPC
# **********************************
# Display data
library(tidyverse)

load(here::here("real_data/output/PointEstimation.i.Rdata"))
load(here::here("real_data/output/boots.results.Rdata"))


# **********************
#   1. Estimator    ----
# **********************

results_g <- results.i |> map_dfr(~.x$out) |> filter(y.family == "gaussian")


gamma_seq_mean <- mean( results_g[results_g$estimator == "gamma_seq", ]$est )

results_g <- results_g |> filter(y.family == "gaussian") |> 
  mutate(est = if_else(estimator == "gamma_seq", gamma_seq_mean, est)
         ) 


# ,
# 

boots.summary <- boots.results |> group_by(estimator, K) |> 
  summarise(CI.low = quantile(est, 0.025),
            CI.high = quantile(est, 0.975),
            SE = sd(est))

results_plot <- results_g |> full_join(boots.summary, join_by(estimator, K)) |> 
  mutate(estimator = factor(estimator, levels = c("gamma_h", "gamma_tilde_h", "gamma_seq")))



# Plot
pd <- position_dodge(width = 0.25)

ggplot(results_plot, aes(x = K, y = est, color = estimator, shape = estimator)) +
  geom_errorbar(aes(ymin = CI.low, ymax = CI.high),
                linewidth = 1.2, width = 0.3, position = pd) +
  geom_point(size = 3, position = pd) +
  geom_line(aes(group = estimator), position = pd, linewidth = 1.2) +
  scale_color_manual(
    values = c(
      "gamma_h" = "#F8766D",        # red
      "gamma_tilde_h" = "#619CFF",  # blue
      "gamma_seq" = "#00BA38"       # green
    ),
    labels = c(
      expression(gamma[h](hat(Q))),
      expression(tilde(gamma)[h](hat(Q))),
      expression(gamma[s](hat(Q)))
    )
  ) +
  scale_shape_manual(
    values = c(16, 17, 15),
    labels = c(
      expression(gamma[h](hat(Q))),
      expression(tilde(gamma)[h](hat(Q))),
      expression(gamma[s](hat(Q)))
    )
  ) +
  labs(x = "K", y = "Estimate (95% CI)",
       color = "Estimator",
       shape = "Estimator") +
  theme_bw(base_size = 15) + 
  theme(legend.position = "top",
        panel.grid = element_blank(),
        legend.title  = element_text(size = 20),
        legend.text  = element_text(size = 20)) -> fig_B_data_est

ggsave(filename = "real_data/output/fig_B_data_est.png",
       plot     = fig_B_data_est,
       width    = 8,
       height   = 6,
       units    = "in",
       dpi      = 1000)

# **********************
#   2. Bin shifts   ----
# **********************


Mk_summary <- map_dfr(c(2, 3, 4, 5), function(K){
  cbind(results.i[[K-1]]$Mk_results, "K" = K)
}) |> mutate(M_shifts = mk_a1_c - mk_a0_c)


Mk_summary_K2 <- Mk_summary |> filter(K == 2) 

Mk_summary_K2 |>  group_by(k)|> summarise(median(M_shifts))
#FFCC33
#33CC66
ggplot(Mk_summary_K2, aes(x = M_shifts, fill = factor(k), color = factor(k))) +
  geom_histogram(aes(y = after_stat(density)),
                 bins = 30,
                 alpha = 0.3,
                 position = "identity") +
 # geom_density(linewidth = 1.2) +
  labs(
    x = "M_shifts",
    y = "Density",
    color = "k",
    fill = "k"
  ) +
  theme_bw(base_size = 18)



ggplot(Mk_summary_K2,  aes(x = M_shifts, fill = factor(k), color = factor(k))) +
  
  geom_histogram(aes(y = after_stat(density)),
                 bins = 40, alpha = 0.5,
                 position = "identity",
                 linewidth = 0.8) +
  geom_vline(xintercept = 9.45,
             linetype = "dashed",
             linewidth = 1,
             color = "blue") +
  geom_vline(xintercept = -24.5,
             linetype = "dashed",
             linewidth = 1 ,
             color = "blue") +
  geom_vline(xintercept = 0,
             linewidth = 1,
             color = "red") +
  # Annotations
  annotate("text",
           x = 9.45, y = 0.12, hjust = -0.1,
           label = "Median1 = 9.45",
           size = 5) +
  
  annotate("text",
           x = -24.5, y = 0.12,hjust = -0.1,
           label = "Median2 = -24.5",
           size = 5) +
  scale_fill_manual(
    values = c("tilde_M_1" = "#FFCC33",   # soft yellow
               "tilde_M_2" = "#35B779"),  # elegant green
    labels = c("1", "2"),
    name = expression(tilde(M) ~ "bins  (K = 2)")
  ) +
  
  scale_color_manual(
    values = c("1" = "#FDE725",
               "2" = "#35B779"),
    guide = "none"   # removes outline legend
  ) +
  scale_x_continuous(
    breaks = seq(
      floor(min(Mk_summary_K2$M_shifts)),
      ceiling(max(Mk_summary_K2$M_shifts)),
      by = 5
    )) +
  labs(
    x = expression(hat(m)[k](a[1], C[i]) -
                     hat(m)[k](a[0], C[i])),
    y = "Density",
    color = "") +
  theme_bw(base_size = 15) +
  theme(
    legend.position = "top",
    panel.grid = element_blank(),
    legend.title = element_text(size = 18),
    legend.text  = element_text(size = 18)
  ) -> fig_B_data_M_shifts

ggsave(filename = "real_data/output/fig_B_data_M_shifts.png",
       plot     = fig_B_data_M_shifts,
       width    = 12,
       height   = 6,
       units    = "in",
       dpi      = 1000)
  