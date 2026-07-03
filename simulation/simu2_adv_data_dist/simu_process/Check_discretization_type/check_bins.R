## *************************************************************
## Diagnostic plots for mediator discretization
## Plots:
## 1. m_k(a1,c) - m_k(a0,c)
## 2. mu'_m{m_k(a1,c),a1,c} * {m_k(a1,c)-m_k(a0,c)} * g_k(a0,c)
## 3. Histogram + density of M
## *************************************************************

pacman::p_load(data.table, ggplot2, scales, truncnorm)

source(here::here("simulation/simu2_adv_data_dist/DGP/2_DGP_strongA_nonlinearM.R"))

## *****************************
## User settings           ----
## *****************************

set.seed(617)
Large_sample <- simulate_data2(n = 10e5)

c_val <- 0
a1 <- 1
a0 <- 0

M_vec <- Large_sample$M

M_median <- median(M_vec)
M_midrange <- (min(M_vec) + max(M_vec)) / 2

## *****************************
## DGP functions           ----
## *****************************

eta <- function(a, c) {
  -0.6 * c + 2 * a + 0.5 * a * c
}

mu_m_prime <- function(m, a, c) {
  0.75 * a + 0.20 * c^2 + 0.3 * m^2
}

## *****************************
## Smooth empirical CDF of M ----
## *****************************

M_sort <- sort(M_vec)

cdf_dt <- data.table(
  x = M_sort,
  p = seq_along(M_sort) / length(M_sort)
)[, .(p = max(p)), by = x]

F_M <- approxfun(
  x = cdf_dt$x,
  y = cdf_dt$p,
  yleft = 0,
  yright = 1
)

find_width <- function(mid, prop, F_fun, upper_bound) {
  obj_fun <- function(w) {
    F_fun(mid + w / 2) - F_fun(mid - w / 2) - prop
  }
  
  if (obj_fun(1e-8) >= 0) return(1e-8)
  if (obj_fun(upper_bound) < 0) return(NA_real_)
  
  tryCatch(
    uniroot(obj_fun, interval = c(1e-8, upper_bound))$root,
    error = function(e) NA_real_
  )
}

## *****************************
## Build grid
## x = exact midpoint of bin
## y = bin proportion
## lower = mid - width / 2
## upper = mid + width / 2
## *****************************

mid_grid <- seq(
  as.numeric(quantile(M_vec, 0.02)),
  as.numeric(quantile(M_vec, 0.98)),
  length.out = 120
)

prop_grid <- seq(0.01, 0.80, length.out = 120)

dt_plot <- CJ(
  mid = mid_grid,
  prop = prop_grid
)

width_upper_bound <- 2 * max(
  abs(mid_grid - min(M_vec)),
  abs(max(M_vec) - mid_grid)
)

dt_plot[, width := purrr::map2_dbl(
  mid,
  prop,
  ~ find_width(
    mid = .x,
    prop = .y,
    F_fun = F_M,
    upper_bound = width_upper_bound
  )
)]

dt_plot <- dt_plot[!is.na(width)]

dt_plot[, lower := mid - width / 2]
dt_plot[, upper := mid + width / 2]

## *****************************
## Within-bin conditional means
## M | A = a, C = c, lower < M < upper
## *****************************

dt_plot[, m_a1 := truncnorm::etruncnorm(
  a = lower,
  b = upper,
  mean = eta(a1, c_val),
  sd = 1
)]

dt_plot[, m_a0 := truncnorm::etruncnorm(
  a = lower,
  b = upper,
  mean = eta(a0, c_val),
  sd = 1
)]

dt_plot[, diff_m := m_a1 - m_a0]

## *****************************
## First-order approximation term
## *****************************

dt_plot[, mu_prime := mu_m_prime(
  m = m_a1,
  a = a1,
  c = c_val
)]

dt_plot[, g_a0 :=
          pnorm(upper, mean = eta(a0, c_val), sd = 1) -
          pnorm(lower, mean = eta(a0, c_val), sd = 1)
]

dt_plot[, first_order_term := mu_prime * diff_m * g_a0]

## *****************************
## Helper for heatmaps      ----
## *****************************

add_reference_lines <- function(p, data) {
  p +
    geom_vline(
      xintercept = M_median,
      linetype = "dashed",
      linewidth = 1.2,
      color = "red"
    ) +
    geom_vline(
      xintercept = M_midrange,
      linetype = "dotted",
      linewidth = 1.2,
      color = "red"
    ) +
    annotate(
      "text",
      x = M_median,
      y = max(data$prop) * 0.98,
      label = "Median",
      angle = 90,
      hjust = 1,
      vjust = -0.4,
      size = 8,
      color = "red"
    ) +
    annotate(
      "text",
      x = M_midrange,
      y = max(data$prop) * 0.98,
      label = "Midrange",
      angle = 90,
      hjust = 1,
      vjust = -0.4,
      size = 8,
      color = "red"
    )
}

make_heatmap <- function(data, fill_var, fill_label, title_label="") {
  
  fill_lims <- quantile(
    data[[fill_var]],
    probs = c(0.02, 0.98),
    na.rm = TRUE
  )
  
  p <- ggplot(data, aes(x = mid, y = prop, fill = .data[[fill_var]])) +
    geom_tile() +
    geom_contour(
      aes(z = .data[[fill_var]]),
      color = "white",
      alpha = 0.5,
      bins = 10
    ) +
    scale_fill_viridis_c(
      option = "plasma",
      limits = fill_lims,
      oob = scales::squish,
      breaks = seq(
        floor(fill_lims[1] * 10) / 10,
        ceiling(fill_lims[2] * 10) / 10,
        by = 0.3
      ),
      labels = function(x) sprintf("%.1f", x),
      guide = guide_colorbar(
        barheight = unit(4, "cm"),
        barwidth = unit(0.5, "cm"),
        ticks = TRUE
      )
    ) +
    scale_x_continuous(
      breaks = seq(
        floor(min(dt_plot$mid) * 5) / 5,
        ceiling(max(dt_plot$mid) * 5) / 5,
        by = 0.5
      ),
      expand = c(0, 0)
    ) +
    scale_y_continuous(
      breaks = seq(0, 0.8, by = 0.1),
      labels = scales::percent_format(accuracy = 1),
      expand = c(0, 0)
    ) +
    labs(
      x = "Midpoint of bin",
      y = "Bin proportion",
      fill = fill_label,
      title = title_label
    ) +
    theme_bw(base_size = 28) +
    theme(
      panel.grid = element_blank(),
      panel.background = element_rect(fill = "white", color = NA),
      plot.background = element_rect(fill = "white", color = NA)
    )
  
  p <- add_reference_lines(p, data)
  
  p
}

## *************************************
## Plot 1: m_k(a1,c) - m_k(a0,c)  ----
## *************************************

p_diff_m <- make_heatmap(
  data = dt_plot,
  fill_var = "diff_m",
  fill_label = expression(atop(m[k](a[1], c), -m[k](a[0], c))),
  title_label = ""
)

p_diff_m

## *********************************
## Plot 2: first-order term   ----
## *********************************

p_first_order <- make_heatmap(
  data = dt_plot,
  fill_var = "first_order_term",
  fill_label = expression(Delta["h,k"]^"*" * (Q)(c)),
  title_label = ""
)

p_first_order

## *************************************
## Plot 3: histogram + density of M  ----
## ************************************* 

desc_M <- psych::describe(M_vec)
skew_M <- desc_M$skew
kurt_M <- desc_M$kurtosis


note_lab <- paste0(
  "Skewness = ", sprintf("%.2f", skew_M), "\n",
  "Kurtosis = ", sprintf("%.2f", kurt_M)
)

p_M_density <- ggplot(data.table(M = M_vec), aes(x = M)) +
  geom_histogram(
    aes(y = after_stat(density)),
    bins = 35,
    fill = "grey85",
    color = "black",
    linewidth = 0.25,
    alpha = 0.85
  ) +
  geom_density(
    linewidth = 1.2,
    color = "black"
  ) +
  annotate(
    "label",
    x = Inf,
    y = Inf,
    label = note_lab,
    hjust = 1.05,
    vjust = 1.15,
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

p_M_density


## Save plots  ----
ggsave(
  filename = "simulation/simu2_adv_data_dist/output/pictures/plot_M_hist_density.png",
  plot = p_M_density,
  width = 6,
  height = 5,
  units = "in",
  dpi = 300
)

ggsave(
  filename = "simulation/simu2_adv_data_dist/output/pictures/bin_check_mk_difference.png",
  plot = p_diff_m,
  width = 12,
  height = 10,
  units = "in",
  dpi = 300
)

ggsave(
  filename = "simulation/simu2_adv_data_dist/output/pictures/bin_check_Delta_k.png",
  plot = p_first_order,
  width = 12,
  height = 10,
  units = "in",
  dpi = 300
)
