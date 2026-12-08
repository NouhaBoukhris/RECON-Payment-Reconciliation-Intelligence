# ============================================================
# PROJECT: Payment Reconciliation Monitoring Using SPC
# SCRIPT: 02_exploratory_analysis.R
# PURPOSE: Explore reconciliation performance and workload
# DATA SOURCE: Synthetic payment reconciliation data
# ============================================================

# 1. Load required libraries ---------------------------------

library(tidyverse)
library(scales)
library(patchwork)

# 2. Load the synthetic dataset ------------------------------

source("R/01_generate_baseline.R")

# 3. Define project color palette ----------------------------

color_navy <- "#142D4E"
color_blue <- "#3478B8"
color_teal <- "#0D9488"
color_orange <- "#D97706"
color_red <- "#DC2626"
color_background <- "#F1F5F9"

# 4. Define a consistent visualization theme -----------------

theme_recon <- function() {
  theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(
        face = "bold",
        size = 17,
        color = color_navy
      ),
      plot.subtitle = element_text(
        size = 11,
        color = "#64748B"
      ),
      plot.caption = element_text(
        size = 9,
        color = "#64748B",
        hjust = 0
      ),
      axis.title = element_text(
        face = "bold",
        color = color_navy
      ),
      panel.grid.minor = element_blank(),
      panel.grid.major.x = element_blank(),
      legend.position = "bottom",
      plot.background = element_rect(
        fill = "white",
        color = NA
      ),
      plot.margin = margin(15, 20, 15, 20)
    )
}

# 5. Daily transaction volume --------------------------------

plot_volume <- ggplot(
  daily_reconciliation,
  aes(x = day_id, y = transfers_due)
) +
  geom_col(
    aes(fill = day_id == 36L),
    width = 0.75
  ) +
  scale_fill_manual(
    values = c(
      "FALSE" = color_blue,
      "TRUE" = color_orange
    ),
    guide = "none"
  ) +
  geom_vline(
    xintercept = baseline_days + 0.5,
    linetype = "dashed",
    color = "#94A3B8"
  ) +
  geom_text(
    data = filter(
      daily_reconciliation,
      day_id == 36L
    ),
    aes(
      label = paste(
        comma(transfers_due),
        "transfers"
      )
    ),
    vjust = -0.6,
    color = color_orange,
    fontface = "bold",
    size = 3.5
  ) +
  scale_y_continuous(
    labels = label_comma(),
    limits = c(0, 2400)
  ) +
  scale_x_continuous(
    breaks = c(1, 10, 20, 30, 40, 50)
  ) +
  labs(
    title = "Daily Payment Transaction Volume",
    subtitle = "Baseline and monitoring periods",
    x = "Observation day",
    y = "Transfers due",
    caption = "Source: Synthetic payment reconciliation data"
  ) +
  theme_recon()

print(plot_volume)

# Export transaction volume visualization

ggsave(
  filename = "outputs/figures/01_daily_transaction_volume.png",
  plot = plot_volume,
  width = 12,
  height = 6,
  dpi = 300,
  bg = "white"
)

# 6. Daily unmatched payments --------------------------------

plot_workload <- ggplot(
  daily_reconciliation,
  aes(x = day_id, y = unmatched_count)
) +
  geom_col(
    aes(fill = is_constructed),
    width = 0.75
  ) +
  scale_fill_manual(
    values = c(
      "FALSE" = color_blue,
      "TRUE" = color_orange
    ),
    guide = "none"
  ) +
  geom_vline(
    xintercept = baseline_days + 0.5,
    linetype = "dashed",
    color = "#94A3B8"
  ) +
  geom_text(
    data = filter(daily_reconciliation, is_constructed),
    aes(label = unmatched_count),
    vjust = -0.6,
    color = color_orange,
    fontface = "bold",
    size = 4
  ) +
  scale_x_continuous(
    breaks = c(1, 10, 20, 30, 40, 50)
  ) +
  scale_y_continuous(
    limits = c(0, 70)
  ) +
  labs(
    title = "Daily Reconciliation Workload",
    subtitle = "Payments requiring further investigation",
    x = "Observation day",
    y = "Unmatched payments",
    caption = "Source: Synthetic payment reconciliation data"
  ) +
  theme_recon()

print(plot_workload)

ggsave(
  filename = "outputs/figures/02_daily_workload.png",
  plot = plot_workload,
  width = 12,
  height = 6,
  dpi = 300,
  bg = "white"
)

# 7. Daily unmatched rate ------------------------------------

# Estimate the reference rate from baseline observations

baseline_rate <- daily_reconciliation %>%
  filter(phase == "Baseline") %>%
  summarise(
    rate = sum(unmatched_count) / sum(transfers_due)
  ) %>%
  pull(rate)

# Visualize daily reconciliation performance

plot_rate <- ggplot(
  daily_reconciliation,
  aes(x = day_id, y = unmatched_rate)
) +
  geom_line(
    color = color_blue,
    linewidth = 0.8
  ) +
  geom_point(
    aes(color = is_constructed),
    size = 2.5
  ) +
  scale_color_manual(
    values = c(
      "FALSE" = color_blue,
      "TRUE" = color_orange
    ),
    guide = "none"
  ) +
  geom_hline(
    yintercept = baseline_rate,
    color = color_teal,
    linetype = "dashed",
    linewidth = 0.8
  ) +
  geom_vline(
    xintercept = baseline_days + 0.5,
    linetype = "dashed",
    color = "#94A3B8"
  ) +
  geom_text(
    data = filter(daily_reconciliation, is_constructed),
    aes(label = percent(unmatched_rate, accuracy = 0.1)),
    vjust = -1,
    color = color_orange,
    fontface = "bold",
    size = 4
  ) +
  scale_y_continuous(
    labels = label_percent(accuracy = 1),
    limits = c(0, 0.085)
  ) +
  scale_x_continuous(
    breaks = c(1, 10, 20, 30, 40, 50)
  ) +
  labs(
    title = "Daily Unmatched Payment Rate",
    subtitle = paste0(
      "Estimated baseline reference: ",
      percent(baseline_rate, accuracy = 0.01)
    ),
    x = "Observation day",
    y = "Unmatched rate",
    caption = "Source: Synthetic payment reconciliation data"
  ) +
  theme_recon()

print(plot_rate)

ggsave(
  filename = "outputs/figures/03_daily_unmatched_rate.png",
  plot = plot_rate,
  width = 12,
  height = 6,
  dpi = 300,
  bg = "white"
)

# 8. Workload versus reconciliation performance -------------

plot_comparison <- ggplot(
  daily_reconciliation,
  aes(x = unmatched_count, y = unmatched_rate)
) +
  geom_point(
    aes(
      color = is_constructed,
      size = transfers_due
    ),
    alpha = 0.75
  ) +
  scale_color_manual(
    values = c(
      "FALSE" = color_blue,
      "TRUE" = color_orange
    ),
    guide = "none"
  ) +
  scale_size_area(
    max_size = 9,
    breaks = c(500, 2000),
    labels = label_comma(),
    name = "Transfers due"
  ) +
  geom_hline(
    yintercept = baseline_rate,
    color = color_teal,
    linetype = "dashed"
  ) +
  geom_text(
    data = filter(daily_reconciliation, is_constructed),
    aes(label = paste("Day", day_id)),
    vjust = -1.5,
    color = color_orange,
    fontface = "bold",
    size = 4
  ) +
  scale_y_continuous(
    labels = label_percent(accuracy = 1),
    limits = c(0, 0.085)
  ) +
  scale_x_continuous(
    limits = c(0, 70)
  ) +
  labs(
    title = "Operational Workload vs. Process Performance",
    subtitle = "Why unmatched counts alone can be misleading",
    x = "Unmatched payments",
    y = "Unmatched rate",
    caption = "Source: Synthetic payment reconciliation data"
  ) +
  theme_recon()

print(plot_comparison)

ggsave(
  filename = "outputs/figures/04_workload_vs_performance.png",
  plot = plot_comparison,
  width = 12,
  height = 7,
  dpi = 300,
  bg = "white"
)

# 9. Create a combined EDA overview --------------------------

eda_overview <- (
  
  (plot_volume +
     labs(
       title = "Transaction Volume",
       subtitle = "Daily eligible payments",
       caption = NULL
     )) +
    
    (plot_workload +
       labs(
         title = "Reconciliation Workload",
         subtitle = "Daily unmatched payments",
         caption = NULL
       )) +
    
    (plot_rate +
       labs(
         title = "Unmatched Payment Rate",
         subtitle = paste0(
           "Baseline reference: ",
           percent(baseline_rate, accuracy = 0.01)
         ),
         caption = NULL
       )) +
    
    (plot_comparison +
       labs(
         title = "Workload vs. Performance",
         subtitle = "Counts and rates tell different stories",
         caption = NULL
       ))
  
) +
  plot_layout(
    ncol = 2,
    nrow = 2
  ) +
  plot_annotation(
    title = "RECON | Payment Reconciliation Analytics",
    
    subtitle = paste0(
      "Exploratory analysis of ",
      nrow(daily_reconciliation),
      " observation days | ",
      comma(sum(daily_reconciliation$transfers_due)),
      " eligible transfers"
    ),
    
    caption = paste(
      "Source: Synthetic payment reconciliation data.",
      "Orange: constructed examples.",
      "Teal dashed line: estimated baseline rate.",
      sep = "\n"
    ),
    
    tag_levels = "A",
    
    theme = theme(
      plot.title = element_text(
        size = 24,
        face = "bold",
        color = color_navy
      ),
      plot.subtitle = element_text(
        size = 13,
        color = "#64748B"
      ),
      plot.caption = element_text(
        size = 10,
        color = "#64748B",
        hjust = 0
      ),
      plot.background = element_rect(
        fill = "white",
        color = NA
      ),
      plot.margin = margin(20, 25, 20, 25)
    )
  )

print(eda_overview)

# 10. Export the combined EDA overview -----------------------

ggsave(
  filename = "outputs/figures/05_eda_overview.png",
  plot = eda_overview,
  width = 16,
  height = 11,
  dpi = 300,
  bg = "white"
)

ggsave(
  filename = "outputs/figures/05_eda_overview.pdf",
  plot = eda_overview,
  width = 16,
  height = 11,
  bg = "white"
)