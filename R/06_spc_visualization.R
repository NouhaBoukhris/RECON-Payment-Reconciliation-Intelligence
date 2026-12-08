
# ============================================================
# PROJECT: Payment Reconciliation Monitoring Using SPC
# SCRIPT: 06_spc_visualization.R
# PURPOSE: Visualize statistical monitoring results
# DATA SOURCE: Validated synthetic reconciliation data
# ============================================================


# 1. Load required libraries ---------------------------------

library(tidyverse)
library(scales)
library(patchwork)


# 2. Execute the validated SPC pipeline ----------------------

source("R/05_statistical_process_control.R")

stopifnot(
  all(qcc_validation$passed)
)

spc_data <- spc_data %>%
  arrange(day_id)

dir.create(
  "outputs/figures",
  recursive = TRUE,
  showWarnings = FALSE
)


# 3. Define project color palette ----------------------------

color_navy <- "#142D4E"
color_blue <- "#3478B8"
color_teal <- "#0D9488"
color_orange <- "#D97706"
color_red <- "#DC2626"
color_gray <- "#94A3B8"
color_background <- "#F1F5F9"


# 4. Define visualization theme ------------------------------

theme_recon <- function() {
  
  theme_minimal(base_size = 12) +
    
    theme(
      plot.title = element_text(
        face = "bold",
        size = 18,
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
      
      legend.title = element_blank(),
      
      plot.background = element_rect(
        fill = "white",
        color = NA
      ),
      
      plot.margin = margin(15, 20, 15, 20)
    )
}


# 5. Prepare visualization data ------------------------------

phase_boundary <- baseline_days + 0.5

chart_data <- spc_data %>%
  mutate(
    
    display_status = case_when(
      signal_status == "High signal" ~ "High signal",
      signal_status == "Low signal" ~ "Low signal",
      is_constructed ~ "Constructed example",
      TRUE ~ "Within limits"
    ),
    
    display_status = factor(
      display_status,
      levels = c(
        "Within limits",
        "Constructed example",
        "High signal",
        "Low signal"
      )
    ),
    
    point_label = case_when(
      is_signal | is_constructed ~ paste0(
        "Day ", day_id, ": ",
        percent(unmatched_rate, accuracy = 0.1)
      ),
      TRUE ~ NA_character_
    )
  )

status_colors <- c(
  "Within limits" = color_blue,
  "Constructed example" = color_orange,
  "High signal" = color_red,
  "Low signal" = color_teal
)

label_data <- chart_data %>%
  filter(is_signal | is_constructed)

# Dynamic vertical space for chart annotations

rate_chart_top <- max(
  chart_data$unmatched_rate,
  chart_data$ucl
) * 1.25

z_chart_top <- max(
  abs(chart_data$z_score),
  sigma_multiplier
) + 2


# 6. Create the volume-adjusted p-chart ----------------------

plot_pchart <- ggplot(
  chart_data,
  aes(x = day_id)
) +
  
  # Shade the monitoring period
  
  annotate(
    "rect",
    xmin = phase_boundary,
    xmax = max(chart_data$day_id) + 0.5,
    ymin = -Inf,
    ymax = Inf,
    fill = color_background,
    alpha = 0.7
  ) +
  
  # Shade the expected statistical range
  
  geom_ribbon(
    aes(
      ymin = lcl,
      ymax = ucl
    ),
    fill = color_teal,
    alpha = 0.09
  ) +
  
  # Upper control limit
  
  geom_line(
    aes(
      y = ucl,
      linetype = "Control limits"
    ),
    color = color_orange,
    linewidth = 0.8
  ) +
  
  # Lower control limit
  
  geom_line(
    aes(
      y = lcl,
      linetype = "Control limits"
    ),
    color = color_orange,
    linewidth = 0.8
  ) +
  
  # Fixed baseline center line
  
  geom_line(
    aes(
      y = center_line,
      linetype = "Baseline center line"
    ),
    color = color_teal,
    linewidth = 0.9
  ) +
  
  # Observed daily unmatched rate
  
  geom_line(
    aes(y = unmatched_rate),
    color = color_blue,
    linewidth = 0.8
  ) +
  
  geom_point(
    aes(
      y = unmatched_rate,
      color = display_status
    ),
    size = 2.7
  ) +
  
  # Emphasize constructed examples and signals
  
  geom_point(
    data = label_data,
    aes(
      y = unmatched_rate,
      color = display_status
    ),
    size = 4
  ) +
  
  # Baseline and monitoring boundary
  
  geom_vline(
    xintercept = phase_boundary,
    linetype = "dashed",
    color = color_gray
  ) +
  
  # Label the important observations
  
  geom_label(
    data = label_data,
    aes(
      y = unmatched_rate,
      label = point_label,
      color = display_status
    ),
    nudge_y = 0.006,
    fill = "white",
    linewidth = 0,
    label.padding = grid::unit(0.15, "lines"),
    fontface = "bold",
    size = 3.5,
    show.legend = FALSE
  ) +
  
  # Identify Phase I
  
  annotate(
    "text",
    x = (1 + baseline_days) / 2,
    y = rate_chart_top * 0.97,
    label = "PHASE I | BASELINE",
    color = color_navy,
    fontface = "bold",
    size = 3.5
  ) +
  
  # Identify Phase II
  
  annotate(
    "text",
    x = (
      baseline_days + 1 +
        max(chart_data$day_id)
    ) / 2,
    y = rate_chart_top * 0.97,
    label = "PHASE II | MONITORING",
    color = color_navy,
    fontface = "bold",
    size = 3.5
  ) +
  
  scale_color_manual(
    values = status_colors
  ) +
  
  scale_linetype_manual(
    values = c(
      "Control limits" = "dashed",
      "Baseline center line" = "longdash"
    )
  ) +
  
  scale_y_continuous(
    labels = label_percent(accuracy = 1),
    breaks = seq(
      0,
      ceiling(rate_chart_top / 0.02) * 0.02,
      by = 0.02
    ),
    expand = expansion(mult = c(0, 0.02))
  ) +
  
  scale_x_continuous(
    breaks = c(1, 10, 20, 30, 40, 50)
  ) +
  
  coord_cartesian(
    ylim = c(0, rate_chart_top)
  ) +
  
  labs(
    title = "Payment Reconciliation Control Chart",
    
    subtitle = paste0(
      "Volume-adjusted ",
      sigma_multiplier,
      "-sigma limits | Estimated baseline: ",
      percent(p_bar, accuracy = 0.01)
    ),
    
    x = "Observation day",
    
    y = "Unmatched payment rate",
    
    caption = paste(
      "Source: Synthetic payment reconciliation data.",
      "Baseline estimated from Phase I only.",
      "Control limits verified against QCC.",
      sep = "\n"
    )
  ) +
  
  theme_recon()

print(plot_pchart)


# 7. Export the p-chart --------------------------------------

ggsave(
  filename = "outputs/figures/06_reconciliation_pchart.png",
  plot = plot_pchart,
  width = 14,
  height = 7,
  dpi = 300,
  bg = "white"
)

ggsave(
  filename = "outputs/figures/06_reconciliation_pchart.pdf",
  plot = plot_pchart,
  width = 14,
  height = 7,
  bg = "white"
)


# 8. Create the standardized Z-score chart -------------------

plot_zscore <- ggplot(
  chart_data,
  aes(
    x = day_id,
    y = z_score
  )
) +
  
  # Shade the monitoring period
  
  annotate(
    "rect",
    xmin = phase_boundary,
    xmax = max(chart_data$day_id) + 0.5,
    ymin = -Inf,
    ymax = Inf,
    fill = color_background,
    alpha = 0.7
  ) +
  
  # Shade the three-sigma range
  
  annotate(
    "rect",
    xmin = -Inf,
    xmax = Inf,
    ymin = -sigma_multiplier,
    ymax = sigma_multiplier,
    fill = color_teal,
    alpha = 0.08
  ) +
  
  # Zero reference line
  
  geom_hline(
    yintercept = 0,
    color = color_teal,
    linewidth = 0.8
  ) +
  
  # Upper and lower standardized limits
  
  geom_hline(
    yintercept = c(
      -sigma_multiplier,
      sigma_multiplier
    ),
    color = color_orange,
    linetype = "dashed",
    linewidth = 0.8
  ) +
  
  # Standardized daily deviations
  
  geom_col(
    aes(fill = display_status),
    width = 0.7,
    alpha = 0.9
  ) +
  
  geom_vline(
    xintercept = phase_boundary,
    linetype = "dashed",
    color = color_gray
  ) +
  
  # Annotate constructed examples and signals
  
  geom_label(
    data = label_data,
    aes(
      y = if_else(
        z_score >= 0,
        z_score + 0.85,
        z_score - 0.85
      ),
      label = paste0(
        "Day ", day_id,
        "\nZ = ", round(z_score, 2)
      ),
      color = display_status
    ),
    fill = "white",
    linewidth = 0,
    label.padding = grid::unit(0.2, "lines"),
    fontface = "bold",
    size = 3.5,
    show.legend = FALSE
  ) +
  
  scale_fill_manual(
    values = status_colors
  ) +
  
  scale_color_manual(
    values = status_colors,
    guide = "none"
  ) +
  
  scale_x_continuous(
    breaks = c(1, 10, 20, 30, 40, 50)
  ) +
  
  coord_cartesian(
    ylim = c(-z_chart_top, z_chart_top)
  ) +
  
  labs(
    title = "Standardized Process Deviations",
    
    subtitle = paste0(
      "Daily deviations from the baseline | ",
      "Signal thresholds: +/- ",
      sigma_multiplier
    ),
    
    x = "Observation day",
    
    y = "Standardized deviation (Z-score)",
    
    caption = paste(
      "Source: Synthetic payment reconciliation data.",
      "Standardization accounts for daily transaction volume.",
      sep = "\n"
    )
  ) +
  
  theme_recon()

print(plot_zscore)


# 9. Export the Z-score chart --------------------------------

ggsave(
  filename = "outputs/figures/07_standardized_zscore.png",
  plot = plot_zscore,
  width = 14,
  height = 7,
  dpi = 300,
  bg = "white"
)


# 10. Create the combined SPC overview -----------------------

spc_overview <- (
  
  (plot_pchart +
     labs(
       title = "Volume-Adjusted p-Chart",
       caption = NULL
     )) /
    
    (plot_zscore +
       labs(
         title = "Standardized Process Deviations",
         caption = NULL
       ))
  
) +
  
  plot_layout(
    heights = c(1.2, 1)
  ) +
  
  plot_annotation(
    
    title = "RECON | Statistical Process Monitoring",
    
    subtitle = paste0(
      nrow(chart_data),
      " observation days | ",
      comma(sum(chart_data$transfers_due)),
      " eligible payments | ",
      monitoring_summary$total_signals,
      " monitoring signal(s) | QCC agreement: ",
      percent(
        qcc_validation_summary$signal_agreement_rate,
        accuracy = 1
      )
    ),
    
    caption = paste(
      "Source: Synthetic payment reconciliation data.",
      "Days 36 and 43 are deliberately constructed business examples.",
      "Signals indicate unusual observations, not confirmed root causes.",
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

print(spc_overview)


# 11. Export the combined SPC overview -----------------------

ggsave(
  filename = "outputs/figures/08_spc_overview.png",
  plot = spc_overview,
  width = 15,
  height = 13,
  dpi = 300,
  bg = "white"
)

ggsave(
  filename = "outputs/figures/08_spc_overview.pdf",
  plot = spc_overview,
  width = 15,
  height = 13,
  bg = "white"
)


# 12. Verify visualization exports ---------------------------

spc_figure_files <- c(
  "06_reconciliation_pchart.png",
  "06_reconciliation_pchart.pdf",
  "07_standardized_zscore.png",
  "08_spc_overview.png",
  "08_spc_overview.pdf"
)

spc_figure_paths <- file.path(
  "outputs/figures",
  spc_figure_files
)

spc_figure_manifest <- tibble(
  
  file_name = spc_figure_files,
  
  exported = file.exists(spc_figure_paths),
  
  size_bytes = file.info(spc_figure_paths)$size
  
) %>%
  mutate(
    status = if_else(
      exported &
        !is.na(size_bytes) &
        size_bytes > 0,
      "SUCCESS",
      "FAILED"
    )
  )

print(
  spc_figure_manifest,
  n = Inf,
  width = Inf
)

stopifnot(
  all(spc_figure_manifest$status == "SUCCESS")
)


# 13. Final execution summary --------------------------------

message(
  "\n",
  "====================================================\n",
  "RECON | SPC VISUALIZATION PIPELINE\n",
  "====================================================\n",
  
  "Observations visualized: ",
  nrow(chart_data), "\n",
  
  "Estimated baseline: ",
  percent(p_bar, accuracy = 0.01), "\n",
  
  "Monitoring signals: ",
  monitoring_summary$total_signals, "\n",
  
  "QCC agreement: ",
  percent(
    qcc_validation_summary$signal_agreement_rate,
    accuracy = 1
  ), "\n",
  
  "Visualization files exported: ",
  sum(spc_figure_manifest$status == "SUCCESS"),
  "/",
  nrow(spc_figure_manifest), "\n",
  
  "Overall status: SUCCESS\n",
  
  "===================================================="
)
