
# ============================================================
# PROJECT: Payment Reconciliation Monitoring Using SPC
# SCRIPT: 16_performance_visualizations.R
# PURPOSE: Create portfolio-ready executive visualizations
# DATA SOURCE: Validated case study, Monte Carlo experiment,
#              threshold optimization and economic analysis
# ============================================================


# 1. Load required libraries ---------------------------------

library(tidyverse)
library(scales)
library(patchwork)


# 2. Define project settings ---------------------------------

viz_table_directory <- "outputs/tables/performance"
viz_figure_directory <- "outputs/figures"
viz_data_directory <- "data/processed/performance"

viz_tolerance <- 1e-8

viz_reference <- "Uncertainty-adjusted"
viz_standard_sigma <- 3
viz_false_positive_limit <- 0.005

color_navy <- "#142D4E"
color_blue <- "#3478B8"
color_teal <- "#0D9488"
color_orange <- "#D97706"
color_red <- "#DC2626"
color_gray <- "#94A3B8"
color_background <- "#F1F5F9"

walk(
  c(
    viz_table_directory,
    viz_figure_directory,
    viz_data_directory
  ),
  ~ dir.create(
    .x,
    recursive = TRUE,
    showWarnings = FALSE
  )
)


# 3. Define required analytical sources ---------------------

viz_source_paths <- c(
  
  "data/processed/daily_reconciliation.csv",
  
  file.path(
    viz_table_directory,
    "threshold_combined_results.csv"
  ),
  
  file.path(
    viz_table_directory,
    "threshold_performance_overall.csv"
  ),
  
  file.path(
    viz_table_directory,
    "threshold_management_summary.csv"
  ),
  
  file.path(
    viz_table_directory,
    "cost_management_summary.csv"
  ),
  
  file.path(
    viz_table_directory,
    "cost_recommended_policy.csv"
  ),
  
  file.path(
    viz_table_directory,
    "cost_robust_policy.csv"
  ),
  
  file.path(
    viz_table_directory,
    "cost_management_breakdown.csv"
  ),
  
  file.path(
    viz_table_directory,
    "cost_sensitivity_summary.csv"
  ),
  
  file.path(
    viz_table_directory,
    "cost_assumptions.csv"
  ),
  
  file.path(
    viz_table_directory,
    "cost_policy_robustness.csv"
  )
)

stopifnot(
  all(file.exists(viz_source_paths))
)


# 4. Verify analytical source integrity ---------------------

viz_manifest_paths <- c(
  
  file.path(
    viz_table_directory,
    "threshold_export_manifest.csv"
  ),
  
  file.path(
    viz_table_directory,
    "cost_export_manifest.csv"
  )
)

stopifnot(
  all(file.exists(viz_manifest_paths))
)

viz_previous_manifests <- map_dfr(
  
  viz_manifest_paths,
  
  function(path) {
    
    read_csv(
      path,
      show_col_types = FALSE
    ) %>%
      select(
        file_path,
        md5_checksum
      )
  }
)

viz_source_integrity <- tibble(
  file_path = viz_source_paths[-1]
) %>%
  left_join(
    viz_previous_manifests,
    by = "file_path"
  ) %>%
  mutate(
    
    current_checksum = unname(
      tools::md5sum(file_path)
    ),
    
    passed =
      !is.na(md5_checksum) &
      !is.na(current_checksum) &
      md5_checksum == current_checksum,
    
    status = if_else(
      passed,
      "PASS",
      "FAIL"
    )
  )

stopifnot(
  nrow(viz_source_integrity) == 10L,
  anyDuplicated(
    viz_source_integrity$file_path
  ) == 0L,
  all(viz_source_integrity$passed)
)


# 5. Load analytical datasets -------------------------------

daily_reconciliation <- read_csv(
  viz_source_paths[1],
  show_col_types = FALSE
)

threshold_combined_results <- read_csv(
  viz_source_paths[2],
  show_col_types = FALSE
)

threshold_performance_overall <- read_csv(
  viz_source_paths[3],
  show_col_types = FALSE
)

threshold_management_summary <- read_csv(
  viz_source_paths[4],
  show_col_types = FALSE
)

cost_management_summary <- read_csv(
  viz_source_paths[5],
  show_col_types = FALSE
)

cost_recommended_policy <- read_csv(
  viz_source_paths[6],
  show_col_types = FALSE
)

cost_robust_policy <- read_csv(
  viz_source_paths[7],
  show_col_types = FALSE
)

cost_management_breakdown <- read_csv(
  viz_source_paths[8],
  show_col_types = FALSE
)

cost_sensitivity_summary <- read_csv(
  viz_source_paths[9],
  show_col_types = FALSE
)

cost_assumptions <- read_csv(
  viz_source_paths[10],
  show_col_types = FALSE
)

cost_policy_robustness <- read_csv(
  viz_source_paths[11],
  show_col_types = FALSE
)

stopifnot(
  nrow(daily_reconciliation) == 50L,
  nrow(threshold_combined_results) == 1098L,
  nrow(threshold_performance_overall) == 183L,
  nrow(cost_management_summary) == 12L,
  nrow(cost_recommended_policy) == 1L,
  nrow(cost_robust_policy) == 1L
)


# 6. Extract recommended monitoring configuration -----------

viz_statistical_policy <-
  threshold_management_summary %>%
  filter(
    reference_id == viz_reference
  )

viz_economic_policy <-
  cost_recommended_policy

viz_robust_policy <-
  cost_robust_policy

viz_recommended_sigma <-
  viz_economic_policy$sigma_multiplier

viz_standard_policy <-
  cost_management_summary %>%
  filter(
    reference_id == viz_reference,
    policy == "Conventional 3-sigma"
  )

stopifnot(
  nrow(viz_statistical_policy) == 1L,
  nrow(viz_standard_policy) == 1L,
  
  near(
    viz_statistical_policy$optimal_sigma,
    viz_recommended_sigma
  ),
  
  near(
    viz_robust_policy$sigma_multiplier,
    viz_recommended_sigma
  )
)


# 7. Reconstruct case-study monitoring statistics -----------

viz_baseline_rate <-
  daily_reconciliation %>%
  filter(phase == "Baseline") %>%
  summarise(
    rate =
      sum(unmatched_count) /
      sum(transfers_due)
  ) %>%
  pull(rate)

viz_daily_capacity <- 40L

viz_case_study <- daily_reconciliation %>%
  mutate(
    
    standard_error = sqrt(
      viz_baseline_rate *
        (1 - viz_baseline_rate) /
        transfers_due
    ),
    
    lower_control_limit = pmax(
      0,
      viz_baseline_rate -
        3 * standard_error
    ),
    
    upper_control_limit = pmin(
      1,
      viz_baseline_rate +
        3 * standard_error
    ),
    
    z_score =
      (unmatched_rate - viz_baseline_rate) /
      standard_error,
    
    capacity_utilization =
      unmatched_count / viz_daily_capacity,
    
    capacity_excess = pmax(
      0,
      unmatched_count - viz_daily_capacity
    ),
    
    high_signal =
      unmatched_rate > upper_control_limit,
    
    low_signal =
      unmatched_rate < lower_control_limit,
    
    capacity_exceeded =
      unmatched_count > viz_daily_capacity,
    
    action = case_when(
      
      (high_signal | low_signal) &
        capacity_exceeded ~
        "Combined escalation",
      
      high_signal | low_signal ~
        "Statistical investigation",
      
      capacity_exceeded ~
        "Capacity review",
      
      TRUE ~ "Routine monitoring"
    )
  )

viz_monitoring_days <- viz_case_study %>%
  filter(phase == "Monitoring")

viz_action_days <- viz_monitoring_days %>%
  filter(action != "Routine monitoring")


# 8. Prepare executive KPI dataset --------------------------

viz_executive_kpis <- tibble(
  
  metric_id = c(
    "case_days",
    "case_payments",
    "case_unmatched",
    "baseline_rate",
    "simulated_days",
    "monitoring_evaluations",
    "recommended_sigma",
    "statistical_detection",
    "economic_detection",
    "minimum_detection",
    "maximum_fpr",
    "annual_cost",
    "annual_savings",
    "relative_savings",
    "optimal_scenarios",
    "maximum_regret"
  ),
  
  metric = c(
    "Case-study observation days",
    "Eligible case-study payments",
    "Unmatched case-study payments",
    "Estimated baseline rate",
    "Unique simulated observations",
    "Monte Carlo monitoring evaluations",
    "Recommended sigma multiplier",
    "Statistical detection rate",
    "Economically weighted detection",
    "Minimum scenario detection",
    "Maximum marginal false-positive rate",
    "Expected annual cost",
    "Expected annual savings",
    "Relative expected savings",
    "Economic scenarios optimized",
    "Maximum annual regret"
  ),
  
  value = c(
    nrow(daily_reconciliation),
    sum(daily_reconciliation$transfers_due),
    sum(daily_reconciliation$unmatched_count),
    viz_baseline_rate,
    300000,
    600000,
    viz_recommended_sigma,
    viz_statistical_policy$average_detection_rate,
    viz_economic_policy$weighted_detection_rate,
    viz_statistical_policy$minimum_detection_rate,
    viz_statistical_policy$maximum_false_positive_rate,
    viz_economic_policy$expected_annual_cost,
    viz_economic_policy$annual_savings_vs_standard,
    viz_economic_policy$relative_savings_vs_standard,
    viz_robust_policy$optimal_scenarios,
    viz_robust_policy$maximum_annual_regret
  ),
  
  unit = c(
    "Days",
    "Payments",
    "Payments",
    "Probability",
    "Observations",
    "Evaluations",
    "Sigma",
    "Probability",
    "Probability",
    "Probability",
    "Probability",
    "USD",
    "USD",
    "Probability",
    "Scenarios",
    "USD"
  ),
  
  evidence_type = c(
    rep("Synthetic case study", 4),
    rep("Monte Carlo experimental design", 2),
    "Constrained optimization",
    rep("Exact statistical model", 4),
    rep("Illustrative economic model", 5)
  )
)


# 9. Prepare scenario-level policy comparison ---------------

viz_scenario_comparison <-
  threshold_combined_results %>%
  
  filter(
    reference_id == viz_reference,
    
    sigma_multiplier %in% c(
      viz_standard_sigma,
      viz_recommended_sigma
    )
  ) %>%
  
  mutate(
    
    policy = if_else(
      near(
        sigma_multiplier,
        viz_recommended_sigma
      ),
      
      "Optimized 2.90-sigma",
      
      "Conventional 3-sigma"
    ),
    
    metric = if_else(
      is_deteriorated,
      "Detection probability",
      "False-positive probability"
    ),
    
    scenario_label = paste0(
      comma(transfers_due),
      " payments | ",
      percent(
        true_probability,
        accuracy = 1
      )
    ),
    
    policy = factor(
      policy,
      levels = c(
        "Conventional 3-sigma",
        "Optimized 2.90-sigma"
      )
    )
  )

viz_detection_comparison <-
  viz_scenario_comparison %>%
  filter(is_deteriorated)

viz_false_alarm_comparison <-
  viz_scenario_comparison %>%
  filter(!is_deteriorated)


# 10. Prepare economic policy comparison --------------------

viz_policy_levels <- c(
  "Conventional 3-sigma",
  "Statistically optimized",
  "Economically optimized",
  "Unconstrained economic optimum"
)

viz_economic_comparison <-
  cost_management_summary %>%
  filter(reference_id == viz_reference) %>%
  mutate(
    
    policy = factor(
      policy,
      levels = viz_policy_levels
    ),
    
    constraint_label = if_else(
      satisfies_false_positive_constraint,
      "Risk constraint satisfied",
      "Risk constraint exceeded"
    )
  )

viz_economic_breakdown <-
  cost_management_breakdown %>%
  mutate(
    policy = factor(
      policy,
      levels = viz_policy_levels
    )
  )


# 11. Prepare economic robustness dataset -------------------

viz_robustness_scenarios <-
  cost_sensitivity_summary %>%
  filter(reference_id == viz_reference) %>%
  mutate(
    
    shared_policy_optimal = near(
      optimal_sigma,
      viz_recommended_sigma
    ),
    
    prevalence_label = factor(
      percent(
        deterioration_prevalence,
        accuracy = 1
      ),
      
      levels = c(
        "1%",
        "5%",
        "10%",
        "20%"
      )
    ),
    
    investigation_label = factor(
      investigation_cost,
      
      levels = c(
        50,
        100,
        250
      ),
      
      labels = c(
        "Investigation: $50",
        "Investigation: $100",
        "Investigation: $250"
      )
    ),
    
    missed_cost_label = factor(
      moderate_missed_cost,
      
      levels = c(
        500,
        1000,
        2500
      ),
      
      labels = c(
        "$500",
        "$1,000",
        "$2,500"
      )
    )
  )


# 12. Define executive visualization theme ------------------

theme_executive <- function(
    base_size = 12
) {
  
  theme_minimal(
    base_size = base_size
  ) +
    
    theme(
      
      plot.title = element_text(
        face = "bold",
        size = 20,
        color = color_navy
      ),
      
      plot.subtitle = element_text(
        size = 11,
        color = "#64748B",
        margin = margin(b = 12)
      ),
      
      plot.caption = element_text(
        size = 9,
        color = "#64748B",
        hjust = 0,
        margin = margin(t = 10)
      ),
      
      axis.title = element_text(
        face = "bold",
        color = color_navy
      ),
      
      axis.text = element_text(
        color = "#475569"
      ),
      
      panel.grid.minor =
        element_blank(),
      
      panel.grid.major.x =
        element_blank(),
      
      strip.background = element_rect(
        fill = color_background,
        color = NA
      ),
      
      strip.text = element_text(
        face = "bold",
        color = color_navy
      ),
      
      panel.spacing =
        grid::unit(1.2, "lines"),
      
      legend.position = "bottom",
      
      legend.title = element_blank(),
      
      plot.background = element_rect(
        fill = "white",
        color = NA
      ),
      
      plot.margin =
        margin(15, 20, 15, 20)
    )
}

viz_policy_colors <- c(
  "Conventional 3-sigma" = color_blue,
  "Optimized 2.90-sigma" = color_teal,
  "Statistically optimized" = color_teal,
  "Economically optimized" = color_orange,
  "Unconstrained economic optimum" = color_gray
)

viz_action_colors <- c(
  "Routine monitoring" = color_gray,
  "Capacity review" = color_orange,
  "Statistical investigation" = color_red,
  "Combined escalation" = color_navy
)


# 13. Define reusable KPI card function ----------------------

make_kpi_card <- function(
    label,
    value,
    subtitle,
    accent = color_teal
) {
  
  ggplot() +
    
    annotate(
      "rect",
      xmin = 0,
      xmax = 1,
      ymin = 0,
      ymax = 1,
      fill = color_background,
      color = NA
    ) +
    
    annotate(
      "rect",
      xmin = 0,
      xmax = 0.018,
      ymin = 0,
      ymax = 1,
      fill = accent,
      color = NA
    ) +
    
    annotate(
      "text",
      x = 0.07,
      y = 0.80,
      label = label,
      hjust = 0,
      size = 3.8,
      color = "#64748B",
      fontface = "bold"
    ) +
    
    annotate(
      "text",
      x = 0.07,
      y = 0.47,
      label = value,
      hjust = 0,
      size = 9,
      color = color_navy,
      fontface = "bold"
    ) +
    
    annotate(
      "text",
      x = 0.07,
      y = 0.17,
      label = subtitle,
      hjust = 0,
      size = 3.4,
      color = "#64748B"
    ) +
    
    coord_cartesian(
      xlim = c(0, 1),
      ylim = c(0, 1),
      expand = FALSE,
      clip = "off"
    ) +
    
    theme_void() +
    
    theme(
      plot.background = element_rect(
        fill = "white",
        color = NA
      ),
      
      plot.margin =
        margin(5, 5, 5, 5)
    )
}


# 14. Create executive KPI cards -----------------------------

kpi_simulation <- make_kpi_card(
  
  label = "SIMULATED OBSERVATIONS",
  
  value = comma(300000),
  
  subtitle = "6 scenarios | 50,000 replications",
  
  accent = color_blue
)

kpi_threshold <- make_kpi_card(
  
  label = "RECOMMENDED THRESHOLD",
  
  value = paste0(
    sprintf(
      "%.2f",
      viz_recommended_sigma
    ),
    " sigma"
  ),
  
  subtitle = "Risk-constrained shared policy",
  
  accent = color_teal
)

kpi_detection <- make_kpi_card(
  
  label = "STATISTICAL DETECTION",
  
  value = percent(
    viz_statistical_policy$average_detection_rate,
    accuracy = 0.01
  ),
  
  subtitle = "Equal experimental scenario weights",
  
  accent = color_teal
)

kpi_savings <- make_kpi_card(
  
  label = "EXPECTED COST REDUCTION",
  
  value = percent(
    viz_economic_policy$relative_savings_vs_standard,
    accuracy = 0.01
  ),
  
  subtitle = paste0(
    dollar(
      viz_economic_policy$annual_savings_vs_standard,
      accuracy = 0.01
    ),
    " modeled annual savings"
  ),
  
  accent = color_orange
)

viz_kpi_row <- wrap_plots(
  kpi_simulation,
  kpi_threshold,
  kpi_detection,
  kpi_savings,
  nrow = 1
)


# 15. Figure 40: Case-study statistical monitoring -----------

plot_executive_pchart <- ggplot(
  viz_case_study,
  aes(
    x = day_id,
    y = unmatched_rate
  )
) +
  
  annotate(
    "rect",
    xmin = 30.5,
    xmax = 50.5,
    ymin = -Inf,
    ymax = Inf,
    fill = color_background,
    alpha = 0.8
  ) +
  
  geom_ribbon(
    aes(
      ymin = lower_control_limit,
      ymax = upper_control_limit
    ),
    fill = color_teal,
    alpha = 0.10
  ) +
  
  geom_line(
    aes(y = upper_control_limit),
    color = color_orange,
    linetype = "dashed"
  ) +
  
  geom_line(
    aes(y = lower_control_limit),
    color = color_orange,
    linetype = "dashed"
  ) +
  
  geom_hline(
    yintercept = viz_baseline_rate,
    color = color_teal,
    linetype = "dashed"
  ) +
  
  geom_vline(
    xintercept = 30.5,
    color = color_gray,
    linetype = "dashed"
  ) +
  
  geom_line(
    color = color_blue,
    linewidth = 0.8
  ) +
  
  geom_point(
    aes(color = action),
    size = 2.6
  ) +
  
  geom_label(
    data = viz_action_days,
    
    aes(
      label = paste0(
        "Day ",
        day_id,
        ": ",
        percent(
          unmatched_rate,
          accuracy = 0.1
        )
      ),
      
      color = action
    ),
    
    vjust = -0.6,
    size = 3.4,
    fontface = "bold",
    show.legend = FALSE
  ) +
  
  scale_color_manual(
    values = viz_action_colors
  ) +
  
  scale_x_continuous(
    breaks = c(
      1, 10, 20, 30, 40, 50
    )
  ) +
  
  scale_y_continuous(
    labels = label_percent(
      accuracy = 1
    )
  ) +
  
  coord_cartesian(
    ylim = c(0, 0.09)
  ) +
  
  labs(
    title =
      "RECON | Statistical Process Monitoring",
    
    subtitle =
      "Original case study using volume-adjusted three-sigma limits",
    
    x = "Observation day",
    
    y = "Unmatched payment rate",
    
    caption = paste(
      "Source: Synthetic 50-day reconciliation case study.",
      "Shaded region: monitoring period.",
      "Days 36 and 43 are deliberately constructed examples.",
      sep = "\n"
    )
  ) +
  
  theme_executive()


# 16. Figure 41: Operational decision matrix -----------------

plot_executive_matrix <- ggplot(
  viz_monitoring_days,
  
  aes(
    x = capacity_utilization,
    y = z_score
  )
) +
  
  annotate(
    "rect",
    xmin = 0,
    xmax = 1,
    ymin = -3,
    ymax = 3,
    fill = "#DDEFEA",
    alpha = 0.8
  ) +
  
  annotate(
    "rect",
    xmin = 1,
    xmax = 1.8,
    ymin = -3,
    ymax = 3,
    fill = "#FEEDD5",
    alpha = 0.8
  ) +
  
  annotate(
    "rect",
    xmin = 0,
    xmax = 1,
    ymin = 3,
    ymax = 6,
    fill = "#FEE2E2",
    alpha = 0.8
  ) +
  
  annotate(
    "rect",
    xmin = 1,
    xmax = 1.8,
    ymin = 3,
    ymax = 6,
    fill = "#E2E8F0",
    alpha = 0.8
  ) +
  
  annotate(
    "rect",
    xmin = 0,
    xmax = 1,
    ymin = -4,
    ymax = -3,
    fill = "#FEE2E2"
  ) +
  
  annotate(
    "rect",
    xmin = 1,
    xmax = 1.8,
    ymin = -4,
    ymax = -3,
    fill = "#E2E8F0"
  ) +
  
  geom_vline(
    xintercept = 1,
    linetype = "dashed",
    color = color_navy
  ) +
  
  geom_hline(
    yintercept = c(-3, 3),
    linetype = "dashed",
    color = color_navy
  ) +
  
  geom_point(
    aes(color = action),
    size = 3.5,
    alpha = 0.85
  ) +
  
  geom_label(
    data = viz_action_days,
    
    aes(
      label = paste(
        "Day",
        day_id
      ),
      color = action
    ),
    
    nudge_y = 0.45,
    fontface = "bold",
    size = 3.8,
    show.legend = FALSE
  ) +
  
  annotate(
    "text",
    x = 0.5,
    y = 5.65,
    label = "Investigate process",
    color = color_red,
    fontface = "bold",
    size = 3.7
  ) +
  
  annotate(
    "text",
    x = 1.4,
    y = 5.65,
    label = "Combined escalation",
    color = color_navy,
    fontface = "bold",
    size = 3.7
  ) +
  
  annotate(
    "text",
    x = 0.5,
    y = 2.5,
    label = "Routine monitoring",
    color = color_teal,
    fontface = "bold",
    size = 3.7
  ) +
  
  annotate(
    "text",
    x = 1.4,
    y = 2.5,
    label = "Capacity review",
    color = color_orange,
    fontface = "bold",
    size = 3.7
  ) +
  
  scale_color_manual(
    values = viz_action_colors
  ) +
  
  scale_x_continuous(
    labels = label_percent(
      accuracy = 1
    )
  ) +
  
  coord_cartesian(
    xlim = c(0, 1.8),
    ylim = c(-4, 6),
    expand = FALSE
  ) +
  
  labs(
    title =
      "RECON | Operational Decision Matrix",
    
    subtitle =
      "Separating process deterioration from workload pressure",
    
    x = "Daily capacity utilization",
    
    y = "Standardized process deviation",
    
    caption = paste(
      "Source: Synthetic monitoring-period observations.",
      "Assumed daily investigation capacity: 40 unmatched payments.",
      "Case-study statistical thresholds: +/- 3 sigma.",
      sep = "\n"
    )
  ) +
  
  theme_executive()


# 17. Figure 42: Detection and false-positive comparison ------

plot_executive_detection <- ggplot(
  viz_detection_comparison,
  
  aes(
    x = scenario_label,
    y = high_signal_rate,
    fill = policy
  )
) +
  
  geom_col(
    position = position_dodge(
      width = 0.8
    ),
    width = 0.7
  ) +
  
  geom_text(
    aes(
      label = percent(
        high_signal_rate,
        accuracy = 0.1
      )
    ),
    
    position = position_dodge(
      width = 0.8
    ),
    
    vjust = -0.5,
    size = 3.3
  ) +
  
  scale_fill_manual(
    values = viz_policy_colors
  ) +
  
  scale_y_continuous(
    labels = label_percent(
      accuracy = 1
    ),
    
    breaks = seq(
      0, 1, 0.25
    )
  ) +
  
  coord_cartesian(
    ylim = c(0, 1.12)
  ) +
  
  labs(
    title = "Detection Performance",
    
    subtitle =
      "Moderate and severe deterioration scenarios",
    
    x = NULL,
    
    y = "Detection probability"
  ) +
  
  theme_executive()


plot_executive_false_alarms <- ggplot(
  viz_false_alarm_comparison,
  
  aes(
    x = scenario_label,
    y = high_signal_rate,
    fill = policy
  )
) +
  
  geom_col(
    position = position_dodge(
      width = 0.8
    ),
    width = 0.65
  ) +
  
  geom_hline(
    yintercept = viz_false_positive_limit,
    color = color_red,
    linetype = "dashed"
  ) +
  
  geom_text(
    aes(
      label = percent(
        high_signal_rate,
        accuracy = 0.001
      )
    ),
    
    position = position_dodge(
      width = 0.8
    ),
    
    vjust = -0.5,
    size = 3.3
  ) +
  
  scale_fill_manual(
    values = viz_policy_colors
  ) +
  
  scale_y_continuous(
    labels = label_percent(
      accuracy = 0.1
    )
  ) +
  
  coord_cartesian(
    ylim = c(0, 0.006)
  ) +
  
  labs(
    title = "False-Alarm Risk",
    
    subtitle =
      "Stable scenarios | Maximum permitted risk: 0.5%",
    
    x = NULL,
    
    y = "False-positive probability"
  ) +
  
  theme_executive()


viz_statistical_comparison <-
  (
    plot_executive_detection /
      plot_executive_false_alarms
  ) +
  
  plot_layout(
    guides = "collect"
  ) +
  
  plot_annotation(
    
    title =
      "RECON | Optimized Monitoring Performance",
    
    subtitle =
      "Conventional versus optimized monitoring under baseline uncertainty",
    
    caption = paste(
      "Source: Exact binomial probability model.",
      "Probabilities integrate over hypothetical 30-day baseline samples.",
      "False-positive probabilities refer to high alerts only.",
      sep = "\n"
    ),
    
    theme = theme(
      plot.title = element_text(
        size = 24,
        face = "bold",
        color = color_navy
      ),
      
      plot.subtitle = element_text(
        color = "#64748B"
      ),
      
      plot.caption = element_text(
        hjust = 0,
        color = "#64748B"
      )
    )
  )

viz_statistical_comparison <-
  viz_statistical_comparison &
  theme(
    legend.position = "bottom"
  )


# 18. Figure 43: Executive economic comparison ---------------

plot_executive_cost <- ggplot(
  viz_economic_comparison,
  
  aes(
    x = policy,
    y = expected_annual_cost,
    fill = constraint_label
  )
) +
  
  geom_col(
    width = 0.65
  ) +
  
  geom_text(
    aes(
      label = dollar(
        expected_annual_cost,
        accuracy = 0.01
      )
    ),
    
    hjust = -0.12,
    size = 3.7,
    color = color_navy,
    fontface = "bold"
  ) +
  
  coord_flip() +
  
  scale_fill_manual(
    values = c(
      "Risk constraint satisfied" =
        color_teal,
      
      "Risk constraint exceeded" =
        color_gray
    )
  ) +
  
  scale_y_continuous(
    labels = label_dollar(),
    
    expand = expansion(
      mult = c(0, 0.24)
    )
  ) +
  
  labs(
    title =
      "RECON | Economic Policy Performance",
    
    subtitle =
      "Expected annual cost under the primary business scenario",
    
    x = NULL,
    
    y = "Expected annual cost (USD)",
    
    caption = paste(
      "Source: Illustrative expected-cost model.",
      "365 monitoring days | 5% deterioration prevalence.",
      "Modeled savings are not realized company savings.",
      sep = "\n"
    )
  ) +
  
  theme_executive()


# 19. Figure 44: Robustness across business scenarios --------

plot_executive_robustness <- ggplot(
  viz_robustness_scenarios,
  
  aes(
    x = prevalence_label,
    y = missed_cost_label,
    fill = shared_policy_optimal
  )
) +
  
  geom_tile(
    color = "white",
    linewidth = 1.2
  ) +
  
  geom_text(
    aes(
      label = sprintf(
        "%.2f",
        optimal_sigma
      )
    ),
    
    color = color_navy,
    fontface = "bold",
    size = 4.5
  ) +
  
  facet_wrap(
    ~ investigation_label,
    ncol = 3
  ) +
  
  scale_fill_manual(
    
    values = c(
      "TRUE" = "#BFE5DC",
      "FALSE" = "#FAD9A6"
    ),
    
    labels = c(
      "TRUE" = "Shared policy selected",
      "FALSE" = "Alternative threshold selected"
    )
  ) +
  
  labs(
    
    title =
      "RECON | Economic Policy Robustness",
    
    subtitle = paste0(
      viz_robust_policy$optimal_scenarios,
      " of ",
      viz_robust_policy$economic_scenarios,
      " scenarios achieve minimum cost at ",
      sprintf(
        "%.2f",
        viz_recommended_sigma
      ),
      " sigma"
    ),
    
    x = "Deterioration prevalence",
    
    y = "Missed moderate-event cost",
    
    caption = paste(
      "Source: 36 illustrative economic scenarios.",
      "Cells display scenario-specific selected optimal thresholds.",
      "Equal-cost ties may have more than one optimal threshold.",
      sep = "\n"
    )
  ) +
  
  theme_executive() +
  
  theme(
    panel.grid = element_blank()
  )


# 20. Create compact dashboard panels -----------------------

dashboard_pchart <- plot_executive_pchart +
  
  labs(
    title = "Statistical Monitoring",
    
    subtitle =
      "Volume-adjusted three-sigma case study",
    
    caption = NULL
  ) +
  
  theme(
    plot.title = element_text(
      size = 16
    ),
    
    legend.position = "none"
  )


dashboard_matrix <- plot_executive_matrix +
  
  labs(
    title = "Operational Decisions",
    
    subtitle =
      "Workload pressure versus process deterioration",
    
    caption = NULL
  ) +
  
  theme(
    plot.title = element_text(
      size = 16
    ),
    
    legend.position = "none"
  )


dashboard_detection <- plot_executive_detection +
  
  labs(
    title = "Detection Performance",
    
    subtitle =
      "Conventional versus optimized threshold"
  ) +
  
  theme(
    plot.title = element_text(
      size = 16
    ),
    
    axis.text.x = element_text(
      angle = 15,
      hjust = 1
    )
  )


dashboard_cost <- plot_executive_cost +
  
  labs(
    title = "Economic Performance",
    
    subtitle =
      "Expected annual cost by monitoring policy",
    
    caption = NULL
  ) +
  
  theme(
    plot.title = element_text(
      size = 16
    ),
    
    axis.text.y = element_text(
      size = 9
    )
  )


# 21. Figure 45: Executive performance overview -------------

viz_dashboard_body <-
  (
    dashboard_pchart +
      dashboard_matrix
  ) /
  (
    dashboard_detection +
      dashboard_cost
  )

viz_executive_overview <-
  wrap_plots(
    
    viz_kpi_row,
    
    viz_dashboard_body,
    
    ncol = 1,
    
    heights = c(
      1,
      4.5
    )
    
  ) +
  
  plot_annotation(
    
    title =
      "RECON | Payment Reconciliation Intelligence",
    
    subtitle =
      "Statistical monitoring, operational decisions and economic optimization",
    
    caption = paste(
      "Synthetic case study and validated Monte Carlo experiment.",
      "Case-study panels use the original three-sigma monitoring rule.",
      "Optimized performance uses a 2.90-sigma policy with baseline uncertainty.",
      "Economic assumptions and expected savings are illustrative.",
      sep = "\n"
    ),
    
    theme = theme(
      
      plot.title = element_text(
        size = 30,
        face = "bold",
        color = color_navy
      ),
      
      plot.subtitle = element_text(
        size = 15,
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
      
      plot.margin =
        margin(25, 30, 25, 30)
    )
  )


# 22. Define analytical validation helpers -------------------

viz_check <- function(
    check_name,
    passed
) {
  
  tibble(
    check_name = check_name,
    
    passed = isTRUE(passed),
    
    status = if_else(
      isTRUE(passed),
      "PASS",
      "FAIL"
    )
  )
}


# 23. Validate executive analytical datasets -----------------

viz_validation <- bind_rows(
  
  viz_check(
    "Correct case-study observation count",
    
    nrow(daily_reconciliation) == 50L
  ),
  
  viz_check(
    "Correct case-study payment total",
    
    sum(
      daily_reconciliation$transfers_due
    ) == 26500L
  ),
  
  viz_check(
    "Correct unmatched payment total",
    
    sum(
      daily_reconciliation$unmatched_count
    ) == 881L
  ),
  
  viz_check(
    "Daily reconciliation rates are consistent",
    
    all(
      abs(
        daily_reconciliation$unmatched_rate -
          daily_reconciliation$unmatched_count /
          daily_reconciliation$transfers_due
      ) < viz_tolerance
    )
  ),
  
  viz_check(
    "Correct baseline reference",
    
    near(
      viz_baseline_rate,
      496 / 15000
    )
  ),
  
  viz_check(
    "Correct monitoring-period length",
    
    nrow(viz_monitoring_days) == 20L
  ),
  
  viz_check(
    "Exactly one statistical investigation",
    
    sum(
      viz_monitoring_days$action ==
        "Statistical investigation"
    ) == 1L
  ),
  
  viz_check(
    "Exactly one capacity review",
    
    sum(
      viz_monitoring_days$action ==
        "Capacity review"
    ) == 1L
  ),
  
  viz_check(
    "Correct action-day identifiers",
    
    setequal(
      viz_action_days$day_id,
      c(36L, 43L)
    )
  ),
  
  viz_check(
    "Statistical and economic thresholds agree",
    
    near(
      viz_statistical_policy$optimal_sigma,
      viz_economic_policy$sigma_multiplier
    )
  ),
  
  viz_check(
    "Economic and minimax-regret thresholds agree",
    
    near(
      viz_economic_policy$sigma_multiplier,
      viz_robust_policy$sigma_multiplier
    )
  ),
  
  viz_check(
    "Recommended false-positive constraint satisfied",
    
    viz_statistical_policy$maximum_false_positive_rate <=
      viz_false_positive_limit
  ),
  
  viz_check(
    "Annual savings reconcile",
    
    abs(
      viz_standard_policy$expected_annual_cost -
        viz_economic_policy$expected_annual_cost -
        viz_economic_policy$annual_savings_vs_standard
    ) < viz_tolerance
  ),
  
  viz_check(
    "Relative savings reconcile",
    
    near(
      viz_economic_policy$relative_savings_vs_standard,
      
      viz_economic_policy$annual_savings_vs_standard /
        viz_standard_policy$expected_annual_cost
    )
  ),
  
  viz_check(
    "Complete scenario-policy comparison",
    
    nrow(viz_scenario_comparison) == 12L
  ),
  
  viz_check(
    "Complete detection comparison",
    
    nrow(viz_detection_comparison) == 8L
  ),
  
  viz_check(
    "Complete false-positive comparison",
    
    nrow(viz_false_alarm_comparison) == 4L
  ),
  
  viz_check(
    "Complete economic policy comparison",
    
    nrow(viz_economic_comparison) == 4L
  ),
  
  viz_check(
    "Complete economic robustness scenarios",
    
    nrow(viz_robustness_scenarios) == 36L
  ),
  
  viz_check(
    "Executive KPI values are finite",
    
    all(
      is.finite(
        viz_executive_kpis$value
      )
    )
  ),
  
  viz_check(
    "Executive KPI identifiers are unique",
    
    anyDuplicated(
      viz_executive_kpis$metric_id
    ) == 0L
  ),
  
  viz_check(
    "Statistical and economic detection labels remain distinct",
    
    all(
      c(
        "statistical_detection",
        "economic_detection"
      ) %in%
        viz_executive_kpis$metric_id
    )
  ),
  
  viz_check(
    "Recommended scenario detection probabilities are valid",
    
    all(
      between(
        viz_detection_comparison$high_signal_rate,
        0,
        1
      )
    )
  ),
  
  viz_check(
    "Economic robustness costs are nonnegative",
    
    all(
      cost_policy_robustness$maximum_annual_regret >=
        -viz_tolerance
    )
  ),
  
  viz_check(
    "Economic cost components reconcile",
    
    {
      component_totals <-
        viz_economic_breakdown %>%
        group_by(policy) %>%
        summarise(
          component_cost =
            sum(annual_cost),
          
          .groups = "drop"
        ) %>%
        left_join(
          
          viz_economic_comparison %>%
            select(
              policy,
              expected_annual_cost
            ),
          
          by = "policy"
        )
      
      nrow(component_totals) == 4L &&
        
        all(
          abs(
            component_totals$component_cost -
              component_totals$expected_annual_cost
          ) < viz_tolerance
        )
    }
  )
  
) %>%
  
  mutate(
    check_id = row_number()
  ) %>%
  
  relocate(check_id)

print(
  viz_validation,
  n = Inf,
  width = Inf
)

stopifnot(
  nrow(viz_validation) == 25L,
  all(viz_validation$passed)
)


# 24. Register portfolio visualization exports --------------

viz_figure_exports <- list(
  
  "40_executive_statistical_monitoring" =
    plot_executive_pchart,
  
  "41_operational_decision_matrix" =
    plot_executive_matrix,
  
  "42_optimized_monitoring_performance" =
    viz_statistical_comparison,
  
  "43_executive_economic_performance" =
    plot_executive_cost,
  
  "44_economic_policy_robustness" =
    plot_executive_robustness,
  
  "45_executive_performance_overview" =
    viz_executive_overview
)

viz_figure_dimensions <- tibble(
  
  figure_name =
    names(viz_figure_exports),
  
  width = c(
    14,
    14,
    15,
    14,
    16,
    22
  ),
  
  height = c(
    7,
    8,
    12,
    8,
    8,
    15
  )
)


# 25. Export PNG and PDF visualizations ----------------------

iwalk(
  
  viz_figure_exports,
  
  function(plot_object, figure_name) {
    
    dimensions <-
      viz_figure_dimensions %>%
      filter(
        .data$figure_name ==
          .env$figure_name
      )
    
    ggsave(
      
      filename = file.path(
        viz_figure_directory,
        paste0(
          figure_name,
          ".png"
        )
      ),
      
      plot = plot_object,
      
      width = dimensions$width,
      
      height = dimensions$height,
      
      dpi = 300,
      
      bg = "white"
    )
    
    ggsave(
      
      filename = file.path(
        viz_figure_directory,
        paste0(
          figure_name,
          ".pdf"
        )
      ),
      
      plot = plot_object,
      
      width = dimensions$width,
      
      height = dimensions$height,
      
      bg = "white"
    )
  }
)


# 26. Create visualization catalog ---------------------------

viz_figure_catalog <- tibble(
  
  figure_id = 40:45,
  
  figure_name =
    names(viz_figure_exports),
  
  title = c(
    
    "Statistical Process Monitoring",
    
    "Operational Decision Matrix",
    
    "Optimized Monitoring Performance",
    
    "Economic Policy Performance",
    
    "Economic Policy Robustness",
    
    "Executive Performance Overview"
  ),
  
  analytical_purpose = c(
    
    "Identify unusual process observations",
    
    "Separate workload and statistical escalation",
    
    "Compare conventional and optimized monitoring",
    
    "Evaluate modeled economic policy costs",
    
    "Assess robustness across economic assumptions",
    
    "Communicate key project findings"
  ),
  
  intended_audience = c(
    
    "Risk and quality analysts",
    
    "Operations managers",
    
    "Statistical analysts",
    
    "Business decision makers",
    
    "Risk and finance managers",
    
    "Executives and portfolio reviewers"
  ),
  
  png_path = file.path(
    
    viz_figure_directory,
    
    paste0(
      figure_name,
      ".png"
    )
  ),
  
  pdf_path = file.path(
    
    viz_figure_directory,
    
    paste0(
      figure_name,
      ".pdf"
    )
  )
)


# 27. Verify visualization files -----------------------------

viz_figure_paths <- c(
  viz_figure_catalog$png_path,
  viz_figure_catalog$pdf_path
)

viz_figure_manifest <- tibble(
  
  file_path =
    viz_figure_paths,
  
  exists =
    file.exists(viz_figure_paths),
  
  size_bytes =
    file.info(viz_figure_paths)$size,
  
  md5_checksum = unname(
    tools::md5sum(
      viz_figure_paths
    )
  )
) %>%
  
  mutate(
    
    exported =
      exists &
      !is.na(size_bytes) &
      size_bytes > 0 &
      !is.na(md5_checksum),
    
    status = if_else(
      exported,
      "SUCCESS",
      "FAILED"
    )
  )

stopifnot(
  nrow(viz_figure_manifest) == 12L,
  all(viz_figure_manifest$exported)
)


# 28. Prepare executive findings table -----------------------

viz_executive_findings <- tibble(
  
  finding_id = sprintf(
    "F%02d",
    1:8
  ),
  
  analytical_area = c(
    
    "Case study",
    
    "Operational decisions",
    
    "Statistical optimization",
    
    "Detection limitation",
    
    "False-positive risk",
    
    "Economic optimization",
    
    "Economic robustness",
    
    "Implementation limitation"
  ),
  
  finding = c(
    
    paste0(
      comma(
        sum(
          daily_reconciliation$transfers_due
        )
      ),
      " eligible payments across ",
      nrow(daily_reconciliation),
      " observation days."
    ),
    
    paste0(
      nrow(viz_action_days),
      " monitoring days require action: ",
      "one capacity review and ",
      "one statistical investigation."
    ),
    
    paste0(
      sprintf(
        "%.2f",
        viz_recommended_sigma
      ),
      " sigma maximizes average detection ",
      "under the selected risk constraint."
    ),
    
    paste0(
      "Worst-scenario detection remains ",
      percent(
        viz_statistical_policy$minimum_detection_rate,
        accuracy = 0.01
      ),
      "."
    ),
    
    paste0(
      "Maximum marginal high-alert false-positive ",
      "probability is ",
      percent(
        viz_statistical_policy$maximum_false_positive_rate,
        accuracy = 0.001
      ),
      "."
    ),
    
    paste0(
      "Expected annual savings of ",
      dollar(
        viz_economic_policy$annual_savings_vs_standard,
        accuracy = 0.01
      ),
      " under the primary illustrative cost scenario."
    ),
    
    paste0(
      "Shared policy minimizes cost in ",
      viz_robust_policy$optimal_scenarios,
      " of ",
      viz_robust_policy$economic_scenarios,
      " economic scenarios."
    ),
    
    paste(
      "Synthetic results require validation",
      "against real operational data",
      "before production deployment."
    )
  ),
  
  evidence_type = c(
    
    "Synthetic case study",
    
    "Synthetic case study",
    
    "Exact constrained optimization",
    
    "Exact binomial model",
    
    "Baseline uncertainty model",
    
    "Illustrative economic model",
    
    "Minimax-regret analysis",
    
    "Model limitation"
  )
)


# 29. Consolidate quality assurance --------------------------

viz_quality_summary <- tibble(
  
  test_category = c(
    
    "Source file integrity",
    
    "Executive analytical validation",
    
    "Visualization export verification"
  ),
  
  total_checks = c(
    
    nrow(viz_source_integrity),
    
    nrow(viz_validation),
    
    nrow(viz_figure_manifest)
  ),
  
  passed_checks = c(
    
    sum(viz_source_integrity$passed),
    
    sum(viz_validation$passed),
    
    sum(viz_figure_manifest$exported)
  )
  
) %>%
  
  mutate(
    
    failed_checks =
      total_checks - passed_checks,
    
    pass_rate =
      passed_checks / total_checks,
    
    status = if_else(
      failed_checks == 0,
      "PASS",
      "FAIL"
    )
  )

stopifnot(
  all(viz_quality_summary$status == "PASS")
)


# 30. Export executive analytical tables ---------------------

viz_table_exports <- list(
  
  viz_executive_kpis =
    viz_executive_kpis,
  
  viz_executive_findings =
    viz_executive_findings,
  
  viz_case_study =
    viz_case_study,
  
  viz_action_days =
    viz_action_days,
  
  viz_scenario_comparison =
    viz_scenario_comparison,
  
  viz_economic_comparison =
    viz_economic_comparison,
  
  viz_robustness_scenarios =
    viz_robustness_scenarios,
  
  viz_figure_catalog =
    viz_figure_catalog,
  
  viz_figure_manifest =
    viz_figure_manifest,
  
  viz_source_integrity =
    viz_source_integrity,
  
  viz_validation =
    viz_validation,
  
  viz_quality_summary =
    viz_quality_summary
)

iwalk(
  
  viz_table_exports,
  
  function(dataset, dataset_name) {
    
    write_csv(
      
      dataset,
      
      file.path(
        
        viz_table_directory,
        
        paste0(
          dataset_name,
          ".csv"
        )
      ),
      
      na = ""
    )
  }
)


# 31. Preserve executive analytical data ---------------------

viz_executive_data <- list(
  
  executive_kpis =
    viz_executive_kpis,
  
  executive_findings =
    viz_executive_findings,
  
  case_study =
    viz_case_study,
  
  scenario_comparison =
    viz_scenario_comparison,
  
  economic_comparison =
    viz_economic_comparison,
  
  robustness_scenarios =
    viz_robustness_scenarios,
  
  figure_catalog =
    viz_figure_catalog
)

viz_rds_path <- file.path(
  viz_data_directory,
  "executive_performance_data.rds"
)

saveRDS(
  viz_executive_data,
  viz_rds_path,
  compress = "gzip"
)

viz_rds_roundtrip <- identical(
  
  viz_executive_data,
  
  readRDS(viz_rds_path)
)

stopifnot(
  viz_rds_roundtrip
)


# 32. Create final visualization export manifest -------------

viz_expected_exports <- c(
  
  viz_figure_paths,
  
  file.path(
    
    viz_table_directory,
    
    paste0(
      names(viz_table_exports),
      ".csv"
    )
  ),
  
  viz_rds_path
)

viz_export_manifest <- tibble(
  
  file_path =
    viz_expected_exports,
  
  exists =
    file.exists(viz_expected_exports),
  
  size_bytes =
    file.info(viz_expected_exports)$size,
  
  md5_checksum = unname(
    tools::md5sum(
      viz_expected_exports
    )
  )
) %>%
  
  mutate(
    
    exported =
      exists &
      !is.na(size_bytes) &
      size_bytes > 0 &
      !is.na(md5_checksum),
    
    status = if_else(
      exported,
      "SUCCESS",
      "FAILED"
    )
  )

stopifnot(
  nrow(viz_export_manifest) == 25L,
  all(viz_export_manifest$exported)
)

write_csv(
  
  viz_export_manifest,
  
  file.path(
    viz_table_directory,
    "viz_export_manifest.csv"
  )
)


# 33. Display final executive results -----------------------

print(
  viz_executive_kpis,
  n = Inf,
  width = Inf
)

print(
  viz_executive_findings,
  n = Inf,
  width = Inf
)

print(
  viz_quality_summary,
  n = Inf,
  width = Inf
)

print(
  viz_figure_catalog,
  n = Inf,
  width = Inf
)


# 34. Final execution summary -------------------------------

message(
  
  "\n",
  
  "====================================================\n",
  
  "RECON | PROFESSIONAL PERFORMANCE VISUALIZATIONS\n",
  
  "====================================================\n",
  
  "Case-study observations: ",
  nrow(daily_reconciliation), "\n",
  
  "Eligible case-study payments: ",
  comma(
    sum(
      daily_reconciliation$transfers_due
    )
  ), "\n",
  
  "Unique simulated observations: ",
  comma(300000), "\n",
  
  "Monte Carlo monitoring evaluations: ",
  comma(600000), "\n",
  
  "Executive KPIs: ",
  nrow(viz_executive_kpis), "\n",
  
  "Executive findings: ",
  nrow(viz_executive_findings), "\n",
  
  "Recommended sigma: ",
  sprintf(
    "%.2f",
    viz_recommended_sigma
  ), "\n",
  
  "Statistical detection rate: ",
  percent(
    viz_statistical_policy$average_detection_rate,
    accuracy = 0.01
  ), "\n",
  
  "Economically weighted detection rate: ",
  percent(
    viz_economic_policy$weighted_detection_rate,
    accuracy = 0.01
  ), "\n",
  
  "Maximum marginal false-positive rate: ",
  percent(
    viz_statistical_policy$maximum_false_positive_rate,
    accuracy = 0.001
  ), "\n",
  
  "Expected annual savings: ",
  dollar(
    viz_economic_policy$annual_savings_vs_standard,
    accuracy = 0.01
  ), "\n",
  
  "Relative expected savings: ",
  percent(
    viz_economic_policy$relative_savings_vs_standard,
    accuracy = 0.01
  ), "\n",
  
  "Economic scenarios optimized: ",
  viz_robust_policy$optimal_scenarios,
  "/",
  viz_robust_policy$economic_scenarios,
  "\n",
  
  "Source integrity checks: ",
  sum(viz_source_integrity$passed),
  "/",
  nrow(viz_source_integrity),
  "\n",
  
  "Executive analytical validation: ",
  sum(viz_validation$passed),
  "/",
  nrow(viz_validation),
  "\n",
  
  "Visualization exports: ",
  sum(viz_figure_manifest$exported),
  "/",
  nrow(viz_figure_manifest),
  "\n",
  
  "RDS round-trip validation: ",
  ifelse(
    viz_rds_roundtrip,
    "PASS",
    "FAIL"
  ), "\n",
  
  "Total quality checks: ",
  sum(viz_quality_summary$passed_checks),
  "/",
  sum(viz_quality_summary$total_checks),
  "\n",
  
  "Primary exports: ",
  sum(viz_export_manifest$exported),
  "/",
  nrow(viz_export_manifest),
  "\n",
  
  "Overall status: SUCCESS\n",
  
  "====================================================\n",
  
  "Task 7.7 completed successfully.\n",
  
  "Ready for final analytical exports.\n",
  
  "===================================================="
)

print(
  viz_executive_overview
)

if (interactive()) {
  
  View(viz_executive_kpis)
  
  View(viz_executive_findings)
  
  View(viz_figure_catalog)
  
  View(viz_quality_summary)
}
