
# ============================================================
# PROJECT: Payment Reconciliation Monitoring Using SPC
# SCRIPT: 13_baseline_sensitivity.R
# PURPOSE: Baseline estimation and monitoring sensitivity
# DATA SOURCE: Validated synthetic reconciliation experiment
# ============================================================

# 1. Load libraries ------------------------------------------

library(tidyverse)
library(scales)
library(patchwork)

# 2. Project settings ---------------------------------------

color_navy <- "#142D4E"
color_blue <- "#3478B8"
color_teal <- "#0D9488"
color_orange <- "#D97706"
color_red <- "#DC2626"
color_background <- "#F1F5F9"

baseline_tolerance <- 1e-10
baseline_confidence_level <- 0.95
baseline_sigma_multiplier <- 3
baseline_true_probability <- 0.03
baseline_daily_volume <- 500L

baseline_periods <- c(10L, 30L, 60L, 120L)
baseline_monitoring_volumes <- c(500L, 2000L)
baseline_process_probabilities <- c(0.03, 0.05, 0.07)
baseline_detection_targets <- c(0.80, 0.90, 0.95)

options(digits = 7)

# 3. Probability precision protection -----------------------

bound_probability <- function(x, tolerance = 1e-10) {
  
  stopifnot(
    all(is.finite(x)),
    all(x >= -tolerance),
    all(x <= 1 + tolerance)
  )
  
  pmin(1, pmax(0, x))
}

# 4. Verify source file integrity ----------------------------

baseline_source_paths <- c(
  "outputs/tables/monte_carlo/scenario_design.csv",
  "outputs/tables/monte_carlo/reference_design.csv",
  "outputs/tables/monte_carlo/mc_signal_comparison.csv",
  "data/processed/performance/volume_sensitivity.rds"
)

mc_export_manifest <- read_csv(
  "outputs/tables/monte_carlo/mc_export_manifest.csv",
  show_col_types = FALSE
)

volume_export_manifest <- read_csv(
  "outputs/tables/performance/volume_export_manifest.csv",
  show_col_types = FALSE
)

baseline_source_manifest <- bind_rows(
  mc_export_manifest %>%
    select(file_path, md5_checksum),
  volume_export_manifest %>%
    select(file_path, md5_checksum)
)

baseline_source_integrity <- baseline_source_manifest %>%
  filter(file_path %in% baseline_source_paths) %>%
  mutate(
    current_checksum = unname(tools::md5sum(file_path)),
    passed = file.exists(file_path) &
      !is.na(current_checksum) &
      md5_checksum == current_checksum,
    status = if_else(passed, "PASS", "FAIL")
  )

stopifnot(
  nrow(baseline_source_integrity) == 4L,
  anyDuplicated(baseline_source_integrity$file_path) == 0,
  all(baseline_source_integrity$passed)
)

# 5. Load validated data -------------------------------------

scenario_design <- read_csv(
  baseline_source_paths[1],
  show_col_types = FALSE
)

reference_design <- read_csv(
  baseline_source_paths[2],
  show_col_types = FALSE
)

mc_signal_comparison <- read_csv(
  baseline_source_paths[3],
  show_col_types = FALSE
)

volume_sensitivity <- readRDS(
  baseline_source_paths[4]
)

estimated_baseline_rate <- reference_design %>%
  filter(reference_id == "Estimated") %>%
  pull(reference_rate)

known_baseline_rate <- reference_design %>%
  filter(reference_id == "Known") %>%
  pull(reference_rate)

stopifnot(
  nrow(scenario_design) == 6L,
  nrow(reference_design) == 2L,
  nrow(mc_signal_comparison) == 12L,
  nrow(volume_sensitivity) == 59406L,
  length(estimated_baseline_rate) == 1L,
  length(known_baseline_rate) == 1L,
  near(known_baseline_rate, baseline_true_probability)
)

# 6. Exact monitoring probability function ------------------

baseline_exact_monitoring <- function(
    transfers_due,
    true_probability,
    reference_rate,
    sigma_multiplier = 3
) {
  
  stopifnot(
    all(is.finite(transfers_due)),
    all(transfers_due > 0),
    all(transfers_due %% 1 == 0),
    all(is.finite(true_probability)),
    all(between(true_probability, 0, 1)),
    all(is.finite(reference_rate)),
    all(between(reference_rate, 0, 1)),
    length(sigma_multiplier) == 1L,
    is.finite(sigma_multiplier),
    sigma_multiplier > 0
  )
  
  tibble(
    transfers_due = transfers_due,
    true_probability = true_probability,
    reference_rate = reference_rate
  ) %>%
    mutate(
      standard_error = sqrt(
        reference_rate * (1 - reference_rate) /
          transfers_due
      ),
      
      lower_control_limit = pmax(
        0,
        reference_rate -
          sigma_multiplier * standard_error
      ),
      
      upper_control_limit = pmin(
        1,
        reference_rate +
          sigma_multiplier * standard_error
      ),
      
      upper_boundary = transfers_due *
        upper_control_limit,
      
      lower_boundary = transfers_due *
        lower_control_limit,
      
      upper_boundary = if_else(
        abs(upper_boundary - round(upper_boundary)) <
          baseline_tolerance,
        round(upper_boundary),
        upper_boundary
      ),
      
      lower_boundary = if_else(
        abs(lower_boundary - round(lower_boundary)) <
          baseline_tolerance,
        round(lower_boundary),
        lower_boundary
      ),
      
      upper_alert_count = floor(upper_boundary) + 1,
      
      lower_alert_count = ceiling(lower_boundary) - 1,
      
      high_signal_rate = bound_probability(
        pbinom(
          upper_alert_count - 1,
          size = transfers_due,
          prob = true_probability,
          lower.tail = FALSE
        )
      ),
      
      low_signal_rate = bound_probability(
        pbinom(
          lower_alert_count,
          size = transfers_due,
          prob = true_probability
        )
      ),
      
      two_sided_signal_rate = bound_probability(
        high_signal_rate + low_signal_rate
      ),
      
      within_limits_rate = bound_probability(
        1 - two_sided_signal_rate
      )
    )
}

# 7. Define process conditions ------------------------------

baseline_process_design <- tibble(
  true_probability = baseline_process_probabilities,
  process_condition = c(
    "Stable",
    "Moderate deterioration",
    "Severe deterioration"
  ),
  is_deteriorated = c(FALSE, TRUE, TRUE)
)

# 8. Reference-rate sensitivity design ----------------------

baseline_reference_grid <- sort(
  unique(
    c(
      seq(0.02, 0.04, by = 0.00005),
      known_baseline_rate,
      estimated_baseline_rate
    )
  )
)

baseline_sensitivity_design <- crossing(
  reference_rate = baseline_reference_grid,
  transfers_due = baseline_monitoring_volumes,
  true_probability = baseline_process_probabilities
)

# 9. Calculate reference-rate sensitivity -------------------

baseline_reference_sensitivity <-
  baseline_exact_monitoring(
    transfers_due =
      baseline_sensitivity_design$transfers_due,
    true_probability =
      baseline_sensitivity_design$true_probability,
    reference_rate =
      baseline_sensitivity_design$reference_rate,
    sigma_multiplier = baseline_sigma_multiplier
  ) %>%
  left_join(
    baseline_process_design,
    by = "true_probability"
  ) %>%
  mutate(
    reference_error_pp =
      (reference_rate - baseline_true_probability) * 100,
    
    primary_metric = if_else(
      is_deteriorated,
      "Detection rate",
      "False-positive rate"
    ),
    
    primary_metric_value = high_signal_rate,
    
    missed_detection_rate = if_else(
      is_deteriorated,
      1 - high_signal_rate,
      NA_real_
    )
  )

# 10. Reproduce original theoretical benchmarks -------------

baseline_benchmark_comparison <- mc_signal_comparison %>%
  select(
    reference_id,
    reference_rate,
    scenario_id,
    transfers_due,
    true_probability,
    theoretical_high_signal_rate
  )

baseline_benchmark_calculations <-
  baseline_exact_monitoring(
    transfers_due =
      baseline_benchmark_comparison$transfers_due,
    true_probability =
      baseline_benchmark_comparison$true_probability,
    reference_rate =
      baseline_benchmark_comparison$reference_rate
  )

baseline_benchmark_comparison <-
  baseline_benchmark_comparison %>%
  mutate(
    recalculated_probability =
      baseline_benchmark_calculations$high_signal_rate,
    
    absolute_difference = abs(
      theoretical_high_signal_rate -
        recalculated_probability
    ),
    
    passed = absolute_difference < baseline_tolerance,
    
    status = if_else(passed, "PASS", "FAIL")
  )

stopifnot(
  nrow(baseline_benchmark_comparison) == 12L,
  all(baseline_benchmark_comparison$passed)
)

# 11. Baseline calibration design ---------------------------

baseline_calibration_design <- tibble(
  baseline_days = baseline_periods,
  daily_payments = baseline_daily_volume,
  true_probability = baseline_true_probability
) %>%
  mutate(
    baseline_payments = baseline_days * daily_payments,
    
    expected_unmatched =
      baseline_payments * true_probability,
    
    theoretical_baseline_se = sqrt(
      true_probability * (1 - true_probability) /
        baseline_payments
    ),
    
    theoretical_baseline_se_pp =
      theoretical_baseline_se * 100
  )

# 12. Exact baseline estimator distributions ----------------

baseline_estimator_distribution <- map_dfr(
  baseline_periods,
  
  function(days) {
    
    total_payments <- days * baseline_daily_volume
    possible_counts <- seq.int(0L, total_payments)
    
    tibble(
      baseline_days = days,
      baseline_payments = total_payments,
      baseline_unmatched_count = possible_counts,
      
      estimated_reference_rate =
        possible_counts / total_payments,
      
      probability = dbinom(
        possible_counts,
        size = total_payments,
        prob = baseline_true_probability
      )
    )
  }
)

# 13. Weighted quantile function ----------------------------

baseline_weighted_quantile <- function(
    values,
    weights,
    probability
) {
  
  stopifnot(
    length(values) == length(weights),
    length(values) > 0,
    all(is.finite(values)),
    all(is.finite(weights)),
    all(weights >= 0),
    sum(weights) > 0,
    length(probability) == 1L,
    probability >= 0,
    probability <= 1
  )
  
  positive_weights <- weights > 0
  
  values <- values[positive_weights]
  weights <- weights[positive_weights]
  
  ordering <- order(values)
  
  sorted_values <- values[ordering]
  sorted_weights <- weights[ordering]
  
  cumulative_weights <- cumsum(sorted_weights) /
    sum(sorted_weights)
  
  cumulative_weights[length(cumulative_weights)] <- 1
  
  sorted_values[
    which(cumulative_weights >= probability)[1]
  ]
}

# 14. Baseline estimation uncertainty -----------------------

baseline_estimation_summary <-
  baseline_estimator_distribution %>%
  group_by(baseline_days, baseline_payments) %>%
  summarise(
    probability_sum = sum(probability),
    
    expected_reference_rate = sum(
      estimated_reference_rate * probability
    ),
    
    baseline_variance = sum(
      (estimated_reference_rate -
         baseline_true_probability)^2 * probability
    ),
    
    lower_95 = baseline_weighted_quantile(
      estimated_reference_rate,
      probability,
      0.025
    ),
    
    upper_95 = baseline_weighted_quantile(
      estimated_reference_rate,
      probability,
      0.975
    ),
    
    probability_above_true_rate = bound_probability(
      sum(
        probability[
          estimated_reference_rate >
            baseline_true_probability
        ]
      )
    ),
    
    probability_at_or_above_observed = bound_probability(
      sum(
        probability[
          estimated_reference_rate >=
            estimated_baseline_rate - baseline_tolerance
        ]
      )
    ),
    
    .groups = "drop"
  ) %>%
  mutate(
    baseline_se = sqrt(baseline_variance),
    baseline_se_pp = baseline_se * 100,
    interval_width_pp = (upper_95 - lower_95) * 100
  )

# 15. Assess original 30-day baseline ------------------------

original_baseline_days <- 30L

original_baseline_payments <-
  original_baseline_days * baseline_daily_volume

original_baseline_unmatched <- round(
  estimated_baseline_rate * original_baseline_payments
)

original_baseline_test <- binom.test(
  x = original_baseline_unmatched,
  n = original_baseline_payments,
  p = baseline_true_probability,
  conf.level = baseline_confidence_level
)

original_baseline_assessment <- tibble(
  baseline_days = original_baseline_days,
  baseline_payments = original_baseline_payments,
  unmatched_payments = original_baseline_unmatched,
  estimated_reference_rate = estimated_baseline_rate,
  known_reference_rate = known_baseline_rate,
  
  estimation_error_pp =
    (estimated_baseline_rate - known_baseline_rate) * 100,
  
  relative_estimation_error =
    (estimated_baseline_rate - known_baseline_rate) /
    known_baseline_rate,
  
  exact_ci_lower =
    unname(original_baseline_test$conf.int[1]),
  
  exact_ci_upper =
    unname(original_baseline_test$conf.int[2]),
  
  exact_test_p_value = original_baseline_test$p.value,
  
  true_rate_inside_ci =
    known_baseline_rate >= exact_ci_lower &
    known_baseline_rate <= exact_ci_upper
)

# 16. Propagate baseline uncertainty -------------------------

baseline_propagation_design <- crossing(
  baseline_days = baseline_periods,
  transfers_due = baseline_monitoring_volumes,
  true_probability = baseline_process_probabilities
)

baseline_propagation_results <- pmap_dfr(
  baseline_propagation_design,
  
  function(baseline_days, transfers_due, true_probability) {
    
    distribution <- baseline_estimator_distribution %>%
      filter(.data$baseline_days == .env$baseline_days)
    
    monitoring <- baseline_exact_monitoring(
      transfers_due = transfers_due,
      true_probability = true_probability,
      reference_rate =
        distribution$estimated_reference_rate,
      sigma_multiplier = baseline_sigma_multiplier
    )
    
    bind_cols(
      distribution,
      
      monitoring %>%
        select(
          transfers_due,
          true_probability,
          lower_control_limit,
          upper_control_limit,
          upper_alert_count,
          lower_alert_count,
          high_signal_rate,
          low_signal_rate,
          two_sided_signal_rate,
          within_limits_rate
        )
    )
  }
) %>%
  left_join(
    baseline_process_design,
    by = "true_probability"
  )

# 17. Unconditional monitoring performance ------------------

baseline_performance_summary <-
  baseline_propagation_results %>%
  group_by(
    baseline_days,
    baseline_payments,
    transfers_due,
    true_probability,
    process_condition,
    is_deteriorated
  ) %>%
  summarise(
    probability_sum = sum(probability),
    
    expected_high_signal_rate = bound_probability(
      sum(probability * high_signal_rate)
    ),
    
    expected_low_signal_rate = bound_probability(
      sum(probability * low_signal_rate)
    ),
    
    expected_two_sided_signal_rate = bound_probability(
      sum(probability * two_sided_signal_rate)
    ),
    
    median_high_signal_rate = baseline_weighted_quantile(
      high_signal_rate,
      probability,
      0.50
    ),
    
    lower_performance_95 = baseline_weighted_quantile(
      high_signal_rate,
      probability,
      0.025
    ),
    
    upper_performance_95 = baseline_weighted_quantile(
      high_signal_rate,
      probability,
      0.975
    ),
    
    .groups = "drop"
  ) %>%
  mutate(
    performance_interval_width_pp =
      (upper_performance_95 - lower_performance_95) * 100,
    
    primary_metric = if_else(
      is_deteriorated,
      "Detection rate",
      "False-positive rate"
    ),
    
    expected_missed_detection_rate = if_else(
      is_deteriorated,
      1 - expected_high_signal_rate,
      NA_real_
    )
  )

# 18. Fixed-reference benchmarks ----------------------------

baseline_known_benchmark <- baseline_exact_monitoring(
  transfers_due =
    baseline_performance_summary$transfers_due,
  true_probability =
    baseline_performance_summary$true_probability,
  reference_rate = known_baseline_rate
)

baseline_estimated_benchmark <- baseline_exact_monitoring(
  transfers_due =
    baseline_performance_summary$transfers_due,
  true_probability =
    baseline_performance_summary$true_probability,
  reference_rate = estimated_baseline_rate
)

baseline_performance_summary <-
  baseline_performance_summary %>%
  mutate(
    known_reference_probability =
      baseline_known_benchmark$high_signal_rate,
    
    observed_reference_probability =
      baseline_estimated_benchmark$high_signal_rate,
    
    difference_from_known_pp =
      (expected_high_signal_rate -
         known_reference_probability) * 100,
    
    difference_from_observed_pp =
      (expected_high_signal_rate -
         observed_reference_probability) * 100
  )

# 19. Detection target reliability ---------------------------

baseline_target_design <- crossing(
  baseline_days = baseline_periods,
  transfers_due = baseline_monitoring_volumes,
  true_probability = c(0.05, 0.07),
  target_detection_rate = baseline_detection_targets
)

baseline_target_reliability <- pmap_dfr(
  baseline_target_design,
  
  function(
    baseline_days,
    transfers_due,
    true_probability,
    target_detection_rate
  ) {
    
    results <- baseline_propagation_results %>%
      filter(
        .data$baseline_days == .env$baseline_days,
        .data$transfers_due == .env$transfers_due,
        .data$true_probability == .env$true_probability
      )
    
    # Correct negligible floating-point deviations
    # before plotting or exporting probabilities.
    
    target_probability <- bound_probability(
      sum(
        results$probability[
          results$high_signal_rate >= target_detection_rate
        ]
      )
    )
    
    tibble(
      baseline_days = baseline_days,
      transfers_due = transfers_due,
      true_probability = true_probability,
      target_detection_rate = target_detection_rate,
      
      probability_target_achieved = target_probability,
      
      probability_target_missed = bound_probability(
        1 - target_probability
      )
    )
  }
) %>%
  left_join(
    baseline_process_design,
    by = "true_probability"
  )

# Strict probability validation

stopifnot(
  all(is.finite(
    baseline_target_reliability$probability_target_achieved
  )),
  
  all(between(
    baseline_target_reliability$probability_target_achieved,
    0, 1
  )),
  
  all(between(
    baseline_target_reliability$probability_target_missed,
    0, 1
  ))
)

# 20. Calibration improvements ------------------------------

baseline_calibration_comparison <-
  baseline_estimation_summary %>%
  select(
    baseline_days,
    baseline_payments,
    baseline_se,
    interval_width_pp
  ) %>%
  arrange(baseline_days) %>%
  mutate(
    se_reduction_vs_10_days =
      1 - baseline_se / first(baseline_se),
    
    se_reduction_vs_30_days =
      1 - baseline_se /
      baseline_se[baseline_days == 30L],
    
    interval_reduction_vs_30_days =
      1 - interval_width_pp /
      interval_width_pp[baseline_days == 30L]
  )

# 21. Management summary ------------------------------------

baseline_management_summary <-
  baseline_performance_summary %>%
  filter(
    transfers_due == 2000L,
    true_probability == 0.05
  ) %>%
  select(
    baseline_days,
    baseline_payments,
    expected_high_signal_rate,
    lower_performance_95,
    upper_performance_95,
    known_reference_probability,
    observed_reference_probability,
    performance_interval_width_pp
  ) %>%
  left_join(
    baseline_target_reliability %>%
      filter(
        transfers_due == 2000L,
        true_probability == 0.05,
        target_detection_rate == 0.90
      ) %>%
      select(
        baseline_days,
        probability_target_achieved
      ),
    by = "baseline_days"
  ) %>%
  rename(
    probability_90_percent_target =
      probability_target_achieved
  )

# 22. Visualization theme -----------------------------------

theme_baseline <- function() {
  
  theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(
        size = 22,
        face = "bold",
        color = color_navy
      ),
      
      plot.subtitle = element_text(
        size = 12,
        color = "#64748B"
      ),
      
      axis.title = element_text(
        face = "bold",
        color = color_navy
      ),
      
      strip.text = element_text(
        face = "bold",
        color = color_navy
      ),
      
      strip.background = element_rect(
        fill = color_background,
        color = NA
      ),
      
      panel.grid.minor = element_blank(),
      
      panel.spacing = grid::unit(1.2, "lines"),
      
      legend.position = "bottom",
      legend.title = element_blank(),
      
      plot.caption = element_text(
        size = 9,
        color = "#64748B",
        hjust = 0
      ),
      
      plot.background = element_rect(
        fill = "white",
        color = NA
      ),
      
      plot.margin = margin(20, 25, 20, 25)
    )
}

baseline_volume_colors <- c(
  "500" = color_blue,
  "2000" = color_teal
)

baseline_volume_labels <- c(
  "500" = "500 payments",
  "2000" = "2,000 payments"
)

# 23. Baseline estimation distribution chart ----------------

baseline_distribution_chart_data <-
  baseline_estimator_distribution %>%
  filter(
    between(estimated_reference_rate, 0.02, 0.04)
  ) %>%
  mutate(
    baseline_period = factor(
      paste(baseline_days, "days"),
      levels = paste(baseline_periods, "days")
    ),
    
    probability_density = probability * baseline_payments
  )

plot_baseline_distribution <- ggplot(
  baseline_distribution_chart_data,
  aes(
    x = estimated_reference_rate,
    y = probability_density,
    fill = baseline_period
  )
) +
  geom_area(
    alpha = 0.65,
    color = color_blue,
    linewidth = 0.4
  ) +
  geom_vline(
    xintercept = known_baseline_rate,
    color = color_teal,
    linetype = "dashed",
    linewidth = 0.9
  ) +
  geom_vline(
    xintercept = estimated_baseline_rate,
    color = color_orange,
    linetype = "dotted",
    linewidth = 0.9
  ) +
  facet_wrap(~ baseline_period, ncol = 2) +
  scale_fill_manual(
    values = c(
      "#BFDBFE",
      "#93C5FD",
      "#60A5FA",
      "#3478B8"
    ),
    guide = "none"
  ) +
  scale_x_continuous(
    labels = label_percent(accuracy = 0.1)
  ) +
  labs(
    title = "RECON | Baseline Estimation Uncertainty",
    subtitle =
      "Exact sampling distributions across calibration periods",
    x = "Estimated unmatched payment probability",
    y = "Probability density approximation",
    caption = paste(
      "Source: Exact binomial baseline sampling model.",
      "Teal dashed line: true stable probability.",
      "Orange dotted line: observed 30-day baseline estimate.",
      "Displayed reference-rate range: 2% to 4%.",
      sep = "\n"
    )
  ) +
  theme_baseline()

# 24. Detection sensitivity chart ---------------------------

plot_baseline_detection <- ggplot(
  baseline_reference_sensitivity %>%
    filter(is_deteriorated),
  
  aes(
    x = reference_rate,
    y = high_signal_rate,
    color = factor(transfers_due)
  )
) +
  geom_hline(
    yintercept = 0.90,
    color = "#94A3B8",
    linetype = "dashed"
  ) +
  geom_vline(
    xintercept = known_baseline_rate,
    color = color_teal,
    linetype = "dashed"
  ) +
  geom_vline(
    xintercept = estimated_baseline_rate,
    color = color_orange,
    linetype = "dotted",
    linewidth = 0.9
  ) +
  geom_step(linewidth = 0.9) +
  facet_wrap(~ process_condition, ncol = 1) +
  scale_color_manual(
    values = baseline_volume_colors,
    labels = baseline_volume_labels
  ) +
  scale_x_continuous(
    labels = label_percent(accuracy = 0.1)
  ) +
  scale_y_continuous(
    labels = label_percent(accuracy = 1),
    breaks = seq(0, 1, 0.25)
  ) +
  coord_cartesian(ylim = c(0, 1)) +
  labs(
    title = "RECON | Reference-Rate Detection Sensitivity",
    subtitle =
      "Impact of baseline underestimation and overestimation",
    x = "Reference unmatched payment probability",
    y = "Detection probability",
    caption = paste(
      "Source: Exact binomial monitoring probabilities.",
      "Teal dashed line: known 3% baseline.",
      "Orange dotted line: observed estimated baseline.",
      "Gray horizontal line: 90% detection target.",
      sep = "\n"
    )
  ) +
  theme_baseline()

# 25. False-alarm sensitivity chart -------------------------

plot_baseline_false_alarm <- ggplot(
  baseline_reference_sensitivity %>%
    filter(!is_deteriorated),
  
  aes(
    x = reference_rate,
    y = high_signal_rate,
    color = factor(transfers_due)
  )
) +
  geom_step(linewidth = 0.9) +
  geom_vline(
    xintercept = known_baseline_rate,
    color = color_teal,
    linetype = "dashed"
  ) +
  geom_vline(
    xintercept = estimated_baseline_rate,
    color = color_orange,
    linetype = "dotted",
    linewidth = 0.9
  ) +
  scale_color_manual(
    values = baseline_volume_colors,
    labels = baseline_volume_labels
  ) +
  scale_x_continuous(
    labels = label_percent(accuracy = 0.1)
  ) +
  scale_y_continuous(
    labels = label_percent(accuracy = 0.01)
  ) +
  labs(
    title = "RECON | Reference-Rate False-Alarm Sensitivity",
    subtitle =
      "Upper-tail false alarms under a stable 3% process",
    x = "Reference unmatched payment probability",
    y = "False-positive probability",
    caption = paste(
      "Source: Exact binomial monitoring model.",
      "Teal dashed line: known baseline.",
      "Orange dotted line: observed estimated baseline.",
      sep = "\n"
    )
  ) +
  theme_baseline()

# 26. Detection reliability chart ---------------------------

plot_baseline_performance <- ggplot(
  baseline_performance_summary %>%
    filter(is_deteriorated),
  
  aes(
    x = factor(baseline_days),
    y = expected_high_signal_rate,
    color = factor(transfers_due),
    group = factor(transfers_due)
  )
) +
  geom_hline(
    yintercept = 0.90,
    color = "#94A3B8",
    linetype = "dashed"
  ) +
  geom_errorbar(
    aes(
      ymin = lower_performance_95,
      ymax = upper_performance_95
    ),
    width = 0.15,
    linewidth = 0.8,
    position = position_dodge(width = 0.4)
  ) +
  geom_line(
    linewidth = 0.8,
    position = position_dodge(width = 0.4)
  ) +
  geom_point(
    size = 3,
    position = position_dodge(width = 0.4)
  ) +
  facet_wrap(~ process_condition, ncol = 2) +
  scale_color_manual(
    values = baseline_volume_colors,
    labels = baseline_volume_labels
  ) +
  scale_y_continuous(
    labels = label_percent(accuracy = 1),
    breaks = seq(0, 1, 0.25)
  ) +
  coord_cartesian(ylim = c(0, 1)) +
  labs(
    title = "RECON | Calibration Period and Detection Reliability",
    subtitle =
      "Expected detection and baseline-induced performance variation",
    x = "Baseline calibration days",
    y = "Detection probability",
    caption = paste(
      "Source: Exact propagation of baseline sampling uncertainty.",
      "Points: unconditional expected detection probabilities.",
      "Bars: central 95% quantile ranges of conditional detection probabilities.",
      "These are performance ranges, not confidence intervals for the mean.",
      sep = "\n"
    )
  ) +
  theme_baseline()

# 27. Detection target reliability chart --------------------

baseline_target_chart_data <-
  baseline_target_reliability %>%
  mutate(
    target_label = factor(
      percent(target_detection_rate, accuracy = 1),
      levels = c("80%", "90%", "95%")
    ),
    
    volume_label = factor(
      paste0(comma(transfers_due), " payments"),
      levels = c("500 payments", "2,000 payments")
    )
  )

plot_baseline_targets <- ggplot(
  baseline_target_chart_data,
  
  aes(
    x = factor(baseline_days),
    y = probability_target_achieved,
    fill = target_label
  )
) +
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7
  ) +
  facet_grid(process_condition ~ volume_label) +
  scale_fill_manual(
    values = c(
      "80%" = color_blue,
      "90%" = color_teal,
      "95%" = color_orange
    )
  ) +
  scale_y_continuous(
    labels = label_percent(accuracy = 1),
    breaks = seq(0, 1, 0.25),
    expand = expansion(mult = c(0, 0.05))
  ) +
  coord_cartesian(ylim = c(0, 1)) +
  labs(
    title = "RECON | Detection Target Reliability",
    subtitle =
      "Probability of meeting detection targets after baseline estimation",
    x = "Baseline calibration days",
    y = "Probability target is achieved",
    caption = paste(
      "Source: Exact baseline sampling distribution.",
      "Reliability is evaluated across repeated hypothetical baseline samples.",
      "Monitoring volumes and true process probabilities remain fixed.",
      sep = "\n"
    )
  ) +
  theme_baseline()

# 28. Combined sensitivity overview -------------------------

baseline_overview <- (
  (
    plot_baseline_distribution +
      labs(
        title = "Baseline Estimation",
        subtitle = "Calibration sample uncertainty",
        caption = NULL
      )
  ) +
    (
      plot_baseline_detection +
        labs(
          title = "Detection Sensitivity",
          subtitle = "Impact of reference-rate error",
          caption = NULL
        )
    )
) / (
  (
    plot_baseline_false_alarm +
      labs(
        title = "False-Alarm Sensitivity",
        subtitle = "Stable process conditions",
        caption = NULL
      )
  ) +
    (
      plot_baseline_performance +
        labs(
          title = "Detection Reliability",
          subtitle = "Baseline-induced performance variation",
          caption = NULL
        )
    )
) +
  plot_annotation(
    title = "RECON | Baseline Estimation Sensitivity",
    
    subtitle = paste(
      "4 calibration periods |",
      "2 monitoring volumes |",
      "3 process conditions"
    ),
    
    caption = paste(
      "Source: Synthetic payment reconciliation model.",
      "Baseline uncertainty is propagated using exact binomial probabilities.",
      "Results assume independent baseline and monitoring samples.",
      sep = "\n"
    ),
    
    tag_levels = "A",
    
    theme = theme(
      plot.title = element_text(
        size = 25,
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

# 29. Function testing --------------------------------------

baseline_function_test <- baseline_exact_monitoring(
  transfers_due = 500L,
  true_probability = 0.03,
  reference_rate = 0.03
)

baseline_test_counts <- 0:500

baseline_test_probabilities <- dbinom(
  baseline_test_counts,
  size = 500,
  prob = 0.03
)

baseline_direct_high <- sum(
  baseline_test_probabilities[
    baseline_test_counts / 500 >
      baseline_function_test$upper_control_limit
  ]
)

baseline_direct_low <- sum(
  baseline_test_probabilities[
    baseline_test_counts / 500 <
      baseline_function_test$lower_control_limit
  ]
)

baseline_boundary_test <- baseline_exact_monitoring(
  transfers_due = c(500L, 500L),
  true_probability = c(0.03, 0.03),
  reference_rate = c(0, 1)
)

baseline_function_tests <- tibble(
  check_id = 1:15,
  
  check_name = c(
    "High-signal probability matches enumeration",
    "Low-signal probability matches enumeration",
    "Two-sided probability matches enumeration",
    "Zero reference produces zero upper limit",
    "Unit reference produces unit lower limit",
    "Zero reference produces no lower alerts",
    "Unit reference produces no upper alerts",
    "Weighted median calculated correctly",
    "Weighted lower quantile calculated correctly",
    "Weighted upper quantile calculated correctly",
    "Floating-point upper deviation corrected",
    "Floating-point lower deviation corrected",
    "Valid probabilities preserved",
    "Invalid upper probability rejected",
    "Invalid lower probability rejected"
  ),
  
  passed = c(
    near(
      baseline_function_test$high_signal_rate,
      baseline_direct_high
    ),
    
    near(
      baseline_function_test$low_signal_rate,
      baseline_direct_low
    ),
    
    near(
      baseline_function_test$two_sided_signal_rate,
      baseline_direct_high + baseline_direct_low
    ),
    
    near(baseline_boundary_test$upper_control_limit[1], 0),
    
    near(baseline_boundary_test$lower_control_limit[2], 1),
    
    near(baseline_boundary_test$low_signal_rate[1], 0),
    
    near(baseline_boundary_test$high_signal_rate[2], 0),
    
    near(
      baseline_weighted_quantile(
        c(1, 2, 3), c(0.2, 0.6, 0.2), 0.50
      ),
      2
    ),
    
    near(
      baseline_weighted_quantile(
        c(1, 2, 3), c(0.2, 0.6, 0.2), 0.10
      ),
      1
    ),
    
    near(
      baseline_weighted_quantile(
        c(1, 2, 3), c(0.2, 0.6, 0.2), 0.90
      ),
      3
    ),
    
    identical(
      bound_probability(1 + .Machine$double.eps),
      1
    ),
    
    identical(
      bound_probability(-.Machine$double.eps),
      0
    ),
    
    identical(
      bound_probability(c(0, 0.25, 0.5, 1)),
      c(0, 0.25, 0.5, 1)
    ),
    
    inherits(
      try(bound_probability(1.01), silent = TRUE),
      "try-error"
    ),
    
    inherits(
      try(bound_probability(-0.01), silent = TRUE),
      "try-error"
    )
  )
) %>%
  mutate(
    passed = coalesce(passed, FALSE),
    status = if_else(passed, "PASS", "FAIL")
  )

stopifnot(all(baseline_function_tests$passed))

# 30. Analytical validation ---------------------------------

baseline_expected_support_size <- sum(
  baseline_periods * baseline_daily_volume + 1
)

baseline_variance_comparison <-
  baseline_estimation_summary %>%
  left_join(
    baseline_calibration_design %>%
      select(baseline_days, theoretical_baseline_se),
    by = "baseline_days"
  )

baseline_validation <- tibble(
  check_id = 1:22,
  
  check_name = c(
    "Correct calibration period count",
    "Correct estimator support size",
    "Estimator probabilities sum to one",
    "Baseline estimator is unbiased",
    "Estimator variance matches binomial theory",
    "Correct reference sensitivity grid size",
    "Reference sensitivity probabilities are valid",
    "Correct propagated dataset size",
    "Correct performance summary row count",
    "Propagated probability weights sum to one",
    "Expected detection probabilities are valid",
    "Performance quantile ranges are ordered",
    "Performance quantile ranges are bounded",
    "Correct detection target row count",
    "Target achievement probabilities strictly bounded",
    "Target achievement and failure reconcile",
    "Baseline standard error decreases with sample size",
    "Original theoretical benchmarks reproduced",
    "Original baseline count matches reference rate",
    "All propagated signal probabilities reconcile",
    "Target failure probabilities strictly bounded",
    "All target chart rows retained"
  ),
  
  passed = c(
    nrow(baseline_calibration_design) == 4L,
    
    nrow(baseline_estimator_distribution) ==
      baseline_expected_support_size,
    
    all(abs(
      baseline_estimation_summary$probability_sum - 1
    ) < baseline_tolerance),
    
    all(abs(
      baseline_estimation_summary$expected_reference_rate -
        baseline_true_probability
    ) < baseline_tolerance),
    
    all(abs(
      baseline_variance_comparison$baseline_se -
        baseline_variance_comparison$theoretical_baseline_se
    ) < baseline_tolerance),
    
    nrow(baseline_reference_sensitivity) ==
      length(baseline_reference_grid) *
      length(baseline_monitoring_volumes) *
      length(baseline_process_probabilities),
    
    all(between(
      baseline_reference_sensitivity$high_signal_rate,
      0, 1
    )),
    
    nrow(baseline_propagation_results) ==
      baseline_expected_support_size *
      length(baseline_monitoring_volumes) *
      length(baseline_process_probabilities),
    
    nrow(baseline_performance_summary) == 24L,
    
    all(abs(
      baseline_performance_summary$probability_sum - 1
    ) < baseline_tolerance),
    
    all(between(
      baseline_performance_summary$expected_high_signal_rate,
      0, 1
    )),
    
    all(
      baseline_performance_summary$lower_performance_95 <=
        baseline_performance_summary$upper_performance_95
    ),
    
    all(
      baseline_performance_summary$lower_performance_95 >= 0 &
        baseline_performance_summary$upper_performance_95 <= 1
    ),
    
    nrow(baseline_target_reliability) == 48L,
    
    all(between(
      baseline_target_reliability$probability_target_achieved,
      0, 1
    )),
    
    all(abs(
      baseline_target_reliability$probability_target_achieved +
        baseline_target_reliability$probability_target_missed -
        1
    ) < baseline_tolerance),
    
    all(diff(
      baseline_estimation_summary$baseline_se[
        order(baseline_estimation_summary$baseline_days)
      ]
    ) < 0),
    
    all(baseline_benchmark_comparison$passed),
    
    abs(
      original_baseline_unmatched /
        original_baseline_payments -
        estimated_baseline_rate
    ) < baseline_tolerance,
    
    all(abs(
      baseline_propagation_results$high_signal_rate +
        baseline_propagation_results$low_signal_rate +
        baseline_propagation_results$within_limits_rate -
        1
    ) < baseline_tolerance),
    
    all(between(
      baseline_target_reliability$probability_target_missed,
      0, 1
    )),
    
    {
      built_bars <- ggplot_build(
        plot_baseline_targets
      )$data[[1]]
      
      nrow(built_bars) == 48L &&
        all(is.finite(built_bars$ymin)) &&
        all(is.finite(built_bars$ymax)) &&
        all(between(built_bars$ymax, 0, 1))
    }
  )
) %>%
  mutate(
    passed = coalesce(passed, FALSE),
    status = if_else(passed, "PASS", "FAIL")
  )

print(baseline_validation, n = Inf, width = Inf)

stopifnot(all(baseline_validation$passed))

# 31. Create output directories -----------------------------

baseline_output_directories <- c(
  "outputs/figures",
  "outputs/tables/performance",
  "data/processed/performance"
)

walk(
  baseline_output_directories,
  
  function(directory) {
    dir.create(
      directory,
      recursive = TRUE,
      showWarnings = FALSE
    )
  }
)

# 32. Export visualizations ----------------------------------

baseline_figure_exports <- list(
  "21_baseline_estimation_distribution" =
    plot_baseline_distribution,
  
  "22_baseline_detection_sensitivity" =
    plot_baseline_detection,
  
  "23_baseline_false_alarm_sensitivity" =
    plot_baseline_false_alarm,
  
  "24_baseline_detection_reliability" =
    plot_baseline_performance,
  
  "25_baseline_target_reliability" =
    plot_baseline_targets,
  
  "26_baseline_sensitivity_overview" =
    baseline_overview
)

iwalk(
  baseline_figure_exports,
  
  function(plot_object, file_name) {
    
    figure_width <- if (
      file_name == "26_baseline_sensitivity_overview"
    ) 19 else 14
    
    figure_height <- case_when(
      file_name == "26_baseline_sensitivity_overview" ~ 14,
      file_name == "22_baseline_detection_sensitivity" ~ 10,
      file_name == "25_baseline_target_reliability" ~ 10,
      TRUE ~ 8
    )
    
    ggsave(
      filename = file.path(
        "outputs/figures",
        paste0(file_name, ".png")
      ),
      plot = plot_object,
      width = figure_width,
      height = figure_height,
      dpi = 300,
      bg = "white"
    )
    
    ggsave(
      filename = file.path(
        "outputs/figures",
        paste0(file_name, ".pdf")
      ),
      plot = plot_object,
      width = figure_width,
      height = figure_height,
      bg = "white"
    )
  }
)

# 33. Export analytical tables ------------------------------

baseline_table_exports <- list(
  baseline_calibration_design =
    baseline_calibration_design,
  
  baseline_estimation_summary =
    baseline_estimation_summary,
  
  original_baseline_assessment =
    original_baseline_assessment,
  
  baseline_reference_sensitivity =
    baseline_reference_sensitivity,
  
  baseline_benchmark_comparison =
    baseline_benchmark_comparison,
  
  baseline_performance_summary =
    baseline_performance_summary,
  
  baseline_target_reliability =
    baseline_target_reliability,
  
  baseline_calibration_comparison =
    baseline_calibration_comparison,
  
  baseline_management_summary =
    baseline_management_summary,
  
  baseline_source_integrity =
    baseline_source_integrity,
  
  baseline_function_tests =
    baseline_function_tests,
  
  baseline_validation =
    baseline_validation
)

iwalk(
  baseline_table_exports,
  
  function(dataset, dataset_name) {
    
    write_csv(
      dataset,
      
      file.path(
        "outputs/tables/performance",
        paste0(dataset_name, ".csv")
      ),
      
      na = ""
    )
  }
)

# 34. Preserve full analytical datasets ---------------------

baseline_rds_exports <- list(
  "data/processed/performance/baseline_estimator_distribution.rds" =
    baseline_estimator_distribution,
  
  "data/processed/performance/baseline_propagation_results.rds" =
    baseline_propagation_results
)

iwalk(
  baseline_rds_exports,
  
  function(dataset, file_path) {
    
    saveRDS(
      dataset,
      file_path,
      compress = "gzip"
    )
  }
)

# 35. Validate RDS round-trips ------------------------------

baseline_rds_validation <- imap_dfr(
  baseline_rds_exports,
  
  function(dataset, file_path) {
    
    imported_dataset <- readRDS(file_path)
    
    tibble(
      file_path = file_path,
      original_rows = nrow(dataset),
      imported_rows = nrow(imported_dataset),
      passed = identical(dataset, imported_dataset)
    )
  }
) %>%
  mutate(
    status = if_else(passed, "PASS", "FAIL")
  )

stopifnot(all(baseline_rds_validation$passed))

write_csv(
  baseline_rds_validation,
  "outputs/tables/performance/baseline_rds_validation.csv"
)

# 36. Consolidate quality assurance -------------------------

baseline_quality_summary <- tibble(
  test_category = c(
    "Source file integrity",
    "Probability and quantile function testing",
    "Original theoretical benchmark agreement",
    "Baseline sensitivity validation",
    "RDS round-trip validation"
  ),
  
  total_checks = c(
    nrow(baseline_source_integrity),
    nrow(baseline_function_tests),
    nrow(baseline_benchmark_comparison),
    nrow(baseline_validation),
    nrow(baseline_rds_validation)
  ),
  
  passed_checks = c(
    sum(baseline_source_integrity$passed),
    sum(baseline_function_tests$passed),
    sum(baseline_benchmark_comparison$passed),
    sum(baseline_validation$passed),
    sum(baseline_rds_validation$passed)
  )
) %>%
  mutate(
    failed_checks = total_checks - passed_checks,
    pass_rate = passed_checks / total_checks,
    status = if_else(failed_checks == 0, "PASS", "FAIL")
  )

stopifnot(all(baseline_quality_summary$status == "PASS"))

write_csv(
  baseline_quality_summary,
  "outputs/tables/performance/baseline_quality_summary.csv"
)

# 37. Export manifest ---------------------------------------

baseline_figure_paths <- unlist(
  lapply(
    names(baseline_figure_exports),
    
    function(file_name) {
      file.path(
        "outputs/figures",
        paste0(file_name, c(".png", ".pdf"))
      )
    }
  )
)

baseline_expected_exports <- c(
  baseline_figure_paths,
  
  file.path(
    "outputs/tables/performance",
    paste0(names(baseline_table_exports), ".csv")
  ),
  
  names(baseline_rds_exports),
  
  "outputs/tables/performance/baseline_rds_validation.csv",
  
  "outputs/tables/performance/baseline_quality_summary.csv"
)

baseline_export_manifest <- tibble(
  file_path = baseline_expected_exports,
  
  exists = file.exists(baseline_expected_exports),
  
  size_bytes = file.info(baseline_expected_exports)$size,
  
  md5_checksum = unname(
    tools::md5sum(baseline_expected_exports)
  )
) %>%
  mutate(
    exported = exists &
      !is.na(size_bytes) &
      size_bytes > 0 &
      !is.na(md5_checksum),
    
    status = if_else(exported, "SUCCESS", "FAILED")
  )

stopifnot(all(baseline_export_manifest$exported))

write_csv(
  baseline_export_manifest,
  "outputs/tables/performance/baseline_export_manifest.csv"
)

# 38. Final execution summary -------------------------------

print(baseline_estimation_summary, n = Inf, width = Inf)

print(original_baseline_assessment, width = Inf)

print(baseline_management_summary, n = Inf, width = Inf)

print(baseline_quality_summary, n = Inf, width = Inf)

message(
  "\n",
  "====================================================\n",
  "RECON | BASELINE ESTIMATION SENSITIVITY\n",
  "====================================================\n",
  
  "True stable probability: ",
  percent(baseline_true_probability, accuracy = 0.01),
  "\n",
  
  "Observed estimated baseline: ",
  percent(estimated_baseline_rate, accuracy = 0.0001),
  "\n",
  
  "Calibration periods: ",
  length(baseline_periods), "\n",
  
  "Monitoring volumes: ",
  length(baseline_monitoring_volumes), "\n",
  
  "Process conditions: ",
  length(baseline_process_probabilities), "\n",
  
  "Distinct reference rates: ",
  comma(length(baseline_reference_grid)), "\n",
  
  "Reference sensitivity evaluations: ",
  comma(nrow(baseline_reference_sensitivity)), "\n",
  
  "Baseline estimator outcomes: ",
  comma(nrow(baseline_estimator_distribution)), "\n",
  
  "Propagated probability evaluations: ",
  comma(nrow(baseline_propagation_results)), "\n",
  
  "Performance summary results: ",
  nrow(baseline_performance_summary), "\n",
  
  "Detection target evaluations: ",
  nrow(baseline_target_reliability), "\n",
  
  "Maximum target probability: ",
  max(baseline_target_reliability$probability_target_achieved),
  "\n",
  
  "Probability bounds: PASS\n",
  
  "Target chart rows: ",
  nrow(ggplot_build(plot_baseline_targets)$data[[1]]),
  "/48\n",
  
  "Source integrity checks: ",
  sum(baseline_source_integrity$passed),
  "/", nrow(baseline_source_integrity), "\n",
  
  "Function tests: ",
  sum(baseline_function_tests$passed),
  "/", nrow(baseline_function_tests), "\n",
  
  "Original benchmark agreement: ",
  sum(baseline_benchmark_comparison$passed),
  "/", nrow(baseline_benchmark_comparison), "\n",
  
  "Analytical validation: ",
  sum(baseline_validation$passed),
  "/", nrow(baseline_validation), "\n",
  
  "RDS round-trip validation: ",
  sum(baseline_rds_validation$passed),
  "/", nrow(baseline_rds_validation), "\n",
  
  "Total quality checks: ",
  sum(baseline_quality_summary$passed_checks),
  "/", sum(baseline_quality_summary$total_checks), "\n",
  
  "Visualization exports: ",
  sum(file.exists(baseline_figure_paths)),
  "/", length(baseline_figure_paths), "\n",
  
  "Primary exports: ",
  sum(baseline_export_manifest$exported),
  "/", nrow(baseline_export_manifest), "\n",
  
  "Overall status: SUCCESS\n",
  
  "====================================================\n",
  "Task 7.4 completed successfully.\n",
  "Ready for control threshold optimization.\n",
  "===================================================="
)

print(baseline_overview)

if (interactive()) {
  View(baseline_estimation_summary)
  View(baseline_management_summary)
  View(baseline_target_reliability)
  View(baseline_quality_summary)
}
