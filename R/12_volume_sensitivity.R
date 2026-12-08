
# ============================================================
# PROJECT: Payment Reconciliation Monitoring Using SPC
# SCRIPT: 12_volume_sensitivity.R
# PURPOSE: Evaluate transaction-volume sensitivity and
#          exact statistical detection power
# DATA SOURCE: Validated synthetic Monte Carlo experiment
# ============================================================


# 1. Load required libraries ---------------------------------

library(tidyverse)
library(scales)
library(patchwork)


# 2. Define project visualization settings -------------------

color_navy <- "#142D4E"
color_blue <- "#3478B8"
color_teal <- "#0D9488"
color_orange <- "#D97706"
color_red <- "#DC2626"
color_background <- "#F1F5F9"

volume_tolerance <- 1e-10


# 3. Load validated experimental results ---------------------

mc_table_directory <- "outputs/tables/monte_carlo"

scenario_design <- read_csv(
  file.path(
    mc_table_directory,
    "scenario_design.csv"
  ),
  show_col_types = FALSE
)

reference_design <- read_csv(
  file.path(
    mc_table_directory,
    "reference_design.csv"
  ),
  show_col_types = FALSE
)

mc_signal_comparison <- read_csv(
  file.path(
    mc_table_directory,
    "mc_signal_comparison.csv"
  ),
  show_col_types = FALSE
)

mc_probability_validation <- read_csv(
  file.path(
    mc_table_directory,
    "mc_probability_validation.csv"
  ),
  show_col_types = FALSE
)

mc_export_manifest <- read_csv(
  file.path(
    mc_table_directory,
    "mc_export_manifest.csv"
  ),
  show_col_types = FALSE
)


# 4. Verify source file integrity ----------------------------

volume_source_files <- file.path(
  mc_table_directory,
  c(
    "scenario_design.csv",
    "reference_design.csv",
    "mc_signal_comparison.csv",
    "mc_probability_validation.csv"
  )
)

volume_source_integrity <- mc_export_manifest %>%
  filter(file_path %in% volume_source_files) %>%
  mutate(
    current_checksum = unname(
      tools::md5sum(file_path)
    ),
    passed = md5_checksum == current_checksum,
    status = if_else(
      passed,
      "PASS",
      "FAIL"
    )
  ) %>%
  select(
    file_path,
    md5_checksum,
    current_checksum,
    passed,
    status
  )

stopifnot(
  nrow(volume_source_integrity) == 4L,
  all(volume_source_integrity$passed),
  nrow(scenario_design) == 6L,
  nrow(reference_design) == 2L,
  nrow(mc_signal_comparison) == 12L,
  all(
    mc_probability_validation$status == "PASS"
  )
)


# 5. Define volume sensitivity parameters --------------------

minimum_volume <- 100L

maximum_volume <- 10000L

volume_increment <- 1L

volume_sigma_multiplier <- 3

stable_probability <- 0.03

moderate_probability <- 0.05

severe_probability <- 0.07

target_detection_rates <- c(
  0.80,
  0.90,
  0.95
)

benchmark_volumes <- c(
  100L,
  250L,
  500L,
  750L,
  1000L,
  1500L,
  2000L,
  3000L,
  5000L,
  7500L,
  10000L
)

volume_grid <- seq.int(
  minimum_volume,
  maximum_volume,
  by = volume_increment
)


# 6. Define the experimental process conditions -------------

volume_process_design <- tibble(
  process_condition = c(
    "Stable",
    "Moderate deterioration",
    "Severe deterioration"
  ),
  
  true_probability = c(
    stable_probability,
    moderate_probability,
    severe_probability
  ),
  
  is_deteriorated = c(
    FALSE,
    TRUE,
    TRUE
  )
)


# 7. Define exact binomial monitoring function ---------------

calculate_exact_monitoring <- function(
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
    all(true_probability >= 0),
    all(true_probability <= 1),
    all(is.finite(reference_rate)),
    all(reference_rate > 0),
    all(reference_rate < 1),
    length(sigma_multiplier) == 1L,
    is.finite(sigma_multiplier),
    sigma_multiplier > 0
  )
  
  input_data <- tibble(
    transfers_due = transfers_due,
    true_probability = true_probability,
    reference_rate = reference_rate
  )
  
  input_data %>%
    mutate(
      
      standard_error = sqrt(
        reference_rate *
          (1 - reference_rate) /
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
      
      # Snap floating-point values extremely close to
      # integer boundaries before applying strict rules.
      
      upper_count_boundary =
        transfers_due * upper_control_limit,
      
      lower_count_boundary =
        transfers_due * lower_control_limit,
      
      upper_count_boundary = if_else(
        abs(
          upper_count_boundary -
            round(upper_count_boundary)
        ) < 1e-10,
        round(upper_count_boundary),
        upper_count_boundary
      ),
      
      lower_count_boundary = if_else(
        abs(
          lower_count_boundary -
            round(lower_count_boundary)
        ) < 1e-10,
        round(lower_count_boundary),
        lower_count_boundary
      ),
      
      # High signal: observed proportion > UCL
      
      upper_alert_count =
        floor(upper_count_boundary) + 1,
      
      # Low signal: observed proportion < LCL
      
      lower_alert_count =
        ceiling(lower_count_boundary) - 1,
      
      theoretical_high_signal_rate = pbinom(
        upper_alert_count - 1,
        size = transfers_due,
        prob = true_probability,
        lower.tail = FALSE
      ),
      
      theoretical_low_signal_rate = pbinom(
        lower_alert_count,
        size = transfers_due,
        prob = true_probability
      ),
      
      theoretical_two_sided_rate =
        theoretical_high_signal_rate +
        theoretical_low_signal_rate,
      
      theoretical_within_limits_rate =
        1 - theoretical_two_sided_rate,
      
      expected_unmatched =
        transfers_due * true_probability,
      
      control_limit_width =
        upper_control_limit -
        lower_control_limit
    )
}


# 8. Create the full volume sensitivity design ---------------

volume_sensitivity_design <- crossing(
  
  transfers_due = volume_grid,
  
  reference_id =
    reference_design$reference_id,
  
  process_condition =
    volume_process_design$process_condition
  
) %>%
  
  left_join(
    reference_design %>%
      select(
        reference_id,
        reference_rate
      ),
    by = "reference_id"
  ) %>%
  
  left_join(
    volume_process_design,
    by = "process_condition"
  )


# 9. Calculate exact monitoring probabilities ----------------

volume_monitoring_results <-
  calculate_exact_monitoring(
    
    transfers_due =
      volume_sensitivity_design$transfers_due,
    
    true_probability =
      volume_sensitivity_design$true_probability,
    
    reference_rate =
      volume_sensitivity_design$reference_rate,
    
    sigma_multiplier =
      volume_sigma_multiplier
  )


volume_sensitivity <- bind_cols(
  
  volume_sensitivity_design %>%
    select(
      reference_id,
      process_condition,
      is_deteriorated
    ),
  
  volume_monitoring_results
  
) %>%
  
  mutate(
    
    detection_rate = if_else(
      is_deteriorated,
      theoretical_high_signal_rate,
      NA_real_
    ),
    
    missed_detection_rate = if_else(
      is_deteriorated,
      1 - theoretical_high_signal_rate,
      NA_real_
    ),
    
    false_positive_rate = if_else(
      !is_deteriorated,
      theoretical_high_signal_rate,
      NA_real_
    ),
    
    primary_metric = if_else(
      is_deteriorated,
      "Detection rate",
      "False-positive rate"
    ),
    
    primary_metric_value =
      theoretical_high_signal_rate
    
  ) %>%
  
  arrange(
    reference_id,
    true_probability,
    transfers_due
  )


print(
  volume_sensitivity,
  n = 10,
  width = Inf
)


# 10. Extract detection and false-positive curves ------------

volume_power_curves <- volume_sensitivity %>%
  filter(is_deteriorated)


volume_false_alarm_curves <- volume_sensitivity %>%
  filter(!is_deteriorated)


# 11. Extract benchmark transaction volumes -----------------

volume_benchmark_results <- volume_sensitivity %>%
  filter(
    transfers_due %in% benchmark_volumes
  ) %>%
  select(
    reference_id,
    reference_rate,
    process_condition,
    true_probability,
    transfers_due,
    expected_unmatched,
    lower_control_limit,
    upper_control_limit,
    upper_alert_count,
    primary_metric,
    primary_metric_value,
    theoretical_two_sided_rate
  ) %>%
  arrange(
    reference_id,
    true_probability,
    transfers_due
  )

print(
  volume_benchmark_results,
  n = Inf,
  width = Inf
)

View(volume_benchmark_results)


# 12. Compare exact probabilities with Monte Carlo results ---

volume_mc_comparison <- mc_signal_comparison %>%
  
  select(
    reference_id,
    scenario_id,
    transfers_due,
    true_probability,
    empirical_high_signal_rate,
    theoretical_high_signal_rate
  ) %>%
  
  rename(
    previous_theoretical_probability =
      theoretical_high_signal_rate
  ) %>%
  
  left_join(
    
    volume_sensitivity %>%
      select(
        reference_id,
        transfers_due,
        true_probability,
        theoretical_high_signal_rate
      ),
    
    by = c(
      "reference_id",
      "transfers_due",
      "true_probability"
    )
  ) %>%
  
  mutate(
    
    theoretical_difference =
      theoretical_high_signal_rate -
      previous_theoretical_probability,
    
    empirical_difference =
      empirical_high_signal_rate -
      theoretical_high_signal_rate,
    
    empirical_difference_pp =
      empirical_difference * 100,
    
    theoretical_agreement =
      abs(theoretical_difference) <
      volume_tolerance,
    
    status = if_else(
      theoretical_agreement,
      "PASS",
      "FAIL"
    )
  )

print(
  volume_mc_comparison,
  n = Inf,
  width = Inf
)

View(volume_mc_comparison)

stopifnot(
  nrow(volume_mc_comparison) == 12L,
  all(volume_mc_comparison$theoretical_agreement)
)


# 13. Calculate sustained detection probabilities ------------

# Exact binomial power is not strictly monotonic because
# integer alert thresholds change as volume increases.
#
# The suffix minimum identifies the lowest power observed
# at the current volume or any larger evaluated volume.

volume_power_curves <- volume_power_curves %>%
  
  group_by(
    reference_id,
    process_condition
  ) %>%
  
  arrange(
    transfers_due,
    .by_group = TRUE
  ) %>%
  
  mutate(
    
    sustained_detection_rate =
      rev(
        cummin(
          rev(detection_rate)
        )
      )
    
  ) %>%
  
  ungroup()


# 14. Determine target detection volume requirements ---------

volume_target_design <- crossing(
  
  reference_id =
    reference_design$reference_id,
  
  process_condition = c(
    "Moderate deterioration",
    "Severe deterioration"
  ),
  
  target_detection_rate =
    target_detection_rates
)


find_volume_requirement <- function(
    reference,
    condition,
    target
) {
  
  curve <- volume_power_curves %>%
    filter(
      reference_id == reference,
      process_condition == condition
    ) %>%
    arrange(transfers_due)
  
  first_crossing <- curve %>%
    filter(
      detection_rate >= target
    ) %>%
    slice_head(n = 1)
  
  sustained_crossing <- curve %>%
    filter(
      sustained_detection_rate >= target
    ) %>%
    slice_head(n = 1)
  
  tibble(
    
    reference_id = reference,
    
    process_condition = condition,
    
    target_detection_rate = target,
    
    first_crossing_volume = if (
      nrow(first_crossing) > 0
    ) {
      first_crossing$transfers_due
    } else {
      NA_integer_
    },
    
    first_crossing_power = if (
      nrow(first_crossing) > 0
    ) {
      first_crossing$detection_rate
    } else {
      NA_real_
    },
    
    sustained_required_volume = if (
      nrow(sustained_crossing) > 0
    ) {
      sustained_crossing$transfers_due
    } else {
      NA_integer_
    },
    
    sustained_minimum_power = if (
      nrow(sustained_crossing) > 0
    ) {
      sustained_crossing$
        sustained_detection_rate
    } else {
      NA_real_
    },
    
    maximum_evaluated_volume =
      maximum_volume
  )
}


volume_requirements <- purrr::pmap_dfr(
  
  volume_target_design,
  
  function(
    reference_id,
    process_condition,
    target_detection_rate
  ) {
    
    find_volume_requirement(
      reference = reference_id,
      condition = process_condition,
      target = target_detection_rate
    )
  }
  
) %>%
  
  mutate(
    
    additional_sustained_volume =
      sustained_required_volume -
      first_crossing_volume,
    
    target_status = if_else(
      is.na(sustained_required_volume),
      "Not achieved within evaluated range",
      "Achieved"
    )
  ) %>%
  
  arrange(
    process_condition,
    reference_id,
    target_detection_rate
  )

print(
  volume_requirements,
  n = Inf,
  width = Inf
)

View(volume_requirements)


# 15. Compare reference-method volume requirements -----------

volume_requirement_comparison <-
  volume_requirements %>%
  
  select(
    process_condition,
    target_detection_rate,
    reference_id,
    sustained_required_volume
  ) %>%
  
  pivot_wider(
    names_from = reference_id,
    values_from = sustained_required_volume
  ) %>%
  
  mutate(
    
    additional_estimated_volume =
      Estimated - Known,
    
    relative_volume_increase =
      (Estimated - Known) / Known
  ) %>%
  
  arrange(
    process_condition,
    target_detection_rate
  )

print(
  volume_requirement_comparison,
  n = Inf,
  width = Inf
)

View(volume_requirement_comparison)


# 16. Evaluate the original case-study transaction volumes ---

volume_case_study_comparison <-
  volume_power_curves %>%
  
  filter(
    transfers_due %in% c(
      500L,
      2000L
    )
  ) %>%
  
  select(
    reference_id,
    process_condition,
    transfers_due,
    detection_rate
  ) %>%
  
  pivot_wider(
    names_from = transfers_due,
    values_from = detection_rate,
    names_prefix = "volume_"
  ) %>%
  
  mutate(
    
    detection_improvement =
      volume_2000 - volume_500,
    
    detection_improvement_pp =
      detection_improvement * 100,
    
    missed_detection_at_500 =
      1 - volume_500,
    
    missed_detection_at_2000 =
      1 - volume_2000
  )

print(
  volume_case_study_comparison,
  n = Inf,
  width = Inf
)

View(volume_case_study_comparison)


# 17. Evaluate false alarms at benchmark volumes -------------

volume_false_alarm_summary <-
  volume_false_alarm_curves %>%
  
  filter(
    transfers_due %in% benchmark_volumes
  ) %>%
  
  transmute(
    
    reference_id,
    
    reference_rate,
    
    transfers_due,
    
    false_positive_rate =
      theoretical_high_signal_rate,
    
    lower_signal_rate =
      theoretical_low_signal_rate,
    
    two_sided_signal_rate =
      theoretical_two_sided_rate,
    
    expected_high_alerts_per_10000_days =
      false_positive_rate * 10000,
    
    expected_total_alerts_per_10000_days =
      two_sided_signal_rate * 10000
  )

print(
  volume_false_alarm_summary,
  n = Inf,
  width = Inf
)

View(volume_false_alarm_summary)


# 18. Evaluate control-limit precision -----------------------

volume_control_limit_summary <-
  volume_sensitivity %>%
  
  filter(
    !is_deteriorated,
    transfers_due %in% benchmark_volumes
  ) %>%
  
  select(
    
    reference_id,
    
    reference_rate,
    
    transfers_due,
    
    standard_error,
    
    lower_control_limit,
    
    upper_control_limit,
    
    control_limit_width,
    
    upper_alert_count,
    
    lower_alert_count
  ) %>%
  
  mutate(
    
    control_limit_width_pp =
      control_limit_width * 100
  )

print(
  volume_control_limit_summary,
  n = Inf,
  width = Inf
)


# 19. Define reusable visualization theme --------------------

theme_volume <- function() {
  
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
        color = color_navy,
        size = 12
      ),
      
      strip.background = element_rect(
        fill = color_background,
        color = NA
      ),
      
      panel.grid.minor =
        element_blank(),
      
      panel.spacing =
        grid::unit(1.5, "lines"),
      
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
      
      plot.margin =
        margin(20, 25, 20, 25)
    )
}


reference_colors <- c(
  "Estimated" = color_blue,
  "Known" = color_teal
)

reference_labels <- c(
  "Estimated" = "Estimated baseline",
  "Known" = "Known baseline"
)


# 20. Create exact statistical power curves ------------------

plot_volume_power <- ggplot(
  
  volume_power_curves,
  
  aes(
    x = transfers_due,
    y = detection_rate,
    color = reference_id
  )
  
) +
  
  geom_hline(
    yintercept = target_detection_rates,
    linetype = "dashed",
    color = "#94A3B8",
    linewidth = 0.5
  ) +
  
  geom_vline(
    xintercept = c(500, 2000),
    linetype = "dotted",
    color = color_orange,
    linewidth = 0.7
  ) +
  
  geom_line(
    linewidth = 0.8
  ) +
  
  geom_point(
    
    data = volume_power_curves %>%
      filter(
        transfers_due %in% c(
          500L,
          2000L
        )
      ),
    
    size = 3
  ) +
  
  facet_wrap(
    ~ process_condition,
    ncol = 1
  ) +
  
  scale_color_manual(
    values = reference_colors,
    labels = reference_labels
  ) +
  
  scale_x_log10(
    
    breaks = c(
      100,
      250,
      500,
      1000,
      2000,
      5000,
      10000
    ),
    
    labels = label_comma()
  ) +
  
  scale_y_continuous(
    
    labels = label_percent(
      accuracy = 1
    ),
    
    breaks = c(
      0,
      0.25,
      0.50,
      0.80,
      0.90,
      0.95,
      1
    ),
    
    limits = c(0, 1)
  ) +
  
  labs(
    
    title =
      "RECON | Transaction-Volume Detection Power",
    
    subtitle =
      "Exact binomial probabilities across daily payment volumes",
    
    x =
      "Daily eligible payments (log scale)",
    
    y =
      "Detection probability",
    
    caption = paste(
      "Source: Exact binomial model under synthetic process assumptions.",
      "Gray dashed lines: 80%, 90% and 95% detection targets.",
      "Orange dotted lines: original case-study volumes.",
      "Local fluctuations arise from discrete integer alert thresholds.",
      sep = "\n"
    )
  ) +
  
  theme_volume()


print(plot_volume_power)


# 21. Create false-positive sensitivity curves ---------------

plot_volume_false_alarm <- ggplot(
  
  volume_false_alarm_curves,
  
  aes(
    x = transfers_due,
    y = theoretical_high_signal_rate,
    color = reference_id
  )
  
) +
  
  geom_line(
    linewidth = 0.7
  ) +
  
  geom_hline(
    yintercept = pnorm(
      -volume_sigma_multiplier
    ),
    linetype = "dashed",
    color = color_orange,
    linewidth = 0.8
  ) +
  
  geom_vline(
    xintercept = c(500, 2000),
    linetype = "dotted",
    color = "#94A3B8"
  ) +
  
  geom_point(
    
    data = volume_false_alarm_curves %>%
      filter(
        transfers_due %in% c(
          500L,
          2000L
        )
      ),
    
    size = 3
  ) +
  
  scale_color_manual(
    values = reference_colors,
    labels = reference_labels
  ) +
  
  scale_x_log10(
    
    breaks = c(
      100,
      250,
      500,
      1000,
      2000,
      5000,
      10000
    ),
    
    labels = label_comma()
  ) +
  
  scale_y_continuous(
    labels = label_percent(
      accuracy = 0.01
    )
  ) +
  
  labs(
    
    title =
      "RECON | False-Alarm Sensitivity",
    
    subtitle =
      "Upper-tail alert probability under stable process conditions",
    
    x =
      "Daily eligible payments (log scale)",
    
    y =
      "False-positive probability",
    
    caption = paste(
      "Source: Exact binomial probabilities with true stable rate of 3%.",
      "Orange dashed line: nominal one-sided normal three-sigma probability.",
      "Exact binomial probabilities need not equal the nominal normal probability.",
      sep = "\n"
    )
  ) +
  
  theme_volume()


print(plot_volume_false_alarm)


# 22. Visualize required transaction volumes -----------------

volume_requirement_chart_data <-
  volume_requirements %>%
  
  filter(
    !is.na(sustained_required_volume)
  ) %>%
  
  mutate(
    
    target_label = factor(
      
      percent(
        target_detection_rate,
        accuracy = 1
      ),
      
      levels = c(
        "80%",
        "90%",
        "95%"
      )
    )
  )


plot_volume_requirements <- ggplot(
  
  volume_requirement_chart_data,
  
  aes(
    x = target_label,
    y = sustained_required_volume,
    fill = reference_id
  )
  
) +
  
  geom_col(
    
    position =
      position_dodge(width = 0.8),
    
    width = 0.7
  ) +
  
  geom_text(
    
    aes(
      label = comma(
        sustained_required_volume
      )
    ),
    
    position =
      position_dodge(width = 0.8),
    
    vjust = -0.5,
    
    color = color_navy,
    
    size = 3.5
  ) +
  
  facet_wrap(
    ~ process_condition,
    ncol = 2
  ) +
  
  scale_fill_manual(
    values = reference_colors,
    labels = reference_labels
  ) +
  
  scale_y_continuous(
    
    labels = label_comma(),
    
    expand = expansion(
      mult = c(0, 0.18)
    )
  ) +
  
  labs(
    
    title =
      "RECON | Detection Target Requirements",
    
    subtitle =
      "Minimum daily volume sustaining each detection target",
    
    x =
      "Target detection probability",
    
    y =
      "Required daily payments",
    
    caption = paste(
      "Source: Exact binomial volume sensitivity analysis.",
      "Sustained targets hold at every evaluated integer volume up to 10,000.",
      "Results are conditional on fixed reference rates and process assumptions.",
      sep = "\n"
    )
  ) +
  
  theme_volume()


print(plot_volume_requirements)


# 23. Create control-limit precision visualization -----------

plot_volume_control_limits <- ggplot(
  
  volume_sensitivity %>%
    filter(!is_deteriorated),
  
  aes(
    x = transfers_due,
    color = reference_id,
    fill = reference_id
  )
  
) +
  
  geom_ribbon(
    
    aes(
      ymin = lower_control_limit,
      ymax = upper_control_limit
    ),
    
    alpha = 0.15,
    
    color = NA
  ) +
  
  geom_line(
    
    aes(
      y = upper_control_limit
    ),
    
    linewidth = 0.8
  ) +
  
  geom_line(
    
    aes(
      y = lower_control_limit
    ),
    
    linewidth = 0.8
  ) +
  
  geom_line(
    
    aes(
      y = reference_rate
    ),
    
    linetype = "dashed",
    
    linewidth = 0.8
  ) +
  
  facet_wrap(
    ~ reference_id,
    ncol = 2,
    labeller = as_labeller(
      reference_labels
    )
  ) +
  
  scale_color_manual(
    values = reference_colors,
    guide = "none"
  ) +
  
  scale_fill_manual(
    values = reference_colors,
    guide = "none"
  ) +
  
  scale_x_log10(
    
    breaks = c(
      100,
      500,
      1000,
      2000,
      5000,
      10000
    ),
    
    labels = label_comma()
  ) +
  
  scale_y_continuous(
    labels = label_percent(
      accuracy = 0.1
    )
  ) +
  
  labs(
    
    title =
      "RECON | Volume-Adjusted Control Limits",
    
    subtitle =
      "Control limits narrow as daily transaction volume increases",
    
    x =
      "Daily eligible payments (log scale)",
    
    y =
      "Unmatched payment rate",
    
    caption = paste(
      "Source: Three-sigma proportion control chart model.",
      "Shaded regions: statistical control limits.",
      "Dashed lines: fixed reference rates.",
      sep = "\n"
    )
  ) +
  
  theme_volume()


print(plot_volume_control_limits)


# 24. Create combined volume sensitivity overview ------------

volume_overview <- (
  
  (
    plot_volume_power +
      
      labs(
        title = "Detection Power",
        subtitle = "Moderate and severe deterioration",
        caption = NULL
      )
  ) +
    
    (
      plot_volume_false_alarm +
        
        labs(
          title = "False-Alarm Sensitivity",
          subtitle = "Stable process conditions",
          caption = NULL
        )
    )
  
) /
  
  (
    
    (
      plot_volume_requirements +
        
        labs(
          title = "Detection Targets",
          subtitle = "Sustained volume requirements",
          caption = NULL
        )
    ) +
      
      (
        plot_volume_control_limits +
          
          labs(
            title = "Control-Limit Precision",
            subtitle = "Volume-adjusted statistical limits",
            caption = NULL
          )
      )
  ) +
  
  plot_annotation(
    
    title =
      "RECON | Transaction-Volume Sensitivity",
    
    subtitle = paste0(
      
      comma(minimum_volume),
      
      "–",
      
      comma(maximum_volume),
      
      " daily payments | ",
      
      comma(nrow(volume_sensitivity)),
      
      " exact probability evaluations"
    ),
    
    caption = paste(
      "Source: Synthetic payment reconciliation model.",
      "Probabilities are calculated analytically using the binomial distribution.",
      "Volume requirements are evaluated over the specified integer grid.",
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
      
      plot.margin =
        margin(20, 25, 20, 25)
    )
  )


print(volume_overview)


# 25. Test exact probability calculation function ------------

volume_test_case <- calculate_exact_monitoring(
  
  transfers_due = 500L,
  
  true_probability = 0.03,
  
  reference_rate = 0.03,
  
  sigma_multiplier = 3
)


# Independent enumeration of all possible counts

test_possible_counts <- 0:500

test_count_probabilities <- dbinom(
  test_possible_counts,
  size = 500,
  prob = 0.03
)

test_high_probability <- sum(
  
  test_count_probabilities[
    
    test_possible_counts / 500 >
      
      volume_test_case$upper_control_limit
  ]
)

test_low_probability <- sum(
  
  test_count_probabilities[
    
    test_possible_counts / 500 <
      
      volume_test_case$lower_control_limit
  ]
)


volume_boundary_test <- calculate_exact_monitoring(
  
  transfers_due = c(
    100L,
    100L
  ),
  
  true_probability = c(
    0,
    1
  ),
  
  reference_rate = c(
    0.03,
    0.03
  )
)


volume_clipping_test <- calculate_exact_monitoring(
  
  transfers_due = 1L,
  
  true_probability = 0.5,
  
  reference_rate = 0.5
)


volume_function_tests <- tibble(
  
  check_id = 1:10,
  
  check_name = c(
    
    "Upper-tail probability matches direct enumeration",
    
    "Lower-tail probability matches direct enumeration",
    
    "Two-sided probability matches direct enumeration",
    
    "Zero true probability produces no high alerts",
    
    "Unit true probability produces certain high alerts",
    
    "Lower control limit is clipped at zero",
    
    "Upper control limit is clipped at one",
    
    "No low alerts when lower limit is zero",
    
    "No high alerts when upper limit is one",
    
    "All test outcome probabilities reconcile"
  ),
  
  passed = c(
    
    abs(
      
      volume_test_case$
        theoretical_high_signal_rate -
        
        test_high_probability
      
    ) < volume_tolerance,
    
    abs(
      
      volume_test_case$
        theoretical_low_signal_rate -
        
        test_low_probability
      
    ) < volume_tolerance,
    
    abs(
      
      volume_test_case$
        theoretical_two_sided_rate -
        
        test_high_probability -
        
        test_low_probability
      
    ) < volume_tolerance,
    
    near(
      volume_boundary_test$
        theoretical_high_signal_rate[1],
      0
    ),
    
    near(
      volume_boundary_test$
        theoretical_high_signal_rate[2],
      1
    ),
    
    near(
      volume_clipping_test$
        lower_control_limit,
      0
    ),
    
    near(
      volume_clipping_test$
        upper_control_limit,
      1
    ),
    
    near(
      volume_clipping_test$
        theoretical_low_signal_rate,
      0
    ),
    
    near(
      volume_clipping_test$
        theoretical_high_signal_rate,
      0
    ),
    
    all(
      
      abs(
        
        volume_boundary_test$
          theoretical_two_sided_rate +
          
          volume_boundary_test$
          theoretical_within_limits_rate -
          
          1
        
      ) < volume_tolerance
    )
  )
  
) %>%
  
  mutate(
    
    passed = coalesce(
      passed,
      FALSE
    ),
    
    status = if_else(
      passed,
      "PASS",
      "FAIL"
    )
  )

print(
  volume_function_tests,
  n = Inf,
  width = Inf
)

stopifnot(
  all(volume_function_tests$passed)
)


# 26. Validate target volume requirements --------------------

volume_requirement_validation <-
  purrr::pmap_dfr(
    
    volume_requirements %>%
      select(
        reference_id,
        process_condition,
        target_detection_rate,
        first_crossing_volume,
        sustained_required_volume
      ),
    
    function(
    reference_id,
    process_condition,
    target_detection_rate,
    first_crossing_volume,
    sustained_required_volume
    ) {
      
      curve <- volume_power_curves %>%
        filter(
          .data$reference_id ==
            .env$reference_id,
          
          .data$process_condition ==
            .env$process_condition
        )
      
      first_valid <- if (
        is.na(first_crossing_volume)
      ) {
        
        !any(
          curve$detection_rate >=
            target_detection_rate
        )
        
      } else {
        
        all(
          
          curve$detection_rate[
            curve$transfers_due <
              first_crossing_volume
          ] < target_detection_rate
          
        ) &&
          
          all(
            
            curve$detection_rate[
              curve$transfers_due ==
                first_crossing_volume
            ] >= target_detection_rate
          )
      }
      
      sustained_valid <- if (
        is.na(sustained_required_volume)
      ) {
        
        !any(
          curve$sustained_detection_rate >=
            target_detection_rate
        )
        
      } else {
        
        all(
          
          curve$detection_rate[
            curve$transfers_due >=
              sustained_required_volume
          ] >= target_detection_rate
          
        ) &&
          
          all(
            
            curve$sustained_detection_rate[
              curve$transfers_due <
                sustained_required_volume
            ] < target_detection_rate
          )
      }
      
      tibble(
        
        reference_id = reference_id,
        
        process_condition =
          process_condition,
        
        target_detection_rate =
          target_detection_rate,
        
        first_crossing_valid =
          first_valid,
        
        sustained_crossing_valid =
          sustained_valid,
        
        passed =
          first_valid &&
          sustained_valid
      )
    }
  ) %>%
  
  mutate(
    
    status = if_else(
      passed,
      "PASS",
      "FAIL"
    )
  )


print(
  volume_requirement_validation,
  n = Inf,
  width = Inf
)

stopifnot(
  all(volume_requirement_validation$passed)
)


# 27. Validate full volume sensitivity analysis --------------

volume_validation <- tibble(
  
  check_id = 1:15,
  
  check_name = c(
    
    "Correct number of volume evaluations",
    
    "Unique volume-reference-condition combinations",
    
    "All transaction volumes are valid",
    
    "All high-signal probabilities are valid",
    
    "All low-signal probabilities are valid",
    
    "All two-sided probabilities are valid",
    
    "Signal and non-signal probabilities reconcile",
    
    "All lower control limits are valid",
    
    "All upper control limits are valid",
    
    "Control limits are correctly ordered",
    
    "Correct number of target requirements",
    
    "All target requirements independently verified",
    
    "Original theoretical benchmarks reproduced",
    
    "Correct number of benchmark results",
    
    "Sustained volume is not below first crossing"
  ),
  
  passed = c(
    
    nrow(volume_sensitivity) ==
      
      length(volume_grid) *
      nrow(reference_design) *
      nrow(volume_process_design),
    
    anyDuplicated(
      
      volume_sensitivity[
        c(
          "reference_id",
          "process_condition",
          "transfers_due"
        )
      ]
      
    ) == 0,
    
    all(
      
      volume_sensitivity$transfers_due >=
        minimum_volume &
        
        volume_sensitivity$transfers_due <=
        maximum_volume
    ),
    
    all(
      
      between(
        volume_sensitivity$
          theoretical_high_signal_rate,
        0,
        1
      )
    ),
    
    all(
      
      between(
        volume_sensitivity$
          theoretical_low_signal_rate,
        0,
        1
      )
    ),
    
    all(
      
      volume_sensitivity$
        theoretical_two_sided_rate >=
        -volume_tolerance &
        
        volume_sensitivity$
        theoretical_two_sided_rate <=
        1 + volume_tolerance
    ),
    
    all(
      
      abs(
        
        volume_sensitivity$
          theoretical_two_sided_rate +
          
          volume_sensitivity$
          theoretical_within_limits_rate -
          
          1
        
      ) < volume_tolerance
    ),
    
    all(
      
      between(
        volume_sensitivity$
          lower_control_limit,
        0,
        1
      )
    ),
    
    all(
      
      between(
        volume_sensitivity$
          upper_control_limit,
        0,
        1
      )
    ),
    
    all(
      
      volume_sensitivity$
        lower_control_limit <=
        
        volume_sensitivity$
        upper_control_limit
    ),
    
    nrow(volume_requirements) == 12L,
    
    all(
      volume_requirement_validation$passed
    ),
    
    all(
      volume_mc_comparison$
        theoretical_agreement
    ),
    
    nrow(volume_benchmark_results) ==
      
      length(benchmark_volumes) *
      nrow(reference_design) *
      nrow(volume_process_design),
    
    all(
      
      is.na(
        volume_requirements$
          sustained_required_volume
      ) |
        
        volume_requirements$
        sustained_required_volume >=
        
        volume_requirements$
        first_crossing_volume
    )
  )
  
) %>%
  
  mutate(
    
    passed = coalesce(
      passed,
      FALSE
    ),
    
    status = if_else(
      passed,
      "PASS",
      "FAIL"
    )
  )


print(
  volume_validation,
  n = Inf,
  width = Inf
)

View(volume_validation)

stopifnot(
  all(volume_validation$passed)
)


# 28. Create output directories ------------------------------

volume_output_directories <- c(
  
  "outputs/figures",
  
  "outputs/tables/performance",
  
  "data/processed/performance"
)

purrr::walk(
  
  volume_output_directories,
  
  function(directory) {
    
    dir.create(
      directory,
      recursive = TRUE,
      showWarnings = FALSE
    )
  }
)


# 29. Export volume sensitivity visualizations ---------------

volume_figure_exports <- list(
  
  "16_volume_detection_power" =
    plot_volume_power,
  
  "17_volume_false_alarm" =
    plot_volume_false_alarm,
  
  "18_volume_requirements" =
    plot_volume_requirements,
  
  "19_volume_control_limits" =
    plot_volume_control_limits,
  
  "20_volume_sensitivity_overview" =
    volume_overview
)


purrr::iwalk(
  
  volume_figure_exports,
  
  function(plot_object, file_name) {
    
    figure_width <- if (
      file_name ==
      "20_volume_sensitivity_overview"
    ) {
      19
    } else {
      14
    }
    
    figure_height <- case_when(
      
      file_name ==
        "20_volume_sensitivity_overview" ~ 14,
      
      file_name ==
        "16_volume_detection_power" ~ 10,
      
      TRUE ~ 7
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


# 30. Export analytical datasets -----------------------------

volume_table_exports <- list(
  
  volume_benchmark_results =
    volume_benchmark_results,
  
  volume_mc_comparison =
    volume_mc_comparison,
  
  volume_requirements =
    volume_requirements,
  
  volume_requirement_comparison =
    volume_requirement_comparison,
  
  volume_case_study_comparison =
    volume_case_study_comparison,
  
  volume_false_alarm_summary =
    volume_false_alarm_summary,
  
  volume_control_limit_summary =
    volume_control_limit_summary,
  
  volume_source_integrity =
    volume_source_integrity,
  
  volume_function_tests =
    volume_function_tests,
  
  volume_requirement_validation =
    volume_requirement_validation,
  
  volume_validation =
    volume_validation
)


purrr::iwalk(
  
  volume_table_exports,
  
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


# Preserve full-resolution analytical datasets

saveRDS(
  
  volume_sensitivity,
  
  "data/processed/performance/volume_sensitivity.rds",
  
  compress = "gzip"
)

saveRDS(
  
  volume_power_curves,
  
  "data/processed/performance/volume_power_curves.rds",
  
  compress = "gzip"
)


# 31. Verify complete dataset round-trips --------------------

volume_rds_validation <- tibble(
  
  dataset = c(
    "volume_sensitivity",
    "volume_power_curves"
  ),
  
  passed = c(
    
    identical(
      
      volume_sensitivity,
      
      readRDS(
        "data/processed/performance/volume_sensitivity.rds"
      )
    ),
    
    identical(
      
      volume_power_curves,
      
      readRDS(
        "data/processed/performance/volume_power_curves.rds"
      )
    )
  )
  
) %>%
  
  mutate(
    
    status = if_else(
      passed,
      "PASS",
      "FAIL"
    )
  )

stopifnot(
  all(volume_rds_validation$passed)
)

write_csv(
  
  volume_rds_validation,
  
  "outputs/tables/performance/volume_rds_validation.csv"
)


# 32. Create and verify export manifest ----------------------

volume_figure_paths <- unlist(
  
  lapply(
    
    names(volume_figure_exports),
    
    function(file_name) {
      
      file.path(
        
        "outputs/figures",
        
        paste0(
          file_name,
          c(".png", ".pdf")
        )
      )
    }
  )
)


volume_expected_exports <- c(
  
  volume_figure_paths,
  
  file.path(
    
    "outputs/tables/performance",
    
    paste0(
      names(volume_table_exports),
      ".csv"
    )
  ),
  
  "data/processed/performance/volume_sensitivity.rds",
  
  "data/processed/performance/volume_power_curves.rds",
  
  "outputs/tables/performance/volume_rds_validation.csv"
)


volume_export_manifest <- tibble(
  
  file_path =
    volume_expected_exports,
  
  exists =
    file.exists(volume_expected_exports),
  
  size_bytes =
    file.info(volume_expected_exports)$size,
  
  md5_checksum =
    unname(
      tools::md5sum(volume_expected_exports)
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
  all(volume_export_manifest$exported)
)

write_csv(
  
  volume_export_manifest,
  
  "outputs/tables/performance/volume_export_manifest.csv"
)


# 33. Consolidate volume sensitivity quality assurance -------

volume_quality_summary <- tibble(
  
  test_category = c(
    
    "Source file integrity",
    
    "Exact probability function testing",
    
    "Original theoretical benchmark agreement",
    
    "Target volume requirement validation",
    
    "Volume sensitivity validation",
    
    "RDS round-trip validation"
  ),
  
  total_checks = c(
    
    nrow(volume_source_integrity),
    
    nrow(volume_function_tests),
    
    nrow(volume_mc_comparison),
    
    nrow(volume_requirement_validation),
    
    nrow(volume_validation),
    
    nrow(volume_rds_validation)
  ),
  
  passed_checks = c(
    
    sum(volume_source_integrity$passed),
    
    sum(volume_function_tests$passed),
    
    sum(
      volume_mc_comparison$
        theoretical_agreement
    ),
    
    sum(
      volume_requirement_validation$passed
    ),
    
    sum(volume_validation$passed),
    
    sum(volume_rds_validation$passed)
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

print(
  volume_quality_summary,
  n = Inf,
  width = Inf
)

View(volume_quality_summary)

stopifnot(
  all(volume_quality_summary$status == "PASS")
)

write_csv(
  
  volume_quality_summary,
  
  "outputs/tables/performance/volume_quality_summary.csv"
)


# 34. Final volume sensitivity execution summary -------------

message(
  
  "\n",
  "====================================================\n",
  "RECON | TRANSACTION-VOLUME SENSITIVITY\n",
  "====================================================\n",
  
  "Minimum daily volume: ",
  comma(minimum_volume), "\n",
  
  "Maximum daily volume: ",
  comma(maximum_volume), "\n",
  
  "Distinct transaction volumes: ",
  comma(length(volume_grid)), "\n",
  
  "Reference methods: ",
  nrow(reference_design), "\n",
  
  "Process conditions: ",
  nrow(volume_process_design), "\n",
  
  "Exact probability evaluations: ",
  comma(nrow(volume_sensitivity)), "\n",
  
  "Detection power evaluations: ",
  comma(nrow(volume_power_curves)), "\n",
  
  "Stable-process evaluations: ",
  comma(nrow(volume_false_alarm_curves)), "\n",
  
  "Target volume requirements: ",
  nrow(volume_requirements), "\n",
  
  "Sustained targets achieved: ",
  sum(
    volume_requirements$target_status ==
      "Achieved"
  ),
  "/",
  nrow(volume_requirements), "\n",
  
  "Original theoretical benchmarks: ",
  sum(
    volume_mc_comparison$
      theoretical_agreement
  ),
  "/",
  nrow(volume_mc_comparison), "\n",
  
  "Function tests: ",
  sum(volume_function_tests$passed),
  "/",
  nrow(volume_function_tests), "\n",
  
  "Target requirement validation: ",
  sum(volume_requirement_validation$passed),
  "/",
  nrow(volume_requirement_validation), "\n",
  
  "Analytical validation: ",
  sum(volume_validation$passed),
  "/",
  nrow(volume_validation), "\n",
  
  "RDS round-trip validation: ",
  sum(volume_rds_validation$passed),
  "/",
  nrow(volume_rds_validation), "\n",
  
  "Total quality checks: ",
  sum(volume_quality_summary$passed_checks),
  "/",
  sum(volume_quality_summary$total_checks), "\n",
  
  "Visualization exports: ",
  sum(file.exists(volume_figure_paths)),
  "/",
  length(volume_figure_paths), "\n",
  
  "Primary exports: ",
  sum(volume_export_manifest$exported),
  "/",
  nrow(volume_export_manifest), "\n",
  
  "Overall status: SUCCESS\n",
  
  "====================================================\n",
  "Task 7.3 completed successfully.\n",
  "Ready for baseline estimation sensitivity analysis.\n",
  "===================================================="
)


View(volume_requirements)
