
# ============================================================
# PROJECT: Payment Reconciliation Monitoring Using SPC
# SCRIPT: 14_threshold_optimization.R
# PURPOSE: Optimize statistical monitoring thresholds
#          under detection and false-positive constraints
# DATA SOURCE: Validated synthetic reconciliation experiment
# ============================================================


# 1. Load required libraries ---------------------------------

library(tidyverse)
library(scales)
library(patchwork)


# 2. Define project settings ---------------------------------

color_navy <- "#142D4E"
color_blue <- "#3478B8"
color_teal <- "#0D9488"
color_orange <- "#D97706"
color_red <- "#DC2626"
color_background <- "#F1F5F9"

threshold_tolerance <- 1e-10

threshold_grid <- round(
  seq(1.5, 4.5, by = 0.05),
  digits = 2
)

standard_threshold <- 3

false_positive_constraints <- c(
  0.001,
  0.0025,
  0.005,
  0.01
)

detection_targets <- c(
  0.80,
  0.90,
  0.95
)

threshold_table_directory <-
  "outputs/tables/performance"

threshold_data_directory <-
  "data/processed/performance"

threshold_figure_directory <-
  "outputs/figures"


# 3. Verify source file integrity ----------------------------

mc_export_manifest <- read_csv(
  "outputs/tables/monte_carlo/mc_export_manifest.csv",
  show_col_types = FALSE
)

baseline_export_manifest <- read_csv(
  file.path(
    threshold_table_directory,
    "baseline_export_manifest.csv"
  ),
  show_col_types = FALSE
)

volume_export_manifest <- read_csv(
  file.path(
    threshold_table_directory,
    "volume_export_manifest.csv"
  ),
  show_col_types = FALSE
)

threshold_source_paths <- c(
  "outputs/tables/monte_carlo/scenario_design.csv",
  "outputs/tables/monte_carlo/reference_design.csv",
  "outputs/tables/monte_carlo/mc_signal_comparison.csv",
  "outputs/tables/performance/baseline_performance_summary.csv",
  "data/processed/performance/baseline_estimator_distribution.rds",
  "data/processed/performance/volume_sensitivity.rds"
)

threshold_source_manifest <- bind_rows(
  mc_export_manifest %>%
    select(file_path, md5_checksum),
  
  baseline_export_manifest %>%
    select(file_path, md5_checksum),
  
  volume_export_manifest %>%
    select(file_path, md5_checksum)
)

threshold_source_integrity <-
  threshold_source_manifest %>%
  filter(file_path %in% threshold_source_paths) %>%
  mutate(
    current_checksum = unname(
      tools::md5sum(file_path)
    ),
    
    passed = file.exists(file_path) &
      !is.na(current_checksum) &
      md5_checksum == current_checksum,
    
    status = if_else(
      passed,
      "PASS",
      "FAIL"
    )
  )

stopifnot(
  nrow(threshold_source_integrity) == 6L,
  anyDuplicated(
    threshold_source_integrity$file_path
  ) == 0,
  all(threshold_source_integrity$passed)
)


# 4. Load validated analytical datasets ----------------------

scenario_design <- read_csv(
  threshold_source_paths[1],
  show_col_types = FALSE
)

reference_design <- read_csv(
  threshold_source_paths[2],
  show_col_types = FALSE
)

mc_signal_comparison <- read_csv(
  threshold_source_paths[3],
  show_col_types = FALSE
)

baseline_performance_summary <- read_csv(
  threshold_source_paths[4],
  show_col_types = FALSE
)

baseline_estimator_distribution <- readRDS(
  threshold_source_paths[5]
)

volume_sensitivity <- readRDS(
  threshold_source_paths[6]
)

stopifnot(
  nrow(scenario_design) == 6L,
  nrow(reference_design) == 2L,
  nrow(mc_signal_comparison) == 12L,
  nrow(baseline_performance_summary) == 24L,
  nrow(baseline_estimator_distribution) == 110004L,
  nrow(volume_sensitivity) == 59406L
)

estimated_reference_rate <- reference_design %>%
  filter(reference_id == "Estimated") %>%
  pull(reference_rate)

known_reference_rate <- reference_design %>%
  filter(reference_id == "Known") %>%
  pull(reference_rate)

stopifnot(
  length(estimated_reference_rate) == 1L,
  length(known_reference_rate) == 1L,
  near(known_reference_rate, 0.03)
)


# 5. Define probability precision protection ----------------

threshold_bound_probability <- function(
    x,
    tolerance = threshold_tolerance
) {
  
  stopifnot(
    all(is.finite(x)),
    all(x >= -tolerance),
    all(x <= 1 + tolerance)
  )
  
  pmin(1, pmax(0, x))
}


# 6. Define exact threshold evaluation function -------------

evaluate_threshold <- function(
    transfers_due,
    true_probability,
    reference_rate,
    sigma_multiplier
) {
  
  stopifnot(
    all(is.finite(transfers_due)),
    all(transfers_due > 0),
    all(transfers_due %% 1 == 0),
    all(is.finite(true_probability)),
    all(between(true_probability, 0, 1)),
    all(is.finite(reference_rate)),
    all(between(reference_rate, 0, 1)),
    all(is.finite(sigma_multiplier)),
    all(sigma_multiplier > 0)
  )
  
  tibble(
    transfers_due = transfers_due,
    true_probability = true_probability,
    reference_rate = reference_rate,
    sigma_multiplier = sigma_multiplier
  ) %>%
    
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
      
      upper_boundary =
        transfers_due * upper_control_limit,
      
      lower_boundary =
        transfers_due * lower_control_limit,
      
      upper_boundary = if_else(
        abs(
          upper_boundary - round(upper_boundary)
        ) < threshold_tolerance,
        round(upper_boundary),
        upper_boundary
      ),
      
      lower_boundary = if_else(
        abs(
          lower_boundary - round(lower_boundary)
        ) < threshold_tolerance,
        round(lower_boundary),
        lower_boundary
      ),
      
      upper_alert_count =
        floor(upper_boundary) + 1,
      
      lower_alert_count =
        ceiling(lower_boundary) - 1,
      
      high_signal_rate =
        threshold_bound_probability(
          pbinom(
            upper_alert_count - 1,
            size = transfers_due,
            prob = true_probability,
            lower.tail = FALSE
          )
        ),
      
      low_signal_rate =
        threshold_bound_probability(
          pbinom(
            lower_alert_count,
            size = transfers_due,
            prob = true_probability
          )
        ),
      
      two_sided_signal_rate =
        threshold_bound_probability(
          high_signal_rate + low_signal_rate
        ),
      
      within_limits_rate =
        threshold_bound_probability(
          1 - two_sided_signal_rate
        )
    )
}


# 7. Create fixed-reference experimental design --------------

threshold_design <- crossing(
  
  scenario_id =
    scenario_design$scenario_id,
  
  reference_id =
    reference_design$reference_id,
  
  sigma_multiplier =
    threshold_grid
  
) %>%
  
  left_join(
    scenario_design %>%
      select(
        scenario_id,
        transfers_due,
        volume_condition,
        process_condition,
        true_probability,
        is_deteriorated
      ),
    
    by = "scenario_id"
  ) %>%
  
  left_join(
    reference_design %>%
      select(
        reference_id,
        reference_rate
      ),
    
    by = "reference_id"
  )


# 8. Calculate exact fixed-reference probabilities -----------

threshold_calculations <- evaluate_threshold(
  
  transfers_due =
    threshold_design$transfers_due,
  
  true_probability =
    threshold_design$true_probability,
  
  reference_rate =
    threshold_design$reference_rate,
  
  sigma_multiplier =
    threshold_design$sigma_multiplier
)

threshold_results <- bind_cols(
  
  threshold_design %>%
    select(
      scenario_id,
      reference_id,
      volume_condition,
      process_condition,
      is_deteriorated
    ),
  
  threshold_calculations
  
) %>%
  
  mutate(
    
    detection_rate = if_else(
      is_deteriorated,
      high_signal_rate,
      NA_real_
    ),
    
    false_positive_rate = if_else(
      !is_deteriorated,
      high_signal_rate,
      NA_real_
    ),
    
    false_negative_rate = if_else(
      is_deteriorated,
      1 - high_signal_rate,
      NA_real_
    ),
    
    primary_metric = if_else(
      is_deteriorated,
      "Detection rate",
      "False-positive rate"
    ),
    
    primary_metric_value =
      high_signal_rate
  )


# 9. Reproduce original three-sigma benchmarks ---------------

threshold_benchmark_comparison <-
  threshold_results %>%
  
  filter(
    sigma_multiplier == standard_threshold
  ) %>%
  
  select(
    reference_id,
    scenario_id,
    high_signal_rate
  ) %>%
  
  left_join(
    
    mc_signal_comparison %>%
      select(
        reference_id,
        scenario_id,
        theoretical_high_signal_rate
      ),
    
    by = c(
      "reference_id",
      "scenario_id"
    )
  ) %>%
  
  mutate(
    
    absolute_difference = abs(
      high_signal_rate -
        theoretical_high_signal_rate
    ),
    
    passed =
      absolute_difference < threshold_tolerance,
    
    status = if_else(
      passed,
      "PASS",
      "FAIL"
    )
  )

stopifnot(
  nrow(threshold_benchmark_comparison) == 12L,
  all(threshold_benchmark_comparison$passed)
)


# 10. Evaluate baseline estimation uncertainty ---------------

# Integrate exact monitoring probabilities over the
# sampling distribution of the original 30-day baseline.
#
# This provides a separate operational calibration model
# rather than treating the observed baseline as universally
# representative of all possible estimated baselines.

threshold_baseline_distribution <-
  baseline_estimator_distribution %>%
  
  filter(
    baseline_days == 30L,
    probability > 0
  ) %>%
  
  select(
    estimated_reference_rate,
    probability
  )

stopifnot(
  abs(
    sum(threshold_baseline_distribution$probability) - 1
  ) < threshold_tolerance
)

threshold_uncertainty_design <- crossing(
  
  scenario_id =
    scenario_design$scenario_id,
  
  sigma_multiplier =
    threshold_grid
  
) %>%
  
  left_join(
    scenario_design %>%
      select(
        scenario_id,
        transfers_due,
        true_probability
      ),
    
    by = "scenario_id"
  )


# 11. Calculate uncertainty-adjusted probabilities -----------

threshold_uncertainty_results <- pmap_dfr(
  
  threshold_uncertainty_design,
  
  function(
    scenario_id,
    sigma_multiplier,
    transfers_due,
    true_probability
  ) {
    
    conditional_results <- evaluate_threshold(
      
      transfers_due = transfers_due,
      
      true_probability = true_probability,
      
      reference_rate =
        threshold_baseline_distribution$
        estimated_reference_rate,
      
      sigma_multiplier = sigma_multiplier
    )
    
    weights <-
      threshold_baseline_distribution$probability
    
    high_probability <-
      threshold_bound_probability(
        sum(
          weights *
            conditional_results$high_signal_rate
        )
      )
    
    low_probability <-
      threshold_bound_probability(
        sum(
          weights *
            conditional_results$low_signal_rate
        )
      )
    
    tibble(
      
      scenario_id = scenario_id,
      
      reference_id = "Uncertainty-adjusted",
      
      sigma_multiplier = sigma_multiplier,
      
      transfers_due = transfers_due,
      
      true_probability = true_probability,
      
      high_signal_rate = high_probability,
      
      low_signal_rate = low_probability,
      
      two_sided_signal_rate =
        threshold_bound_probability(
          high_probability + low_probability
        ),
      
      within_limits_rate =
        threshold_bound_probability(
          1 - high_probability - low_probability
        )
    )
  }
) %>%
  
  left_join(
    
    scenario_design %>%
      select(
        scenario_id,
        volume_condition,
        process_condition,
        is_deteriorated
      ),
    
    by = "scenario_id"
  )


# 12. Validate uncertainty-adjusted benchmarks ----------------

threshold_uncertainty_benchmark <-
  threshold_uncertainty_results %>%
  
  filter(
    sigma_multiplier == standard_threshold
  ) %>%
  
  left_join(
    
    baseline_performance_summary %>%
      
      filter(baseline_days == 30L) %>%
      
      select(
        transfers_due,
        true_probability,
        expected_high_signal_rate
      ),
    
    by = c(
      "transfers_due",
      "true_probability"
    )
  ) %>%
  
  mutate(
    
    absolute_difference = abs(
      high_signal_rate -
        expected_high_signal_rate
    ),
    
    passed =
      absolute_difference < threshold_tolerance,
    
    status = if_else(
      passed,
      "PASS",
      "FAIL"
    )
  )

stopifnot(
  nrow(threshold_uncertainty_benchmark) == 6L,
  all(threshold_uncertainty_benchmark$passed)
)


# 13. Combine all monitoring models -------------------------

threshold_combined_results <- bind_rows(
  
  threshold_results %>%
    select(
      scenario_id,
      reference_id,
      sigma_multiplier,
      transfers_due,
      volume_condition,
      process_condition,
      true_probability,
      is_deteriorated,
      high_signal_rate,
      low_signal_rate,
      two_sided_signal_rate,
      within_limits_rate
    ),
  
  threshold_uncertainty_results
  
) %>%
  
  mutate(
    
    detection_rate = if_else(
      is_deteriorated,
      high_signal_rate,
      NA_real_
    ),
    
    false_positive_rate = if_else(
      !is_deteriorated,
      high_signal_rate,
      NA_real_
    ),
    
    false_negative_rate = if_else(
      is_deteriorated,
      1 - high_signal_rate,
      NA_real_
    )
  ) %>%
  
  arrange(
    reference_id,
    sigma_multiplier,
    scenario_id
  )


# 14. Calculate volume-level performance --------------------

threshold_performance_by_volume <-
  threshold_combined_results %>%
  
  group_by(
    reference_id,
    sigma_multiplier,
    transfers_due,
    volume_condition
  ) %>%
  
  summarise(
    
    false_positive_rate =
      high_signal_rate[!is_deteriorated],
    
    moderate_detection_rate =
      high_signal_rate[true_probability == 0.05],
    
    severe_detection_rate =
      high_signal_rate[true_probability == 0.07],
    
    average_detection_rate =
      mean(high_signal_rate[is_deteriorated]),
    
    minimum_detection_rate =
      min(high_signal_rate[is_deteriorated]),
    
    .groups = "drop"
    
  ) %>%
  
  mutate(
    
    specificity =
      1 - false_positive_rate,
    
    false_negative_rate =
      1 - average_detection_rate,
    
    balanced_accuracy =
      (average_detection_rate + specificity) / 2,
    
    youden_index =
      average_detection_rate -
      false_positive_rate,
    
    expected_false_alerts_per_10000 =
      false_positive_rate * 10000
  )


# 15. Calculate overall threshold performance ----------------

# Equal weights are assigned to the two transaction volumes
# and the two deteriorated process conditions.
#
# These are experimental weights, not estimated real-world
# scenario frequencies.

threshold_performance_overall <-
  threshold_performance_by_volume %>%
  
  group_by(
    reference_id,
    sigma_multiplier
  ) %>%
  
  summarise(
    
    average_false_positive_rate =
      mean(false_positive_rate),
    
    maximum_false_positive_rate =
      max(false_positive_rate),
    
    moderate_detection_rate =
      mean(moderate_detection_rate),
    
    severe_detection_rate =
      mean(severe_detection_rate),
    
    average_detection_rate =
      mean(average_detection_rate),
    
    minimum_detection_rate =
      min(minimum_detection_rate),
    
    .groups = "drop"
    
  ) %>%
  
  mutate(
    
    specificity =
      1 - average_false_positive_rate,
    
    false_negative_rate =
      1 - average_detection_rate,
    
    balanced_accuracy =
      (average_detection_rate + specificity) / 2,
    
    youden_index =
      average_detection_rate -
      average_false_positive_rate,
    
    expected_false_alerts_per_10000 =
      average_false_positive_rate * 10000
  )


# 16. Extract standard three-sigma performance ---------------

threshold_standard_performance <-
  threshold_performance_overall %>%
  
  filter(
    sigma_multiplier == standard_threshold
  )

stopifnot(
  nrow(threshold_standard_performance) == 3L
)


# 17. Define Pareto efficiency function ----------------------

# A configuration is dominated when another configuration
# provides at least as much detection and no more false
# alarms, with a strict improvement in either objective.

identify_pareto <- function(
    detection,
    false_positive,
    tolerance = threshold_tolerance
) {
  
  stopifnot(
    length(detection) == length(false_positive),
    all(is.finite(detection)),
    all(is.finite(false_positive))
  )
  
  vapply(
    
    seq_along(detection),
    
    function(i) {
      
      dominates_i <-
        
        detection >= detection[i] - tolerance &
        
        false_positive <=
        false_positive[i] + tolerance &
        
        (
          detection > detection[i] + tolerance |
            
            false_positive <
            false_positive[i] - tolerance
        )
      
      !any(dominates_i)
    },
    
    logical(1)
  )
}


# 18. Identify Pareto-efficient configurations ---------------

threshold_pareto_results <-
  threshold_performance_overall %>%
  
  group_by(reference_id) %>%
  
  mutate(
    
    pareto_efficient = identify_pareto(
      average_detection_rate,
      maximum_false_positive_rate
    )
    
  ) %>%
  
  ungroup()

threshold_pareto_frontier <-
  threshold_pareto_results %>%
  
  filter(pareto_efficient)


# 19. Define constrained optimization function ---------------

# The selected threshold maximizes average detection
# while satisfying the false-positive constraint at
# BOTH transaction volumes.
#
# Tie-breaking:
# 1. Higher average detection
# 2. Lower worst-volume false-positive probability
# 3. Lower average false-positive probability
# 4. Higher sigma multiplier

select_optimal_threshold <- function(
    candidates,
    false_positive_limit
) {
  
  stopifnot(
    length(false_positive_limit) == 1L,
    is.finite(false_positive_limit),
    false_positive_limit >= 0,
    false_positive_limit <= 1
  )
  
  feasible <- candidates %>%
    
    filter(
      maximum_false_positive_rate <=
        false_positive_limit
    ) %>%
    
    arrange(
      desc(average_detection_rate),
      maximum_false_positive_rate,
      average_false_positive_rate,
      desc(sigma_multiplier)
    )
  
  if (nrow(feasible) == 0L) {
    
    return(
      tibble(
        optimal_sigma = NA_real_,
        average_detection_rate = NA_real_,
        minimum_detection_rate = NA_real_,
        average_false_positive_rate = NA_real_,
        maximum_false_positive_rate = NA_real_,
        balanced_accuracy = NA_real_,
        feasible_configurations = 0L,
        optimization_status = "Infeasible"
      )
    )
  }
  
  feasible %>%
    
    slice_head(n = 1) %>%
    
    transmute(
      optimal_sigma = sigma_multiplier,
      average_detection_rate,
      minimum_detection_rate,
      average_false_positive_rate,
      maximum_false_positive_rate,
      balanced_accuracy,
      feasible_configurations = nrow(feasible),
      optimization_status = "Optimal within grid"
    )
}


# 20. Optimize thresholds under false-positive constraints ---

threshold_reference_ids <- c(
  "Estimated",
  "Known",
  "Uncertainty-adjusted"
)

threshold_optimization_design <- crossing(
  
  reference_id =
    threshold_reference_ids,
  
  false_positive_limit =
    false_positive_constraints
)

threshold_optimal_configurations <- pmap_dfr(
  
  threshold_optimization_design,
  
  function(reference_id, false_positive_limit) {
    
    candidates <-
      threshold_performance_overall %>%
      
      filter(
        .data$reference_id == .env$reference_id
      )
    
    selected <- select_optimal_threshold(
      candidates,
      false_positive_limit
    )
    
    bind_cols(
      
      tibble(
        reference_id = reference_id,
        false_positive_limit = false_positive_limit
      ),
      
      selected
    )
  }
)


# 21. Compare optimized and standard thresholds --------------

threshold_optimization_comparison <-
  threshold_optimal_configurations %>%
  
  left_join(
    
    threshold_standard_performance %>%
      
      transmute(
        
        reference_id,
        
        standard_detection_rate =
          average_detection_rate,
        
        standard_average_false_positive_rate =
          average_false_positive_rate,
        
        standard_maximum_false_positive_rate =
          maximum_false_positive_rate,
        
        standard_balanced_accuracy =
          balanced_accuracy
      ),
    
    by = "reference_id"
    
  ) %>%
  
  mutate(
    
    sigma_change =
      optimal_sigma - standard_threshold,
    
    detection_change_pp =
      (
        average_detection_rate -
          standard_detection_rate
      ) * 100,
    
    false_positive_change_pp =
      (
        average_false_positive_rate -
          standard_average_false_positive_rate
      ) * 100,
    
    balanced_accuracy_change_pp =
      (
        balanced_accuracy -
          standard_balanced_accuracy
      ) * 100,
    
    standard_satisfies_constraint =
      standard_maximum_false_positive_rate <=
      false_positive_limit
  )


# 22. Evaluate simultaneous detection targets ----------------

threshold_target_design <- crossing(
  
  reference_id =
    threshold_reference_ids,
  
  false_positive_limit =
    false_positive_constraints,
  
  target_detection_rate =
    detection_targets
)

threshold_target_feasibility <- pmap_dfr(
  
  threshold_target_design,
  
  function(
    reference_id,
    false_positive_limit,
    target_detection_rate
  ) {
    
    feasible <- threshold_performance_overall %>%
      
      filter(
        
        .data$reference_id ==
          .env$reference_id,
        
        maximum_false_positive_rate <=
          false_positive_limit,
        
        minimum_detection_rate >=
          target_detection_rate
      )
    
    tibble(
      
      reference_id = reference_id,
      
      false_positive_limit =
        false_positive_limit,
      
      target_detection_rate =
        target_detection_rate,
      
      feasible_configurations =
        nrow(feasible),
      
      target_feasible =
        nrow(feasible) > 0L,
      
      minimum_feasible_sigma = if (
        nrow(feasible) > 0L
      ) {
        min(feasible$sigma_multiplier)
      } else {
        NA_real_
      },
      
      maximum_feasible_sigma = if (
        nrow(feasible) > 0L
      ) {
        max(feasible$sigma_multiplier)
      } else {
        NA_real_
      }
    )
  }
)


# 23. Evaluate volume-specific threshold policies ------------

threshold_volume_design <- crossing(
  
  reference_id =
    threshold_reference_ids,
  
  transfers_due =
    c(500L, 2000L),
  
  false_positive_limit =
    false_positive_constraints
)

threshold_volume_policies <- pmap_dfr(
  
  threshold_volume_design,
  
  function(
    reference_id,
    transfers_due,
    false_positive_limit
  ) {
    
    candidates <- threshold_performance_by_volume %>%
      
      filter(
        
        .data$reference_id ==
          .env$reference_id,
        
        .data$transfers_due ==
          .env$transfers_due
      ) %>%
      
      mutate(
        
        average_false_positive_rate =
          false_positive_rate,
        
        maximum_false_positive_rate =
          false_positive_rate
      )
    
    selected <- select_optimal_threshold(
      candidates,
      false_positive_limit
    )
    
    bind_cols(
      
      tibble(
        
        reference_id = reference_id,
        
        transfers_due = transfers_due,
        
        false_positive_limit =
          false_positive_limit
      ),
      
      selected
    )
  }
)


# 24. Compare shared and volume-specific policies ------------

threshold_policy_comparison <-
  threshold_volume_policies %>%
  
  group_by(
    reference_id,
    false_positive_limit
  ) %>%
  
  summarise(
    
    volume_specific_detection_rate =
      mean(average_detection_rate),
    
    volume_specific_false_positive_rate =
      mean(average_false_positive_rate),
    
    volume_specific_maximum_fpr =
      max(maximum_false_positive_rate),
    
    all_volume_policies_feasible =
      all(
        optimization_status ==
          "Optimal within grid"
      ),
    
    .groups = "drop"
    
  ) %>%
  
  left_join(
    
    threshold_optimal_configurations %>%
      
      transmute(
        
        reference_id,
        
        false_positive_limit,
        
        shared_sigma = optimal_sigma,
        
        shared_detection_rate =
          average_detection_rate,
        
        shared_false_positive_rate =
          average_false_positive_rate
      ),
    
    by = c(
      "reference_id",
      "false_positive_limit"
    )
    
  ) %>%
  
  mutate(
    
    detection_gain_pp =
      (
        volume_specific_detection_rate -
          shared_detection_rate
      ) * 100,
    
    false_positive_change_pp =
      (
        volume_specific_false_positive_rate -
          shared_false_positive_rate
      ) * 100
  )


# 25. Prepare management recommendation ----------------------

# Illustrative policy:
# Maximum daily high-alert false-positive probability
# of 0.5% at either transaction volume.
#
# The uncertainty-adjusted model is selected for the
# illustrative operational recommendation.

management_false_positive_limit <- 0.005

threshold_management_summary <-
  threshold_optimization_comparison %>%
  
  filter(
    false_positive_limit ==
      management_false_positive_limit
  ) %>%
  
  mutate(
    
    operational_role = case_when(
      
      reference_id == "Known" ~
        "Theoretical benchmark",
      
      reference_id == "Estimated" ~
        "Observed baseline assessment",
      
      reference_id == "Uncertainty-adjusted" ~
        "Illustrative operational policy"
    )
  )

threshold_recommended_policy <-
  threshold_management_summary %>%
  
  filter(
    reference_id == "Uncertainty-adjusted"
  )


# 26. Prepare scenario-level recommendation details ----------

threshold_recommended_scenarios <-
  threshold_combined_results %>%
  
  inner_join(
    
    threshold_recommended_policy %>%
      
      filter(
        optimization_status ==
          "Optimal within grid"
      ) %>%
      
      select(
        reference_id,
        optimal_sigma
      ),
    
    by = c(
      "reference_id",
      "sigma_multiplier" = "optimal_sigma"
    )
    
  ) %>%
  
  select(
    
    scenario_id,
    
    reference_id,
    
    sigma_multiplier,
    
    transfers_due,
    
    process_condition,
    
    true_probability,
    
    high_signal_rate,
    
    low_signal_rate,
    
    two_sided_signal_rate,
    
    detection_rate,
    
    false_positive_rate
  )


# 27. Define visualization theme ----------------------------

theme_threshold <- function() {
  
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
      
      panel.grid.minor =
        element_blank(),
      
      panel.spacing =
        grid::unit(1.2, "lines"),
      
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

threshold_reference_colors <- c(
  "Estimated" = color_blue,
  "Known" = color_teal,
  "Uncertainty-adjusted" = color_orange
)

threshold_reference_labels <- c(
  "Estimated" = "Observed baseline",
  "Known" = "Known baseline",
  "Uncertainty-adjusted" = "Calibration uncertainty"
)


# 28. Visualize detection versus sigma threshold -------------

plot_threshold_detection <- ggplot(
  
  threshold_combined_results %>%
    filter(is_deteriorated),
  
  aes(
    x = sigma_multiplier,
    y = high_signal_rate,
    color = reference_id
  )
  
) +
  
  geom_vline(
    xintercept = standard_threshold,
    linetype = "dashed",
    color = "#94A3B8"
  ) +
  
  geom_hline(
    yintercept = 0.90,
    linetype = "dotted",
    color = "#94A3B8"
  ) +
  
  geom_line(linewidth = 0.9) +
  
  facet_grid(
    process_condition ~ volume_condition
  ) +
  
  scale_color_manual(
    values = threshold_reference_colors,
    labels = threshold_reference_labels
  ) +
  
  scale_y_continuous(
    labels = label_percent(accuracy = 1),
    breaks = seq(0, 1, 0.25)
  ) +
  
  coord_cartesian(
    ylim = c(0, 1)
  ) +
  
  labs(
    
    title =
      "RECON | Threshold Detection Sensitivity",
    
    subtitle =
      "Detection performance across alternative sigma multipliers",
    
    x =
      "Sigma multiplier",
    
    y =
      "Detection probability",
    
    caption = paste(
      "Source: Exact binomial monitoring probabilities.",
      "Vertical dashed line: conventional three-sigma threshold.",
      "Calibration uncertainty integrates over hypothetical 30-day baseline samples.",
      sep = "\n"
    )
  ) +
  
  theme_threshold()


# 29. Visualize false-positive threshold sensitivity ---------

plot_threshold_false_positive <- ggplot(
  
  threshold_combined_results %>%
    filter(!is_deteriorated),
  
  aes(
    x = sigma_multiplier,
    y = high_signal_rate,
    color = reference_id
  )
  
) +
  
  geom_vline(
    xintercept = standard_threshold,
    linetype = "dashed",
    color = "#94A3B8"
  ) +
  
  geom_hline(
    yintercept = management_false_positive_limit,
    linetype = "dotted",
    color = color_red
  ) +
  
  geom_line(linewidth = 0.9) +
  
  facet_wrap(
    ~ volume_condition,
    ncol = 2
  ) +
  
  scale_color_manual(
    values = threshold_reference_colors,
    labels = threshold_reference_labels
  ) +
  
  scale_y_continuous(
    labels = label_percent(accuracy = 0.1)
  ) +
  
  labs(
    
    title =
      "RECON | Threshold False-Alarm Sensitivity",
    
    subtitle =
      "Upper-tail false-positive probability under stable conditions",
    
    x =
      "Sigma multiplier",
    
    y =
      "False-positive probability",
    
    caption = paste(
      "Source: Exact binomial monitoring model.",
      "Red dotted line: illustrative 0.5% false-positive constraint.",
      "The constraint applies separately to each transaction volume.",
      sep = "\n"
    )
  ) +
  
  theme_threshold()


# 30. Visualize detection and false-alarm trade-offs ----------

plot_threshold_tradeoff <- ggplot(
  
  threshold_pareto_results,
  
  aes(
    
    x = maximum_false_positive_rate,
    
    y = average_detection_rate,
    
    color = reference_id
  )
  
) +
  
  geom_line(
    
    aes(group = reference_id),
    
    linewidth = 0.7,
    
    alpha = 0.5
  ) +
  
  geom_point(
    
    data = threshold_pareto_frontier,
    
    size = 1.8,
    
    alpha = 0.8
  ) +
  
  geom_point(
    
    data = threshold_pareto_results %>%
      filter(sigma_multiplier == standard_threshold),
    
    shape = 21,
    
    fill = "white",
    
    size = 4,
    
    stroke = 1.2
  ) +
  
  geom_vline(
    
    xintercept = management_false_positive_limit,
    
    color = color_red,
    
    linetype = "dashed"
  ) +
  
  scale_color_manual(
    values = threshold_reference_colors,
    labels = threshold_reference_labels
  ) +
  
  scale_x_continuous(
    labels = label_percent(accuracy = 0.1)
  ) +
  
  scale_y_continuous(
    labels = label_percent(accuracy = 1)
  ) +
  
  labs(
    
    title =
      "RECON | Statistical Monitoring Trade-Off",
    
    subtitle =
      "Detection performance versus worst-volume false-alarm risk",
    
    x =
      "Maximum false-positive probability",
    
    y =
      "Average detection probability",
    
    caption = paste(
      "Source: Exact threshold sensitivity analysis.",
      "Filled points: Pareto-efficient configurations within each model.",
      "Open circles: conventional three-sigma configurations.",
      "Red dashed line: illustrative false-positive constraint.",
      sep = "\n"
    )
  ) +
  
  theme_threshold()


# 31. Visualize optimal thresholds ---------------------------

threshold_optimal_chart_data <-
  threshold_optimal_configurations %>%
  
  filter(
    optimization_status == "Optimal within grid"
  ) %>%
  
  mutate(
    
    constraint_label = factor(
      
      percent(
        false_positive_limit,
        accuracy = 0.01
      ),
      
      levels = percent(
        false_positive_constraints,
        accuracy = 0.01
      )
    )
  )

plot_threshold_optimal <- ggplot(
  
  threshold_optimal_chart_data,
  
  aes(
    
    x = constraint_label,
    
    y = optimal_sigma,
    
    fill = reference_id
  )
  
) +
  
  geom_col(
    
    position = position_dodge(width = 0.8),
    
    width = 0.7
  ) +
  
  geom_hline(
    
    yintercept = standard_threshold,
    
    linetype = "dashed",
    
    color = "#64748B"
  ) +
  
  geom_text(
    
    aes(
      label = sprintf("%.2f", optimal_sigma)
    ),
    
    position = position_dodge(width = 0.8),
    
    vjust = -0.5,
    
    size = 3.4,
    
    color = color_navy
  ) +
  
  scale_fill_manual(
    
    values = threshold_reference_colors,
    
    labels = threshold_reference_labels
  ) +
  
  scale_y_continuous(
    
    expand = expansion(
      mult = c(0, 0.15)
    )
  ) +
  
  labs(
    
    title =
      "RECON | Constrained Threshold Optimization",
    
    subtitle =
      "Optimal sigma multipliers under alternative false-positive limits",
    
    x =
      "Maximum permitted false-positive probability",
    
    y =
      "Optimal sigma multiplier",
    
    caption = paste(
      "Source: Constrained optimization over the evaluated threshold grid.",
      "Objective: maximize average detection probability.",
      "Constraints must hold at both monitoring volumes.",
      sep = "\n"
    )
  ) +
  
  theme_threshold()


# 32. Visualize shared versus volume-specific policies --------

threshold_policy_chart_data <-
  threshold_policy_comparison %>%
  
  select(
    
    reference_id,
    
    false_positive_limit,
    
    shared_detection_rate,
    
    volume_specific_detection_rate
  ) %>%
  
  pivot_longer(
    
    cols = c(
      shared_detection_rate,
      volume_specific_detection_rate
    ),
    
    names_to = "policy",
    
    values_to = "detection_rate"
  ) %>%
  
  mutate(
    
    policy = recode(
      
      policy,
      
      shared_detection_rate =
        "Shared threshold",
      
      volume_specific_detection_rate =
        "Volume-specific thresholds"
    ),
    
    constraint_label = factor(
      
      percent(
        false_positive_limit,
        accuracy = 0.01
      ),
      
      levels = percent(
        false_positive_constraints,
        accuracy = 0.01
      )
    )
  ) %>%
  
  filter(
    !is.na(detection_rate)
  )

plot_threshold_policy <- ggplot(
  
  threshold_policy_chart_data,
  
  aes(
    
    x = constraint_label,
    
    y = detection_rate,
    
    fill = policy
  )
  
) +
  
  geom_col(
    
    position = position_dodge(width = 0.8),
    
    width = 0.7
  ) +
  
  facet_wrap(
    
    ~ reference_id,
    
    ncol = 1,
    
    labeller = as_labeller(
      threshold_reference_labels
    )
  ) +
  
  scale_fill_manual(
    
    values = c(
      
      "Shared threshold" =
        color_blue,
      
      "Volume-specific thresholds" =
        color_teal
    )
  ) +
  
  scale_y_continuous(
    
    labels = label_percent(accuracy = 1),
    
    breaks = seq(0, 1, 0.25)
  ) +
  
  coord_cartesian(
    ylim = c(0, 1)
  ) +
  
  labs(
    
    title =
      "RECON | Monitoring Policy Comparison",
    
    subtitle =
      "Shared versus transaction-volume-specific sigma thresholds",
    
    x =
      "Maximum permitted false-positive probability",
    
    y =
      "Average detection probability",
    
    caption = paste(
      "Source: Exact constrained threshold optimization.",
      "Both policies satisfy the same volume-level false-positive constraints.",
      "Volume-specific policies may introduce additional operational complexity.",
      sep = "\n"
    )
  ) +
  
  theme_threshold()


# 33. Create combined threshold optimization overview --------

threshold_overview <- (
  
  (
    plot_threshold_detection +
      
      labs(
        title = "Detection Sensitivity",
        subtitle = "Alternative sigma thresholds",
        caption = NULL
      )
  ) +
    
    (
      plot_threshold_false_positive +
        
        labs(
          title = "False-Alarm Sensitivity",
          subtitle = "Stable process conditions",
          caption = NULL
        )
    )
  
) /
  
  (
    
    (
      plot_threshold_tradeoff +
        
        labs(
          title = "Detection vs. False Alarms",
          subtitle = "Pareto-efficient configurations",
          caption = NULL
        )
    ) +
      
      (
        plot_threshold_optimal +
          
          labs(
            title = "Optimal Thresholds",
            subtitle = "Constrained detection maximization",
            caption = NULL
          )
      )
  ) +
  
  plot_annotation(
    
    title =
      "RECON | Control Threshold Optimization",
    
    subtitle = paste0(
      
      length(threshold_grid),
      
      " sigma thresholds | ",
      
      "3 monitoring models | ",
      
      comma(nrow(threshold_combined_results)),
      
      " probability evaluations"
    ),
    
    caption = paste(
      "Source: Synthetic payment reconciliation model.",
      "Optimization is conditional on the evaluated threshold grid and scenario weights.",
      "False-positive constraints are enforced at both transaction volumes.",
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


# 34. Test threshold evaluation functions -------------------

threshold_test_case <- evaluate_threshold(
  transfers_due = 500L,
  true_probability = 0.03,
  reference_rate = 0.03,
  sigma_multiplier = 3
)

threshold_test_counts <- 0:500

threshold_test_probabilities <- dbinom(
  threshold_test_counts,
  size = 500,
  prob = 0.03
)

threshold_direct_high <- sum(
  
  threshold_test_probabilities[
    
    threshold_test_counts / 500 >
      threshold_test_case$upper_control_limit
  ]
)

threshold_direct_low <- sum(
  
  threshold_test_probabilities[
    
    threshold_test_counts / 500 <
      threshold_test_case$lower_control_limit
  ]
)

threshold_test_sequence <- evaluate_threshold(
  transfers_due = 500L,
  true_probability = 0.05,
  reference_rate = 0.03,
  sigma_multiplier = threshold_grid
)

threshold_pareto_test <- identify_pareto(
  
  detection = c(
    0.80,
    0.90,
    0.70
  ),
  
  false_positive = c(
    0.01,
    0.02,
    0.03
  )
)

threshold_test_candidates <- tibble(
  
  sigma_multiplier =
    c(2, 3, 4),
  
  average_detection_rate =
    c(0.95, 0.85, 0.65),
  
  minimum_detection_rate =
    c(0.90, 0.80, 0.60),
  
  average_false_positive_rate =
    c(0.018, 0.004, 0.0005),
  
  maximum_false_positive_rate =
    c(0.020, 0.005, 0.001),
  
  balanced_accuracy =
    c(0.966, 0.923, 0.82475)
)

threshold_test_optimum <-
  select_optimal_threshold(
    threshold_test_candidates,
    0.005
  )

threshold_test_infeasible <-
  select_optimal_threshold(
    threshold_test_candidates,
    0.00001
  )

threshold_function_tests <- tibble(
  
  check_id = 1:12,
  
  check_name = c(
    
    "Upper-tail probability matches enumeration",
    
    "Lower-tail probability matches enumeration",
    
    "Two-sided probability matches enumeration",
    
    "Detection is non-increasing with sigma",
    
    "Upper control limits are non-decreasing",
    
    "Lower control limits are non-increasing",
    
    "Pareto classification identifies dominated points",
    
    "Constrained optimizer selects correct threshold",
    
    "Infeasible constraints are handled correctly",
    
    "Floating-point upper deviations corrected",
    
    "Floating-point lower deviations corrected",
    
    "Materially invalid probabilities rejected"
  ),
  
  passed = c(
    
    abs(
      threshold_test_case$high_signal_rate -
        threshold_direct_high
    ) < threshold_tolerance,
    
    abs(
      threshold_test_case$low_signal_rate -
        threshold_direct_low
    ) < threshold_tolerance,
    
    abs(
      threshold_test_case$two_sided_signal_rate -
        threshold_direct_high -
        threshold_direct_low
    ) < threshold_tolerance,
    
    all(
      diff(
        threshold_test_sequence$high_signal_rate
      ) <= threshold_tolerance
    ),
    
    all(
      diff(
        threshold_test_sequence$upper_control_limit
      ) >= -threshold_tolerance
    ),
    
    all(
      diff(
        threshold_test_sequence$lower_control_limit
      ) <= threshold_tolerance
    ),
    
    identical(
      threshold_pareto_test,
      c(TRUE, TRUE, FALSE)
    ),
    
    near(
      threshold_test_optimum$optimal_sigma,
      3
    ),
    
    threshold_test_infeasible$optimization_status ==
      "Infeasible",
    
    identical(
      
      threshold_bound_probability(
        1 + .Machine$double.eps
      ),
      
      1
    ),
    
    identical(
      
      threshold_bound_probability(
        -.Machine$double.eps
      ),
      
      0
    ),
    
    inherits(
      
      try(
        threshold_bound_probability(1.01),
        silent = TRUE
      ),
      
      "try-error"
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

stopifnot(
  all(threshold_function_tests$passed)
)


# 35. Independently validate selected configurations ----------

threshold_optimum_validation <- pmap_dfr(
  
  threshold_optimal_configurations %>%
    
    select(
      
      reference_id,
      
      false_positive_limit,
      
      optimal_sigma,
      
      average_detection_rate,
      
      optimization_status
    ),
  
  function(
    
    reference_id,
    
    false_positive_limit,
    
    optimal_sigma,
    
    average_detection_rate,
    
    optimization_status
    
  ) {
    
    feasible <- threshold_performance_overall %>%
      
      filter(
        
        .data$reference_id ==
          .env$reference_id,
        
        maximum_false_positive_rate <=
          false_positive_limit
      )
    
    if (nrow(feasible) == 0L) {
      
      passed <-
        
        is.na(optimal_sigma) &&
        
        optimization_status == "Infeasible"
      
    } else {
      
      selected <- feasible %>%
        
        filter(
          sigma_multiplier == optimal_sigma
        )
      
      passed <-
        
        nrow(selected) == 1L &&
        
        abs(
          
          average_detection_rate -
            
            max(feasible$average_detection_rate)
          
        ) < threshold_tolerance &&
        
        abs(
          
          selected$average_detection_rate -
            
            average_detection_rate
          
        ) < threshold_tolerance
    }
    
    tibble(
      
      reference_id = reference_id,
      
      false_positive_limit =
        false_positive_limit,
      
      optimal_sigma = optimal_sigma,
      
      passed = passed,
      
      status = if_else(
        passed,
        "PASS",
        "FAIL"
      )
    )
  }
)

stopifnot(
  all(threshold_optimum_validation$passed)
)


# 36. Validate monotonic threshold behavior -----------------

threshold_monotonicity <- threshold_combined_results %>%
  
  group_by(
    reference_id,
    scenario_id
  ) %>%
  
  arrange(
    sigma_multiplier,
    .by_group = TRUE
  ) %>%
  
  summarise(
    
    passed = all(
      
      diff(high_signal_rate) <=
        threshold_tolerance
    ),
    
    .groups = "drop"
    
  ) %>%
  
  mutate(
    
    status = if_else(
      passed,
      "PASS",
      "FAIL"
    )
  )

stopifnot(
  all(threshold_monotonicity$passed)
)


# 37. Full analytical validation -----------------------------

threshold_validation <- tibble(
  
  check_id = 1:20,
  
  check_name = c(
    
    "Correct sigma grid size",
    
    "Conventional three-sigma threshold included",
    
    "Correct fixed-reference evaluation count",
    
    "Correct uncertainty-adjusted evaluation count",
    
    "Correct combined evaluation count",
    
    "Unique scenario-reference-threshold combinations",
    
    "All high-signal probabilities are valid",
    
    "All low-signal probabilities are valid",
    
    "All signal probabilities reconcile",
    
    "Original fixed-reference benchmarks reproduced",
    
    "Baseline uncertainty benchmarks reproduced",
    
    "Correct volume-level performance count",
    
    "Correct overall performance count",
    
    "All threshold curves are monotonic",
    
    "Correct constrained optimization count",
    
    "All selected thresholds independently verified",
    
    "All feasible policies satisfy constraints",
    
    "Correct target feasibility count",
    
    "Correct volume-specific policy count",
    
    "Volume-specific optimization does not reduce optimal detection"
  ),
  
  passed = c(
    
    length(threshold_grid) == 61L,
    
    standard_threshold %in% threshold_grid,
    
    nrow(threshold_results) == 732L,
    
    nrow(threshold_uncertainty_results) == 366L,
    
    nrow(threshold_combined_results) == 1098L,
    
    anyDuplicated(
      
      threshold_combined_results[
        c(
          "scenario_id",
          "reference_id",
          "sigma_multiplier"
        )
      ]
      
    ) == 0L,
    
    all(
      
      between(
        threshold_combined_results$high_signal_rate,
        0,
        1
      )
    ),
    
    all(
      
      between(
        threshold_combined_results$low_signal_rate,
        0,
        1
      )
    ),
    
    all(
      
      abs(
        
        threshold_combined_results$high_signal_rate +
          
          threshold_combined_results$low_signal_rate +
          
          threshold_combined_results$within_limits_rate -
          
          1
        
      ) < threshold_tolerance
    ),
    
    all(
      threshold_benchmark_comparison$passed
    ),
    
    all(
      threshold_uncertainty_benchmark$passed
    ),
    
    nrow(threshold_performance_by_volume) == 366L,
    
    nrow(threshold_performance_overall) == 183L,
    
    all(threshold_monotonicity$passed),
    
    nrow(threshold_optimal_configurations) == 12L,
    
    all(threshold_optimum_validation$passed),
    
    all(
      
      threshold_optimal_configurations %>%
        
        filter(
          optimization_status == "Optimal within grid"
        ) %>%
        
        transmute(
          
          valid =
            maximum_false_positive_rate <=
            false_positive_limit
        ) %>%
        
        pull(valid)
    ),
    
    nrow(threshold_target_feasibility) == 36L,
    
    nrow(threshold_volume_policies) == 24L,
    
    all(
      
      threshold_policy_comparison %>%
        
        filter(
          
          all_volume_policies_feasible,
          
          !is.na(shared_detection_rate)
        ) %>%
        
        transmute(
          
          valid =
            detection_gain_pp >=
            -threshold_tolerance
        ) %>%
        
        pull(valid)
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
  threshold_validation,
  n = Inf,
  width = Inf
)

stopifnot(
  all(threshold_validation$passed)
)


# 38. Create output directories ------------------------------

walk(
  
  c(
    threshold_table_directory,
    threshold_data_directory,
    threshold_figure_directory
  ),
  
  function(directory) {
    
    dir.create(
      directory,
      recursive = TRUE,
      showWarnings = FALSE
    )
  }
)


# 39. Export threshold optimization visualizations -----------

threshold_figure_exports <- list(
  
  "27_threshold_detection_sensitivity" =
    plot_threshold_detection,
  
  "28_threshold_false_alarm_sensitivity" =
    plot_threshold_false_positive,
  
  "29_threshold_tradeoff" =
    plot_threshold_tradeoff,
  
  "30_threshold_optimal_configurations" =
    plot_threshold_optimal,
  
  "31_threshold_policy_comparison" =
    plot_threshold_policy,
  
  "32_threshold_optimization_overview" =
    threshold_overview
)

iwalk(
  
  threshold_figure_exports,
  
  function(plot_object, file_name) {
    
    figure_width <- if (
      file_name ==
      "32_threshold_optimization_overview"
    ) {
      19
    } else {
      14
    }
    
    figure_height <- case_when(
      
      file_name ==
        "32_threshold_optimization_overview" ~ 14,
      
      file_name ==
        "27_threshold_detection_sensitivity" ~ 10,
      
      file_name ==
        "31_threshold_policy_comparison" ~ 12,
      
      TRUE ~ 8
    )
    
    ggsave(
      
      filename = file.path(
        
        threshold_figure_directory,
        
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
        
        threshold_figure_directory,
        
        paste0(file_name, ".pdf")
      ),
      
      plot = plot_object,
      
      width = figure_width,
      
      height = figure_height,
      
      bg = "white"
    )
  }
)


# 40. Export analytical tables -------------------------------

threshold_table_exports <- list(
  
  threshold_results =
    threshold_results,
  
  threshold_uncertainty_results =
    threshold_uncertainty_results,
  
  threshold_combined_results =
    threshold_combined_results,
  
  threshold_benchmark_comparison =
    threshold_benchmark_comparison,
  
  threshold_uncertainty_benchmark =
    threshold_uncertainty_benchmark,
  
  threshold_performance_by_volume =
    threshold_performance_by_volume,
  
  threshold_performance_overall =
    threshold_performance_overall,
  
  threshold_standard_performance =
    threshold_standard_performance,
  
  threshold_pareto_results =
    threshold_pareto_results,
  
  threshold_pareto_frontier =
    threshold_pareto_frontier,
  
  threshold_optimal_configurations =
    threshold_optimal_configurations,
  
  threshold_optimization_comparison =
    threshold_optimization_comparison,
  
  threshold_target_feasibility =
    threshold_target_feasibility,
  
  threshold_volume_policies =
    threshold_volume_policies,
  
  threshold_policy_comparison =
    threshold_policy_comparison,
  
  threshold_management_summary =
    threshold_management_summary,
  
  threshold_recommended_policy =
    threshold_recommended_policy,
  
  threshold_recommended_scenarios =
    threshold_recommended_scenarios,
  
  threshold_source_integrity =
    threshold_source_integrity,
  
  threshold_function_tests =
    threshold_function_tests,
  
  threshold_optimum_validation =
    threshold_optimum_validation,
  
  threshold_monotonicity =
    threshold_monotonicity,
  
  threshold_validation =
    threshold_validation
)

iwalk(
  
  threshold_table_exports,
  
  function(dataset, dataset_name) {
    
    write_csv(
      
      dataset,
      
      file.path(
        
        threshold_table_directory,
        
        paste0(dataset_name, ".csv")
      ),
      
      na = ""
    )
  }
)


# 41. Preserve complete analytical datasets ------------------

threshold_rds_exports <- list(
  
  "threshold_combined_results.rds" =
    threshold_combined_results,
  
  "threshold_performance_overall.rds" =
    threshold_performance_overall
)

iwalk(
  
  threshold_rds_exports,
  
  function(dataset, file_name) {
    
    saveRDS(
      
      dataset,
      
      file.path(
        threshold_data_directory,
        file_name
      ),
      
      compress = "gzip"
    )
  }
)


# 42. Validate complete RDS round-trips ----------------------

threshold_rds_validation <- imap_dfr(
  
  threshold_rds_exports,
  
  function(dataset, file_name) {
    
    file_path <- file.path(
      threshold_data_directory,
      file_name
    )
    
    imported_dataset <- readRDS(
      file_path
    )
    
    tibble(
      
      file_path = file_path,
      
      original_rows =
        nrow(dataset),
      
      imported_rows =
        nrow(imported_dataset),
      
      passed = identical(
        dataset,
        imported_dataset
      )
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

stopifnot(
  all(threshold_rds_validation$passed)
)

write_csv(
  
  threshold_rds_validation,
  
  file.path(
    
    threshold_table_directory,
    
    "threshold_rds_validation.csv"
  )
)


# 43. Consolidate threshold quality assurance ----------------

threshold_quality_summary <- tibble(
  
  test_category = c(
    
    "Source file integrity",
    
    "Threshold function testing",
    
    "Original fixed-reference benchmark agreement",
    
    "Baseline uncertainty benchmark agreement",
    
    "Independent optimum validation",
    
    "Monotonic threshold behavior",
    
    "Threshold analytical validation",
    
    "RDS round-trip validation"
  ),
  
  total_checks = c(
    
    nrow(threshold_source_integrity),
    
    nrow(threshold_function_tests),
    
    nrow(threshold_benchmark_comparison),
    
    nrow(threshold_uncertainty_benchmark),
    
    nrow(threshold_optimum_validation),
    
    nrow(threshold_monotonicity),
    
    nrow(threshold_validation),
    
    nrow(threshold_rds_validation)
  ),
  
  passed_checks = c(
    
    sum(threshold_source_integrity$passed),
    
    sum(threshold_function_tests$passed),
    
    sum(threshold_benchmark_comparison$passed),
    
    sum(threshold_uncertainty_benchmark$passed),
    
    sum(threshold_optimum_validation$passed),
    
    sum(threshold_monotonicity$passed),
    
    sum(threshold_validation$passed),
    
    sum(threshold_rds_validation$passed)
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
  all(threshold_quality_summary$status == "PASS")
)

write_csv(
  
  threshold_quality_summary,
  
  file.path(
    
    threshold_table_directory,
    
    "threshold_quality_summary.csv"
  )
)


# 44. Verify complete export manifest ------------------------

threshold_figure_paths <- unlist(
  
  lapply(
    
    names(threshold_figure_exports),
    
    function(file_name) {
      
      file.path(
        
        threshold_figure_directory,
        
        paste0(
          file_name,
          c(".png", ".pdf")
        )
      )
    }
  )
)

threshold_expected_exports <- c(
  
  threshold_figure_paths,
  
  file.path(
    
    threshold_table_directory,
    
    paste0(
      names(threshold_table_exports),
      ".csv"
    )
  ),
  
  file.path(
    
    threshold_data_directory,
    
    names(threshold_rds_exports)
  ),
  
  file.path(
    
    threshold_table_directory,
    
    c(
      "threshold_rds_validation.csv",
      "threshold_quality_summary.csv"
    )
  )
)

threshold_export_manifest <- tibble(
  
  file_path =
    threshold_expected_exports,
  
  exists =
    file.exists(threshold_expected_exports),
  
  size_bytes =
    file.info(threshold_expected_exports)$size,
  
  md5_checksum = unname(
    tools::md5sum(threshold_expected_exports)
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
  all(threshold_export_manifest$exported)
)

write_csv(
  
  threshold_export_manifest,
  
  file.path(
    
    threshold_table_directory,
    
    "threshold_export_manifest.csv"
  )
)


# 45. Display final analytical results -----------------------

print(
  threshold_standard_performance,
  n = Inf,
  width = Inf
)

print(
  threshold_optimal_configurations,
  n = Inf,
  width = Inf
)

print(
  threshold_management_summary,
  n = Inf,
  width = Inf
)

print(
  threshold_policy_comparison,
  n = Inf,
  width = Inf
)

print(
  threshold_quality_summary,
  n = Inf,
  width = Inf
)


# 46. Final execution summary -------------------------------

message(
  
  "\n",
  
  "====================================================\n",
  
  "RECON | CONTROL THRESHOLD OPTIMIZATION\n",
  
  "====================================================\n",
  
  "Minimum sigma threshold: ",
  min(threshold_grid), "\n",
  
  "Maximum sigma threshold: ",
  max(threshold_grid), "\n",
  
  "Distinct sigma thresholds: ",
  length(threshold_grid), "\n",
  
  "Monitoring models: ",
  length(threshold_reference_ids), "\n",
  
  "Fixed-reference evaluations: ",
  comma(nrow(threshold_results)), "\n",
  
  "Uncertainty-adjusted evaluations: ",
  comma(nrow(threshold_uncertainty_results)), "\n",
  
  "Total probability evaluations: ",
  comma(nrow(threshold_combined_results)), "\n",
  
  "Volume-level performance results: ",
  nrow(threshold_performance_by_volume), "\n",
  
  "Overall performance results: ",
  nrow(threshold_performance_overall), "\n",
  
  "Pareto-efficient configurations: ",
  nrow(threshold_pareto_frontier), "\n",
  
  "Constrained optimization results: ",
  nrow(threshold_optimal_configurations), "\n",
  
  "Feasible shared-threshold policies: ",
  sum(
    threshold_optimal_configurations$
      optimization_status ==
      "Optimal within grid"
  ), "\n",
  
  "Detection target feasibility results: ",
  nrow(threshold_target_feasibility), "\n",
  
  "Volume-specific policies: ",
  nrow(threshold_volume_policies), "\n",
  
  "Management false-positive constraint: ",
  percent(
    management_false_positive_limit,
    accuracy = 0.01
  ), "\n",
  
  "Illustrative recommended sigma: ",
  threshold_recommended_policy$optimal_sigma,
  "\n",
  
  "Recommended expected detection: ",
  percent(
    threshold_recommended_policy$
      average_detection_rate,
    accuracy = 0.01
  ), "\n",
  
  "Recommended maximum false-positive rate: ",
  percent(
    threshold_recommended_policy$
      maximum_false_positive_rate,
    accuracy = 0.001
  ), "\n",
  
  "Source integrity checks: ",
  sum(threshold_source_integrity$passed),
  "/", nrow(threshold_source_integrity), "\n",
  
  "Function tests: ",
  sum(threshold_function_tests$passed),
  "/", nrow(threshold_function_tests), "\n",
  
  "Fixed-reference benchmark agreement: ",
  sum(threshold_benchmark_comparison$passed),
  "/", nrow(threshold_benchmark_comparison), "\n",
  
  "Uncertainty benchmark agreement: ",
  sum(threshold_uncertainty_benchmark$passed),
  "/", nrow(threshold_uncertainty_benchmark), "\n",
  
  "Independent optimum validation: ",
  sum(threshold_optimum_validation$passed),
  "/", nrow(threshold_optimum_validation), "\n",
  
  "Monotonicity checks: ",
  sum(threshold_monotonicity$passed),
  "/", nrow(threshold_monotonicity), "\n",
  
  "Analytical validation: ",
  sum(threshold_validation$passed),
  "/", nrow(threshold_validation), "\n",
  
  "RDS round-trip validation: ",
  sum(threshold_rds_validation$passed),
  "/", nrow(threshold_rds_validation), "\n",
  
  "Total quality checks: ",
  sum(threshold_quality_summary$passed_checks),
  "/", sum(threshold_quality_summary$total_checks), "\n",
  
  "Visualization exports: ",
  sum(file.exists(threshold_figure_paths)),
  "/", length(threshold_figure_paths), "\n",
  
  "Primary exports: ",
  sum(threshold_export_manifest$exported),
  "/", nrow(threshold_export_manifest), "\n",
  
  "Overall status: SUCCESS\n",
  
  "====================================================\n",
  
  "Task 7.5 completed successfully.\n",
  
  "Ready for business cost and decision trade-off analysis.\n",
  
  "===================================================="
)

print(threshold_overview)

if (interactive()) {
  
  View(threshold_optimal_configurations)
  
  View(threshold_optimization_comparison)
  
  View(threshold_management_summary)
  
  View(threshold_policy_comparison)
  
  View(threshold_quality_summary)
}
