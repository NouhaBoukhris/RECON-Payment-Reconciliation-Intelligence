
# ============================================================
# PROJECT: Payment Reconciliation Monitoring Using SPC
# SCRIPT: 15_business_cost_analysis.R
# PURPOSE: Economic monitoring optimization and business
#          decision trade-off analysis
# DATA SOURCE: Validated threshold optimization results
# ============================================================


# 1. Load required libraries ---------------------------------

library(tidyverse)
library(scales)
library(patchwork)


# 2. Project settings ----------------------------------------

color_navy <- "#142D4E"
color_blue <- "#3478B8"
color_teal <- "#0D9488"
color_orange <- "#D97706"
color_red <- "#DC2626"
color_background <- "#F1F5F9"

cost_tolerance <- 1e-8

cost_investigation_grid <- c(50, 100, 250)

cost_moderate_grid <- c(500, 1000, 2500)

cost_prevalence_grid <- c(0.01, 0.05, 0.10, 0.20)

cost_severe_multiplier <- 3

cost_severe_share <- 0.25

cost_standard_volume_weight <- 0.50

cost_high_volume_weight <- 0.50

cost_monitoring_horizon <- 365L

cost_false_positive_limit <- 0.005

cost_standard_sigma <- 3

cost_primary_investigation <- 100

cost_primary_moderate <- 1000

cost_primary_prevalence <- 0.05

cost_table_directory <- "outputs/tables/performance"

cost_data_directory <- "data/processed/performance"

cost_figure_directory <- "outputs/figures"


# 3. Verify source file integrity ----------------------------

cost_source_paths <- c(
  "outputs/tables/performance/threshold_combined_results.csv",
  "outputs/tables/performance/threshold_performance_overall.csv",
  "outputs/tables/performance/threshold_optimal_configurations.csv",
  "outputs/tables/performance/threshold_management_summary.csv"
)

cost_source_manifest <- read_csv(
  file.path(
    cost_table_directory,
    "threshold_export_manifest.csv"
  ),
  show_col_types = FALSE
)

cost_source_integrity <- cost_source_manifest %>%
  filter(file_path %in% cost_source_paths) %>%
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
  nrow(cost_source_integrity) == 4L,
  anyDuplicated(cost_source_integrity$file_path) == 0L,
  all(cost_source_integrity$passed)
)


# 4. Load validated threshold results -----------------------

threshold_combined_results <- read_csv(
  cost_source_paths[1],
  show_col_types = FALSE
)

threshold_performance_overall <- read_csv(
  cost_source_paths[2],
  show_col_types = FALSE
)

threshold_optimal_configurations <- read_csv(
  cost_source_paths[3],
  show_col_types = FALSE
)

threshold_management_summary <- read_csv(
  cost_source_paths[4],
  show_col_types = FALSE
)

stopifnot(
  nrow(threshold_combined_results) == 1098L,
  nrow(threshold_performance_overall) == 183L,
  nrow(threshold_optimal_configurations) == 12L,
  nrow(threshold_management_summary) == 3L
)

cost_reference_ids <- c(
  "Estimated",
  "Known",
  "Uncertainty-adjusted"
)

cost_sigma_grid <- sort(
  unique(
    threshold_combined_results$sigma_multiplier
  )
)

stopifnot(
  length(cost_sigma_grid) == 61L,
  cost_standard_sigma %in% cost_sigma_grid
)


# 5. Create economic assumptions table ----------------------

cost_assumptions <- tibble(
  parameter = c(
    "Monitoring horizon",
    "Severe deterioration share",
    "Severe cost multiplier",
    "Standard-volume weight",
    "High-volume weight",
    "Maximum false-positive constraint",
    "Primary investigation cost",
    "Primary moderate missed-event cost",
    "Primary severe missed-event cost",
    "Primary deterioration prevalence"
  ),
  
  value = c(
    cost_monitoring_horizon,
    cost_severe_share,
    cost_severe_multiplier,
    cost_standard_volume_weight,
    cost_high_volume_weight,
    cost_false_positive_limit,
    cost_primary_investigation,
    cost_primary_moderate,
    cost_primary_moderate * cost_severe_multiplier,
    cost_primary_prevalence
  ),
  
  unit = c(
    "Days",
    "Proportion",
    "Multiplier",
    "Proportion",
    "Proportion",
    "Probability",
    "USD per alert",
    "USD per missed day",
    "USD per missed day",
    "Probability"
  ),
  
  assumption_type = "Illustrative"
)


# 6. Create economic experimental scenarios -----------------

cost_scenario_design <- crossing(
  investigation_cost = cost_investigation_grid,
  
  moderate_missed_cost = cost_moderate_grid,
  
  deterioration_prevalence = cost_prevalence_grid
) %>%
  mutate(
    economic_scenario_id = sprintf(
      "E%02d",
      row_number()
    ),
    
    severe_missed_cost =
      moderate_missed_cost * cost_severe_multiplier,
    
    severe_share = cost_severe_share,
    
    moderate_share = 1 - severe_share,
    
    stable_probability =
      1 - deterioration_prevalence,
    
    moderate_probability =
      deterioration_prevalence * moderate_share,
    
    severe_probability =
      deterioration_prevalence * severe_share,
    
    moderate_cost_ratio =
      moderate_missed_cost / investigation_cost,
    
    severe_cost_ratio =
      severe_missed_cost / investigation_cost,
    
    is_primary_scenario =
      investigation_cost == cost_primary_investigation &
      moderate_missed_cost == cost_primary_moderate &
      deterioration_prevalence == cost_primary_prevalence
  ) %>%
  relocate(economic_scenario_id)

stopifnot(
  nrow(cost_scenario_design) == 36L,
  sum(cost_scenario_design$is_primary_scenario) == 1L
)


# 7. Prepare monitoring performance inputs ------------------

cost_monitoring_inputs <-
  threshold_combined_results %>%
  group_by(
    reference_id,
    sigma_multiplier,
    transfers_due
  ) %>%
  summarise(
    false_positive_rate =
      high_signal_rate[true_probability == 0.03],
    
    moderate_detection_rate =
      high_signal_rate[true_probability == 0.05],
    
    severe_detection_rate =
      high_signal_rate[true_probability == 0.07],
    
    .groups = "drop"
  ) %>%
  mutate(
    volume_weight = case_when(
      transfers_due == 500L ~
        cost_standard_volume_weight,
      
      transfers_due == 2000L ~
        cost_high_volume_weight,
      
      TRUE ~ NA_real_
    )
  )

stopifnot(
  nrow(cost_monitoring_inputs) == 366L,
  !anyNA(cost_monitoring_inputs$volume_weight)
)


# 8. Define expected business cost function -----------------

calculate_business_cost <- function(
    false_positive_rate,
    moderate_detection_rate,
    severe_detection_rate,
    deterioration_prevalence,
    investigation_cost,
    moderate_missed_cost,
    severe_missed_cost,
    severe_share = 0.25,
    monitoring_days = 365
) {
  
  probability_inputs <- c(
    false_positive_rate,
    moderate_detection_rate,
    severe_detection_rate,
    deterioration_prevalence,
    severe_share
  )
  
  stopifnot(
    all(is.finite(probability_inputs)),
    all(probability_inputs >= 0),
    all(probability_inputs <= 1),
    
    all(is.finite(investigation_cost)),
    all(is.finite(moderate_missed_cost)),
    all(is.finite(severe_missed_cost)),
    
    all(investigation_cost >= 0),
    all(moderate_missed_cost >= 0),
    all(severe_missed_cost >= 0),
    
    length(monitoring_days) == 1L,
    is.finite(monitoring_days),
    monitoring_days > 0
  )
  
  stable_probability <-
    1 - deterioration_prevalence
  
  moderate_probability <-
    deterioration_prevalence *
    (1 - severe_share)
  
  severe_probability <-
    deterioration_prevalence * severe_share
  
  false_alert_probability <-
    stable_probability * false_positive_rate
  
  detected_moderate_probability <-
    moderate_probability * moderate_detection_rate
  
  detected_severe_probability <-
    severe_probability * severe_detection_rate
  
  true_alert_probability <-
    detected_moderate_probability +
    detected_severe_probability
  
  missed_moderate_probability <-
    moderate_probability *
    (1 - moderate_detection_rate)
  
  missed_severe_probability <-
    severe_probability *
    (1 - severe_detection_rate)
  
  missed_event_probability <-
    missed_moderate_probability +
    missed_severe_probability
  
  total_alert_probability <-
    false_alert_probability +
    true_alert_probability
  
  daily_false_alert_cost <-
    false_alert_probability * investigation_cost
  
  daily_true_alert_cost <-
    true_alert_probability * investigation_cost
  
  daily_missed_moderate_cost <-
    missed_moderate_probability * moderate_missed_cost
  
  daily_missed_severe_cost <-
    missed_severe_probability * severe_missed_cost
  
  daily_investigation_cost <-
    daily_false_alert_cost +
    daily_true_alert_cost
  
  daily_missed_event_cost <-
    daily_missed_moderate_cost +
    daily_missed_severe_cost
  
  expected_daily_cost <-
    daily_investigation_cost +
    daily_missed_event_cost
  
  tibble(
    false_alert_probability =
      false_alert_probability,
    
    true_alert_probability =
      true_alert_probability,
    
    total_alert_probability =
      total_alert_probability,
    
    missed_moderate_probability =
      missed_moderate_probability,
    
    missed_severe_probability =
      missed_severe_probability,
    
    missed_event_probability =
      missed_event_probability,
    
    daily_false_alert_cost =
      daily_false_alert_cost,
    
    daily_true_alert_cost =
      daily_true_alert_cost,
    
    daily_missed_moderate_cost =
      daily_missed_moderate_cost,
    
    daily_missed_severe_cost =
      daily_missed_severe_cost,
    
    daily_investigation_cost =
      daily_investigation_cost,
    
    daily_missed_event_cost =
      daily_missed_event_cost,
    
    expected_daily_cost =
      expected_daily_cost,
    
    expected_annual_cost =
      expected_daily_cost * monitoring_days,
    
    expected_annual_alerts =
      total_alert_probability * monitoring_days,
    
    expected_annual_false_alerts =
      false_alert_probability * monitoring_days,
    
    expected_annual_true_alerts =
      true_alert_probability * monitoring_days,
    
    expected_annual_missed_events =
      missed_event_probability * monitoring_days
  )
}


# 9. Build complete economic evaluation grid -----------------

cost_evaluation_design <- crossing(
  economic_scenario_id =
    cost_scenario_design$economic_scenario_id,
  
  reference_id = cost_reference_ids,
  
  sigma_multiplier = cost_sigma_grid,
  
  transfers_due = c(500L, 2000L)
) %>%
  left_join(
    cost_scenario_design,
    by = "economic_scenario_id"
  ) %>%
  left_join(
    cost_monitoring_inputs,
    by = c(
      "reference_id",
      "sigma_multiplier",
      "transfers_due"
    )
  )

stopifnot(
  nrow(cost_evaluation_design) == 13176L
)


# 10. Evaluate economic outcomes ----------------------------

cost_calculations <- calculate_business_cost(
  false_positive_rate =
    cost_evaluation_design$false_positive_rate,
  
  moderate_detection_rate =
    cost_evaluation_design$moderate_detection_rate,
  
  severe_detection_rate =
    cost_evaluation_design$severe_detection_rate,
  
  deterioration_prevalence =
    cost_evaluation_design$deterioration_prevalence,
  
  investigation_cost =
    cost_evaluation_design$investigation_cost,
  
  moderate_missed_cost =
    cost_evaluation_design$moderate_missed_cost,
  
  severe_missed_cost =
    cost_evaluation_design$severe_missed_cost,
  
  severe_share = cost_severe_share,
  
  monitoring_days = cost_monitoring_horizon
)

cost_results_by_volume <- bind_cols(
  cost_evaluation_design,
  cost_calculations
)


# 11. Aggregate economic performance ------------------------

cost_aggregation_columns <- names(
  cost_calculations
)

cost_results_overall <-
  cost_results_by_volume %>%
  group_by(
    economic_scenario_id,
    reference_id,
    sigma_multiplier,
    investigation_cost,
    moderate_missed_cost,
    severe_missed_cost,
    deterioration_prevalence,
    moderate_cost_ratio,
    severe_cost_ratio,
    is_primary_scenario
  ) %>%
  summarise(
    across(
      all_of(cost_aggregation_columns),
      ~ sum(.x * volume_weight)
    ),
    
    average_false_positive_rate =
      sum(false_positive_rate * volume_weight),
    
    maximum_false_positive_rate =
      max(false_positive_rate),
    
    weighted_detection_rate =
      sum(
        volume_weight *
          (
            (1 - cost_severe_share) *
              moderate_detection_rate +
              
              cost_severe_share *
              severe_detection_rate
          )
      ),
    
    minimum_detection_rate =
      min(
        moderate_detection_rate,
        severe_detection_rate
      ),
    
    .groups = "drop"
  ) %>%
  mutate(
    satisfies_false_positive_constraint =
      maximum_false_positive_rate <=
      cost_false_positive_limit
  )

stopifnot(
  nrow(cost_results_overall) == 6588L
)


# 12. Define economic optimization function -----------------

select_minimum_cost <- function(
    candidates,
    constrained = TRUE,
    false_positive_limit = 0.005
) {
  
  stopifnot(
    length(constrained) == 1L,
    !is.na(constrained),
    length(false_positive_limit) == 1L,
    is.finite(false_positive_limit),
    false_positive_limit >= 0,
    false_positive_limit <= 1
  )
  
  feasible <- candidates
  
  if (constrained) {
    
    feasible <- feasible %>%
      filter(
        maximum_false_positive_rate <=
          false_positive_limit
      )
  }
  
  if (nrow(feasible) == 0L) {
    
    return(
      tibble(
        optimal_sigma = NA_real_,
        expected_annual_cost = NA_real_,
        weighted_detection_rate = NA_real_,
        minimum_detection_rate = NA_real_,
        average_false_positive_rate = NA_real_,
        maximum_false_positive_rate = NA_real_,
        expected_annual_alerts = NA_real_,
        expected_annual_false_alerts = NA_real_,
        expected_annual_missed_events = NA_real_,
        feasible_configurations = 0L,
        optimization_status = "Infeasible"
      )
    )
  }
  
  feasible %>%
    arrange(
      expected_annual_cost,
      maximum_false_positive_rate,
      desc(weighted_detection_rate),
      desc(sigma_multiplier)
    ) %>%
    slice_head(n = 1) %>%
    transmute(
      optimal_sigma = sigma_multiplier,
      expected_annual_cost,
      weighted_detection_rate,
      minimum_detection_rate,
      average_false_positive_rate,
      maximum_false_positive_rate,
      expected_annual_alerts,
      expected_annual_false_alerts,
      expected_annual_missed_events,
      feasible_configurations = nrow(feasible),
      optimization_status = "Optimal within grid"
    )
}


# 13. Unconstrained economic optimization -------------------

cost_unconstrained_optima <-
  cost_results_overall %>%
  group_by(
    economic_scenario_id,
    reference_id
  ) %>%
  group_modify(
    ~ select_minimum_cost(
      .x,
      constrained = FALSE
    )
  ) %>%
  ungroup() %>%
  mutate(
    policy_type = "Unconstrained"
  )


# 14. Risk-constrained economic optimization ----------------

cost_constrained_optima <-
  cost_results_overall %>%
  group_by(
    economic_scenario_id,
    reference_id
  ) %>%
  group_modify(
    ~ select_minimum_cost(
      .x,
      constrained = TRUE,
      false_positive_limit =
        cost_false_positive_limit
    )
  ) %>%
  ungroup() %>%
  mutate(
    policy_type = "Risk-constrained"
  )


# 15. Combine economic optimization results -----------------

cost_optimal_configurations <- bind_rows(
  cost_unconstrained_optima,
  cost_constrained_optima
) %>%
  left_join(
    cost_scenario_design,
    by = "economic_scenario_id"
  )

stopifnot(
  nrow(cost_unconstrained_optima) == 108L,
  nrow(cost_constrained_optima) == 108L,
  nrow(cost_optimal_configurations) == 216L
)


# 16. Evaluate conventional three-sigma policy --------------

cost_standard_policy <- cost_results_overall %>%
  filter(
    sigma_multiplier == cost_standard_sigma
  ) %>%
  mutate(
    policy = "Conventional 3-sigma"
  )


# 17. Evaluate statistical optimization policy --------------

cost_statistical_thresholds <-
  threshold_optimal_configurations %>%
  filter(
    abs(
      false_positive_limit -
        cost_false_positive_limit
    ) < cost_tolerance,
    
    optimization_status ==
      "Optimal within grid"
  ) %>%
  select(
    reference_id,
    optimal_sigma
  )

cost_statistical_policy <- cost_results_overall %>%
  inner_join(
    cost_statistical_thresholds,
    
    by = c(
      "reference_id",
      "sigma_multiplier" = "optimal_sigma"
    )
  ) %>%
  mutate(
    policy = "Statistically optimized"
  )


# 18. Evaluate economically optimized policies --------------

cost_economic_policy <- cost_results_overall %>%
  inner_join(
    cost_constrained_optima %>%
      filter(
        optimization_status ==
          "Optimal within grid"
      ) %>%
      select(
        economic_scenario_id,
        reference_id,
        optimal_sigma
      ),
    
    by = c(
      "economic_scenario_id",
      "reference_id",
      "sigma_multiplier" = "optimal_sigma"
    )
  ) %>%
  mutate(
    policy = "Economically optimized"
  )

cost_unconstrained_policy <- cost_results_overall %>%
  inner_join(
    cost_unconstrained_optima %>%
      filter(
        optimization_status ==
          "Optimal within grid"
      ) %>%
      select(
        economic_scenario_id,
        reference_id,
        optimal_sigma
      ),
    
    by = c(
      "economic_scenario_id",
      "reference_id",
      "sigma_multiplier" = "optimal_sigma"
    )
  ) %>%
  mutate(
    policy = "Unconstrained economic optimum"
  )


# 19. Create complete policy comparison ---------------------

cost_policy_comparison <- bind_rows(
  cost_standard_policy,
  cost_statistical_policy,
  cost_economic_policy,
  cost_unconstrained_policy
) %>%
  left_join(
    cost_standard_policy %>%
      transmute(
        economic_scenario_id,
        reference_id,
        
        standard_annual_cost =
          expected_annual_cost,
        
        standard_annual_alerts =
          expected_annual_alerts,
        
        standard_annual_missed_events =
          expected_annual_missed_events
      ),
    
    by = c(
      "economic_scenario_id",
      "reference_id"
    )
  ) %>%
  mutate(
    annual_savings_vs_standard =
      standard_annual_cost -
      expected_annual_cost,
    
    relative_savings_vs_standard =
      if_else(
        standard_annual_cost > 0,
        
        annual_savings_vs_standard /
          standard_annual_cost,
        
        NA_real_
      ),
    
    additional_alerts_vs_standard =
      expected_annual_alerts -
      standard_annual_alerts,
    
    avoided_missed_events_vs_standard =
      standard_annual_missed_events -
      expected_annual_missed_events
  )


# 20. Calculate cost of risk constraints ---------------------

cost_constraint_tradeoff <-
  cost_constrained_optima %>%
  select(
    economic_scenario_id,
    reference_id,
    
    constrained_sigma = optimal_sigma,
    
    constrained_annual_cost =
      expected_annual_cost,
    
    constrained_detection_rate =
      weighted_detection_rate,
    
    constrained_maximum_fpr =
      maximum_false_positive_rate
  ) %>%
  left_join(
    cost_unconstrained_optima %>%
      select(
        economic_scenario_id,
        reference_id,
        
        unconstrained_sigma =
          optimal_sigma,
        
        unconstrained_annual_cost =
          expected_annual_cost,
        
        unconstrained_detection_rate =
          weighted_detection_rate,
        
        unconstrained_maximum_fpr =
          maximum_false_positive_rate
      ),
    
    by = c(
      "economic_scenario_id",
      "reference_id"
    )
  ) %>%
  mutate(
    annual_constraint_cost =
      constrained_annual_cost -
      unconstrained_annual_cost,
    
    detection_tradeoff_pp =
      (
        constrained_detection_rate -
          unconstrained_detection_rate
      ) * 100,
    
    false_positive_reduction_pp =
      (
        unconstrained_maximum_fpr -
          constrained_maximum_fpr
      ) * 100
  ) %>%
  left_join(
    cost_scenario_design,
    by = "economic_scenario_id"
  )


# 21. Compare with no-alert and always-alert benchmarks ------

cost_no_monitoring_benchmark <-
  cost_scenario_design %>%
  mutate(
    expected_daily_cost =
      moderate_probability * moderate_missed_cost +
      severe_probability * severe_missed_cost,
    
    expected_annual_cost =
      expected_daily_cost * cost_monitoring_horizon,
    
    expected_annual_alerts = 0,
    
    expected_annual_missed_events =
      deterioration_prevalence *
      cost_monitoring_horizon,
    
    policy = "No alerts"
  )

cost_always_alert_benchmark <-
  cost_scenario_design %>%
  mutate(
    expected_daily_cost =
      investigation_cost,
    
    expected_annual_cost =
      expected_daily_cost * cost_monitoring_horizon,
    
    expected_annual_alerts =
      cost_monitoring_horizon,
    
    expected_annual_missed_events = 0,
    
    policy = "Always alert"
  )

cost_benchmark_comparison <- bind_rows(
  cost_no_monitoring_benchmark,
  cost_always_alert_benchmark
)


# 22. Calculate economic value of monitoring ----------------

cost_value_of_monitoring <-
  cost_constrained_optima %>%
  left_join(
    cost_no_monitoring_benchmark %>%
      transmute(
        economic_scenario_id,
        
        no_monitoring_annual_cost =
          expected_annual_cost
      ),
    
    by = "economic_scenario_id"
  ) %>%
  left_join(
    cost_always_alert_benchmark %>%
      transmute(
        economic_scenario_id,
        
        always_alert_annual_cost =
          expected_annual_cost
      ),
    
    by = "economic_scenario_id"
  ) %>%
  mutate(
    annual_value_vs_no_monitoring =
      no_monitoring_annual_cost -
      expected_annual_cost,
    
    annual_value_vs_always_alert =
      always_alert_annual_cost -
      expected_annual_cost,
    
    monitoring_economically_beneficial =
      annual_value_vs_no_monitoring > 0
  ) %>%
  left_join(
    cost_scenario_design,
    by = "economic_scenario_id"
  )


# 23. Prepare primary management scenario -------------------

cost_primary_scenario <-
  cost_scenario_design %>%
  filter(is_primary_scenario)

cost_primary_scenario_id <-
  cost_primary_scenario$economic_scenario_id

cost_management_summary <-
  cost_policy_comparison %>%
  filter(
    economic_scenario_id ==
      cost_primary_scenario_id
  ) %>%
  select(
    reference_id,
    policy,
    sigma_multiplier,
    expected_annual_cost,
    annual_savings_vs_standard,
    relative_savings_vs_standard,
    weighted_detection_rate,
    minimum_detection_rate,
    maximum_false_positive_rate,
    expected_annual_alerts,
    expected_annual_false_alerts,
    expected_annual_missed_events,
    satisfies_false_positive_constraint
  ) %>%
  arrange(
    reference_id,
    expected_annual_cost
  )

cost_recommended_policy <-
  cost_management_summary %>%
  filter(
    reference_id == "Uncertainty-adjusted",
    policy == "Economically optimized"
  )


# 24. Prepare management cost breakdown ---------------------

cost_management_breakdown <-
  cost_policy_comparison %>%
  filter(
    economic_scenario_id ==
      cost_primary_scenario_id,
    
    reference_id ==
      "Uncertainty-adjusted"
  ) %>%
  select(
    policy,
    sigma_multiplier,
    daily_false_alert_cost,
    daily_true_alert_cost,
    daily_missed_moderate_cost,
    daily_missed_severe_cost
  ) %>%
  pivot_longer(
    cols = starts_with("daily_"),
    
    names_to = "cost_component",
    
    values_to = "expected_daily_cost"
  ) %>%
  mutate(
    annual_cost =
      expected_daily_cost *
      cost_monitoring_horizon,
    
    cost_component = recode(
      cost_component,
      
      daily_false_alert_cost =
        "False-alert investigations",
      
      daily_true_alert_cost =
        "True-alert investigations",
      
      daily_missed_moderate_cost =
        "Missed moderate deterioration",
      
      daily_missed_severe_cost =
        "Missed severe deterioration"
    )
  )


# 25. Prepare cost sensitivity results ----------------------

cost_sensitivity_summary <-
  cost_constrained_optima %>%
  left_join(
    cost_scenario_design,
    by = "economic_scenario_id"
  ) %>%
  left_join(
    cost_standard_policy %>%
      transmute(
        economic_scenario_id,
        reference_id,
        
        standard_annual_cost =
          expected_annual_cost
      ),
    
    by = c(
      "economic_scenario_id",
      "reference_id"
    )
  ) %>%
  mutate(
    annual_savings =
      standard_annual_cost -
      expected_annual_cost,
    
    savings_percentage =
      if_else(
        standard_annual_cost > 0,
        
        annual_savings /
          standard_annual_cost,
        
        NA_real_
      )
  )


# 26. Assess robustness across economic scenarios -----------

cost_policy_robustness <-
  cost_results_overall %>%
  filter(
    reference_id ==
      "Uncertainty-adjusted",
    
    satisfies_false_positive_constraint
  ) %>%
  left_join(
    cost_constrained_optima %>%
      select(
        economic_scenario_id,
        reference_id,
        
        optimal_annual_cost =
          expected_annual_cost
      ),
    
    by = c(
      "economic_scenario_id",
      "reference_id"
    )
  ) %>%
  mutate(
    annual_regret =
      expected_annual_cost -
      optimal_annual_cost
  ) %>%
  group_by(sigma_multiplier) %>%
  summarise(
    economic_scenarios = n(),
    
    average_annual_cost =
      mean(expected_annual_cost),
    
    average_annual_regret =
      mean(annual_regret),
    
    maximum_annual_regret =
      max(annual_regret),
    
    optimal_scenarios =
      sum(
        abs(annual_regret) <
          cost_tolerance
      ),
    
    .groups = "drop"
  ) %>%
  arrange(
    maximum_annual_regret,
    average_annual_regret,
    desc(sigma_multiplier)
  )

cost_robust_policy <-
  cost_policy_robustness %>%
  slice_head(n = 1) %>%
  mutate(
    selection_method = "Minimax regret"
  )


# 27. Define visualization theme ----------------------------

theme_cost <- function() {
  
  theme_minimal(base_size = 12) +
    theme(
      plot.title = element_text(
        size = 21,
        face = "bold",
        color = color_navy
      ),
      
      plot.subtitle = element_text(
        size = 11,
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
      
      panel.spacing = grid::unit(
        1.2,
        "lines"
      ),
      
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
      
      plot.margin = margin(
        20, 25, 20, 25
      )
    )
}

cost_reference_colors <- c(
  "Estimated" = color_blue,
  "Known" = color_teal,
  "Uncertainty-adjusted" = color_orange
)

cost_policy_levels <- c(
  "Conventional 3-sigma",
  "Statistically optimized",
  "Economically optimized",
  "Unconstrained economic optimum"
)

cost_policy_colors <- c(
  "Conventional 3-sigma" = color_blue,
  "Statistically optimized" = color_teal,
  "Economically optimized" = color_orange,
  "Unconstrained economic optimum" = "#94A3B8"
)


# 28. Visualize expected annual cost curves ------------------

plot_cost_curves <- ggplot(
  cost_results_overall %>%
    filter(is_primary_scenario),
  
  aes(
    x = sigma_multiplier,
    y = expected_annual_cost,
    color = reference_id
  )
) +
  geom_line(linewidth = 1) +
  
  geom_vline(
    xintercept = cost_standard_sigma,
    linetype = "dashed",
    color = "#94A3B8"
  ) +
  
  geom_point(
    data = cost_economic_policy %>%
      filter(is_primary_scenario),
    
    size = 3.5
  ) +
  
  scale_color_manual(
    values = cost_reference_colors
  ) +
  
  scale_y_continuous(
    labels = label_dollar()
  ) +
  
  labs(
    title = "RECON | Economic Threshold Sensitivity",
    
    subtitle =
      "Expected annual cost across monitoring thresholds",
    
    x = "Sigma multiplier",
    
    y = "Expected annual cost (USD)",
    
    caption = paste(
      "Source: Synthetic monitoring model and illustrative costs.",
      "Points: risk-constrained economic optima.",
      "Dashed line: conventional three-sigma threshold.",
      sep = "\n"
    )
  ) +
  
  theme_cost()


# 29. Visualize management cost components -------------------

plot_cost_breakdown <- ggplot(
  cost_management_breakdown %>%
    mutate(
      policy = factor(
        policy,
        levels = cost_policy_levels
      )
    ),
  
  aes(
    x = policy,
    y = annual_cost,
    fill = cost_component
  )
) +
  geom_col(width = 0.65) +
  
  coord_flip() +
  
  scale_fill_manual(
    values = c(
      "False-alert investigations" =
        "#94A3B8",
      
      "True-alert investigations" =
        color_blue,
      
      "Missed moderate deterioration" =
        color_orange,
      
      "Missed severe deterioration" =
        color_red
    )
  ) +
  
  scale_y_continuous(
    labels = label_dollar()
  ) +
  
  labs(
    title = "RECON | Annual Business Cost Breakdown",
    
    subtitle =
      "Primary scenario under calibration uncertainty",
    
    x = NULL,
    
    y = "Expected annual cost (USD)",
    
    caption = paste(
      "Source: Illustrative expected-cost model.",
      "Investigation costs apply to both true and false high alerts.",
      "Missed-event costs apply to undetected deterioration.",
      sep = "\n"
    )
  ) +
  
  theme_cost() +
  
  theme(
    legend.text = element_text(size = 9)
  )


# 30. Visualize economic threshold sensitivity heatmap -------

cost_heatmap_data <-
  cost_sensitivity_summary %>%
  filter(
    reference_id ==
      "Uncertainty-adjusted"
  ) %>%
  mutate(
    prevalence_label = factor(
      percent(
        deterioration_prevalence,
        accuracy = 1
      ),
      
      levels = percent(
        cost_prevalence_grid,
        accuracy = 1
      )
    ),
    
    investigation_label = paste0(
      "Investigation: ",
      dollar(investigation_cost)
    ),
    
    missed_cost_label = factor(
      dollar(moderate_missed_cost),
      
      levels = dollar(cost_moderate_grid)
    )
  )

plot_cost_heatmap <- ggplot(
  cost_heatmap_data,
  
  aes(
    x = prevalence_label,
    y = missed_cost_label,
    fill = optimal_sigma
  )
) +
  geom_tile(
    color = "white",
    linewidth = 1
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
    size = 4
  ) +
  
  facet_wrap(
    ~ investigation_label,
    ncol = 3
  ) +
  
  scale_fill_gradient(
    low = "#DBEAFE",
    high = "#60A5FA"
  ) +
  
  labs(
    title = "RECON | Economic Threshold Sensitivity",
    
    subtitle =
      "Optimal risk-constrained sigma across business assumptions",
    
    x = "Deterioration prevalence",
    
    y = "Missed moderate-event cost",
    
    caption = paste(
      "Source: 36 illustrative economic scenarios.",
      "Each cell minimizes expected annual cost.",
      "Maximum marginal false-positive probability: 0.5%.",
      sep = "\n"
    )
  ) +
  
  theme_cost() +
  
  theme(
    panel.grid = element_blank()
  )


# 31. Visualize expected annual savings ----------------------

plot_cost_savings <- ggplot(
  cost_heatmap_data,
  
  aes(
    x = deterioration_prevalence,
    y = annual_savings,
    color = factor(moderate_missed_cost)
  )
) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    color = "#94A3B8"
  ) +
  
  geom_line(linewidth = 0.9) +
  
  geom_point(size = 2.5) +
  
  facet_wrap(
    ~ investigation_label,
    ncol = 3
  ) +
  
  scale_color_manual(
    values = c(
      "500" = color_blue,
      "1000" = color_teal,
      "2500" = color_orange
    ),
    
    labels = dollar(cost_moderate_grid)
  ) +
  
  scale_x_continuous(
    breaks = cost_prevalence_grid,
    labels = label_percent()
  ) +
  
  scale_y_continuous(
    labels = label_dollar()
  ) +
  
  labs(
    title = "RECON | Economic Optimization Value",
    
    subtitle =
      "Expected annual savings relative to conventional monitoring",
    
    x = "Deterioration prevalence",
    
    y = "Expected annual savings (USD)",
    
    caption = paste(
      "Source: Illustrative cost sensitivity experiment.",
      "Legend: missed moderate-event cost.",
      "Negative savings indicate a more expensive constrained policy.",
      sep = "\n"
    )
  ) +
  
  theme_cost()


# 32. Visualize alert and missed-event trade-offs -------------

cost_workload_chart_data <-
  cost_management_summary %>%
  filter(
    reference_id ==
      "Uncertainty-adjusted"
  ) %>%
  select(
    policy,
    expected_annual_false_alerts,
    expected_annual_missed_events
  ) %>%
  pivot_longer(
    cols = starts_with("expected_"),
    
    names_to = "metric",
    
    values_to = "expected_events"
  ) %>%
  mutate(
    metric = recode(
      metric,
      
      expected_annual_false_alerts =
        "False alerts",
      
      expected_annual_missed_events =
        "Missed deterioration days"
    ),
    
    policy = factor(
      policy,
      levels = cost_policy_levels
    )
  )

plot_cost_workload <- ggplot(
  cost_workload_chart_data,
  
  aes(
    x = policy,
    y = expected_events,
    fill = policy
  )
) +
  geom_col(width = 0.65) +
  
  geom_text(
    aes(
      label = number(
        expected_events,
        accuracy = 0.01
      )
    ),
    
    hjust = -0.15,
    size = 3.5,
    color = color_navy
  ) +
  
  coord_flip() +
  
  facet_wrap(
    ~ metric,
    scales = "free_x"
  ) +
  
  scale_fill_manual(
    values = cost_policy_colors,
    guide = "none"
  ) +
  
  scale_y_continuous(
    expand = expansion(
      mult = c(0, 0.25)
    )
  ) +
  
  labs(
    title = "RECON | Operational Decision Trade-Off",
    
    subtitle =
      "Expected false alerts and missed deterioration over 365 days",
    
    x = NULL,
    
    y = "Expected annual events",
    
    caption = paste(
      "Source: Primary illustrative economic scenario.",
      "Expected event counts may be fractional.",
      "Panels use separate horizontal scales.",
      sep = "\n"
    )
  ) +
  
  theme_cost()


# 33. Visualize robust policy selection ----------------------

plot_cost_robustness <- ggplot(
  cost_policy_robustness,
  
  aes(
    x = sigma_multiplier
  )
) +
  geom_line(
    aes(
      y = maximum_annual_regret,
      color = "Maximum regret"
    ),
    
    linewidth = 1
  ) +
  
  geom_line(
    aes(
      y = average_annual_regret,
      color = "Average regret"
    ),
    
    linewidth = 0.9
  ) +
  
  geom_vline(
    xintercept =
      cost_robust_policy$sigma_multiplier,
    
    linetype = "dashed",
    color = color_orange
  ) +
  
  geom_point(
    data = cost_robust_policy,
    
    aes(y = maximum_annual_regret),
    
    size = 3.5,
    color = color_orange
  ) +
  
  scale_color_manual(
    values = c(
      "Maximum regret" = color_blue,
      "Average regret" = color_teal
    )
  ) +
  
  scale_y_continuous(
    labels = label_dollar()
  ) +
  
  labs(
    title = "RECON | Robust Economic Policy",
    
    subtitle =
      "Minimax regret across alternative business assumptions",
    
    x = "Risk-constrained sigma multiplier",
    
    y = "Annual cost regret (USD)",
    
    caption = paste(
      "Source: 36 illustrative economic scenarios.",
      "Regret is additional cost relative to each scenario-specific optimum.",
      "Orange line identifies the minimax-regret configuration.",
      sep = "\n"
    )
  ) +
  
  theme_cost()


# 34. Create combined economic overview ---------------------

cost_overview <- (
  (
    plot_cost_curves +
      labs(
        title = "Economic Threshold Sensitivity",
        subtitle = "Expected annual cost",
        caption = NULL
      )
  ) +
    
    (
      plot_cost_breakdown +
        labs(
          title = "Business Cost Breakdown",
          subtitle = "Primary economic scenario",
          caption = NULL
        )
    )
) / (
  (
    plot_cost_heatmap +
      labs(
        title = "Optimal Economic Thresholds",
        subtitle = "Sensitivity to business assumptions",
        caption = NULL
      )
  ) +
    
    (
      plot_cost_robustness +
        labs(
          title = "Robust Policy Selection",
          subtitle = "Minimax-regret analysis",
          caption = NULL
        )
    )
) +
  plot_annotation(
    title = "RECON | Economic Decision Support",
    
    subtitle = paste(
      "36 economic scenarios |",
      "3 monitoring models |",
      "61 sigma thresholds"
    ),
    
    caption = paste(
      "Source: Validated synthetic payment reconciliation model.",
      "All monetary inputs are illustrative assumptions, not observed company costs.",
      "Economic results represent expected costs, not guaranteed realized savings.",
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
      
      plot.margin = margin(
        20, 25, 20, 25
      )
    )
  )


# 35. Test economic calculation functions -------------------

cost_test_no_alert <- calculate_business_cost(
  false_positive_rate = 0,
  moderate_detection_rate = 0,
  severe_detection_rate = 0,
  deterioration_prevalence = 0.10,
  investigation_cost = 100,
  moderate_missed_cost = 1000,
  severe_missed_cost = 3000
)

cost_test_always_alert <- calculate_business_cost(
  false_positive_rate = 1,
  moderate_detection_rate = 1,
  severe_detection_rate = 1,
  deterioration_prevalence = 0.10,
  investigation_cost = 100,
  moderate_missed_cost = 1000,
  severe_missed_cost = 3000
)

cost_test_perfect <- calculate_business_cost(
  false_positive_rate = 0,
  moderate_detection_rate = 1,
  severe_detection_rate = 1,
  deterioration_prevalence = 0.10,
  investigation_cost = 100,
  moderate_missed_cost = 1000,
  severe_missed_cost = 3000
)

cost_test_stable <- calculate_business_cost(
  false_positive_rate = 0.01,
  moderate_detection_rate = 0.80,
  severe_detection_rate = 0.90,
  deterioration_prevalence = 0,
  investigation_cost = 100,
  moderate_missed_cost = 1000,
  severe_missed_cost = 3000
)

cost_test_zero_cost <- calculate_business_cost(
  false_positive_rate = 0.01,
  moderate_detection_rate = 0.80,
  severe_detection_rate = 0.90,
  deterioration_prevalence = 0.10,
  investigation_cost = 0,
  moderate_missed_cost = 0,
  severe_missed_cost = 0
)

cost_test_candidates <- tibble(
  sigma_multiplier = c(2, 3, 4),
  
  expected_annual_cost =
    c(1000, 1200, 1500),
  
  weighted_detection_rate =
    c(0.90, 0.80, 0.60),
  
  minimum_detection_rate =
    c(0.70, 0.60, 0.40),
  
  average_false_positive_rate =
    c(0.015, 0.003, 0.0005),
  
  maximum_false_positive_rate =
    c(0.020, 0.004, 0.001),
  
  expected_annual_alerts =
    c(30, 20, 10),
  
  expected_annual_false_alerts =
    c(5, 2, 0.5),
  
  expected_annual_missed_events =
    c(2, 4, 8)
)

cost_test_constrained <-
  select_minimum_cost(
    cost_test_candidates,
    constrained = TRUE,
    false_positive_limit = 0.005
  )

cost_test_unconstrained <-
  select_minimum_cost(
    cost_test_candidates,
    constrained = FALSE
  )

cost_test_infeasible <-
  select_minimum_cost(
    cost_test_candidates,
    constrained = TRUE,
    false_positive_limit = 0
  )

cost_function_tests <- tibble(
  check_id = 1:12,
  
  check_name = c(
    "No-alert expected cost is correct",
    "Always-alert expected cost is correct",
    "Perfect detection cost is correct",
    "Stable-process investigation cost is correct",
    "Zero cost assumptions produce zero cost",
    "No-alert policy has zero investigations",
    "Perfect detection has zero missed events",
    "Annual cost equals daily cost times horizon",
    "Constrained optimizer selects correct sigma",
    "Unconstrained optimizer selects correct sigma",
    "Infeasible optimization handled correctly",
    "Invalid probability input rejected"
  ),
  
  passed = c(
    near(
      cost_test_no_alert$expected_daily_cost,
      150
    ),
    
    near(
      cost_test_always_alert$expected_daily_cost,
      100
    ),
    
    near(
      cost_test_perfect$expected_daily_cost,
      10
    ),
    
    near(
      cost_test_stable$expected_daily_cost,
      1
    ),
    
    near(
      cost_test_zero_cost$expected_daily_cost,
      0
    ),
    
    near(
      cost_test_no_alert$expected_annual_alerts,
      0
    ),
    
    near(
      cost_test_perfect$expected_annual_missed_events,
      0
    ),
    
    near(
      cost_test_no_alert$expected_annual_cost,
      
      cost_test_no_alert$expected_daily_cost *
        cost_monitoring_horizon
    ),
    
    near(
      cost_test_constrained$optimal_sigma,
      3
    ),
    
    near(
      cost_test_unconstrained$optimal_sigma,
      2
    ),
    
    cost_test_infeasible$optimization_status ==
      "Infeasible",
    
    inherits(
      try(
        calculate_business_cost(
          false_positive_rate = 1.01,
          moderate_detection_rate = 0.80,
          severe_detection_rate = 0.90,
          deterioration_prevalence = 0.10,
          investigation_cost = 100,
          moderate_missed_cost = 1000,
          severe_missed_cost = 3000
        ),
        
        silent = TRUE
      ),
      
      "try-error"
    )
  )
) %>%
  mutate(
    passed = coalesce(passed, FALSE),
    
    status = if_else(
      passed,
      "PASS",
      "FAIL"
    )
  )

stopifnot(
  all(cost_function_tests$passed)
)


# 36. Independently verify economic optima -------------------

cost_independent_validation <-
  cost_optimal_configurations %>%
  select(
    economic_scenario_id,
    reference_id,
    policy_type,
    optimal_sigma,
    expected_annual_cost,
    optimization_status
  ) %>%
  pmap_dfr(
    function(
    economic_scenario_id,
    reference_id,
    policy_type,
    optimal_sigma,
    expected_annual_cost,
    optimization_status
    ) {
      
      candidates <- cost_results_overall %>%
        filter(
          .data$economic_scenario_id ==
            .env$economic_scenario_id,
          
          .data$reference_id ==
            .env$reference_id
        )
      
      if (policy_type == "Risk-constrained") {
        
        candidates <- candidates %>%
          filter(
            satisfies_false_positive_constraint
          )
      }
      
      if (nrow(candidates) == 0L) {
        
        passed <-
          is.na(optimal_sigma) &&
          optimization_status == "Infeasible"
        
      } else {
        
        selected <- candidates %>%
          filter(
            sigma_multiplier == optimal_sigma
          )
        
        passed <-
          nrow(selected) == 1L &&
          
          abs(
            expected_annual_cost -
              min(candidates$expected_annual_cost)
          ) < cost_tolerance &&
          
          abs(
            selected$expected_annual_cost -
              expected_annual_cost
          ) < cost_tolerance
      }
      
      tibble(
        economic_scenario_id =
          economic_scenario_id,
        
        reference_id = reference_id,
        
        policy_type = policy_type,
        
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
  nrow(cost_independent_validation) == 216L,
  all(cost_independent_validation$passed)
)


# 37. Full analytical validation -----------------------------

cost_validation <- tibble(
  check_id = 1:20,
  
  check_name = c(
    "Correct economic scenario count",
    "Unique economic scenario identifiers",
    "Scenario probabilities sum to one",
    "Correct volume-level evaluation count",
    "Correct overall evaluation count",
    "Unique economic monitoring configurations",
    "Expected costs are finite and nonnegative",
    "Alert probabilities are bounded",
    "Missed-event probabilities are bounded",
    "Investigation costs reconcile",
    "Missed-event costs reconcile",
    "Total expected costs reconcile",
    "Annual costs reconcile with monitoring horizon",
    "Correct economic optimization count",
    "All economic optima independently verified",
    "Constrained policies satisfy false-positive limits",
    "Unconstrained optimum cannot exceed constrained optimum",
    "Economic optimum cannot exceed feasible statistical policy",
    "Economic regret is nonnegative",
    "Exactly one primary operational recommendation"
  ),
  
  passed = c(
    nrow(cost_scenario_design) == 36L,
    
    anyDuplicated(
      cost_scenario_design$economic_scenario_id
    ) == 0L,
    
    all(
      abs(
        cost_scenario_design$stable_probability +
          
          cost_scenario_design$moderate_probability +
          
          cost_scenario_design$severe_probability -
          
          1
      ) < cost_tolerance
    ),
    
    nrow(cost_results_by_volume) == 13176L,
    
    nrow(cost_results_overall) == 6588L,
    
    anyDuplicated(
      cost_results_overall[
        c(
          "economic_scenario_id",
          "reference_id",
          "sigma_multiplier"
        )
      ]
    ) == 0L,
    
    all(
      is.finite(
        cost_results_overall$expected_annual_cost
      ) &
        
        cost_results_overall$expected_annual_cost >= 0
    ),
    
    all(
      between(
        cost_results_overall$total_alert_probability,
        0, 1
      )
    ),
    
    all(
      between(
        cost_results_overall$missed_event_probability,
        0, 1
      )
    ),
    
    all(
      abs(
        cost_results_overall$daily_false_alert_cost +
          
          cost_results_overall$daily_true_alert_cost -
          
          cost_results_overall$daily_investigation_cost
      ) < cost_tolerance
    ),
    
    all(
      abs(
        cost_results_overall$daily_missed_moderate_cost +
          
          cost_results_overall$daily_missed_severe_cost -
          
          cost_results_overall$daily_missed_event_cost
      ) < cost_tolerance
    ),
    
    all(
      abs(
        cost_results_overall$daily_investigation_cost +
          
          cost_results_overall$daily_missed_event_cost -
          
          cost_results_overall$expected_daily_cost
      ) < cost_tolerance
    ),
    
    all(
      abs(
        cost_results_overall$expected_daily_cost *
          cost_monitoring_horizon -
          
          cost_results_overall$expected_annual_cost
      ) < cost_tolerance
    ),
    
    nrow(cost_optimal_configurations) == 216L,
    
    all(cost_independent_validation$passed),
    
    all(
      cost_constrained_optima %>%
        filter(
          optimization_status ==
            "Optimal within grid"
        ) %>%
        pull(maximum_false_positive_rate) <=
        cost_false_positive_limit
    ),
    
    all(
      cost_constraint_tradeoff$annual_constraint_cost >=
        -cost_tolerance,
      
      na.rm = TRUE
    ),
    
    {
      comparison <- cost_economic_policy %>%
        select(
          economic_scenario_id,
          reference_id,
          
          economic_cost =
            expected_annual_cost
        ) %>%
        inner_join(
          cost_statistical_policy %>%
            select(
              economic_scenario_id,
              reference_id,
              
              statistical_cost =
                expected_annual_cost
            ),
          
          by = c(
            "economic_scenario_id",
            "reference_id"
          )
        )
      
      nrow(comparison) == 108L &&
        
        all(
          comparison$economic_cost <=
            comparison$statistical_cost +
            cost_tolerance
        )
    },
    
    all(
      cost_policy_robustness$maximum_annual_regret >=
        -cost_tolerance
    ),
    
    nrow(cost_recommended_policy) == 1L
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
  cost_validation,
  n = Inf,
  width = Inf
)

stopifnot(
  all(cost_validation$passed)
)


# 38. Create output directories -----------------------------

walk(
  c(
    cost_table_directory,
    cost_data_directory,
    cost_figure_directory
  ),
  
  function(directory) {
    
    dir.create(
      directory,
      recursive = TRUE,
      showWarnings = FALSE
    )
  }
)


# 39. Export economic visualizations ------------------------

cost_figure_exports <- list(
  "33_economic_threshold_sensitivity" =
    plot_cost_curves,
  
  "34_business_cost_breakdown" =
    plot_cost_breakdown,
  
  "35_economic_threshold_heatmap" =
    plot_cost_heatmap,
  
  "36_economic_optimization_value" =
    plot_cost_savings,
  
  "37_operational_decision_tradeoff" =
    plot_cost_workload,
  
  "38_robust_economic_policy" =
    plot_cost_robustness,
  
  "39_economic_decision_overview" =
    cost_overview
)

iwalk(
  cost_figure_exports,
  
  function(plot_object, file_name) {
    
    figure_width <- case_when(
      file_name ==
        "39_economic_decision_overview" ~ 22,
      
      file_name ==
        "35_economic_threshold_heatmap" ~ 16,
      
      TRUE ~ 14
    )
    
    figure_height <- if (
      file_name ==
      "39_economic_decision_overview"
    ) 15 else 8
    
    ggsave(
      filename = file.path(
        cost_figure_directory,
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
        cost_figure_directory,
        paste0(file_name, ".pdf")
      ),
      
      plot = plot_object,
      width = figure_width,
      height = figure_height,
      bg = "white"
    )
  }
)


# 40. Export economic analytical tables ---------------------

cost_table_exports <- list(
  cost_assumptions =
    cost_assumptions,
  
  cost_scenario_design =
    cost_scenario_design,
  
  cost_monitoring_inputs =
    cost_monitoring_inputs,
  
  cost_results_by_volume =
    cost_results_by_volume,
  
  cost_results_overall =
    cost_results_overall,
  
  cost_unconstrained_optima =
    cost_unconstrained_optima,
  
  cost_constrained_optima =
    cost_constrained_optima,
  
  cost_optimal_configurations =
    cost_optimal_configurations,
  
  cost_policy_comparison =
    cost_policy_comparison,
  
  cost_constraint_tradeoff =
    cost_constraint_tradeoff,
  
  cost_benchmark_comparison =
    cost_benchmark_comparison,
  
  cost_value_of_monitoring =
    cost_value_of_monitoring,
  
  cost_management_summary =
    cost_management_summary,
  
  cost_recommended_policy =
    cost_recommended_policy,
  
  cost_management_breakdown =
    cost_management_breakdown,
  
  cost_sensitivity_summary =
    cost_sensitivity_summary,
  
  cost_policy_robustness =
    cost_policy_robustness,
  
  cost_robust_policy =
    cost_robust_policy,
  
  cost_source_integrity =
    cost_source_integrity,
  
  cost_function_tests =
    cost_function_tests,
  
  cost_independent_validation =
    cost_independent_validation,
  
  cost_validation =
    cost_validation
)

iwalk(
  cost_table_exports,
  
  function(dataset, dataset_name) {
    
    write_csv(
      dataset,
      
      file.path(
        cost_table_directory,
        paste0(dataset_name, ".csv")
      ),
      
      na = ""
    )
  }
)


# 41. Preserve complete economic datasets -------------------

cost_rds_exports <- list(
  "cost_results_by_volume.rds" =
    cost_results_by_volume,
  
  "cost_results_overall.rds" =
    cost_results_overall
)

iwalk(
  cost_rds_exports,
  
  function(dataset, file_name) {
    
    saveRDS(
      dataset,
      
      file.path(
        cost_data_directory,
        file_name
      ),
      
      compress = "gzip"
    )
  }
)


# 42. Validate RDS round-trip consistency --------------------

cost_rds_validation <- imap_dfr(
  cost_rds_exports,
  
  function(dataset, file_name) {
    
    file_path <- file.path(
      cost_data_directory,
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
  all(cost_rds_validation$passed)
)

write_csv(
  cost_rds_validation,
  
  file.path(
    cost_table_directory,
    "cost_rds_validation.csv"
  )
)


# 43. Consolidate economic quality assurance ----------------

cost_quality_summary <- tibble(
  test_category = c(
    "Source file integrity",
    "Economic function testing",
    "Independent economic optimum validation",
    "Economic analytical validation",
    "RDS round-trip validation"
  ),
  
  total_checks = c(
    nrow(cost_source_integrity),
    nrow(cost_function_tests),
    nrow(cost_independent_validation),
    nrow(cost_validation),
    nrow(cost_rds_validation)
  ),
  
  passed_checks = c(
    sum(cost_source_integrity$passed),
    sum(cost_function_tests$passed),
    sum(cost_independent_validation$passed),
    sum(cost_validation$passed),
    sum(cost_rds_validation$passed)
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
  all(cost_quality_summary$status == "PASS")
)

write_csv(
  cost_quality_summary,
  
  file.path(
    cost_table_directory,
    "cost_quality_summary.csv"
  )
)


# 44. Verify complete export manifest -----------------------

cost_figure_paths <- unlist(
  lapply(
    names(cost_figure_exports),
    
    function(file_name) {
      
      file.path(
        cost_figure_directory,
        
        paste0(
          file_name,
          c(".png", ".pdf")
        )
      )
    }
  )
)

cost_expected_exports <- c(
  cost_figure_paths,
  
  file.path(
    cost_table_directory,
    
    paste0(
      names(cost_table_exports),
      ".csv"
    )
  ),
  
  file.path(
    cost_data_directory,
    names(cost_rds_exports)
  ),
  
  file.path(
    cost_table_directory,
    
    c(
      "cost_rds_validation.csv",
      "cost_quality_summary.csv"
    )
  )
)

cost_export_manifest <- tibble(
  file_path = cost_expected_exports,
  
  exists = file.exists(
    cost_expected_exports
  ),
  
  size_bytes = file.info(
    cost_expected_exports
  )$size,
  
  md5_checksum = unname(
    tools::md5sum(
      cost_expected_exports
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
  all(cost_export_manifest$exported)
)

write_csv(
  cost_export_manifest,
  
  file.path(
    cost_table_directory,
    "cost_export_manifest.csv"
  )
)


# 45. Display management results ----------------------------

print(
  cost_primary_scenario,
  width = Inf
)

print(
  cost_management_summary,
  n = Inf,
  width = Inf
)

print(
  cost_recommended_policy,
  width = Inf
)

print(
  cost_robust_policy,
  width = Inf
)

print(
  cost_quality_summary,
  n = Inf,
  width = Inf
)


# 46. Final execution summary -------------------------------

message(
  "\n",
  
  "====================================================\n",
  
  "RECON | ECONOMIC DECISION SUPPORT\n",
  
  "====================================================\n",
  
  "Economic scenarios: ",
  nrow(cost_scenario_design), "\n",
  
  "Monitoring models: ",
  length(cost_reference_ids), "\n",
  
  "Sigma thresholds: ",
  length(cost_sigma_grid), "\n",
  
  "Monitoring horizon: ",
  cost_monitoring_horizon, " days\n",
  
  "Volume-level economic evaluations: ",
  comma(nrow(cost_results_by_volume)), "\n",
  
  "Overall economic evaluations: ",
  comma(nrow(cost_results_overall)), "\n",
  
  "Unconstrained economic optima: ",
  nrow(cost_unconstrained_optima), "\n",
  
  "Risk-constrained economic optima: ",
  nrow(cost_constrained_optima), "\n",
  
  "Total economic optimization results: ",
  nrow(cost_optimal_configurations), "\n",
  
  "Policy comparison results: ",
  nrow(cost_policy_comparison), "\n",
  
  "Primary deterioration prevalence: ",
  percent(cost_primary_prevalence), "\n",
  
  "Primary investigation cost: ",
  dollar(cost_primary_investigation), "\n",
  
  "Primary moderate missed-event cost: ",
  dollar(cost_primary_moderate), "\n",
  
  "Primary severe missed-event cost: ",
  dollar(
    cost_primary_moderate *
      cost_severe_multiplier
  ), "\n",
  
  "False-positive constraint: ",
  percent(
    cost_false_positive_limit,
    accuracy = 0.01
  ), "\n",
  
  "Recommended economic sigma: ",
  cost_recommended_policy$sigma_multiplier, "\n",
  
  "Recommended expected annual cost: ",
  dollar(
    cost_recommended_policy$expected_annual_cost
  ), "\n",
  
  "Expected annual savings vs 3-sigma: ",
  dollar(
    cost_recommended_policy$
      annual_savings_vs_standard
  ), "\n",
  
  "Relative expected savings: ",
  percent(
    cost_recommended_policy$
      relative_savings_vs_standard,
    accuracy = 0.01
  ), "\n",
  
  "Expected annual false alerts: ",
  number(
    cost_recommended_policy$
      expected_annual_false_alerts,
    accuracy = 0.01
  ), "\n",
  
  "Expected annual missed events: ",
  number(
    cost_recommended_policy$
      expected_annual_missed_events,
    accuracy = 0.01
  ), "\n",
  
  "Robust minimax-regret sigma: ",
  cost_robust_policy$sigma_multiplier, "\n",
  
  "Maximum annual regret: ",
  dollar(
    cost_robust_policy$maximum_annual_regret
  ), "\n",
  
  "Source integrity checks: ",
  sum(cost_source_integrity$passed),
  "/", nrow(cost_source_integrity), "\n",
  
  "Economic function tests: ",
  sum(cost_function_tests$passed),
  "/", nrow(cost_function_tests), "\n",
  
  "Independent optimum checks: ",
  sum(cost_independent_validation$passed),
  "/", nrow(cost_independent_validation), "\n",
  
  "Analytical validation: ",
  sum(cost_validation$passed),
  "/", nrow(cost_validation), "\n",
  
  "RDS round-trip validation: ",
  sum(cost_rds_validation$passed),
  "/", nrow(cost_rds_validation), "\n",
  
  "Total quality checks: ",
  sum(cost_quality_summary$passed_checks),
  "/", sum(cost_quality_summary$total_checks), "\n",
  
  "Visualization exports: ",
  sum(file.exists(cost_figure_paths)),
  "/", length(cost_figure_paths), "\n",
  
  "Primary exports: ",
  sum(cost_export_manifest$exported),
  "/", nrow(cost_export_manifest), "\n",
  
  "Overall status: SUCCESS\n",
  
  "====================================================\n",
  
  "Task 7.6 completed successfully.\n",
  
  "Ready for professional performance visualizations.\n",
  
  "===================================================="
)

print(cost_overview)

if (interactive()) {
  
  View(cost_management_summary)
  
  View(cost_recommended_policy)
  
  View(cost_constraint_tradeoff)
  
  View(cost_robust_policy)
  
  View(cost_quality_summary)
}
