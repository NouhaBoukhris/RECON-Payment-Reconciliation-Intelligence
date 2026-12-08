
# ============================================================
# PROJECT: Payment Reconciliation Monitoring Using SPC
# SCRIPT: 17_final_analytical_exports.R
# PURPOSE: Consolidate validated analytical results and prepare
#          the final Power BI analytical data package
# DATA SOURCE: Synthetic reconciliation case study and
#              validated Monte Carlo experiments
# ============================================================


# 1. Load required libraries ---------------------------------

library(tidyverse)
library(scales)


# 2. Define final export settings ----------------------------

final_tolerance <- 1e-8

final_powerbi_directory <- "powerbi/data/final"

final_table_directory <- "outputs/tables/final"

final_data_directory <- "data/processed/final"

final_documentation_directory <- "documentation/final"

final_directories <- c(
  final_powerbi_directory,
  final_table_directory,
  final_data_directory,
  final_documentation_directory
)

walk(
  final_directories,
  ~ dir.create(
    .x,
    recursive = TRUE,
    showWarnings = FALSE
  )
)


# 3. Discover previously exported analytical tables ----------

final_source_inventory <- list.files(
  path = c(
    "outputs/tables",
    "data/processed"
  ),
  pattern = "\\.csv$",
  recursive = TRUE,
  full.names = TRUE
)

# Exclude outputs created by this script

final_source_inventory <- final_source_inventory[
  !grepl(
    "/final/",
    final_source_inventory,
    fixed = TRUE
  )
]

stopifnot(
  length(final_source_inventory) > 0L
)


# 4. Define analytical source resolution function ------------

resolve_final_source <- function(file_name) {
  
  matches <- final_source_inventory[
    basename(final_source_inventory) == file_name
  ]
  
  if (length(matches) == 0L) {
    
    stop(
      paste(
        "Required analytical source not found:",
        file_name
      )
    )
  }
  
  if (length(matches) > 1L) {
    
    checksums <- unname(
      tools::md5sum(matches)
    )
    
    if (
      anyNA(checksums) ||
      length(unique(checksums)) != 1L
    ) {
      
      stop(
        paste(
          "Conflicting source files:",
          file_name,
          paste(matches, collapse = " | ")
        )
      )
    }
  }
  
  sort(matches)[1]
}


# 5. Register final analytical datasets ----------------------

final_dataset_registry <- tribble(
  
  ~table_name,
  ~source_file,
  ~analytical_area,
  ~table_grain,
  
  "executive_kpis",
  "viz_executive_kpis.csv",
  "Executive overview",
  "One row per executive KPI",
  
  "executive_findings",
  "viz_executive_findings.csv",
  "Executive overview",
  "One row per executive finding",
  
  "daily_monitoring",
  "viz_case_study.csv",
  "Operational monitoring",
  "One row per case-study observation day",
  
  "action_days",
  "viz_action_days.csv",
  "Operational monitoring",
  "One row per monitoring day requiring action",
  
  "overall_kpis",
  "overall_kpis.csv",
  "Operational monitoring",
  "One row for the complete case study",
  
  "phase_kpis",
  "phase_kpis.csv",
  "Operational monitoring",
  "One row per observation phase",
  
  "management_kpis",
  "management_kpis.csv",
  "Operational monitoring",
  "One row for monitoring-period management KPIs",
  
  "scenario_design",
  "scenario_design.csv",
  "Monte Carlo experiment",
  "One row per experimental scenario",
  
  "reference_design",
  "reference_design.csv",
  "Monte Carlo experiment",
  "One row per reference method",
  
  "experiment_summary",
  "experiment_summary.csv",
  "Monte Carlo experiment",
  "One row for the experimental design",
  
  "performance_by_scenario",
  "performance_by_scenario.csv",
  "Statistical performance",
  "One row per scenario and reference method",
  
  "performance_by_volume",
  "performance_by_volume.csv",
  "Statistical performance",
  "One row per transaction volume and reference method",
  
  "performance_overall",
  "performance_overall.csv",
  "Statistical performance",
  "One row per reference method",
  
  "performance_reference_comparison",
  "performance_reference_comparison.csv",
  "Statistical performance",
  "One row per classification metric",
  
  "scenario_uncertainty",
  "scenario_uncertainty.csv",
  "Uncertainty analysis",
  "One row per scenario and reference method",
  
  "pooled_uncertainty",
  "pooled_uncertainty.csv",
  "Uncertainty analysis",
  "One row per pooled metric and reference method",
  
  "paired_scenario_uncertainty",
  "paired_scenario_uncertainty.csv",
  "Uncertainty analysis",
  "One row per paired scenario comparison",
  
  "paired_pooled_uncertainty",
  "paired_pooled_uncertainty.csv",
  "Uncertainty analysis",
  "One row per pooled paired metric",
  
  "volume_requirements",
  "volume_requirements.csv",
  "Volume sensitivity",
  "One row per evaluated detection target configuration",
  
  "volume_requirement_comparison",
  "volume_requirement_comparison.csv",
  "Volume sensitivity",
  "One row per process condition and detection target",
  
  "baseline_performance_summary",
  "baseline_performance_summary.csv",
  "Baseline sensitivity",
  "One row per calibration and monitoring configuration",
  
  "baseline_target_reliability",
  "baseline_target_reliability.csv",
  "Baseline sensitivity",
  "One row per calibration and detection target configuration",
  
  "baseline_management_summary",
  "baseline_management_summary.csv",
  "Baseline sensitivity",
  "One row per baseline calibration period",
  
  "threshold_performance",
  "threshold_performance_overall.csv",
  "Threshold optimization",
  "One row per monitoring model and sigma threshold",
  
  "threshold_optimal_configurations",
  "threshold_optimal_configurations.csv",
  "Threshold optimization",
  "One row per monitoring model and false-positive constraint",
  
  "threshold_management_summary",
  "threshold_management_summary.csv",
  "Threshold optimization",
  "One row per monitoring model at the management constraint",
  
  "threshold_policy_comparison",
  "threshold_policy_comparison.csv",
  "Threshold optimization",
  "One row per monitoring model and risk constraint",
  
  "optimized_scenario_comparison",
  "viz_scenario_comparison.csv",
  "Threshold optimization",
  "One row per scenario and selected monitoring policy",
  
  "cost_management_summary",
  "cost_management_summary.csv",
  "Economic decision support",
  "One row per monitoring model and economic policy",
  
  "cost_recommended_policy",
  "cost_recommended_policy.csv",
  "Economic decision support",
  "One row for the recommended economic policy",
  
  "cost_constraint_tradeoff",
  "cost_constraint_tradeoff.csv",
  "Economic decision support",
  "One row per evaluated economic constraint configuration",
  
  "cost_robust_policy",
  "cost_robust_policy.csv",
  "Economic decision support",
  "One row for the minimax-regret policy",
  
  "economic_policy_comparison",
  "viz_economic_comparison.csv",
  "Economic decision support",
  "One row per selected economic policy",
  
  "economic_robustness",
  "viz_robustness_scenarios.csv",
  "Economic decision support",
  "One row per illustrative economic scenario",
  
  "figure_catalog",
  "viz_figure_catalog.csv",
  "Portfolio documentation",
  "One row per executive visualization"
)

stopifnot(
  anyDuplicated(
    final_dataset_registry$table_name
  ) == 0L
)


# 6. Resolve and verify source files -------------------------

final_dataset_registry <- final_dataset_registry %>%
  mutate(
    
    source_path = map_chr(
      source_file,
      resolve_final_source
    ),
    
    source_exists = file.exists(
      source_path
    ),
    
    source_size_bytes = file.info(
      source_path
    )$size,
    
    source_md5 = unname(
      tools::md5sum(source_path)
    )
  )

stopifnot(
  all(final_dataset_registry$source_exists),
  
  all(
    final_dataset_registry$source_size_bytes > 0
  ),
  
  !anyNA(
    final_dataset_registry$source_md5
  )
)


# 7. Load analytical tables ----------------------------------

final_datasets <- map(
  
  final_dataset_registry$source_path,
  
  function(path) {
    
    read_csv(
      path,
      show_col_types = FALSE,
      guess_max = Inf
    )
  }
)

names(final_datasets) <-
  final_dataset_registry$table_name

stopifnot(
  all(
    map_int(final_datasets, nrow) > 0L
  ),
  
  all(
    map_int(final_datasets, ncol) > 0L
  ),
  
  all(
    map_lgl(
      final_datasets,
      ~ nrow(problems(.x)) == 0L
    )
  )
)


# 8. Define reusable validation helpers ----------------------

final_check <- function(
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


final_equal <- function(x, y) {
  
  isTRUE(
    
    all.equal(
      x,
      y,
      tolerance = final_tolerance,
      check.attributes = FALSE
    )
  )
}


final_get_kpi <- function(metric_id_value) {
  
  result <- final_datasets$executive_kpis %>%
    filter(
      metric_id == metric_id_value
    ) %>%
    pull(value)
  
  stopifnot(
    length(result) == 1L,
    is.finite(result)
  )
  
  result
}


# 9. Extract core analytical datasets ------------------------

final_daily <-
  final_datasets$daily_monitoring

final_actions <-
  final_datasets$action_days

final_scenarios <-
  final_datasets$scenario_design

final_performance <-
  final_datasets$performance_overall

final_threshold <-
  final_datasets$threshold_management_summary %>%
  filter(
    reference_id == "Uncertainty-adjusted"
  )

final_economic_policy <-
  final_datasets$cost_recommended_policy

final_robust_policy <-
  final_datasets$cost_robust_policy

final_standard_policy <-
  final_datasets$cost_management_summary %>%
  filter(
    reference_id == "Uncertainty-adjusted",
    policy == "Conventional 3-sigma"
  )

stopifnot(
  nrow(final_threshold) == 1L,
  nrow(final_economic_policy) == 1L,
  nrow(final_robust_policy) == 1L,
  nrow(final_standard_policy) == 1L
)


# 10. Validate cross-stage analytical consistency ------------

final_analytical_validation <- bind_rows(
  
  final_check(
    "Correct number of case-study days",
    
    nrow(final_daily) == 50L
  ),
  
  final_check(
    "Unique observation day identifiers",
    
    anyDuplicated(final_daily$day_id) == 0L
  ),
  
  final_check(
    "Correct number of eligible payments",
    
    sum(final_daily$transfers_due) == 26500L
  ),
  
  final_check(
    "Correct unmatched payment total",
    
    sum(final_daily$unmatched_count) == 881L
  ),
  
  final_check(
    "Matched and unmatched counts reconcile",
    
    all(
      final_daily$matched_count +
        final_daily$unmatched_count ==
        final_daily$transfers_due
    )
  ),
  
  final_check(
    "Daily unmatched rates reconcile",
    
    final_equal(
      final_daily$unmatched_rate,
      
      final_daily$unmatched_count /
        final_daily$transfers_due
    )
  ),
  
  final_check(
    "Correct baseline period",
    
    sum(
      final_daily$phase == "Baseline"
    ) == 30L
  ),
  
  final_check(
    "Correct monitoring period",
    
    sum(
      final_daily$phase == "Monitoring"
    ) == 20L
  ),
  
  final_check(
    "Correct estimated baseline rate",
    
    final_equal(
      final_get_kpi("baseline_rate"),
      496 / 15000
    )
  ),
  
  final_check(
    "Correct number of action days",
    
    nrow(final_actions) == 2L
  ),
  
  final_check(
    "Correct action day identifiers",
    
    setequal(
      final_actions$day_id,
      c(36L, 43L)
    )
  ),
  
  final_check(
    "Correct experimental scenario count",
    
    nrow(final_scenarios) == 6L
  ),
  
  final_check(
    "Correct total simulated observations",
    
    sum(final_scenarios$replications) == 300000L
  ),
  
  final_check(
    "Correct represented payment volume",
    
    sum(
      as.double(final_scenarios$replications) *
        final_scenarios$transfers_due
    ) == 375000000
  ),
  
  final_check(
    "Correct number of reference methods",
    
    nrow(final_datasets$reference_design) == 2L
  ),
  
  final_check(
    "Correct monitoring evaluation count",
    
    sum(final_performance$observations) == 600000L
  ),
  
  final_check(
    "Confusion matrix counts reconcile",
    
    all(
      
      final_performance$true_positives +
        
        final_performance$false_positives +
        
        final_performance$true_negatives +
        
        final_performance$false_negatives ==
        
        final_performance$observations
    )
  ),
  
  final_check(
    "Correct scenario-level performance rows",
    
    nrow(
      final_datasets$performance_by_scenario
    ) == 12L
  ),
  
  final_check(
    "Correct volume-level performance rows",
    
    nrow(
      final_datasets$performance_by_volume
    ) == 4L
  ),
  
  final_check(
    "Complete scenario uncertainty results",
    
    nrow(
      final_datasets$scenario_uncertainty
    ) == 12L
  ),
  
  final_check(
    "Complete threshold evaluation results",
    
    nrow(
      final_datasets$threshold_performance
    ) == 183L
  ),
  
  final_check(
    "Complete threshold optimization configurations",
    
    nrow(
      final_datasets$threshold_optimal_configurations
    ) == 12L
  ),
  
  final_check(
    "Complete baseline target reliability results",
    
    nrow(
      final_datasets$baseline_target_reliability
    ) == 48L
  ),
  
  final_check(
    "Statistical and economic thresholds agree",
    
    final_equal(
      final_threshold$optimal_sigma,
      
      final_economic_policy$sigma_multiplier
    )
  ),
  
  final_check(
    "Economic and minimax-regret thresholds agree",
    
    final_equal(
      final_economic_policy$sigma_multiplier,
      
      final_robust_policy$sigma_multiplier
    )
  ),
  
  final_check(
    "Recommended false-positive constraint satisfied",
    
    final_threshold$maximum_false_positive_rate <=
      0.005 + final_tolerance
  ),
  
  final_check(
    "Expected annual savings reconcile",
    
    final_equal(
      
      final_standard_policy$expected_annual_cost -
        final_economic_policy$expected_annual_cost,
      
      final_economic_policy$annual_savings_vs_standard
    )
  ),
  
  final_check(
    "Relative economic savings reconcile",
    
    final_equal(
      
      final_economic_policy$relative_savings_vs_standard,
      
      final_economic_policy$annual_savings_vs_standard /
        final_standard_policy$expected_annual_cost
    )
  ),
  
  final_check(
    "Executive threshold matches economic policy",
    
    final_equal(
      
      final_get_kpi("recommended_sigma"),
      
      final_economic_policy$sigma_multiplier
    )
  ),
  
  final_check(
    "Executive statistical detection matches optimization",
    
    final_equal(
      
      final_get_kpi("statistical_detection"),
      
      final_threshold$average_detection_rate
    )
  ),
  
  final_check(
    "Executive economic detection matches cost model",
    
    final_equal(
      
      final_get_kpi("economic_detection"),
      
      final_economic_policy$weighted_detection_rate
    )
  ),
  
  final_check(
    "Executive annual savings match economic model",
    
    final_equal(
      
      final_get_kpi("annual_savings"),
      
      final_economic_policy$annual_savings_vs_standard
    )
  ),
  
  final_check(
    "Complete economic robustness scenarios",
    
    nrow(
      final_datasets$economic_robustness
    ) == 36L
  ),
  
  final_check(
    "Complete executive KPI dataset",
    
    nrow(
      final_datasets$executive_kpis
    ) == 16L
  ),
  
  final_check(
    "Complete executive findings dataset",
    
    nrow(
      final_datasets$executive_findings
    ) == 8L
  ),
  
  final_check(
    "Complete executive figure catalog",
    
    nrow(
      final_datasets$figure_catalog
    ) == 6L
  )
  
) %>%
  
  mutate(
    check_id = row_number()
  ) %>%
  
  relocate(check_id)

print(
  final_analytical_validation,
  n = Inf,
  width = Inf
)

stopifnot(
  nrow(final_analytical_validation) == 36L,
  
  all(final_analytical_validation$passed)
)


# 11. Create consolidated quality assurance register ---------

final_quality_registry <- tribble(
  
  ~project_stage,
  ~source_file,
  
  "Case study and Monte Carlo",
  "project_quality_master.csv",
  
  "Statistical performance",
  "performance_function_tests.csv",
  
  "Statistical performance",
  "performance_validation.csv",
  
  "Uncertainty analysis",
  "uncertainty_validation.csv",
  
  "Volume sensitivity",
  "volume_quality_summary.csv",
  
  "Baseline sensitivity",
  "baseline_quality_summary.csv",
  
  "Threshold optimization",
  "threshold_quality_summary.csv",
  
  "Economic decision support",
  "cost_quality_summary.csv",
  
  "Professional visualizations",
  "viz_quality_summary.csv"
)


# 12. Standardize quality summary formats --------------------

normalize_final_quality <- function(
    dataset,
    stage,
    source_file
) {
  
  total_candidates <- c(
    "total_checks",
    "total_tests"
  )
  
  passed_candidates <- c(
    "passed_checks",
    "passed_tests"
  )
  
  total_column <- intersect(
    total_candidates,
    names(dataset)
  )
  
  passed_column <- intersect(
    passed_candidates,
    names(dataset)
  )
  
  if (
    
    length(total_column) > 0L &&
    
    length(passed_column) > 0L
    
  ) {
    
    category_candidates <- intersect(
      
      c(
        "test_category",
        "validation_category",
        "check_name"
      ),
      
      names(dataset)
    )
    
    category <- if (
      length(category_candidates) > 0L
    ) {
      
      as.character(
        dataset[[category_candidates[1]]]
      )
      
    } else {
      
      paste(
        "Quality category",
        seq_len(nrow(dataset))
      )
    }
    
    result <- tibble(
      
      project_stage = stage,
      
      test_category = category,
      
      total_checks = as.numeric(
        dataset[[total_column[1]]]
      ),
      
      passed_checks = as.numeric(
        dataset[[passed_column[1]]]
      ),
      
      source_file = source_file
    )
    
  } else if (
    "passed" %in% names(dataset)
  ) {
    
    result <- tibble(
      
      project_stage = stage,
      
      test_category = sub(
        "\\.csv$",
        "",
        source_file
      ),
      
      total_checks = nrow(dataset),
      
      passed_checks = sum(
        dataset$passed %in% TRUE
      ),
      
      source_file = source_file
    )
    
  } else if (
    "status" %in% names(dataset)
  ) {
    
    result <- tibble(
      
      project_stage = stage,
      
      test_category = sub(
        "\\.csv$",
        "",
        source_file
      ),
      
      total_checks = nrow(dataset),
      
      passed_checks = sum(
        
        toupper(
          as.character(dataset$status)
        ) %in% c("PASS", "SUCCESS", "VALIDATED")
      ),
      
      source_file = source_file
    )
    
  } else {
    
    stop(
      paste(
        "Unsupported quality report format:",
        source_file
      )
    )
  }
  
  result %>%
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
}


# 13. Load consolidated quality evidence ---------------------

final_quality_register <- pmap_dfr(
  
  final_quality_registry,
  
  function(
    project_stage,
    source_file
  ) {
    
    source_path <- resolve_final_source(
      source_file
    )
    
    quality_data <- read_csv(
      source_path,
      show_col_types = FALSE
    )
    
    normalize_final_quality(
      quality_data,
      project_stage,
      source_file
    )
  }
)

stopifnot(
  
  all(
    is.finite(
      final_quality_register$total_checks
    )
  ),
  
  all(
    final_quality_register$total_checks > 0
  ),
  
  all(
    final_quality_register$passed_checks >= 0
  ),
  
  all(
    final_quality_register$passed_checks <=
      final_quality_register$total_checks
  ),
  
  all(
    final_quality_register$status == "PASS"
  )
)


# 14. Create quality evidence coverage summary ---------------

# The quality register contains selected historical reports.
# Its totals are evidence coverage counts, not a claim that
# every historical check is independent or included.

final_historical_quality <- final_quality_register %>%
  
  group_by(project_stage) %>%
  
  summarise(
    
    report_rows = n(),
    
    total_checks = sum(total_checks),
    
    passed_checks = sum(passed_checks),
    
    failed_checks = sum(failed_checks),
    
    .groups = "drop"
    
  ) %>%
  
  mutate(
    
    pass_rate =
      passed_checks / total_checks,
    
    status = if_else(
      failed_checks == 0,
      "PASS",
      "FAIL"
    )
  )


# 15. Register analytical quality datasets -------------------

final_datasets$quality_register <-
  final_quality_register

final_datasets$historical_quality <-
  final_historical_quality

final_datasets$analytical_validation <-
  final_analytical_validation


# 16. Create table-level data dictionary ---------------------

final_table_dictionary <- final_dataset_registry %>%
  
  select(
    
    table_name,
    
    analytical_area,
    
    table_grain,
    
    source_file,
    
    source_path
    
  ) %>%
  
  bind_rows(
    
    tribble(
      
      ~table_name,
      ~analytical_area,
      ~table_grain,
      ~source_file,
      ~source_path,
      
      "quality_register",
      "Quality assurance",
      "One row per normalized quality report category",
      "Generated",
      "R/17_final_analytical_exports.R",
      
      "historical_quality",
      "Quality assurance",
      "One row per included project stage",
      "Generated",
      "R/17_final_analytical_exports.R",
      
      "analytical_validation",
      "Quality assurance",
      "One row per final analytical consistency check",
      "Generated",
      "R/17_final_analytical_exports.R"
    )
  ) %>%
  
  mutate(
    
    rows = map_int(
      table_name,
      ~ nrow(final_datasets[[.x]])
    ),
    
    columns = map_int(
      table_name,
      ~ ncol(final_datasets[[.x]])
    ),
    
    export_file = paste0(
      table_name,
      ".csv"
    )
  )


# 17. Define common field descriptions -----------------------

final_field_definitions <- c(
  
  day_id =
    "Sequential case-study observation identifier.",
  
  date =
    "Calendar date of the observation.",
  
  phase =
    "Baseline calibration or monitoring period.",
  
  transfers_due =
    "Number of eligible payments due for reconciliation.",
  
  unmatched_count =
    "Number of payments requiring further reconciliation.",
  
  matched_count =
    "Number of successfully matched payments.",
  
  unmatched_rate =
    "Unmatched payments divided by eligible payments.",
  
  reconciliation_rate =
    "Matched payments divided by eligible payments.",
  
  true_probability =
    "Underlying unmatched probability in the synthetic model.",
  
  is_constructed =
    "Identifies a deliberately constructed case-study example.",
  
  reference_id =
    "Reference baseline or monitoring model identifier.",
  
  reference_rate =
    "Unmatched probability used to define control limits.",
  
  scenario_id =
    "Monte Carlo experimental scenario identifier.",
  
  volume_condition =
    "Experimental transaction-volume category.",
  
  process_condition =
    "Stable, moderately deteriorated or severely deteriorated process.",
  
  is_deteriorated =
    "Indicates whether the simulated process is deteriorated.",
  
  replications =
    "Number of simulated observations in the scenario.",
  
  observations =
    "Number of observations represented by the analytical result.",
  
  sigma_multiplier =
    "Multiplier applied to the binomial standard error.",
  
  optimal_sigma =
    "Selected sigma threshold under the evaluated objective.",
  
  lower_control_limit =
    "Volume-adjusted lower statistical control limit.",
  
  upper_control_limit =
    "Volume-adjusted upper statistical control limit.",
  
  z_score =
    "Standardized deviation from the baseline unmatched rate.",
  
  high_signal =
    "Indicates an observation above its upper control limit.",
  
  low_signal =
    "Indicates an observation below its lower control limit.",
  
  high_signal_rate =
    "Probability or observed frequency of an upper-limit signal.",
  
  low_signal_rate =
    "Probability or observed frequency of a lower-limit signal.",
  
  capacity_utilization =
    "Unmatched workload divided by assumed investigation capacity.",
  
  capacity_excess =
    "Unmatched workload exceeding assumed daily capacity.",
  
  capacity_exceeded =
    "Indicates workload above assumed daily capacity.",
  
  action =
    "Operational response assigned by the decision rules.",
  
  true_positives =
    "Deteriorated observations producing high alerts.",
  
  false_positives =
    "Stable observations producing high alerts.",
  
  false_negatives =
    "Deteriorated observations without high alerts.",
  
  true_negatives =
    "Stable observations without high alerts.",
  
  sensitivity =
    "Proportion of deteriorated observations correctly detected.",
  
  specificity =
    "Proportion of stable observations without high alerts.",
  
  false_positive_rate =
    "Proportion of stable observations producing high alerts.",
  
  false_negative_rate =
    "Proportion of deteriorated observations without high alerts.",
  
  precision =
    "Proportion of high alerts associated with deterioration.",
  
  accuracy =
    "Proportion of correctly classified observations.",
  
  balanced_accuracy =
    "Arithmetic mean of sensitivity and specificity.",
  
  f1_score =
    "Harmonic mean of precision and sensitivity.",
  
  mcc =
    "Matthews correlation coefficient.",
  
  average_detection_rate =
    "Average detection probability under experimental scenario weights.",
  
  minimum_detection_rate =
    "Lowest detection probability across evaluated deterioration scenarios.",
  
  maximum_false_positive_rate =
    "Largest marginal false-positive probability across evaluated volumes.",
  
  false_positive_limit =
    "Maximum permitted high-alert false-positive probability.",
  
  weighted_detection_rate =
    "Detection probability weighted by economic scenario assumptions.",
  
  expected_annual_cost =
    "Illustrative modeled annual monitoring and missed-event cost in USD.",
  
  annual_savings_vs_standard =
    "Modeled annual cost reduction relative to the conventional policy.",
  
  relative_savings_vs_standard =
    "Modeled annual savings divided by conventional annual cost.",
  
  deterioration_prevalence =
    "Assumed proportion of monitoring days experiencing deterioration.",
  
  investigation_cost =
    "Illustrative cost of investigating an alert in USD.",
  
  maximum_annual_regret =
    "Largest annual cost regret across evaluated economic scenarios.",
  
  optimal_scenarios =
    "Number of economic scenarios where the selected policy minimizes cost.",
  
  economic_scenarios =
    "Number of evaluated illustrative economic scenarios.",
  
  baseline_days =
    "Number of days used to estimate the baseline probability.",
  
  baseline_payments =
    "Number of eligible payments used for baseline calibration.",
  
  target_detection_rate =
    "Desired probability of detecting process deterioration.",
  
  ci_lower =
    "Lower endpoint of the reported uncertainty interval.",
  
  ci_upper =
    "Upper endpoint of the reported uncertainty interval.",
  
  monte_carlo_se =
    "Monte Carlo standard error of the reported estimate.",
  
  metric_id =
    "Unique identifier of an executive KPI.",
  
  metric =
    "Name of the reported analytical metric.",
  
  value =
    "Numeric value of the corresponding metric.",
  
  unit =
    "Measurement unit associated with the metric.",
  
  evidence_type =
    "Analytical evidence or model supporting the result.",
  
  total_checks =
    "Number of checks included in the quality report.",
  
  passed_checks =
    "Number of checks satisfying their validation criteria.",
  
  failed_checks =
    "Number of checks not satisfying their validation criteria.",
  
  pass_rate =
    "Passed checks divided by total checks.",
  
  passed =
    "Logical result of an individual validation check.",
  
  status =
    "Reported validation or execution status."
)


# 18. Define field metadata functions ------------------------

final_field_description <- function(field_name) {
  
  if (
    field_name %in% names(final_field_definitions)
  ) {
    
    return(
      unname(
        final_field_definitions[field_name]
      )
    )
  }
  
  paste0(
    
    "Source analytical field: ",
    
    str_replace_all(
      field_name,
      "_",
      " "
    ),
    
    ". Refer to the originating analytical script."
  )
}


final_powerbi_type <- function(x) {
  
  if (inherits(x, "Date")) {
    
    return("Date")
  }
  
  if (inherits(x, "POSIXt")) {
    
    return("Date/Time")
  }
  
  if (is.logical(x)) {
    
    return("True/False")
  }
  
  if (is.integer(x)) {
    
    return("Whole number")
  }
  
  if (is.numeric(x)) {
    
    return("Decimal number")
  }
  
  "Text"
}


# 19. Generate field-level data dictionary --------------------

final_field_dictionary <- imap_dfr(
  
  final_datasets,
  
  function(dataset, table_name) {
    
    imap_dfr(
      
      dataset,
      
      function(column, field_name) {
        
        tibble(
          
          table_name = table_name,
          
          field_name = field_name,
          
          r_data_type = paste(
            class(column),
            collapse = "/"
          ),
          
          powerbi_data_type =
            final_powerbi_type(column),
          
          description =
            final_field_description(field_name),
          
          description_status = if_else(
            
            field_name %in%
              names(final_field_definitions),
            
            "Defined",
            
            "Source field - review"
          ),
          
          missing_values =
            sum(is.na(column)),
          
          distinct_values =
            n_distinct(
              column,
              na.rm = TRUE
            ),
          
          contains_missing =
            anyNA(column)
        )
      }
    )
  }
)


# 20. Register proposed Power BI relationships ----------------

# This is a relationship blueprint, not an implemented
# Power BI semantic model.

final_relationship_blueprint <- tribble(
  
  ~dimension_table,
  ~dimension_key,
  ~fact_table,
  ~fact_key,
  
  "scenario_design",
  "scenario_id",
  "performance_by_scenario",
  "scenario_id",
  
  "scenario_design",
  "scenario_id",
  "scenario_uncertainty",
  "scenario_id",
  
  "scenario_design",
  "scenario_id",
  "paired_scenario_uncertainty",
  "scenario_id",
  
  "reference_design",
  "reference_id",
  "performance_by_scenario",
  "reference_id",
  
  "reference_design",
  "reference_id",
  "performance_by_volume",
  "reference_id",
  
  "reference_design",
  "reference_id",
  "performance_overall",
  "reference_id",
  
  "reference_design",
  "reference_id",
  "scenario_uncertainty",
  "reference_id"
) %>%
  
  mutate(
    
    cardinality = "One-to-many",
    
    cross_filter_direction = "Single",
    
    implementation_status = "Proposed"
  )


# 21. Validate proposed relationship keys ---------------------

final_relationship_validation <- pmap_dfr(
  
  final_relationship_blueprint,
  
  function(
    dimension_table,
    dimension_key,
    fact_table,
    fact_key,
    cardinality,
    cross_filter_direction,
    implementation_status
  ) {
    
    dimension_data <-
      final_datasets[[dimension_table]]
    
    fact_data <-
      final_datasets[[fact_table]]
    
    keys_exist <-
      
      dimension_key %in% names(dimension_data) &&
      
      fact_key %in% names(fact_data)
    
    if (!keys_exist) {
      
      return(
        
        tibble(
          
          dimension_table = dimension_table,
          
          fact_table = fact_table,
          
          keys_exist = FALSE,
          
          dimension_unique = FALSE,
          
          foreign_keys_valid = FALSE,
          
          passed = FALSE
        )
      )
    }
    
    dimension_values <-
      dimension_data[[dimension_key]]
    
    fact_values <-
      fact_data[[fact_key]]
    
    dimension_unique <-
      
      !anyNA(dimension_values) &&
      
      anyDuplicated(dimension_values) == 0L
    
    foreign_keys_valid <-
      
      !anyNA(fact_values) &&
      
      all(
        fact_values %in% dimension_values
      )
    
    tibble(
      
      dimension_table = dimension_table,
      
      fact_table = fact_table,
      
      keys_exist = keys_exist,
      
      dimension_unique = dimension_unique,
      
      foreign_keys_valid = foreign_keys_valid,
      
      passed =
        
        keys_exist &&
        
        dimension_unique &&
        
        foreign_keys_valid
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
  all(final_relationship_validation$passed)
)


# 22. Export final Power BI analytical datasets ---------------

iwalk(
  
  final_datasets,
  
  function(dataset, table_name) {
    
    write_csv(
      
      dataset,
      
      file.path(
        
        final_powerbi_directory,
        
        paste0(
          table_name,
          ".csv"
        )
      ),
      
      na = ""
    )
  }
)


# 23. Validate CSV round-trip consistency --------------------

# Explicit column specifications preserve the types inferred
# when reading the original analytical source tables.

final_csv_collector <- function(x) {
  
  if (inherits(x, "Date")) {
    
    return(col_date())
  }
  
  if (inherits(x, "POSIXt")) {
    
    return(col_datetime())
  }
  
  if (is.logical(x)) {
    
    return(col_logical())
  }
  
  if (is.integer(x)) {
    
    return(col_integer())
  }
  
  if (is.numeric(x)) {
    
    return(col_double())
  }
  
  col_character()
}


final_roundtrip_validation <- imap_dfr(
  
  final_datasets,
  
  function(dataset, table_name) {
    
    export_path <- file.path(
      
      final_powerbi_directory,
      
      paste0(
        table_name,
        ".csv"
      )
    )
    
    column_specification <- do.call(
      
      cols,
      
      map(
        dataset,
        final_csv_collector
      )
    )
    
    imported <- read_csv(
      
      export_path,
      
      col_types = column_specification,
      
      show_col_types = FALSE
    )
    
    row_count_match <-
      nrow(imported) == nrow(dataset)
    
    column_count_match <-
      ncol(imported) == ncol(dataset)
    
    column_names_match <-
      identical(
        names(imported),
        names(dataset)
      )
    
    values_match <-
      
      column_names_match &&
      
      all(
        
        map2_lgl(
          
          dataset,
          
          imported,
          
          function(original, restored) {
            
            if (
              is.character(original) ||
              is.factor(original)
            ) {
              
              original <- as.character(original)
              
              restored <- as.character(restored)
              
              original[
                !is.na(original) &
                  original == ""
              ] <- NA_character_
              
              restored[
                !is.na(restored) &
                  restored == ""
              ] <- NA_character_
            }
            
            final_equal(
              original,
              restored
            )
          }
        )
      )
    
    no_parsing_problems <-
      nrow(problems(imported)) == 0L
    
    tibble(
      
      table_name = table_name,
      
      original_rows = nrow(dataset),
      
      imported_rows = nrow(imported),
      
      row_count_match = row_count_match,
      
      column_count_match = column_count_match,
      
      column_names_match = column_names_match,
      
      values_match = values_match,
      
      no_parsing_problems = no_parsing_problems,
      
      passed =
        
        row_count_match &&
        
        column_count_match &&
        
        column_names_match &&
        
        values_match &&
        
        no_parsing_problems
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
  final_roundtrip_validation,
  n = Inf,
  width = Inf
)

stopifnot(
  all(final_roundtrip_validation$passed)
)


# 24. Preserve the complete analytical data package ----------

final_analytical_package <- list(
  
  project =
    "RECON | Payment Reconciliation Intelligence",
  
  datasets =
    final_datasets,
  
  table_dictionary =
    final_table_dictionary,
  
  field_dictionary =
    final_field_dictionary,
  
  relationship_blueprint =
    final_relationship_blueprint,
  
  relationship_validation =
    final_relationship_validation,
  
  analytical_validation =
    final_analytical_validation,
  
  roundtrip_validation =
    final_roundtrip_validation
)

# Normalize only nonessential readr import metadata before serialization.
normalize_rds_metadata <- function(x) {
  if (is.data.frame(x)) {
    attr(x, "spec") <- NULL
    attr(x, "problems") <- NULL
    if (inherits(x, "spec_tbl_df")) {
      class(x) <- setdiff(class(x), "spec_tbl_df")
    }
    return(x)
  }
  if (is.list(x)) {
    return(lapply(x, normalize_rds_metadata))
  }
  x
}

normalized_package <- normalize_rds_metadata(final_analytical_package)

# Verify exact preservation of every analytical column and package key.
normalization_validation <- imap_dfr(
  final_analytical_package$datasets,
  function(original, table_name) {
    normalized <- normalized_package$datasets[[table_name]]
    tibble(
      table_name = table_name,
      passed = identical(dim(original), dim(normalized)) &&
        identical(names(original), names(normalized)) &&
        identical(lapply(original, class), lapply(normalized, class)) &&
        all(map2_lgl(original, normalized, identical))
    )
  }
)

stopifnot(
  identical(names(final_analytical_package), names(normalized_package)),
  identical(names(final_analytical_package$datasets),
            names(normalized_package$datasets)),
  length(normalized_package) == 8L,
  nrow(normalization_validation) == 38L,
  all(normalization_validation$passed)
)

# All non-dataset components must remain strictly identical.
other_components <- setdiff(names(final_analytical_package), "datasets")
stopifnot(all(map_lgl(other_components, function(key) {
  identical(final_analytical_package[[key]], normalized_package[[key]])
})))

final_analytical_package <- normalized_package

message("RDS metadata normalization: 38/38 datasets preserved.")

final_rds_path <- file.path(
  
  final_data_directory,
  
  "recon_final_analytical_package.rds"
)

saveRDS(
  
  final_analytical_package,
  
  final_rds_path,
  
  compress = "gzip"
)

final_rds_roundtrip <- identical(
  
  final_analytical_package,
  
  readRDS(final_rds_path)
)

stopifnot(
  final_rds_roundtrip
)


# 25. Validate data dictionary completeness ------------------

final_dictionary_validation <- bind_rows(
  
  final_check(
    
    "All analytical datasets documented",
    
    setequal(
      
      final_table_dictionary$table_name,
      
      names(final_datasets)
    )
  ),
  
  final_check(
    
    "Every analytical field documented",
    
    nrow(final_field_dictionary) ==
      
      sum(
        map_int(final_datasets, ncol)
      )
  ),
  
  final_check(
    
    "Table dictionary identifiers are unique",
    
    anyDuplicated(
      final_table_dictionary$table_name
    ) == 0L
  ),
  
  final_check(
    
    "Field dictionary identifiers are unique",
    
    anyDuplicated(
      
      paste(
        
        final_field_dictionary$table_name,
        
        final_field_dictionary$field_name,
        
        sep = "::"
      )
    ) == 0L
  ),
  
  final_check(
    
    "No missing field descriptions",
    
    all(
      
      !is.na(
        final_field_dictionary$description
      ) &
        
        nzchar(
          final_field_dictionary$description
        )
    )
  ),
  
  final_check(
    
    "All Power BI data types assigned",
    
    all(
      
      final_field_dictionary$powerbi_data_type %in%
        
        c(
          "Date",
          "Date/Time",
          "True/False",
          "Whole number",
          "Decimal number",
          "Text"
        )
    )
  )
)

stopifnot(
  all(final_dictionary_validation$passed)
)


# 26. Verify source files remain unchanged -------------------

final_source_integrity <- final_dataset_registry %>%
  
  transmute(
    
    table_name,
    
    source_path,
    
    original_checksum = source_md5,
    
    current_checksum = unname(
      tools::md5sum(source_path)
    ),
    
    passed =
      
      !is.na(current_checksum) &
      
      original_checksum == current_checksum,
    
    status = if_else(
      passed,
      "PASS",
      "FAIL"
    )
  )

stopifnot(
  all(final_source_integrity$passed)
)


# 27. Create final quality assurance summary -----------------

final_quality_summary <- tibble(
  
  test_category = c(
    
    "Source file integrity",
    
    "Cross-stage analytical validation",
    
    "Power BI relationship validation",
    
    "CSV round-trip validation",
    
    "Data dictionary validation",
    
    "RDS round-trip validation"
  ),
  
  total_checks = c(
    
    nrow(final_source_integrity),
    
    nrow(final_analytical_validation),
    
    nrow(final_relationship_validation),
    
    nrow(final_roundtrip_validation),
    
    nrow(final_dictionary_validation),
    
    1L
  ),
  
  passed_checks = c(
    
    sum(final_source_integrity$passed),
    
    sum(final_analytical_validation$passed),
    
    sum(final_relationship_validation$passed),
    
    sum(final_roundtrip_validation$passed),
    
    sum(final_dictionary_validation$passed),
    
    as.integer(final_rds_roundtrip)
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
  all(final_quality_summary$status == "PASS")
)


# 28. Export documentation tables ----------------------------

final_documentation_exports <- list(
  
  table_dictionary =
    final_table_dictionary,
  
  field_dictionary =
    final_field_dictionary,
  
  relationship_blueprint =
    final_relationship_blueprint,
  
  relationship_validation =
    final_relationship_validation
)

iwalk(
  
  final_documentation_exports,
  
  function(dataset, dataset_name) {
    
    write_csv(
      
      dataset,
      
      file.path(
        
        final_documentation_directory,
        
        paste0(
          dataset_name,
          ".csv"
        )
      ),
      
      na = ""
    )
  }
)


# 29. Export final audit tables ------------------------------

final_audit_exports <- list(
  
  final_dataset_registry =
    final_dataset_registry,
  
  final_source_integrity =
    final_source_integrity,
  
  final_analytical_validation =
    final_analytical_validation,
  
  final_roundtrip_validation =
    final_roundtrip_validation,
  
  final_dictionary_validation =
    final_dictionary_validation,
  
  final_quality_register =
    final_quality_register,
  
  final_historical_quality =
    final_historical_quality,
  
  final_quality_summary =
    final_quality_summary
)

iwalk(
  
  final_audit_exports,
  
  function(dataset, dataset_name) {
    
    write_csv(
      
      dataset,
      
      file.path(
        
        final_table_directory,
        
        paste0(
          dataset_name,
          ".csv"
        )
      ),
      
      na = ""
    )
  }
)


# 30. Create final analytical package summary -----------------

final_package_summary <- tibble(
  
  project =
    "RECON | Payment Reconciliation Intelligence",
  
  case_study_days =
    nrow(final_daily),
  
  case_study_payments =
    sum(final_daily$transfers_due),
  
  case_study_unmatched =
    sum(final_daily$unmatched_count),
  
  simulated_observations =
    sum(final_scenarios$replications),
  
  monitoring_evaluations =
    sum(final_performance$observations),
  
  represented_simulated_payments =
    sum(
      
      as.double(final_scenarios$replications) *
        
        final_scenarios$transfers_due
    ),
  
  recommended_sigma =
    final_economic_policy$sigma_multiplier,
  
  statistical_detection_rate =
    final_threshold$average_detection_rate,
  
  economic_detection_rate =
    final_economic_policy$weighted_detection_rate,
  
  minimum_detection_rate =
    final_threshold$minimum_detection_rate,
  
  maximum_false_positive_rate =
    final_threshold$maximum_false_positive_rate,
  
  expected_annual_cost =
    final_economic_policy$expected_annual_cost,
  
  expected_annual_savings =
    final_economic_policy$annual_savings_vs_standard,
  
  relative_expected_savings =
    final_economic_policy$relative_savings_vs_standard,
  
  economic_scenarios_optimized =
    final_robust_policy$optimal_scenarios,
  
  total_economic_scenarios =
    final_robust_policy$economic_scenarios,
  
  powerbi_tables =
    length(final_datasets),
  
  documented_fields =
    nrow(final_field_dictionary),
  
  proposed_relationships =
    nrow(final_relationship_blueprint),
  
  final_quality_checks =
    sum(final_quality_summary$total_checks),
  
  final_passed_checks =
    sum(final_quality_summary$passed_checks),
  
  overall_status =
    "SUCCESS"
)

final_package_summary_path <- file.path(
  
  final_table_directory,
  
  "final_package_summary.csv"
)

write_csv(
  
  final_package_summary,
  
  final_package_summary_path
)


# 31. Document analytical assumptions and limitations --------

final_limitations <- c(
  
  "RECON | Analytical Assumptions and Limitations",
  
  "============================================================",
  
  "",
  
  "1. Data provenance",
  
  "All case-study and Monte Carlo observations are synthetic.",
  
  "The project does not use confidential financial records.",
  
  "The 375 million represented payments are simulated exposure,",
  
  "not individual observed or stored transaction records.",
  
  "",
  
  "2. Statistical assumptions",
  
  "The core simulation assumes binomial unmatched counts.",
  
  "Payment outcomes are modeled as independent within each day.",
  
  "The baseline and monitoring samples are assumed independent.",
  
  "Real payment processes may exhibit clustering, seasonality,",
  
  "overdispersion and temporal dependence.",
  
  "",
  
  "3. Monitoring interpretation",
  
  "The case study retains the conventional three-sigma rule.",
  
  "The optimized policy uses the selected 2.90-sigma threshold.",
  
  "Statistical signals are not confirmed operational root causes.",
  
  "The false-positive constraint concerns upper-limit alerts.",
  
  "Marginal false-positive risk is averaged over the modeled",
  
  "baseline sampling distribution, not guaranteed for every",
  
  "possible estimated baseline.",
  
  "",
  
  "4. Performance interpretation",
  
  "Monte Carlo classification metrics are based on daily alerts.",
  
  "Pooled metrics depend on the experimental scenario mixture.",
  
  "Statistical and economically weighted detection rates differ",
  
  "because they use different scenario weights.",
  
  "Confidence intervals quantify modeled sampling uncertainty.",
  
  "They do not establish external validity.",
  
  "",
  
  "5. Economic assumptions",
  
  "All investigation costs and missed-event costs are illustrative.",
  
  "Expected annual savings are modeled, not realized savings.",
  
  "The recommended policy is conditional on the evaluated grid,",
  
  "risk constraint and economic assumptions.",
  
  "",
  
  "6. Operational assumptions",
  
  "Daily investigation capacity is assumed to be 40 payments.",
  
  "Actual capacity should be established using operational data.",
  
  "",
  
  "7. Quality assurance",
  
  "Validation checks include analytical tests, file integrity,",
  
  "reproducibility and export consistency.",
  
  "They are not independent empirical experiments.",
  
  "The historical quality register consolidates selected reports",
  
  "and should not be interpreted as an exhaustive unique-test count.",
  
  "",
  
  "8. Deployment readiness",
  
  "This project is a validated synthetic proof of concept.",
  
  "Production deployment requires real-data validation,",
  
  "monitoring governance and stakeholder approval.",
  
  "",
  
  "9. Power BI integration",
  
  "The final CSV tables are prepared for Power BI import.",
  
  "The relationship blueprint is proposed, not yet implemented.",
  
  "Pre-aggregated probabilities must not be summed across rows.",
  
  "Reference methods share the same Monte Carlo observations.",
  
  "They must not be counted as independent simulated datasets.",
  
  "",
  
  "10. Data dictionary",
  
  "Common fields have explicit analytical definitions.",
  
  "Other fields retain their source names and are marked for review.",
  
  "CSV exports normalize empty text fields to missing values.",
  
  "",
  
  "============================================================"
)

final_limitations_path <- file.path(
  
  final_documentation_directory,
  
  "analytical_assumptions_and_limitations.txt"
)

writeLines(
  
  final_limitations,
  
  final_limitations_path
)


# 32. Capture reproducibility information --------------------

final_session_path <- file.path(
  
  final_documentation_directory,
  
  "session_info.txt"
)

writeLines(
  
  capture.output(
    sessionInfo()
  ),
  
  final_session_path
)


# 33. Create final export manifest ----------------------------

final_expected_exports <- c(
  
  file.path(
    
    final_powerbi_directory,
    
    paste0(
      names(final_datasets),
      ".csv"
    )
  ),
  
  file.path(
    
    final_documentation_directory,
    
    paste0(
      names(final_documentation_exports),
      ".csv"
    )
  ),
  
  file.path(
    
    final_table_directory,
    
    paste0(
      names(final_audit_exports),
      ".csv"
    )
  ),
  
  final_rds_path,
  
  final_package_summary_path,
  
  final_limitations_path,
  
  final_session_path
)

stopifnot(
  
  anyDuplicated(
    final_expected_exports
  ) == 0L
)

final_export_manifest <- tibble(
  
  file_path =
    final_expected_exports,
  
  file_type =
    tools::file_ext(
      final_expected_exports
    ),
  
  exists =
    file.exists(
      final_expected_exports
    ),
  
  size_bytes =
    file.info(
      final_expected_exports
    )$size,
  
  md5_checksum = unname(
    
    tools::md5sum(
      final_expected_exports
    )
  )
  
) %>%
  
  mutate(
    
    size_mb =
      size_bytes / 1024^2,
    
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
  
  all(
    final_export_manifest$exported
  )
)

write_csv(
  
  final_export_manifest,
  
  file.path(
    
    final_table_directory,
    
    "final_export_manifest.csv"
  )
)


# 34. Display final analytical outputs -----------------------

print(
  
  final_package_summary,
  
  width = Inf
)

print(
  
  final_quality_summary,
  
  n = Inf,
  
  width = Inf
)

print(
  
  final_historical_quality,
  
  n = Inf,
  
  width = Inf
)

print(
  
  final_table_dictionary,
  
  n = Inf,
  
  width = Inf
)


# 35. Final execution summary --------------------------------

message(
  
  "\n",
  
  "====================================================\n",
  
  "RECON | FINAL ANALYTICAL EXPORTS\n",
  
  "====================================================\n",
  
  "Case-study observations: ",
  
  nrow(final_daily), "\n",
  
  "Eligible case-study payments: ",
  
  comma(
    sum(final_daily$transfers_due)
  ), "\n",
  
  "Unique simulated observations: ",
  
  comma(
    sum(final_scenarios$replications)
  ), "\n",
  
  "Monte Carlo monitoring evaluations: ",
  
  comma(
    sum(final_performance$observations)
  ), "\n",
  
  "Recommended sigma: ",
  
  sprintf(
    "%.2f",
    final_economic_policy$sigma_multiplier
  ), "\n",
  
  "Statistical detection rate: ",
  
  percent(
    final_threshold$average_detection_rate,
    accuracy = 0.01
  ), "\n",
  
  "Economically weighted detection rate: ",
  
  percent(
    final_economic_policy$weighted_detection_rate,
    accuracy = 0.01
  ), "\n",
  
  "Maximum marginal false-positive rate: ",
  
  percent(
    final_threshold$maximum_false_positive_rate,
    accuracy = 0.001
  ), "\n",
  
  "Expected annual savings: ",
  
  dollar(
    final_economic_policy$annual_savings_vs_standard,
    accuracy = 0.01
  ), "\n",
  
  "Relative expected savings: ",
  
  percent(
    final_economic_policy$relative_savings_vs_standard,
    accuracy = 0.01
  ), "\n",
  
  "----------------------------------------------------\n",
  
  "Analytical source tables: ",
  
  nrow(final_dataset_registry), "\n",
  
  "Power BI analytical tables: ",
  
  length(final_datasets), "\n",
  
  "Documented tables: ",
  
  nrow(final_table_dictionary), "\n",
  
  "Documented fields: ",
  
  nrow(final_field_dictionary), "\n",
  
  "Fields requiring definition review: ",
  
  sum(
    
    final_field_dictionary$description_status ==
      "Source field - review"
  ), "\n",
  
  "Validated proposed relationships: ",
  
  sum(final_relationship_validation$passed),
  
  "/",
  
  nrow(final_relationship_validation), "\n",
  
  "Historical quality report rows: ",
  
  nrow(final_quality_register), "\n",
  
  "----------------------------------------------------\n",
  
  "Source integrity checks: ",
  
  sum(final_source_integrity$passed),
  
  "/",
  
  nrow(final_source_integrity), "\n",
  
  "Cross-stage analytical checks: ",
  
  sum(final_analytical_validation$passed),
  
  "/",
  
  nrow(final_analytical_validation), "\n",
  
  "CSV round-trip checks: ",
  
  sum(final_roundtrip_validation$passed),
  
  "/",
  
  nrow(final_roundtrip_validation), "\n",
  
  "Data dictionary checks: ",
  
  sum(final_dictionary_validation$passed),
  
  "/",
  
  nrow(final_dictionary_validation), "\n",
  
  "RDS round-trip validation: ",
  
  ifelse(
    final_rds_roundtrip,
    "PASS",
    "FAIL"
  ), "\n",
  
  "New quality checks: ",
  
  sum(final_quality_summary$passed_checks),
  
  "/",
  
  sum(final_quality_summary$total_checks), "\n",
  
  "Primary exports: ",
  
  sum(final_export_manifest$exported),
  
  "/",
  
  nrow(final_export_manifest), "\n",
  
  "Total export size (MB): ",
  
  round(
    sum(final_export_manifest$size_mb),
    2
  ), "\n",
  
  "Overall status: SUCCESS\n",
  
  "====================================================\n",
  
  "Task 7.8 completed successfully.\n",
  
  "Stage 7 completed successfully.\n",
  
  "Ready for Power BI dashboard development.\n",
  
  "===================================================="
)


# 36. Open final analytical tables ---------------------------

if (interactive()) {
  
  View(final_package_summary)
  
  View(final_quality_summary)
  
  View(final_table_dictionary)
  
  View(final_field_dictionary)
  
  View(final_relationship_validation)
  
  View(final_export_manifest)
}
