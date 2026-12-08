
# ============================================================
# PROJECT: Payment Reconciliation Monitoring Using SPC
# SCRIPT: 10_export_mc_results.R
# PURPOSE: Export validated Monte Carlo experimental results
# DATA SOURCE: Fully synthetic experimental data
# ============================================================


# 1. Load required libraries ---------------------------------

library(tidyverse)
library(scales)


# 2. Execute the validated Monte Carlo pipeline --------------

source("R/09_monte_carlo_simulation.R")

stopifnot(
  all(design_validation$passed),
  all(pilot_validation$passed),
  all(pilot_reproducibility$passed),
  all(mc_structure_validation$passed),
  all(mc_reproducibility$passed),
  all(mc_monitoring_validation$passed),
  all(mc_final_validation$passed),
  mc_validation_status == "SUCCESS"
)


# 3. Create export directories -------------------------------

mc_export_directories <- c(
  "data/processed/monte_carlo",
  "outputs/tables/monte_carlo",
  "powerbi",
  "documentation"
)

for (directory in mc_export_directories) {
  
  dir.create(
    directory,
    recursive = TRUE,
    showWarnings = FALSE
  )
}


# 4. Define the complete analytical dataset exports ---------

mc_rds_exports <- list(
  
  "data/processed/monte_carlo/mc_simulation.rds" =
    mc_simulation,
  
  "data/processed/monte_carlo/mc_evaluation.rds" =
    mc_evaluation,
  
  "data/processed/monte_carlo/mc_paired_evaluation.rds" =
    mc_paired_evaluation
)


# Save complete datasets using compressed RDS format

purrr::iwalk(
  
  mc_rds_exports,
  
  function(dataset, file_path) {
    
    saveRDS(
      object = dataset,
      file = file_path,
      compress = "gzip"
    )
  }
)


# 5. Define experimental design and pilot exports -----------

mc_design_exports <- list(
  
  scenario_design = scenario_design,
  
  reference_design = reference_design,
  
  experiment_summary = experiment_summary,
  
  design_validation = design_validation,
  
  pilot_simulation = pilot_simulation,
  
  pilot_summary = pilot_summary,
  
  pilot_validation = pilot_validation,
  
  pilot_diagnostics = pilot_diagnostics,
  
  pilot_reproducibility = pilot_reproducibility
)


# 6. Define full-scale simulation reports --------------------

mc_simulation_exports <- list(
  
  mc_dataset_summary = mc_dataset_summary,
  
  mc_scenario_summary = mc_scenario_summary,
  
  mc_scenario_counts = mc_scenario_counts,
  
  mc_structure_validation = mc_structure_validation,
  
  mc_diagnostics = mc_diagnostics,
  
  mc_reproducibility = mc_reproducibility,
  
  mc_empirical_distribution =
    mc_empirical_distribution,
  
  mc_theoretical_distribution =
    mc_theoretical_distribution
)


# 7. Define monitoring evaluation reports -------------------

mc_monitoring_exports <- list(
  
  mc_evaluation_summary = mc_evaluation_summary,
  
  mc_confusion_counts = mc_confusion_counts,
  
  mc_confusion_overall = mc_confusion_overall,
  
  mc_theoretical_benchmark = mc_theoretical_benchmark,
  
  mc_signal_comparison = mc_signal_comparison,
  
  mc_monitoring_validation = mc_monitoring_validation
)


# 8. Define statistical validation reports ------------------

mc_validation_exports <- list(
  
  mc_probability_validation =
    mc_probability_validation,
  
  mc_rare_event_diagnostics =
    mc_rare_event_diagnostics,
  
  mc_rare_event_cases =
    mc_rare_event_cases,
  
  mc_paired_summary =
    mc_paired_summary,
  
  mc_paired_impact =
    mc_paired_impact,
  
  mc_final_validation =
    mc_final_validation,
  
  mc_quality_summary =
    mc_quality_summary
)


# 9. Combine and export all analytical reports ---------------

mc_csv_exports <- c(
  
  mc_design_exports,
  
  mc_simulation_exports,
  
  mc_monitoring_exports,
  
  mc_validation_exports
)

stopifnot(
  anyDuplicated(names(mc_csv_exports)) == 0
)

purrr::iwalk(
  
  mc_csv_exports,
  
  function(dataset, dataset_name) {
    
    write_csv(
      
      dataset,
      
      file.path(
        "outputs/tables/monte_carlo",
        paste0(dataset_name, ".csv")
      ),
      
      na = ""
    )
  }
)


# 10. Prepare Power BI scenario-level data -------------------

# One row per experimental scenario and reference method.
# All probability and rate columns remain numeric.

powerbi_mc_scenarios <- mc_signal_comparison %>%
  select(
    
    reference_id,
    reference_rate,
    scenario_id,
    volume_condition,
    process_condition,
    transfers_due,
    true_probability,
    is_deteriorated,
    observations,
    true_positives,
    false_positives,
    false_negatives,
    true_negatives,
    high_signals,
    low_signals,
    total_signals,
    within_limits,
    upper_alert_count,
    lower_alert_count,
    empirical_high_signal_rate,
    empirical_low_signal_rate,
    empirical_two_sided_rate,
    theoretical_high_signal_rate,
    theoretical_low_signal_rate,
    theoretical_two_sided_rate,
    high_signal_difference,
    high_signal_mcse
    
  ) %>%
  arrange(
    reference_id,
    scenario_id
  )


# 11. Prepare Power BI distribution data ---------------------

powerbi_mc_distributions <-
  mc_theoretical_distribution %>%
  
  left_join(
    
    mc_empirical_distribution,
    
    by = c(
      "scenario_id",
      "unmatched_count"
    )
    
  ) %>%
  
  mutate(
    
    frequency =
      replace_na(frequency, 0L),
    
    empirical_probability =
      replace_na(empirical_probability, 0)
    
  ) %>%
  
  left_join(
    
    scenario_design %>%
      select(
        scenario_id,
        transfers_due,
        true_probability,
        process_condition,
        volume_condition
      ),
    
    by = "scenario_id"
    
  ) %>%
  
  mutate(
    
    unmatched_rate =
      unmatched_count / transfers_due
  )


# 12. Prepare Power BI validation and reference tables -------

powerbi_mc_exports <- list(
  
  mc_scenarios =
    powerbi_mc_scenarios,
  
  mc_distributions =
    powerbi_mc_distributions,
  
  mc_probability_validation =
    mc_probability_validation,
  
  mc_paired_summary =
    mc_paired_summary,
  
  mc_quality_summary =
    mc_quality_summary,
  
  dim_mc_scenario =
    scenario_design,
  
  dim_mc_reference =
    reference_design
)


purrr::iwalk(
  
  powerbi_mc_exports,
  
  function(dataset, dataset_name) {
    
    write_csv(
      
      dataset,
      
      file.path(
        "powerbi",
        paste0(dataset_name, ".csv")
      ),
      
      na = ""
    )
  }
)


# 13. Document Monte Carlo experiment assumptions ------------

mc_model_parameters <- tibble(
  
  parameter = c(
    
    "simulation_seed",
    "pilot_seed",
    "pilot_replications",
    "replications_per_scenario",
    "total_scenarios",
    "total_simulated_observations",
    "standard_volume",
    "high_volume",
    "stable_probability",
    "moderate_probability",
    "severe_probability",
    "estimated_reference_rate",
    "known_reference_rate",
    "sigma_multiplier",
    "validation_family_alpha",
    "individual_validation_alpha",
    "rare_event_expected_count_threshold"
  ),
  
  value = c(
    
    simulation_seed,
    pilot_seed,
    pilot_replications,
    replications_per_scenario,
    nrow(scenario_design),
    nrow(mc_simulation),
    standard_volume,
    high_volume,
    true_stable_probability,
    0.05,
    0.07,
    estimated_reference_rate,
    known_reference_rate,
    mc_sigma_multiplier,
    validation_family_alpha,
    individual_alpha,
    5
  ),
  
  description = c(
    
    "Random seed for the full-scale simulation",
    
    "Separate random seed for pilot testing",
    
    "Number of pilot observations",
    
    "Independent daily observations per scenario",
    
    "Number of factorial experimental scenarios",
    
    "Total unique simulated daily observations",
    
    "Standard daily payment volume",
    
    "High daily payment volume",
    
    "True unmatched probability under stable conditions",
    
    "Assumed moderate deterioration probability",
    
    "Assumed severe deterioration probability",
    
    "Fixed reference estimated from the case study",
    
    "Known stable probability used as a benchmark",
    
    "Standard error multiplier for control limits",
    
    "Family-wise significance level for probability diagnostics",
    
    "Bonferroni-adjusted individual significance level",
    
    "Expected count below which events are considered rare"
  )
)

write_csv(
  
  mc_model_parameters,
  
  "documentation/mc_model_parameters.csv"
)


# 14. Document the computational environment -----------------

writeLines(
  
  capture.output(sessionInfo()),
  
  "documentation/mc_session_info.txt"
)


# 15. Verify the complete export manifest ---------------------

mc_expected_exports <- c(
  
  names(mc_rds_exports),
  
  file.path(
    "outputs/tables/monte_carlo",
    paste0(names(mc_csv_exports), ".csv")
  ),
  
  file.path(
    "powerbi",
    paste0(names(powerbi_mc_exports), ".csv")
  ),
  
  "documentation/mc_model_parameters.csv",
  
  "documentation/mc_session_info.txt"
)


mc_export_manifest <- tibble(
  
  file_path = mc_expected_exports,
  
  exists = file.exists(mc_expected_exports),
  
  size_bytes =
    file.info(mc_expected_exports)$size
  
) %>%
  mutate(
    
    size_mb = size_bytes / 1024^2,
    
    file_type = tools::file_ext(file_path),
    
    exported = exists &
      !is.na(size_bytes) &
      size_bytes > 0,
    
    status = if_else(
      exported,
      "SUCCESS",
      "FAILED"
    )
  )

print(
  mc_export_manifest,
  n = Inf,
  width = Inf
)

stopifnot(
  all(mc_export_manifest$exported)
)


# Record checksums for future integrity verification

mc_export_manifest <- mc_export_manifest %>%
  mutate(
    
    md5_checksum = unname(
      tools::md5sum(file_path)
    )
  )

write_csv(
  
  mc_export_manifest,
  
  "outputs/tables/monte_carlo/mc_export_manifest.csv"
)


# 16. Validate complete RDS dataset round-trips --------------

mc_rds_validation <- purrr::imap_dfr(
  
  mc_rds_exports,
  
  function(original_dataset, file_path) {
    
    imported_dataset <- readRDS(file_path)
    
    tibble(
      
      file_path = file_path,
      
      original_rows = nrow(original_dataset),
      
      imported_rows = nrow(imported_dataset),
      
      original_columns = ncol(original_dataset),
      
      imported_columns = ncol(imported_dataset),
      
      identical_values = identical(
        original_dataset,
        imported_dataset
      ),
      
      passed = identical(
        original_dataset,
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

print(
  mc_rds_validation,
  width = Inf
)

stopifnot(
  all(mc_rds_validation$passed)
)

write_csv(
  
  mc_rds_validation,
  
  "outputs/tables/monte_carlo/mc_rds_validation.csv"
)


# 17. Validate Power BI CSV round-trips ----------------------

# Preserve intended column types during CSV re-import.

validate_mc_csv <- function(
    original_dataset,
    file_path
) {
  
  column_parsers <- purrr::map(
    
    original_dataset,
    
    function(column) {
      
      if (inherits(column, "Date")) {
        
        col_date()
        
      } else if (is.logical(column)) {
        
        col_logical()
        
      } else if (is.integer(column)) {
        
        col_integer()
        
      } else if (is.numeric(column)) {
        
        col_double()
        
      } else {
        
        col_character()
      }
    }
  )
  
  column_spec <- do.call(
    readr::cols,
    column_parsers
  )
  
  imported_dataset <- read_csv(
    
    file_path,
    
    col_types = column_spec,
    
    show_col_types = FALSE
  )
  
  values_match <- isTRUE(
    
    all.equal(
      
      as.data.frame(imported_dataset),
      
      as.data.frame(original_dataset),
      
      tolerance = 1e-10,
      
      check.attributes = TRUE
    )
  )
  
  tibble(
    
    file_path = file_path,
    
    original_rows = nrow(original_dataset),
    
    imported_rows = nrow(imported_dataset),
    
    parsing_problems =
      nrow(problems(imported_dataset)),
    
    values_match = values_match,
    
    passed =
      
      nrow(problems(imported_dataset)) == 0 &&
      
      values_match
  )
}


mc_powerbi_roundtrip <- purrr::imap_dfr(
  
  powerbi_mc_exports,
  
  function(dataset, dataset_name) {
    
    validate_mc_csv(
      
      original_dataset = dataset,
      
      file_path = file.path(
        
        "powerbi",
        
        paste0(dataset_name, ".csv")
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

print(
  mc_powerbi_roundtrip,
  n = Inf,
  width = Inf
)

stopifnot(
  all(mc_powerbi_roundtrip$passed)
)

write_csv(
  
  mc_powerbi_roundtrip,
  
  "outputs/tables/monte_carlo/mc_powerbi_roundtrip.csv"
)


# 18. Validate Power BI analytical consistency ---------------

mc_distribution_totals <-
  powerbi_mc_distributions %>%
  
  group_by(scenario_id) %>%
  
  summarise(
    
    empirical_probability_sum =
      sum(empirical_probability),
    
    theoretical_probability_sum =
      sum(theoretical_probability),
    
    total_frequency =
      sum(frequency),
    
    .groups = "drop"
  )


mc_powerbi_validation <- tibble(
  
  check_id = 1:12,
  
  check_name = c(
    
    "Correct scenario-reference row count",
    
    "Unique scenario-reference combinations",
    
    "All scenario identifiers exist in dimension",
    
    "All reference identifiers exist in dimension",
    
    "Total evaluation counts preserved",
    
    "High-alert counts preserved",
    
    "Confusion matrix counts reconcile",
    
    "Empirical distributions sum to one",
    
    "Theoretical distributions sum to one",
    
    "Correct frequency per experimental scenario",
    
    "All Power BI CSV round-trips passed",
    
    "All complete RDS round-trips passed"
  ),
  
  passed = c(
    
    nrow(powerbi_mc_scenarios) == 12L,
    
    anyDuplicated(
      
      powerbi_mc_scenarios[
        c("scenario_id", "reference_id")
      ]
      
    ) == 0,
    
    all(
      
      powerbi_mc_scenarios$scenario_id %in%
        scenario_design$scenario_id
    ),
    
    all(
      
      powerbi_mc_scenarios$reference_id %in%
        reference_design$reference_id
    ),
    
    sum(powerbi_mc_scenarios$observations) ==
      nrow(mc_evaluation),
    
    sum(powerbi_mc_scenarios$high_signals) ==
      sum(mc_evaluation$high_signal),
    
    all(
      
      powerbi_mc_scenarios$true_positives +
        
        powerbi_mc_scenarios$false_positives +
        
        powerbi_mc_scenarios$false_negatives +
        
        powerbi_mc_scenarios$true_negatives ==
        
        powerbi_mc_scenarios$observations
    ),
    
    all(
      
      abs(
        mc_distribution_totals$
          empirical_probability_sum - 1
      ) < 1e-10
    ),
    
    all(
      
      abs(
        mc_distribution_totals$
          theoretical_probability_sum - 1
      ) < 1e-10
    ),
    
    all(
      
      mc_distribution_totals$total_frequency ==
        replications_per_scenario
    ),
    
    all(mc_powerbi_roundtrip$passed),
    
    all(mc_rds_validation$passed)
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

print(
  
  mc_powerbi_validation,
  
  n = Inf,
  
  width = Inf
)

stopifnot(
  all(mc_powerbi_validation$passed)
)

write_csv(
  
  mc_powerbi_validation,
  
  "outputs/tables/monte_carlo/mc_powerbi_validation.csv"
)


# 19. Consolidate project-wide quality assurance ------------

project_quality_master <- bind_rows(
  
  project_quality_summary %>%
    transmute(
      
      project_stage = "Case study",
      
      test_category,
      
      total_checks = total_tests,
      
      passed_checks = passed_tests
    ),
  
  tibble(
    
    project_stage = "Case study",
    
    test_category = "Power BI export validation",
    
    total_checks =
      nrow(powerbi_export_validation),
    
    passed_checks =
      sum(powerbi_export_validation$passed)
  ),
  
  mc_quality_summary %>%
    transmute(
      
      project_stage = "Monte Carlo",
      
      test_category,
      
      total_checks,
      
      passed_checks
    ),
  
  tibble(
    
    project_stage = "Monte Carlo export",
    
    test_category = c(
      
      "Complete RDS round-trip validation",
      
      "Power BI CSV round-trip validation",
      
      "Power BI analytical consistency"
    ),
    
    total_checks = c(
      
      nrow(mc_rds_validation),
      
      nrow(mc_powerbi_roundtrip),
      
      nrow(mc_powerbi_validation)
    ),
    
    passed_checks = c(
      
      sum(mc_rds_validation$passed),
      
      sum(mc_powerbi_roundtrip$passed),
      
      sum(mc_powerbi_validation$passed)
    )
  )
  
) %>%
  mutate(
    
    nonpassing_checks =
      total_checks - passed_checks,
    
    pass_rate =
      passed_checks / total_checks,
    
    status = if_else(
      nonpassing_checks == 0,
      "PASS",
      "REVIEW"
    )
  )

print(
  
  project_quality_master,
  
  n = Inf,
  
  width = Inf
)

View(project_quality_master)

stopifnot(
  all(project_quality_master$status == "PASS")
)

write_csv(
  
  project_quality_master,
  
  "outputs/tables/project_quality_master.csv"
)


# 20. Summarize project-wide validation ----------------------

project_quality_totals <-
  project_quality_master %>%
  
  group_by(project_stage) %>%
  
  summarise(
    
    total_checks = sum(total_checks),
    
    passed_checks = sum(passed_checks),
    
    nonpassing_checks = sum(nonpassing_checks),
    
    pass_rate = passed_checks / total_checks,
    
    .groups = "drop"
  )

print(
  
  project_quality_totals,
  
  width = Inf
)

View(project_quality_totals)

write_csv(
  
  project_quality_totals,
  
  "outputs/tables/project_quality_totals.csv"
)


# 21. Verify additional audit report exports -----------------

mc_audit_paths <- c(
  
  "outputs/tables/monte_carlo/mc_export_manifest.csv",
  
  "outputs/tables/monte_carlo/mc_rds_validation.csv",
  
  "outputs/tables/monte_carlo/mc_powerbi_roundtrip.csv",
  
  "outputs/tables/monte_carlo/mc_powerbi_validation.csv",
  
  "outputs/tables/project_quality_master.csv",
  
  "outputs/tables/project_quality_totals.csv"
)

stopifnot(
  
  all(file.exists(mc_audit_paths)),
  
  all(file.info(mc_audit_paths)$size > 0)
)


# 22. Final Monte Carlo export summary -----------------------

message(
  
  "\n",
  "====================================================\n",
  "RECON | MONTE CARLO EXPERIMENTAL EXPORT\n",
  "====================================================\n",
  
  "Unique simulated observations: ",
  comma(nrow(mc_simulation)), "\n",
  
  "Monitoring evaluations: ",
  comma(nrow(mc_evaluation)), "\n",
  
  "Represented payments: ",
  comma(
    mc_dataset_summary$total_simulated_payments
  ), "\n",
  
  "Complete RDS datasets: ",
  length(mc_rds_exports), "\n",
  
  "Analytical CSV reports: ",
  length(mc_csv_exports), "\n",
  
  "Power BI datasets: ",
  length(powerbi_mc_exports), "\n",
  
  "Primary files exported: ",
  sum(mc_export_manifest$exported),
  "/",
  nrow(mc_export_manifest), "\n",
  
  "Additional audit reports: ",
  length(mc_audit_paths), "\n",
  
  "Primary export size (MB): ",
  round(sum(mc_export_manifest$size_mb), 2),
  "\n",
  
  "RDS round-trip validation: ",
  sum(mc_rds_validation$passed),
  "/",
  nrow(mc_rds_validation), "\n",
  
  "Power BI CSV round-trips: ",
  sum(mc_powerbi_roundtrip$passed),
  "/",
  nrow(mc_powerbi_roundtrip), "\n",
  
  "Analytical consistency checks: ",
  sum(mc_powerbi_validation$passed),
  "/",
  nrow(mc_powerbi_validation), "\n",
  
  "Project-wide quality checks: ",
  sum(project_quality_master$passed_checks),
  "/",
  sum(project_quality_master$total_checks), "\n",
  
  "Overall status: SUCCESS\n",
  
  "====================================================\n",
  "Stage 6 completed successfully.\n",
  "Ready for statistical performance evaluation.\n",
  "===================================================="
)

View(mc_export_manifest)