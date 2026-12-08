
# ============================================================
# PROJECT: Payment Reconciliation Monitoring Using SPC
# SCRIPT: 08_export_spc_results.R
# PURPOSE: Export statistical and decision-support results
# DATA SOURCE: Validated synthetic reconciliation data
# ============================================================


# 1. Load required libraries ---------------------------------

library(tidyverse)
library(scales)


# 2. Execute the validated decision-support pipeline ---------

source("R/07_business_recommendations.R")

stopifnot(
  all(validation_results$passed),
  all(negative_test_results$error_detected),
  all(reproducibility_result$passed),
  all(qcc_validation$passed),
  all(decision_rule_tests$passed),
  all(decision_validation$passed)
)


# 3. Ensure export directories exist -------------------------

export_directories <- c(
  "data/processed",
  "outputs/tables",
  "powerbi",
  "documentation"
)

for (directory in export_directories) {
  
  dir.create(
    directory,
    recursive = TRUE,
    showWarnings = FALSE
  )
}


# 4. Prepare the consolidated monitoring dataset -------------

monitoring_dataset <- decision_support %>%
  arrange(day_id)

stopifnot(
  nrow(monitoring_dataset) == n_days,
  
  anyDuplicated(monitoring_dataset$day_id) == 0,
  
  sum(monitoring_dataset$transfers_due) ==
    overall_kpis$total_transfers,
  
  sum(monitoring_dataset$unmatched_count) ==
    overall_kpis$total_unmatched
)

print(
  monitoring_dataset,
  n = 5,
  width = Inf
)


# 5. Export processed analytical datasets --------------------

write_csv(
  spc_data,
  "data/processed/spc_results.csv"
)

write_csv(
  monitoring_dataset,
  "data/processed/monitoring_dataset.csv"
)


# 6. Export statistical reports ------------------------------

write_csv(
  baseline_statistics,
  "outputs/tables/baseline_statistics.csv"
)

write_csv(
  baseline_assessment,
  "outputs/tables/baseline_assessment.csv"
)

write_csv(
  monitoring_summary,
  "outputs/tables/monitoring_summary.csv"
)

write_csv(
  flagged_days,
  "outputs/tables/flagged_days.csv"
)

write_csv(
  business_comparison,
  "outputs/tables/business_comparison.csv"
)


# 7. Export independent statistical validation --------------

write_csv(
  qcc_comparison,
  "outputs/tables/qcc_comparison.csv"
)

write_csv(
  qcc_validation,
  "outputs/tables/qcc_validation.csv"
)

write_csv(
  qcc_validation_summary,
  "outputs/tables/qcc_validation_summary.csv"
)


# 8. Export business decision-support reports ----------------

write_csv(
  action_register,
  "outputs/tables/action_register.csv"
)

write_csv(
  action_summary,
  "outputs/tables/action_summary.csv"
)

write_csv(
  management_kpis,
  "outputs/tables/management_kpis.csv"
)

write_csv(
  management_comparison,
  "outputs/tables/management_comparison.csv"
)

write_csv(
  decision_rule_tests,
  "outputs/tables/decision_rule_tests.csv"
)

write_csv(
  decision_validation,
  "outputs/tables/decision_validation.csv"
)


# 9. Document statistical and business assumptions ----------

model_parameters <- tibble(
  
  parameter = c(
    "total_observation_days",
    "baseline_days",
    "monitoring_days",
    "simulation_probability",
    "estimated_baseline_rate",
    "sigma_multiplier",
    "daily_workload_capacity"
  ),
  
  value = c(
    n_days,
    baseline_days,
    monitoring_days,
    baseline_probability,
    p_bar,
    sigma_multiplier,
    workload_capacity
  ),
  
  category = c(
    "Simulation design",
    "Simulation design",
    "Simulation design",
    "Simulation assumption",
    "Estimated statistical parameter",
    "Statistical design",
    "Business assumption"
  ),
  
  description = c(
    "Total number of synthetic daily observations",
    "Days used to estimate baseline performance",
    "Days used for prospective monitoring",
    "True probability used in stable simulation",
    "Volume-weighted rate estimated from Phase I",
    "Number of standard errors defining limits",
    "Illustrative daily investigation capacity"
  )
)

write_csv(
  model_parameters,
  "documentation/model_parameters.csv"
)


# 10. Create a consolidated quality assurance report ---------

project_quality_summary <- tibble(
  
  test_category = c(
    "Data quality validation",
    "Negative testing",
    "Reproducibility testing",
    "CSV round-trip consistency",
    "Imported data validation",
    "Independent QCC validation",
    "Business decision rule testing",
    "Business decision validation"
  ),
  
  total_tests = c(
    nrow(validation_results),
    nrow(negative_test_results),
    nrow(reproducibility_result),
    nrow(roundtrip_result),
    nrow(imported_validation),
    nrow(qcc_validation),
    nrow(decision_rule_tests),
    nrow(decision_validation)
  ),
  
  passed_tests = c(
    sum(validation_results$passed),
    sum(negative_test_results$error_detected),
    sum(reproducibility_result$passed),
    sum(roundtrip_result$passed),
    sum(imported_validation$passed),
    sum(qcc_validation$passed),
    sum(decision_rule_tests$passed),
    sum(decision_validation$passed)
  )
  
) %>%
  mutate(
    
    failed_tests = total_tests - passed_tests,
    
    pass_rate = passed_tests / total_tests,
    
    status = if_else(
      failed_tests == 0,
      "PASS",
      "FAIL"
    )
  )

stopifnot(
  all(project_quality_summary$status == "PASS")
)

write_csv(
  project_quality_summary,
  "outputs/tables/project_quality_summary.csv"
)

print(
  project_quality_summary,
  n = Inf,
  width = Inf
)

View(project_quality_summary)


# 11. Prepare Power BI-ready data ----------------------------

# Retain numeric rates rather than formatted percentages.
# Exclude simulation-only probability from the business table.

powerbi_daily_monitoring <- monitoring_dataset %>%
  select(-true_probability)

write_csv(
  powerbi_daily_monitoring,
  "powerbi/daily_monitoring.csv"
)


# Export monitoring action register

write_csv(
  action_register,
  "powerbi/action_register.csv"
)


# Create a calendar dimension

dim_date <- tibble(
  
  date = seq.Date(
    from = min(monitoring_dataset$date),
    to = max(monitoring_dataset$date),
    by = "day"
  )
  
) %>%
  mutate(
    
    year = lubridate::year(date),
    
    month_number = lubridate::month(date),
    
    month_name = month.name[month_number],
    
    year_month = format(date, "%Y-%m"),
    
    day_of_month = lubridate::day(date),
    
    day_of_week = lubridate::wday(
      date,
      week_start = 1
    ),
    
    day_name = c(
      "Monday",
      "Tuesday",
      "Wednesday",
      "Thursday",
      "Friday",
      "Saturday",
      "Sunday"
    )[day_of_week],
    
    is_weekend = day_of_week >= 6
  )

stopifnot(
  anyDuplicated(dim_date$date) == 0,
  
  all(
    powerbi_daily_monitoring$date %in%
      dim_date$date
  )
)

write_csv(
  dim_date,
  "powerbi/dim_date.csv"
)


# 12. Record the analytical environment ----------------------

writeLines(
  capture.output(sessionInfo()),
  "documentation/session_info.txt"
)


# 13. Verify all exported files -------------------------------

spc_expected_exports <- c(
  
  "data/processed/spc_results.csv",
  "data/processed/monitoring_dataset.csv",
  
  "outputs/tables/baseline_statistics.csv",
  "outputs/tables/baseline_assessment.csv",
  "outputs/tables/monitoring_summary.csv",
  "outputs/tables/flagged_days.csv",
  "outputs/tables/business_comparison.csv",
  
  "outputs/tables/qcc_comparison.csv",
  "outputs/tables/qcc_validation.csv",
  "outputs/tables/qcc_validation_summary.csv",
  
  "outputs/tables/action_register.csv",
  "outputs/tables/action_summary.csv",
  "outputs/tables/management_kpis.csv",
  "outputs/tables/management_comparison.csv",
  "outputs/tables/decision_rule_tests.csv",
  "outputs/tables/decision_validation.csv",
  
  "documentation/model_parameters.csv",
  
  "outputs/tables/project_quality_summary.csv",
  
  "powerbi/daily_monitoring.csv",
  "powerbi/action_register.csv",
  "powerbi/dim_date.csv",
  
  "documentation/session_info.txt"
)

spc_export_manifest <- tibble(
  
  file_path = spc_expected_exports,
  
  exists = file.exists(spc_expected_exports),
  
  size_bytes = file.info(
    spc_expected_exports
  )$size
  
) %>%
  mutate(
    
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
  spc_export_manifest,
  n = Inf,
  width = Inf
)

stopifnot(
  all(spc_export_manifest$exported)
)

write_csv(
  spc_export_manifest,
  "outputs/tables/spc_export_manifest.csv"
)


# 14. Verify Power BI dataset round-trip ---------------------

powerbi_import <- read_csv(
  
  "powerbi/daily_monitoring.csv",
  
  col_types = cols(
    .default = col_guess(),
    date = col_date()
  ),
  
  show_col_types = FALSE
)

powerbi_export_validation <- tibble(
  
  check_name = c(
    "No CSV parsing problems",
    "Correct number of observations",
    "Correct number of columns",
    "Unique observation identifiers",
    "Total transfers preserved",
    "Total unmatched payments preserved",
    "Statistical signals preserved",
    "Capacity exceedances preserved",
    "Exported values match original dataset"
  ),
  
  passed = c(
    
    nrow(problems(powerbi_import)) == 0,
    
    nrow(powerbi_import) ==
      nrow(powerbi_daily_monitoring),
    
    ncol(powerbi_import) ==
      ncol(powerbi_daily_monitoring),
    
    anyDuplicated(powerbi_import$day_id) == 0,
    
    sum(powerbi_import$transfers_due) ==
      sum(powerbi_daily_monitoring$transfers_due),
    
    sum(powerbi_import$unmatched_count) ==
      sum(powerbi_daily_monitoring$unmatched_count),
    
    sum(powerbi_import$is_signal) ==
      sum(powerbi_daily_monitoring$is_signal),
    
    sum(powerbi_import$high_workload) ==
      sum(powerbi_daily_monitoring$high_workload),
    
    isTRUE(
      all.equal(
        as.data.frame(powerbi_import),
        as.data.frame(powerbi_daily_monitoring),
        tolerance = 1e-10
      )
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

print(
  powerbi_export_validation,
  n = Inf,
  width = Inf
)

stopifnot(
  all(powerbi_export_validation$passed)
)

write_csv(
  powerbi_export_validation,
  "outputs/tables/powerbi_export_validation.csv"
)


# 15. Final execution summary --------------------------------

message(
  "\n",
  "====================================================\n",
  "RECON | STATISTICAL RESULTS EXPORT\n",
  "====================================================\n",
  
  "Daily observations: ",
  nrow(monitoring_dataset), "\n",
  
  "Eligible payments: ",
  sum(monitoring_dataset$transfers_due), "\n",
  
  "Primary files exported: ",
  sum(spc_export_manifest$exported),
  "/",
  nrow(spc_export_manifest), "\n",
  
  "Cumulative quality checks: ",
  sum(project_quality_summary$passed_tests),
  "/",
  sum(project_quality_summary$total_tests), "\n",
  
  "Power BI export checks: ",
  sum(powerbi_export_validation$passed),
  "/",
  nrow(powerbi_export_validation), "\n",
  
  "Overall status: SUCCESS\n",
  
  "====================================================\n",
  "Stage 5 completed successfully.\n",
  "Ready for Monte Carlo simulation.\n",
  "===================================================="
)

View(spc_export_manifest)
