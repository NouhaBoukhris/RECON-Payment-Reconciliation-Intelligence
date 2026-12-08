
# ============================================================
# PROJECT: Payment Reconciliation Monitoring Using SPC
# SCRIPT: 04_export_data.R
# PURPOSE: Export validated datasets and analytical reports
# DATA SOURCE: Synthetic payment reconciliation data
# ============================================================


# 1. Load required libraries ---------------------------------

library(tidyverse)


# 2. Execute the data validation pipeline --------------------

source("R/03_data_validation.R")

# Confirm that all tests passed before exporting

stopifnot(
  all(validation_results$passed),
  all(negative_test_results$error_detected),
  all(reproducibility_result$passed)
)


# 3. Ensure export directories exist -------------------------

export_directories <- c(
  "data/raw",
  "data/processed",
  "outputs/tables"
)

for (directory in export_directories) {
  dir.create(
    directory,
    recursive = TRUE,
    showWarnings = FALSE
  )
}


# 4. Export the original synthetic dataset -------------------

write_csv(
  stable_reconciliation,
  "data/raw/stable_reconciliation.csv"
)


# 5. Export the validated analytical dataset -----------------

write_csv(
  daily_reconciliation,
  "data/processed/daily_reconciliation.csv"
)


# 6. Export simulation parameters ----------------------------

write_csv(
  simulation_parameters,
  "outputs/tables/simulation_parameters.csv"
)


# 7. Export financial KPI reports ----------------------------

write_csv(
  overall_kpis,
  "outputs/tables/overall_kpis.csv"
)

write_csv(
  phase_kpis,
  "outputs/tables/phase_kpis.csv"
)


# 8. Export data quality reports -----------------------------

write_csv(
  validation_results,
  "outputs/tables/validation_results.csv"
)

write_csv(
  quality_summary,
  "outputs/tables/quality_summary.csv"
)

write_csv(
  negative_test_results,
  "outputs/tables/negative_test_results.csv"
)

write_csv(
  reproducibility_result,
  "outputs/tables/reproducibility_result.csv"
)

write_csv(
  testing_summary,
  "outputs/tables/testing_summary.csv"
)


# 9. Verify exported files -----------------------------------

expected_exports <- c(
  "data/raw/stable_reconciliation.csv",
  "data/processed/daily_reconciliation.csv",
  "outputs/tables/simulation_parameters.csv",
  "outputs/tables/overall_kpis.csv",
  "outputs/tables/phase_kpis.csv",
  "outputs/tables/validation_results.csv",
  "outputs/tables/quality_summary.csv",
  "outputs/tables/negative_test_results.csv",
  "outputs/tables/reproducibility_result.csv",
  "outputs/tables/testing_summary.csv"
)

export_manifest <- tibble(
  file_path = expected_exports,
  
  exists = file.exists(expected_exports),
  
  size_bytes = file.info(expected_exports)$size
  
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
  export_manifest,
  n = Inf,
  width = Inf
)

stopifnot(
  all(export_manifest$exported)
)


# 10. Verify exported data by re-importing -------------------

imported_reconciliation <- read_csv(
  "data/processed/daily_reconciliation.csv",
  
  col_types = cols(
    day_id = col_integer(),
    date = col_date(),
    phase = col_character(),
    transfers_due = col_integer(),
    true_probability = col_double(),
    unmatched_count = col_integer(),
    is_constructed = col_logical(),
    matched_count = col_integer(),
    unmatched_rate = col_double(),
    reconciliation_rate = col_double()
  ),
  
  show_col_types = FALSE
)

# Confirm that the CSV was parsed successfully

stopifnot(
  nrow(problems(imported_reconciliation)) == 0
)

# Compare exported and original data

roundtrip_result <- tibble(
  test_name = "CSV export and re-import consistency",
  
  passed = isTRUE(
    all.equal(
      as.data.frame(daily_reconciliation),
      as.data.frame(imported_reconciliation),
      tolerance = 1e-10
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

print(roundtrip_result, width = Inf)

stopifnot(
  all(roundtrip_result$passed)
)


# 11. Validate the imported dataset --------------------------

imported_validation <- validate_reconciliation(
  imported_reconciliation
)

stopifnot(
  all(imported_validation$passed)
)


# 12. Export the export verification reports ----------------

write_csv(
  export_manifest,
  "outputs/tables/export_manifest.csv"
)

write_csv(
  roundtrip_result,
  "outputs/tables/roundtrip_result.csv"
)


# 13. Final export summary -----------------------------------

message(
  "\n",
  "====================================================\n",
  "RECON | DATA EXPORT PIPELINE\n",
  "====================================================\n",
  
  "Primary files exported: ",
  sum(export_manifest$exported), "/",
  nrow(export_manifest), "\n",
  
  "CSV round-trip test:    ",
  roundtrip_result$status, "\n",
  
  "Imported data checks:   ",
  sum(imported_validation$passed), "/",
  nrow(imported_validation), "\n",
  
  "Overall status:         SUCCESS\n",
  
  "====================================================\n",
  "Validated data ready for statistical analysis.\n",
  "===================================================="
)

View(export_manifest)