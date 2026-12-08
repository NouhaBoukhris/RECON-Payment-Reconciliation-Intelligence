
# ============================================================
# PROJECT: Payment Reconciliation Monitoring Using SPC
# SCRIPT: 03_data_validation.R
# PURPOSE: Automated data quality and integrity validation
# DATA SOURCE: Synthetic payment reconciliation data
# ============================================================


# 1. Load required libraries ---------------------------------

library(tidyverse)


# 2. Load generated data -------------------------------------

source("R/01_generate_baseline.R")


# 3. Define validation requirements --------------------------

required_columns <- c(
  "day_id",
  "date",
  "phase",
  "transfers_due",
  "true_probability",
  "unmatched_count",
  "is_constructed",
  "matched_count",
  "unmatched_rate",
  "reconciliation_rate"
)

# Columns that must never contain missing values

mandatory_columns <- setdiff(
  required_columns,
  "true_probability"
)

# Numerical tolerance for floating-point comparisons

tolerance <- 1e-10


# 4. Define reusable validation function ---------------------

validate_reconciliation <- function(daily_reconciliation) {
  
  # Stop early if required columns are missing
  
  stopifnot(
    all(required_columns %in% names(daily_reconciliation))
  )
  
  # Create validation results
  
  validation_results <- tibble(
    
    check_id = 1:15,
    
    dimension = c(
      "Completeness",
      "Completeness",
      "Uniqueness",
      "Uniqueness",
      "Validity",
      "Validity",
      "Validity",
      "Validity",
      "Consistency",
      "Consistency",
      "Consistency",
      "Consistency",
      "Integrity",
      "Integrity",
      "Integrity"
    ),
    
    check_name = c(
      "Correct number of observations",
      "No missing mandatory values",
      "Unique day identifiers",
      "Unique observation dates",
      "Positive integer transaction volumes",
      "Valid unmatched payment counts",
      "Valid matched payment counts",
      "Rates between zero and one",
      "Matched and unmatched counts reconcile",
      "Unmatched rate calculation is correct",
      "Reconciliation rate calculation is correct",
      "Both rates sum to one",
      "Correct baseline and monitoring periods",
      "Constructed observations correctly identified",
      "Simulation probabilities correctly recorded"
    ),
    
    passed = c(
      
      # Check 1: Correct number of observations
      
      nrow(daily_reconciliation) == n_days,
      
      
      # Check 2: No missing mandatory values
      
      !anyNA(daily_reconciliation[mandatory_columns]),
      
      
      # Check 3: Unique day identifiers
      
      anyDuplicated(daily_reconciliation$day_id) == 0,
      
      
      # Check 4: Unique observation dates
      
      anyDuplicated(daily_reconciliation$date) == 0,
      
      
      # Check 5: Positive integer transaction volumes
      
      all(
        is.finite(daily_reconciliation$transfers_due) &
          daily_reconciliation$transfers_due > 0 &
          daily_reconciliation$transfers_due %% 1 == 0
      ),
      
      
      # Check 6: Valid unmatched payment counts
      
      all(
        is.finite(daily_reconciliation$unmatched_count) &
          daily_reconciliation$unmatched_count >= 0 &
          daily_reconciliation$unmatched_count <=
          daily_reconciliation$transfers_due &
          daily_reconciliation$unmatched_count %% 1 == 0
      ),
      
      
      # Check 7: Valid matched payment counts
      
      all(
        is.finite(daily_reconciliation$matched_count) &
          daily_reconciliation$matched_count >= 0 &
          daily_reconciliation$matched_count <=
          daily_reconciliation$transfers_due &
          daily_reconciliation$matched_count %% 1 == 0
      ),
      
      
      # Check 8: Rates between zero and one
      
      all(
        between(
          daily_reconciliation$unmatched_rate, 0, 1
        ) &
          between(
            daily_reconciliation$reconciliation_rate, 0, 1
          )
      ),
      
      
      # Check 9: Financial count consistency
      
      all(
        daily_reconciliation$matched_count +
          daily_reconciliation$unmatched_count ==
          daily_reconciliation$transfers_due
      ),
      
      
      # Check 10: Correct unmatched rate
      
      all(
        abs(
          daily_reconciliation$unmatched_rate -
            daily_reconciliation$unmatched_count /
            daily_reconciliation$transfers_due
        ) < tolerance
      ),
      
      
      # Check 11: Correct reconciliation rate
      
      all(
        abs(
          daily_reconciliation$reconciliation_rate -
            daily_reconciliation$matched_count /
            daily_reconciliation$transfers_due
        ) < tolerance
      ),
      
      
      # Check 12: Both rates sum to one
      
      all(
        abs(
          daily_reconciliation$unmatched_rate +
            daily_reconciliation$reconciliation_rate - 1
        ) < tolerance
      ),
      
      
      # Check 13: Correct dates and phase classification
      
      identical(
        daily_reconciliation$day_id,
        seq_len(n_days)
      ) &&
        all(
          daily_reconciliation$date ==
            start_date + daily_reconciliation$day_id - 1
        ) &&
        all(
          daily_reconciliation$phase ==
            if_else(
              daily_reconciliation$day_id <= baseline_days,
              "Baseline",
              "Monitoring"
            )
        ),
      
      
      # Check 14: Constructed observations correctly identified
      
      all(
        daily_reconciliation$is_constructed ==
          (daily_reconciliation$day_id %in% c(36L, 43L))
      ),
      
      
      # Check 15: Simulation probabilities correctly recorded
      
      all(
        is.na(
          daily_reconciliation$true_probability[
            daily_reconciliation$is_constructed
          ]
        )
      ) &&
        all(
          daily_reconciliation$true_probability[
            !daily_reconciliation$is_constructed
          ] == baseline_probability
        )
    )
  ) %>%
    mutate(
      passed = coalesce(passed, FALSE),
      status = if_else(passed, "PASS", "FAIL")
    )
  
  return(validation_results)
}


# 5. Validate the original dataset ---------------------------

validation_results <- validate_reconciliation(
  daily_reconciliation
)

print(
  validation_results,
  n = Inf,
  width = Inf
)

View(validation_results)


# 6. Summarize data quality results --------------------------

quality_summary <- validation_results %>%
  summarise(
    total_checks = n(),
    
    passed_checks = sum(passed),
    
    failed_checks = sum(!passed),
    
    pass_rate = mean(passed),
    
    overall_status = if_else(
      all(passed),
      "VALIDATED",
      "VALIDATION FAILED"
    )
  )

print(quality_summary, width = Inf)

View(quality_summary)


# 7. Enforce the initial data quality gate --------------------

if (!all(validation_results$passed)) {
  
  print(
    validation_results %>%
      filter(!passed)
  )
  
  stop(
    "Data validation failed. Resolve errors before analysis."
  )
  
} else {
  
  message(
    "SUCCESS: All 15 data quality checks passed."
  )
}


# 8. Negative testing ----------------------------------------
# Deliberately introduce errors into temporary datasets.
# The original analytical dataset remains unchanged.


# Test 1: Impossible unmatched payment count

test_invalid_count <- daily_reconciliation

test_invalid_count$unmatched_count[1] <-
  test_invalid_count$transfers_due[1] + 1L


# Test 2: Duplicate day identifier

test_duplicate <- daily_reconciliation

test_duplicate$day_id[2] <-
  test_duplicate$day_id[1]


# Test 3: Missing mandatory value

test_missing <- daily_reconciliation

test_missing$unmatched_count[1] <- NA_integer_


# Test 4: Incorrect unmatched rate

test_invalid_rate <- daily_reconciliation

test_invalid_rate$unmatched_rate[1] <- 0.99


# Test 5: Incorrect phase classification

test_invalid_phase <- daily_reconciliation

test_invalid_phase$phase[1] <- "Monitoring"


# Test 6: Incorrect simulation probability

test_invalid_probability <- daily_reconciliation

test_invalid_probability$true_probability[1] <- 0.06


# 9. Evaluate negative test results --------------------------

negative_tests <- list(
  invalid_count = test_invalid_count,
  duplicate_id = test_duplicate,
  missing_value = test_missing,
  invalid_rate = test_invalid_rate,
  invalid_phase = test_invalid_phase,
  invalid_probability = test_invalid_probability
)

# Specific validation rule expected to detect each error

expected_check_ids <- c(
  6L,
  3L,
  2L,
  10L,
  13L,
  15L
)

# Execute each negative test

negative_test_results <- map_dfr(
  seq_along(negative_tests),
  
  function(i) {
    
    result <- validate_reconciliation(
      negative_tests[[i]]
    )
    
    failed_rules <- result %>%
      filter(!passed)
    
    error_found <-
      expected_check_ids[i] %in% failed_rules$check_id
    
    tibble(
      test_case = names(negative_tests)[i],
      
      expected_check_id = expected_check_ids[i],
      
      failed_checks = nrow(failed_rules),
      
      error_detected = error_found
    )
  }
) %>%
  mutate(
    test_status = if_else(
      error_detected,
      "PASS",
      "FAIL"
    )
  )

print(
  negative_test_results,
  n = Inf,
  width = Inf
)

View(negative_test_results)

# Confirm that all deliberate errors were detected

stopifnot(
  all(negative_test_results$error_detected)
)

message(
  "SUCCESS: All 6 negative tests passed."
)


# 10. Test simulation reproducibility ------------------------

# Preserve the original dataset

original_dataset <- daily_reconciliation

# Regenerate the dataset using the original script

source("R/01_generate_baseline.R")

# Compare the original and regenerated datasets

reproducibility_result <- tibble(
  
  test_name = "Identical dataset after regeneration",
  
  passed = identical(
    original_dataset,
    daily_reconciliation
  )
  
) %>%
  mutate(
    status = if_else(
      passed,
      "PASS",
      "FAIL"
    )
  )

print(reproducibility_result, width = Inf)

View(reproducibility_result)

stopifnot(
  all(reproducibility_result$passed)
)

message(
  "SUCCESS: Simulation reproducibility verified."
)


# 11. Create comprehensive testing summary ------------------

testing_summary <- tibble(
  
  test_category = c(
    "Data quality validation",
    "Negative testing",
    "Reproducibility testing"
  ),
  
  total_tests = c(
    nrow(validation_results),
    nrow(negative_test_results),
    nrow(reproducibility_result)
  ),
  
  passed_tests = c(
    sum(validation_results$passed),
    sum(negative_test_results$error_detected),
    sum(reproducibility_result$passed)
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

print(testing_summary, width = Inf)

View(testing_summary)


# 12. Final comprehensive quality gate -----------------------

stopifnot(
  all(validation_results$passed),
  all(negative_test_results$error_detected),
  all(reproducibility_result$passed)
)

message(
  "\n",
  "====================================================\n",
  "RECON | DATA QUALITY ASSURANCE\n",
  "====================================================\n",
  "Data quality checks:  ",
  sum(validation_results$passed), "/",
  nrow(validation_results), " passed\n",
  
  "Negative tests:       ",
  sum(negative_test_results$error_detected), "/",
  nrow(negative_test_results), " passed\n",
  
  "Reproducibility:      ",
  sum(reproducibility_result$passed), "/",
  nrow(reproducibility_result), " passed\n",
  
  "Total tests:          ",
  sum(testing_summary$passed_tests), "/",
  sum(testing_summary$total_tests), " passed\n",
  
  "Overall status:       VALIDATED\n",
  "====================================================\n",
  "Dataset ready for statistical process control.\n",
  "===================================================="
)
