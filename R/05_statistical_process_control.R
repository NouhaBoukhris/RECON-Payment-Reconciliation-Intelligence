
# ============================================================
# PROJECT: Payment Reconciliation Monitoring Using SPC
# SCRIPT: 05_statistical_process_control.R
# PURPOSE: Calculate volume-adjusted p-chart control limits
# DATA SOURCE: Validated synthetic reconciliation data
# ============================================================


# 1. Load required libraries ---------------------------------

library(tidyverse)
library(scales)


# 2. Execute the validated data pipeline ---------------------

source("R/04_export_data.R")

# Use the validated and re-imported analytical dataset

spc_data <- imported_reconciliation


# 3. Define SPC parameters -----------------------------------

sigma_multiplier <- 3

tolerance <- 1e-10


# 4. Extract Phase I baseline observations -------------------

baseline_data <- spc_data %>%
  filter(phase == "Baseline")

stopifnot(
  nrow(baseline_data) == baseline_days,
  !any(baseline_data$is_constructed)
)


# 5. Estimate the baseline unmatched proportion --------------

baseline_statistics <- baseline_data %>%
  summarise(
    baseline_days = n(),
    baseline_transfers = sum(transfers_due),
    baseline_unmatched = sum(unmatched_count),
    baseline_rate =
      baseline_unmatched / baseline_transfers
  )

p_bar <- baseline_statistics$baseline_rate

stopifnot(
  is.finite(p_bar),
  p_bar > 0,
  p_bar < 1
)

print(baseline_statistics, width = Inf)


# 6. Calculate volume-adjusted control limits ----------------

spc_data <- spc_data %>%
  mutate(
    
    # Fixed center line estimated from Phase I
    
    center_line = p_bar,
    
    # Standard error based on daily transaction volume
    
    standard_error = sqrt(
      center_line * (1 - center_line) /
        transfers_due
    ),
    
    # Lower control limit
    
    lcl = pmax(
      0,
      center_line -
        sigma_multiplier * standard_error
    ),
    
    # Upper control limit
    
    ucl = pmin(
      1,
      center_line +
        sigma_multiplier * standard_error
    ),
    
    # Expected number of unmatched payments
    
    expected_unmatched =
      transfers_due * center_line,
    
    # Standardized deviation from the baseline
    
    z_score =
      (unmatched_rate - center_line) /
      standard_error
  )


# 7. Validate calculated control limits ----------------------

stopifnot(
  
  all(is.finite(spc_data$standard_error)),
  
  all(spc_data$standard_error > 0),
  
  all(spc_data$lcl >= 0),
  
  all(spc_data$ucl <= 1),
  
  all(spc_data$lcl <= spc_data$center_line),
  
  all(spc_data$ucl >= spc_data$center_line),
  
  all(spc_data$lcl <= spc_data$ucl),
  
  all(
    abs(spc_data$center_line - p_bar) <
      tolerance
  )
)


# 8. Inspect constructed business examples -------------------

spc_comparison <- spc_data %>%
  filter(is_constructed) %>%
  select(
    day_id,
    transfers_due,
    unmatched_count,
    expected_unmatched,
    unmatched_rate,
    center_line,
    standard_error,
    lcl,
    ucl,
    z_score
  )

print(spc_comparison, width = Inf)

View(spc_comparison)


# 9. Create readable verification table ----------------------

spc_verification <- spc_comparison %>%
  transmute(
    day_id,
    transfers_due,
    unmatched_count,
    
    expected_unmatched =
      round(expected_unmatched, 2),
    
    observed_rate =
      percent(unmatched_rate, accuracy = 0.01),
    
    baseline_rate =
      percent(center_line, accuracy = 0.01),
    
    lower_limit =
      percent(lcl, accuracy = 0.01),
    
    upper_limit =
      percent(ucl, accuracy = 0.01),
    
    z_score = round(z_score, 3)
  )

print(spc_verification, width = Inf)

View(spc_verification)


# 10. Final execution message --------------------------------

message(
  "\n",
  "====================================================\n",
  "RECON | STATISTICAL PROCESS CONTROL\n",
  "====================================================\n",
  "Baseline observations: ", nrow(baseline_data), "\n",
  "Estimated baseline: ",
  percent(p_bar, accuracy = 0.0001), "\n",
  "Sigma multiplier: ", sigma_multiplier, "\n",
  "Control limits calculated: ", nrow(spc_data), "\n",
  "Calculation checks: PASS\n",
  "===================================================="
)


# 11. Classify statistical signals ---------------------------

spc_data <- spc_data %>%
  mutate(
    
    # Classify each observation
    
    signal_status = case_when(
      unmatched_rate > ucl ~ "High signal",
      unmatched_rate < lcl ~ "Low signal",
      TRUE ~ "Within limits"
    ),
    
    # Binary statistical signal indicator
    
    is_signal = signal_status != "Within limits",
    
    # Difference between observed and expected counts
    
    excess_unmatched =
      unmatched_count - expected_unmatched,
    
    # Difference from baseline in percentage points
    
    rate_deviation_pp =
      (unmatched_rate - center_line) * 100,
    
    # Observed rate relative to the baseline
    
    rate_ratio =
      unmatched_rate / center_line
  )

# Verify signal classification against the Z-score

stopifnot(
  all(
    spc_data$is_signal ==
      (abs(spc_data$z_score) > sigma_multiplier)
  )
)

# Inspect all statistical signals

flagged_days <- spc_data %>%
  filter(is_signal) %>%
  select(
    day_id,
    date,
    phase,
    transfers_due,
    unmatched_count,
    expected_unmatched,
    unmatched_rate,
    lcl,
    ucl,
    z_score,
    signal_status,
    is_constructed
  )

print(flagged_days, n = Inf, width = Inf)

View(flagged_days)


# 12. Assess Phase I baseline stability ----------------------

baseline_assessment <- spc_data %>%
  filter(phase == "Baseline") %>%
  summarise(
    
    total_days = n(),
    
    high_signals =
      sum(signal_status == "High signal"),
    
    low_signals =
      sum(signal_status == "Low signal"),
    
    total_signals = sum(is_signal),
    
    signal_rate = mean(is_signal),
    
    minimum_z_score = min(z_score),
    
    maximum_z_score = max(z_score),
    
    assessment = if_else(
      total_signals == 0,
      "No three-sigma signals detected",
      "Baseline requires investigation"
    )
  )

print(baseline_assessment, width = Inf)

View(baseline_assessment)

if (baseline_assessment$total_signals > 0) {
  
  warning(
    "Baseline contains statistical signals. ",
    "Investigate before interpreting monitoring results."
  )
  
} else {
  
  message(
    "Phase I: No three-sigma signals detected."
  )
  
}


# 13. Summarize Phase II monitoring results ------------------

monitoring_summary <- spc_data %>%
  filter(phase == "Monitoring") %>%
  summarise(
    
    monitoring_days = n(),
    
    total_transfers = sum(transfers_due),
    
    total_unmatched = sum(unmatched_count),
    
    overall_unmatched_rate =
      total_unmatched / total_transfers,
    
    high_signals =
      sum(signal_status == "High signal"),
    
    low_signals =
      sum(signal_status == "Low signal"),
    
    total_signals = sum(is_signal),
    
    days_within_limits = sum(!is_signal),
    
    signal_rate = mean(is_signal),
    
    first_signal_day = if (any(is_signal)) {
      min(day_id[is_signal])
    } else {
      NA_integer_
    }
  )

print(monitoring_summary, width = Inf)

View(monitoring_summary)


# 14. Compare constructed business examples -----------------

business_comparison <- spc_data %>%
  filter(is_constructed) %>%
  transmute(
    
    day_id,
    date,
    transfers_due,
    unmatched_count,
    
    expected_unmatched =
      round(expected_unmatched, 2),
    
    excess_unmatched =
      round(excess_unmatched, 2),
    
    unmatched_rate =
      percent(unmatched_rate, accuracy = 0.01),
    
    lower_limit =
      percent(lcl, accuracy = 0.01),
    
    upper_limit =
      percent(ucl, accuracy = 0.01),
    
    rate_deviation_pp =
      round(rate_deviation_pp, 3),
    
    rate_ratio = round(rate_ratio, 2),
    
    z_score = round(z_score, 3),
    
    signal_status
  )

print(business_comparison, width = Inf)

View(business_comparison)


# 15. Final signal detection summary -------------------------

message(
  "\n",
  "====================================================\n",
  "RECON | STATISTICAL SIGNAL DETECTION\n",
  "====================================================\n",
  
  "Baseline observations: ",
  baseline_assessment$total_days, "\n",
  
  "Baseline signals:      ",
  baseline_assessment$total_signals, "\n",
  
  "Monitoring days:       ",
  monitoring_summary$monitoring_days, "\n",
  
  "High signals:          ",
  monitoring_summary$high_signals, "\n",
  
  "Low signals:           ",
  monitoring_summary$low_signals, "\n",
  
  "Days within limits:    ",
  monitoring_summary$days_within_limits, "\n",
  
  "Monitoring signal rate: ",
  percent(
    monitoring_summary$signal_rate,
    accuracy = 0.1
  ), "\n",
  
  "First signal day:      ",
  monitoring_summary$first_signal_day, "\n",
  
  "===================================================="
)


# 16. Independent validation using QCC -----------------------

library(qcc)

# Record the QCC package version

qcc_version <- as.character(packageVersion("qcc"))

# Separate baseline and monitoring observations

qcc_baseline_data <- spc_data %>%
  filter(phase == "Baseline") %>%
  arrange(day_id)

qcc_monitoring_data <- spc_data %>%
  filter(phase == "Monitoring") %>%
  arrange(day_id)

# Build a reference p-chart using baseline data only

qcc_baseline <- qcc::qcc(
  data = qcc_baseline_data$unmatched_count,
  sizes = qcc_baseline_data$transfers_due,
  type = "p",
  nsigmas = sigma_multiplier,
  plot = FALSE
)

# Extract independently estimated baseline parameters

qcc_center <- as.numeric(qcc_baseline$center)

qcc_std_dev <- as.numeric(qcc_baseline$std.dev)

# Calculate QCC limits for all daily transaction volumes
# Keep the baseline parameters fixed during monitoring

qcc_limits <- qcc::limits.p(
  center = qcc_center,
  std.dev = qcc_std_dev,
  sizes = spc_data$transfers_due,
  conf = sigma_multiplier
)

# Create a day-by-day comparison table

qcc_comparison <- spc_data %>%
  transmute(
    day_id,
    phase,
    transfers_due,
    unmatched_count,
    unmatched_rate,
    
    manual_center = center_line,
    qcc_center = qcc_center,
    
    manual_lcl = lcl,
    qcc_lcl = as.numeric(qcc_limits[, 1]),
    
    manual_ucl = ucl,
    qcc_ucl = as.numeric(qcc_limits[, 2]),
    
    center_difference =
      abs(manual_center - qcc_center),
    
    lcl_difference =
      abs(manual_lcl - qcc_lcl),
    
    ucl_difference =
      abs(manual_ucl - qcc_ucl),
    
    manual_signal = signal_status,
    
    qcc_signal = case_when(
      unmatched_rate > qcc_ucl ~ "High signal",
      unmatched_rate < qcc_lcl ~ "Low signal",
      TRUE ~ "Within limits"
    ),
    
    signal_agreement =
      manual_signal == qcc_signal
  )

print(qcc_comparison, n = 10, width = Inf)

View(qcc_comparison)


# 17. Summarize independent validation results ---------------

qcc_validation <- tibble(
  
  check_id = 1:5,
  
  validation_check = c(
    "Baseline center line agreement",
    "Binomial standard deviation agreement",
    "Lower control limits agreement",
    "Upper control limits agreement",
    "Statistical signal classification agreement"
  ),
  
  maximum_difference = c(
    max(qcc_comparison$center_difference),
    
    abs(
      qcc_std_dev -
        sqrt(p_bar * (1 - p_bar))
    ),
    
    max(qcc_comparison$lcl_difference),
    
    max(qcc_comparison$ucl_difference),
    
    sum(!qcc_comparison$signal_agreement)
  )
  
) %>%
  mutate(
    passed = maximum_difference < tolerance,
    
    status = if_else(
      passed,
      "PASS",
      "FAIL"
    )
  )

print(qcc_validation, n = Inf, width = Inf)

View(qcc_validation)


# 18. Create independent validation summary ------------------

qcc_validation_summary <- tibble(
  
  package = "qcc",
  
  package_version = qcc_version,
  
  observations_compared = nrow(qcc_comparison),
  
  total_checks = nrow(qcc_validation),
  
  passed_checks = sum(qcc_validation$passed),
  
  failed_checks = sum(!qcc_validation$passed),
  
  signal_agreement_rate =
    mean(qcc_comparison$signal_agreement),
  
  overall_status = if_else(
    all(qcc_validation$passed),
    "VALIDATED",
    "VALIDATION FAILED"
  )
)

print(qcc_validation_summary, width = Inf)

View(qcc_validation_summary)


# 19. Enforce statistical validation gate --------------------

stopifnot(
  all(qcc_validation$passed)
)

message(
  "\n",
  "====================================================\n",
  "RECON | INDEPENDENT STATISTICAL VALIDATION\n",
  "====================================================\n",
  
  "QCC package version: ",
  qcc_version, "\n",
  
  "Observations compared: ",
  nrow(qcc_comparison), "\n",
  
  "Validation checks: ",
  sum(qcc_validation$passed), "/",
  nrow(qcc_validation), "\n",
  
  "Signal agreement: ",
  percent(
    mean(qcc_comparison$signal_agreement),
    accuracy = 0.01
  ), "\n",
  
  "Overall status: VALIDATED\n",
  
  "====================================================\n",
  "Manual p-chart calculations verified against QCC.\n",
  "===================================================="
)
