
# ============================================================
# PROJECT: Payment Reconciliation Monitoring Using SPC
# SCRIPT: 07_business_recommendations.R
# PURPOSE: Translate statistical signals into business actions
# DATA SOURCE: Validated synthetic reconciliation data
# ============================================================


# 1. Load required libraries ---------------------------------

library(tidyverse)
library(scales)


# 2. Execute the validated SPC pipeline ----------------------

source("R/05_statistical_process_control.R")

stopifnot(
  all(qcc_validation$passed),
  baseline_assessment$total_signals == 0
)


# 3. Define business assumptions ----------------------------

# Illustrative daily investigation capacity.
# This is a business assumption, not a statistical limit.

workload_capacity <- 40L

stopifnot(
  workload_capacity > 0
)


# 4. Create a reusable business classification function -----

classify_action <- function(signal_status, high_workload) {
  
  case_when(
    
    signal_status == "High signal" & high_workload ~
      "Investigate and allocate resources",
    
    signal_status == "High signal" ~
      "Investigate deterioration",
    
    signal_status == "Low signal" & high_workload ~
      "Verify low signal and review capacity",
    
    signal_status == "Low signal" ~
      "Verify improvement or data completeness",
    
    high_workload ~
      "Capacity review",
    
    TRUE ~
      "Routine monitoring"
  )
}


# 5. Create the business decision-support dataset ------------

decision_support <- spc_data %>%
  mutate(
    
    # Operational capacity threshold
    
    workload_capacity = workload_capacity,
    
    # Workload classification
    
    high_workload =
      unmatched_count > workload_capacity,
    
    workload_status = if_else(
      high_workload,
      "Above capacity",
      "Within capacity"
    ),
    
    # Percentage of assumed investigation capacity used
    
    capacity_utilization =
      unmatched_count / workload_capacity,
    
    # Unmatched payments exceeding assumed capacity
    
    capacity_excess = pmax(
      0L,
      unmatched_count - workload_capacity
    ),
    
    # Business action classification
    
    recommended_action = classify_action(
      signal_status,
      high_workload
    ),
    
    # Proposed investigation priority
    
    priority = case_when(
      
      signal_status == "High signal" &
        high_workload ~ "P1 - Critical",
      
      signal_status == "High signal" ~
        "P2 - High",
      
      signal_status == "Low signal" |
        high_workload ~ "P3 - Review",
      
      TRUE ~ "P4 - Routine"
    ),
    
    # Statistical escalation indicator
    
    requires_investigation = is_signal,
    
    # Operational capacity review indicator
    
    requires_capacity_review = high_workload,
    
    # Suggested operational response
    
    action_detail = case_when(
      
      signal_status == "High signal" &
        high_workload ~
        
        paste(
          "Investigate reconciliation exceptions and",
          "processing logs. Review staffing capacity",
          "and prioritize the unmatched payment queue."
        ),
      
      signal_status == "High signal" ~
        
        paste(
          "Review reconciliation exceptions,",
          "processing logs and partner file delivery."
        ),
      
      signal_status == "Low signal" &
        high_workload ~
        
        paste(
          "Verify data completeness and possible",
          "process improvement. Review staffing capacity."
        ),
      
      signal_status == "Low signal" ~
        
        paste(
          "Verify data completeness and assess",
          "whether genuine improvement occurred."
        ),
      
      high_workload ~
        
        paste(
          "Review staffing capacity and prioritize",
          "the unmatched payment queue."
        ),
      
      TRUE ~
        
        "Continue routine reconciliation monitoring."
    ),
    
    # Suggested responsible team
    
    responsible_team = case_when(
      
      is_signal & high_workload ~
        "Reconciliation and Payment Operations",
      
      is_signal ~
        "Reconciliation and Data Quality",
      
      high_workload ~
        "Reconciliation Operations",
      
      TRUE ~
        "Reconciliation Operations"
    )
  )

print(decision_support, n = 5, width = Inf)


# 6. Create the monitoring action register -------------------

# Phase I observations are historical baseline records.
# Only Phase II exceptions enter the action register.

action_register <- decision_support %>%
  filter(
    phase == "Monitoring",
    requires_investigation |
      requires_capacity_review
  ) %>%
  arrange(
    priority,
    desc(abs(z_score))
  ) %>%
  select(
    day_id,
    date,
    transfers_due,
    unmatched_count,
    unmatched_rate,
    expected_unmatched,
    excess_unmatched,
    lcl,
    ucl,
    z_score,
    signal_status,
    workload_status,
    workload_capacity,
    capacity_utilization,
    capacity_excess,
    priority,
    recommended_action,
    action_detail,
    responsible_team,
    is_constructed
  )

print(action_register, n = Inf, width = Inf)

View(action_register)


# 7. Summarize management actions ---------------------------

action_summary <- decision_support %>%
  filter(phase == "Monitoring") %>%
  group_by(
    priority,
    recommended_action
  ) %>%
  summarise(
    
    observation_days = n(),
    
    total_transfers = sum(transfers_due),
    
    total_unmatched = sum(unmatched_count),
    
    statistical_signals = sum(is_signal),
    
    capacity_exceedances = sum(high_workload),
    
    .groups = "drop"
    
  ) %>%
  arrange(priority) %>%
  mutate(
    share_of_monitoring_days =
      observation_days / monitoring_days
  )

print(action_summary, width = Inf)

View(action_summary)


# 8. Calculate management decision KPIs ---------------------

management_kpis <- decision_support %>%
  filter(phase == "Monitoring") %>%
  summarise(
    
    monitoring_days = n(),
    
    statistical_investigation_days =
      sum(requires_investigation),
    
    capacity_review_days =
      sum(requires_capacity_review),
    
    combined_escalation_days =
      sum(
        requires_investigation &
          requires_capacity_review
      ),
    
    total_action_days =
      sum(
        requires_investigation |
          requires_capacity_review
      ),
    
    routine_monitoring_days =
      sum(
        !requires_investigation &
          !requires_capacity_review
      ),
    
    action_rate =
      total_action_days / monitoring_days,
    
    total_capacity_excess =
      sum(capacity_excess),
    
    maximum_capacity_utilization =
      max(capacity_utilization)
  )

print(management_kpis, width = Inf)

View(management_kpis)


# 9. Create management-friendly business comparison ----------

management_comparison <- decision_support %>%
  filter(is_constructed) %>%
  transmute(
    
    day_id,
    date,
    transfers_due,
    unmatched_count,
    
    unmatched_rate =
      percent(unmatched_rate, accuracy = 0.01),
    
    upper_control_limit =
      percent(ucl, accuracy = 0.01),
    
    z_score = round(z_score, 3),
    
    capacity_utilization =
      percent(capacity_utilization, accuracy = 1),
    
    capacity_excess,
    
    signal_status,
    workload_status,
    priority,
    recommended_action
  )

print(management_comparison, width = Inf)

View(management_comparison)


# 10. Test all business decision rules ----------------------

decision_rule_tests <- tibble(
  
  signal_status = rep(
    c(
      "Within limits",
      "High signal",
      "Low signal"
    ),
    each = 2
  ),
  
  high_workload = rep(
    c(FALSE, TRUE),
    times = 3
  ),
  
  expected_action = c(
    "Routine monitoring",
    "Capacity review",
    "Investigate deterioration",
    "Investigate and allocate resources",
    "Verify improvement or data completeness",
    "Verify low signal and review capacity"
  )
  
) %>%
  mutate(
    
    actual_action = classify_action(
      signal_status,
      high_workload
    ),
    
    passed = actual_action == expected_action,
    
    status = if_else(
      passed,
      "PASS",
      "FAIL"
    )
  )

print(decision_rule_tests, n = Inf, width = Inf)

View(decision_rule_tests)


# 11. Validate decision-support calculations -----------------

decision_validation <- tibble(
  
  check_name = c(
    "All six decision rules passed",
    "All observations classified",
    "Statistical signal counts preserved",
    "Capacity excess is nonnegative",
    "Monitoring action counts reconcile",
    "Action register contains all action days",
    "No baseline observations in action register"
  ),
  
  passed = c(
    
    all(decision_rule_tests$passed),
    
    !anyNA(decision_support$recommended_action),
    
    sum(decision_support$requires_investigation) ==
      sum(spc_data$is_signal),
    
    all(decision_support$capacity_excess >= 0),
    
    management_kpis$total_action_days +
      management_kpis$routine_monitoring_days ==
      management_kpis$monitoring_days,
    
    nrow(action_register) ==
      management_kpis$total_action_days,
    
    all(action_register$day_id > baseline_days)
  )
  
) %>%
  mutate(
    status = if_else(
      passed,
      "PASS",
      "FAIL"
    )
  )

print(decision_validation, n = Inf, width = Inf)

stopifnot(
  all(decision_validation$passed)
)


# 12. Final execution summary -------------------------------

message(
  "\n",
  "====================================================\n",
  "RECON | BUSINESS DECISION SUPPORT\n",
  "====================================================\n",
  
  "Monitoring days:          ",
  management_kpis$monitoring_days, "\n",
  
  "Assumed daily capacity:   ",
  workload_capacity, "\n",
  
  "Statistical investigations: ",
  management_kpis$statistical_investigation_days, "\n",
  
  "Capacity reviews:         ",
  management_kpis$capacity_review_days, "\n",
  
  "Total action days:        ",
  management_kpis$total_action_days, "\n",
  
  "Routine monitoring days:  ",
  management_kpis$routine_monitoring_days, "\n",
  
  "Monitoring action rate:   ",
  percent(
    management_kpis$action_rate,
    accuracy = 0.1
  ), "\n",
  
  "Decision rule tests:      ",
  sum(decision_rule_tests$passed), "/",
  nrow(decision_rule_tests), "\n",
  
  "Validation checks:        ",
  sum(decision_validation$passed), "/",
  nrow(decision_validation), "\n",
  
  "Overall status: SUCCESS\n",
  
  "===================================================="
)
