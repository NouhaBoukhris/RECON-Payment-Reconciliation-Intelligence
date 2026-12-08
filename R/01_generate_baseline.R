# ============================================================
# PROJECT: Payment Reconciliation Monitoring Using SPC
# SCRIPT: 01_generate_baseline.R
# PURPOSE: Generate synthetic daily reconciliation data
# DATA SOURCE: Synthetic - Binomial Simulation
# ============================================================

# 1. Load required libraries ----------------------------------

library(tidyverse)

# 2. Set random seed ------------------------------------------

set.seed(42)

# 3. Define simulation parameters -----------------------------

n_days <- 50L
baseline_days <- 30L
monitoring_days <- n_days - baseline_days

standard_volume <- 500L
high_volume <- 2000L

baseline_probability <- 0.03

start_date <- as.Date("2026-01-01")

# 4. Review simulation parameters -----------------------------

simulation_parameters <- tibble(
  total_days = n_days,
  baseline_days = baseline_days,
  monitoring_days = monitoring_days,
  standard_volume = standard_volume,
  high_volume = high_volume,
  baseline_probability = baseline_probability,
  start_date = start_date
)

print(simulation_parameters, width = Inf)

# 5. Generate synthetic daily reconciliation data ------------

daily_reconciliation <- tibble(
  day_id = seq_len(n_days),
  
  date = seq.Date(
    from = start_date,
    by = "day",
    length.out = n_days
  ),
  
  phase = if_else(
    day_id <= baseline_days,
    "Baseline",
    "Monitoring"
  ),
  
  transfers_due = rep(standard_volume, n_days),
  
  true_probability = rep(baseline_probability, n_days),
  
  unmatched_count = rbinom(
    n = n_days,
    size = transfers_due,
    prob = true_probability
  ),
  
  is_constructed = FALSE
)

# Inspect the generated dataset
print(daily_reconciliation, n = 10, width = Inf)

# Open the dataset in the RStudio Data Viewer
View(daily_reconciliation)

# 6. Introduce constructed business examples -----------------

# Preserve the original stable simulation
stable_reconciliation <- daily_reconciliation

# Create the illustrative business case
daily_reconciliation <- daily_reconciliation %>%
  mutate(
    transfers_due = case_when(
      day_id == 36L ~ high_volume,
      TRUE ~ transfers_due
    ),
    
    unmatched_count = case_when(
      day_id == 36L ~ 60L,
      day_id == 43L ~ 36L,
      TRUE ~ unmatched_count
    ),
    
    is_constructed = day_id %in% c(36L, 43L),
    
    true_probability = if_else(
      is_constructed,
      NA_real_,
      true_probability
    )
  )

# Inspect the constructed observations
daily_reconciliation %>%
  filter(is_constructed) %>%
  print(width = Inf)

# 7. Calculate daily reconciliation KPIs ---------------------

daily_reconciliation <- daily_reconciliation %>%
  mutate(
    matched_count = transfers_due - unmatched_count,
    
    unmatched_rate = unmatched_count / transfers_due,
    
    reconciliation_rate = matched_count / transfers_due
  )

# Inspect the updated dataset
print(daily_reconciliation, n = 10, width = Inf)

# 8. Calculate overall reconciliation KPIs -------------------

overall_kpis <- daily_reconciliation %>%
  summarise(
    total_days = n(),
    
    total_transfers = sum(transfers_due),
    
    total_matched = sum(matched_count),
    
    total_unmatched = sum(unmatched_count),
    
    overall_unmatched_rate =
      total_unmatched / total_transfers,
    
    overall_reconciliation_rate =
      total_matched / total_transfers,
    
    avg_daily_workload = mean(unmatched_count)
  )

print(overall_kpis, width = Inf)

# 9. Compare baseline and monitoring performance -------------

phase_kpis <- daily_reconciliation %>%
  group_by(phase) %>%
  summarise(
    days = n(),
    
    total_transfers = sum(transfers_due),
    
    total_matched = sum(matched_count),
    
    total_unmatched = sum(unmatched_count),
    
    unmatched_rate =
      total_unmatched / total_transfers,
    
    reconciliation_rate =
      total_matched / total_transfers,
    
    avg_daily_workload = mean(unmatched_count),
    
    .groups = "drop"
  )

print(phase_kpis, width = Inf)