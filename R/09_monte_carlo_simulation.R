
# ============================================================
# PROJECT: Payment Reconciliation Monitoring Using SPC
# SCRIPT: 09_monte_carlo_simulation.R
# PURPOSE: Evaluate statistical monitoring performance
# METHOD: Monte Carlo simulation using binomial sampling
# DATA SOURCE: Fully synthetic experimental data
# ============================================================


# 1. Load required libraries ---------------------------------

library(tidyverse)
library(scales)


# 2. Execute the validated statistical pipeline -------------

source("R/08_export_spc_results.R")

stopifnot(
  all(qcc_validation$passed),
  all(decision_validation$passed),
  all(powerbi_export_validation$passed)
)


# 3. Define Monte Carlo simulation parameters ----------------

simulation_seed <- 2026L

replications_per_scenario <- 50000L

true_stable_probability <- baseline_probability

estimated_reference_rate <- p_bar

known_reference_rate <- true_stable_probability

mc_sigma_multiplier <- sigma_multiplier

# Set a separate seed for the Monte Carlo experiment

set.seed(simulation_seed)


# 4. Define experimental factor levels -----------------------

volume_levels <- c(
  standard_volume,
  high_volume
)

probability_levels <- c(
  true_stable_probability,
  0.05,
  0.07
)


# 5. Create the factorial experimental design ----------------

scenario_design <- expand_grid(
  
  true_probability = probability_levels,
  
  transfers_due = volume_levels
  
) %>%
  mutate(
    
    scenario_id = sprintf(
      "S%02d",
      row_number()
    ),
    
    volume_condition = case_when(
      transfers_due == standard_volume ~
        "Standard volume",
      
      transfers_due == high_volume ~
        "High volume",
      
      TRUE ~ "Other volume"
    ),
    
    process_condition = case_when(
      
      near(
        true_probability,
        true_stable_probability
      ) ~ "Stable",
      
      near(true_probability, 0.05) ~
        "Moderate deterioration",
      
      near(true_probability, 0.07) ~
        "Severe deterioration",
      
      TRUE ~ "Other condition"
    ),
    
    is_deteriorated =
      true_probability > true_stable_probability,
    
    replications = replications_per_scenario,
    
    expected_unmatched =
      transfers_due * true_probability,
    
    theoretical_count_sd = sqrt(
      transfers_due *
        true_probability *
        (1 - true_probability)
    ),
    
    theoretical_rate_sd = sqrt(
      true_probability *
        (1 - true_probability) /
        transfers_due
    )
    
  ) %>%
  relocate(
    scenario_id,
    volume_condition,
    process_condition
  )

print(
  scenario_design,
  n = Inf,
  width = Inf
)

View(scenario_design)


# 6. Define reference baseline methods -----------------------

reference_design <- tibble(
  
  reference_id = c(
    "Estimated",
    "Known"
  ),
  
  reference_rate = c(
    estimated_reference_rate,
    known_reference_rate
  ),
  
  description = c(
    "Baseline estimated from the 30-day case study",
    "Known true probability used as theoretical benchmark"
  )
)

print(reference_design, width = Inf)

View(reference_design)


# 7. Summarize the experimental design -----------------------

experiment_summary <- scenario_design %>%
  summarise(
    
    total_scenarios = n(),
    
    volume_levels = n_distinct(transfers_due),
    
    probability_levels =
      n_distinct(true_probability),
    
    total_simulated_days = sum(replications),
    
    stable_observations = sum(
      replications[!is_deteriorated]
    ),
    
    deteriorated_observations = sum(
      replications[is_deteriorated]
    ),
    
    total_simulated_payments = sum(
      as.double(transfers_due) * replications
    )
  )

print(experiment_summary, width = Inf)

View(experiment_summary)


# 8. Validate the experimental design ------------------------

design_validation <- tibble(
  
  check_name = c(
    "Exactly six experimental scenarios",
    "Unique scenario identifiers",
    "All factorial combinations represented",
    "Correct replication count per scenario",
    "Valid probability values",
    "Positive integer transaction volumes",
    "Exactly 300000 simulated observations planned",
    "Correct stable and deteriorated labels",
    "Valid reference baseline probabilities",
    "Exactly two reference methods"
  ),
  
  passed = c(
    
    nrow(scenario_design) == 6L,
    
    anyDuplicated(
      scenario_design$scenario_id
    ) == 0,
    
    nrow(
      distinct(
        scenario_design,
        transfers_due,
        true_probability
      )
    ) == length(volume_levels) *
      length(probability_levels),
    
    all(
      scenario_design$replications ==
        replications_per_scenario
    ),
    
    all(
      scenario_design$true_probability > 0 &
        scenario_design$true_probability < 1
    ),
    
    all(
      scenario_design$transfers_due > 0 &
        scenario_design$transfers_due %% 1 == 0
    ),
    
    experiment_summary$total_simulated_days ==
      300000L,
    
    all(
      scenario_design$is_deteriorated ==
        (
          scenario_design$true_probability >
            true_stable_probability
        )
    ),
    
    all(
      reference_design$reference_rate > 0 &
        reference_design$reference_rate < 1
    ),
    
    nrow(reference_design) == 2L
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
  design_validation,
  n = Inf,
  width = Inf
)

View(design_validation)

stopifnot(
  all(design_validation$passed)
)


# 9. Final experimental design summary -----------------------

message(
  "\n",
  "====================================================\n",
  "RECON | MONTE CARLO EXPERIMENTAL DESIGN\n",
  "====================================================\n",
  
  "Random seed: ",
  simulation_seed, "\n",
  
  "Experimental scenarios: ",
  experiment_summary$total_scenarios, "\n",
  
  "Replications per scenario: ",
  comma(replications_per_scenario), "\n",
  
  "Total planned observations: ",
  comma(experiment_summary$total_simulated_days), "\n",
  
  "Stable observations: ",
  comma(experiment_summary$stable_observations), "\n",
  
  "Deteriorated observations: ",
  comma(experiment_summary$deteriorated_observations), "\n",
  
  "Total represented payments: ",
  comma(experiment_summary$total_simulated_payments), "\n",
  
  "Estimated reference rate: ",
  percent(estimated_reference_rate, accuracy = 0.0001),
  "\n",
  
  "Known reference rate: ",
  percent(known_reference_rate, accuracy = 0.01),
  "\n",
  
  "Design validation: ",
  sum(design_validation$passed), "/",
  nrow(design_validation), "\n",
  
  "Overall status: SUCCESS\n",
  
  "====================================================\n",
  "Experimental design ready for Monte Carlo simulation.\n",
  "===================================================="
)


# 10. Define the reusable simulation engine ------------------

simulate_scenario <- function(
    scenario_id,
    volume_condition,
    process_condition,
    transfers_due,
    true_probability,
    replications,
    is_deteriorated
) {
  
  # Validate function inputs
  
  stopifnot(
    
    length(scenario_id) == 1L,
    
    length(volume_condition) == 1L,
    
    length(process_condition) == 1L,
    
    length(transfers_due) == 1L,
    
    length(true_probability) == 1L,
    
    length(replications) == 1L,
    
    length(is_deteriorated) == 1L,
    
    is.finite(transfers_due),
    
    transfers_due > 0,
    
    transfers_due %% 1 == 0,
    
    is.finite(true_probability),
    
    true_probability >= 0,
    
    true_probability <= 1,
    
    is.finite(replications),
    
    replications > 0,
    
    replications %% 1 == 0,
    
    is.logical(is_deteriorated),
    
    !is.na(is_deteriorated)
  )
  
  
  # Generate unmatched payment counts
  
  simulated_counts <- rbinom(
    
    n = replications,
    
    size = transfers_due,
    
    prob = true_probability
  )
  
  
  # Construct the simulated dataset
  
  simulated_data <- tibble(
    
    scenario_id = scenario_id,
    
    replication_id = seq_len(replications),
    
    volume_condition = volume_condition,
    
    process_condition = process_condition,
    
    transfers_due = transfers_due,
    
    true_probability = true_probability,
    
    is_deteriorated = is_deteriorated,
    
    unmatched_count = simulated_counts,
    
    matched_count =
      transfers_due - unmatched_count,
    
    unmatched_rate =
      unmatched_count / transfers_due,
    
    reconciliation_rate =
      matched_count / transfers_due
  )
  
  
  # Validate generated observations
  
  stopifnot(
    
    nrow(simulated_data) == replications,
    
    !anyNA(simulated_data),
    
    all(simulated_data$unmatched_count >= 0),
    
    all(
      simulated_data$unmatched_count <=
        simulated_data$transfers_due
    ),
    
    all(
      simulated_data$matched_count +
        simulated_data$unmatched_count ==
        simulated_data$transfers_due
    )
  )
  
  
  return(simulated_data)
}


# 11. Run a pilot simulation ---------------------------------

pilot_seed <- 2027L

pilot_replications <- 1000L

set.seed(pilot_seed)


# Extract the first experimental scenario

pilot_scenario <- scenario_design %>%
  filter(scenario_id == "S01")

stopifnot(
  nrow(pilot_scenario) == 1L
)


# Generate pilot observations

pilot_simulation <- simulate_scenario(
  
  scenario_id =
    pilot_scenario$scenario_id,
  
  volume_condition =
    pilot_scenario$volume_condition,
  
  process_condition =
    pilot_scenario$process_condition,
  
  transfers_due =
    pilot_scenario$transfers_due,
  
  true_probability =
    pilot_scenario$true_probability,
  
  replications =
    pilot_replications,
  
  is_deteriorated =
    pilot_scenario$is_deteriorated
)

print(
  pilot_simulation,
  n = 10,
  width = Inf
)

View(pilot_simulation)


# 12. Evaluate pilot simulation statistics -------------------

pilot_summary <- pilot_simulation %>%
  summarise(
    
    scenario_id = first(scenario_id),
    
    observations = n(),
    
    total_transfers = sum(transfers_due),
    
    total_unmatched = sum(unmatched_count),
    
    empirical_mean_count =
      mean(unmatched_count),
    
    theoretical_mean_count =
      first(transfers_due) *
      first(true_probability),
    
    empirical_count_sd =
      sd(unmatched_count),
    
    theoretical_count_sd = sqrt(
      first(transfers_due) *
        first(true_probability) *
        (1 - first(true_probability))
    ),
    
    empirical_mean_rate =
      mean(unmatched_rate),
    
    theoretical_mean_rate =
      first(true_probability),
    
    empirical_rate_sd =
      sd(unmatched_rate),
    
    theoretical_rate_sd = sqrt(
      first(true_probability) *
        (1 - first(true_probability)) /
        first(transfers_due)
    ),
    
    minimum_unmatched = min(unmatched_count),
    
    maximum_unmatched = max(unmatched_count)
    
  ) %>%
  mutate(
    
    mean_difference =
      empirical_mean_count -
      theoretical_mean_count,
    
    mean_relative_error =
      abs(mean_difference) /
      theoretical_mean_count,
    
    sd_relative_error =
      abs(
        empirical_count_sd -
          theoretical_count_sd
      ) / theoretical_count_sd,
    
    monte_carlo_se =
      theoretical_count_sd /
      sqrt(observations),
    
    mean_standardized_error =
      mean_difference / monte_carlo_se
  )

print(
  pilot_summary,
  width = Inf
)

View(pilot_summary)


# 13. Validate the pilot simulation --------------------------

pilot_validation <- tibble(
  
  check_id = 1:10,
  
  check_name = c(
    "Correct number of pilot observations",
    "No missing values",
    "Unique replication identifiers",
    "Valid unmatched payment counts",
    "Valid matched payment counts",
    "Financial counts reconcile",
    "Unmatched rates calculated correctly",
    "Reconciliation rates calculated correctly",
    "Rates sum to one",
    "Correct experimental ground truth"
  ),
  
  passed = c(
    
    nrow(pilot_simulation) ==
      pilot_replications,
    
    !anyNA(pilot_simulation),
    
    anyDuplicated(
      pilot_simulation$replication_id
    ) == 0,
    
    all(
      pilot_simulation$unmatched_count >= 0 &
        pilot_simulation$unmatched_count <=
        pilot_simulation$transfers_due &
        pilot_simulation$unmatched_count %% 1 == 0
    ),
    
    all(
      pilot_simulation$matched_count >= 0 &
        pilot_simulation$matched_count <=
        pilot_simulation$transfers_due &
        pilot_simulation$matched_count %% 1 == 0
    ),
    
    all(
      pilot_simulation$matched_count +
        pilot_simulation$unmatched_count ==
        pilot_simulation$transfers_due
    ),
    
    all(
      abs(
        pilot_simulation$unmatched_rate -
          pilot_simulation$unmatched_count /
          pilot_simulation$transfers_due
      ) < tolerance
    ),
    
    all(
      abs(
        pilot_simulation$reconciliation_rate -
          pilot_simulation$matched_count /
          pilot_simulation$transfers_due
      ) < tolerance
    ),
    
    all(
      abs(
        pilot_simulation$unmatched_rate +
          pilot_simulation$reconciliation_rate - 1
      ) < tolerance
    ),
    
    all(
      pilot_simulation$is_deteriorated ==
        pilot_scenario$is_deteriorated
    ) &&
      all(
        pilot_simulation$true_probability ==
          pilot_scenario$true_probability
      ) &&
      all(
        pilot_simulation$transfers_due ==
          pilot_scenario$transfers_due
      ) &&
      all(
        pilot_simulation$scenario_id ==
          pilot_scenario$scenario_id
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
  pilot_validation,
  n = Inf,
  width = Inf
)

View(pilot_validation)

stopifnot(
  all(pilot_validation$passed)
)


# 14. Evaluate statistical diagnostics -----------------------

pilot_diagnostics <- tibble(
  
  diagnostic = c(
    "Empirical mean within 4 Monte Carlo standard errors",
    "Empirical standard deviation within 10 percent"
  ),
  
  observed_value = c(
    abs(pilot_summary$mean_standardized_error),
    pilot_summary$sd_relative_error
  ),
  
  diagnostic_threshold = c(
    4,
    0.10
  )
  
) %>%
  mutate(
    
    within_threshold =
      observed_value <= diagnostic_threshold,
    
    status = if_else(
      within_threshold,
      "PASS",
      "REVIEW"
    )
  )

print(
  pilot_diagnostics,
  width = Inf
)

View(pilot_diagnostics)

if (!all(pilot_diagnostics$within_threshold)) {
  
  warning(
    "Pilot statistical diagnostics require review."
  )
}


# 15. Verify pilot reproducibility ---------------------------

set.seed(pilot_seed)

pilot_repeat <- simulate_scenario(
  
  scenario_id =
    pilot_scenario$scenario_id,
  
  volume_condition =
    pilot_scenario$volume_condition,
  
  process_condition =
    pilot_scenario$process_condition,
  
  transfers_due =
    pilot_scenario$transfers_due,
  
  true_probability =
    pilot_scenario$true_probability,
  
  replications =
    pilot_replications,
  
  is_deteriorated =
    pilot_scenario$is_deteriorated
)

pilot_reproducibility <- tibble(
  
  test_name =
    "Identical pilot results using the same seed",
  
  passed = identical(
    pilot_simulation,
    pilot_repeat
  )
  
) %>%
  mutate(
    
    status = if_else(
      passed,
      "PASS",
      "FAIL"
    )
  )

print(
  pilot_reproducibility,
  width = Inf
)

stopifnot(
  all(pilot_reproducibility$passed)
)


# 16. Visualize the pilot distribution -----------------------

library(ggplot2)

# Project color palette

color_navy <- "#142D4E"
color_blue <- "#3478B8"
color_teal <- "#0D9488"
color_orange <- "#D97706"

# Calculate empirical probabilities

pilot_distribution <- pilot_simulation %>%
  count(
    unmatched_count,
    name = "frequency"
  ) %>%
  mutate(
    empirical_probability =
      frequency / sum(frequency)
  )


# Calculate theoretical binomial probabilities

theoretical_distribution <- tibble(
  
  unmatched_count = seq.int(
    0L,
    max(
      pilot_simulation$unmatched_count,
      qbinom(
        0.9999,
        size = pilot_scenario$transfers_due,
        prob = pilot_scenario$true_probability
      )
    )
  )
  
) %>%
  mutate(
    
    theoretical_probability = dbinom(
      unmatched_count,
      size = pilot_scenario$transfers_due,
      prob = pilot_scenario$true_probability
    )
  )


# Create the comparison chart

plot_pilot_distribution <- ggplot() +
  
  geom_col(
    data = pilot_distribution,
    
    aes(
      x = unmatched_count,
      y = empirical_probability,
      fill = "Empirical simulation"
    ),
    
    width = 0.8,
    alpha = 0.8
  ) +
  
  geom_line(
    data = theoretical_distribution,
    
    aes(
      x = unmatched_count,
      y = theoretical_probability,
      color = "Theoretical binomial"
    ),
    
    linewidth = 1
  ) +
  
  geom_point(
    data = theoretical_distribution,
    
    aes(
      x = unmatched_count,
      y = theoretical_probability,
      color = "Theoretical binomial"
    ),
    
    size = 1.8
  ) +
  
  geom_vline(
    xintercept =
      pilot_summary$theoretical_mean_count,
    
    color = color_orange,
    
    linetype = "dashed",
    
    linewidth = 0.8
  ) +
  
  scale_fill_manual(
    values = c(
      "Empirical simulation" = color_blue
    )
  ) +
  
  scale_color_manual(
    values = c(
      "Theoretical binomial" = color_teal
    )
  ) +
  
  scale_y_continuous(
    labels = label_percent(accuracy = 1)
  ) +
  
  labs(
    
    title =
      "Monte Carlo Pilot: Empirical vs. Theoretical Distribution",
    
    subtitle = paste0(
      comma(pilot_replications),
      " simulated observations | ",
      comma(pilot_scenario$transfers_due),
      " payments per observation | True probability: ",
      percent(
        pilot_scenario$true_probability,
        accuracy = 1
      )
    ),
    
    x = "Unmatched payments",
    
    y = "Probability",
    
    caption = paste(
      "Source: Synthetic binomial Monte Carlo simulation.",
      "Orange dashed line: theoretical expected count.",
      sep = "\n"
    )
  ) +
  
  theme_minimal(base_size = 12) +
  
  theme(
    
    plot.title = element_text(
      size = 18,
      face = "bold",
      color = color_navy
    ),
    
    plot.subtitle = element_text(
      color = "#64748B"
    ),
    
    axis.title = element_text(
      face = "bold",
      color = color_navy
    ),
    
    panel.grid.minor = element_blank(),
    
    panel.grid.major.x = element_blank(),
    
    legend.position = "bottom",
    
    legend.title = element_blank(),
    
    plot.caption = element_text(
      hjust = 0,
      color = "#64748B"
    ),
    
    plot.background = element_rect(
      fill = "white",
      color = NA
    ),
    
    plot.margin = margin(15, 20, 15, 20)
  )

print(plot_pilot_distribution)


# Export pilot visualization

ggsave(
  
  filename =
    "outputs/figures/09_monte_carlo_pilot.png",
  
  plot = plot_pilot_distribution,
  
  width = 14,
  
  height = 7,
  
  dpi = 300,
  
  bg = "white"
)


# 17. Final simulation engine summary ------------------------

stopifnot(
  
  all(pilot_validation$passed),
  
  all(pilot_reproducibility$passed),
  
  file.exists(
    "outputs/figures/09_monte_carlo_pilot.png"
  )
)

pilot_engine_status <- if (
  all(pilot_diagnostics$within_threshold)
) {
  "SUCCESS"
} else {
  "REVIEW REQUIRED"
}

message(
  "\n",
  "====================================================\n",
  "RECON | MONTE CARLO SIMULATION ENGINE\n",
  "====================================================\n",
  
  "Pilot scenario: ",
  pilot_scenario$scenario_id, "\n",
  
  "Pilot observations: ",
  comma(nrow(pilot_simulation)), "\n",
  
  "Theoretical mean: ",
  round(pilot_summary$theoretical_mean_count, 4),
  "\n",
  
  "Empirical mean: ",
  round(pilot_summary$empirical_mean_count, 4),
  "\n",
  
  "Theoretical standard deviation: ",
  round(pilot_summary$theoretical_count_sd, 4),
  "\n",
  
  "Empirical standard deviation: ",
  round(pilot_summary$empirical_count_sd, 4),
  "\n",
  
  "Structural validation: ",
  sum(pilot_validation$passed),
  "/",
  nrow(pilot_validation), "\n",
  
  "Statistical diagnostics: ",
  sum(pilot_diagnostics$within_threshold),
  "/",
  nrow(pilot_diagnostics), "\n",
  
  "Reproducibility: ",
  pilot_reproducibility$status, "\n",
  
  "Overall status: ",
  pilot_engine_status, "\n",
  
  "===================================================="
)


# 18. Define the full-scale simulation function --------------

generate_mc_dataset <- function(design, seed) {
  
  set.seed(seed)
  
  # Generate one dataset for each experimental scenario
  
  scenario_datasets <- purrr::map(
    
    seq_len(nrow(design)),
    
    function(i) {
      
      scenario <- design[i, ]
      
      simulate_scenario(
        
        scenario_id =
          scenario$scenario_id,
        
        volume_condition =
          scenario$volume_condition,
        
        process_condition =
          scenario$process_condition,
        
        transfers_due =
          scenario$transfers_due,
        
        true_probability =
          scenario$true_probability,
        
        replications =
          scenario$replications,
        
        is_deteriorated =
          scenario$is_deteriorated
      )
    }
  )
  
  # Combine all scenario datasets
  
  bind_rows(scenario_datasets) %>%
    mutate(
      simulation_id = row_number()
    ) %>%
    relocate(
      simulation_id,
      scenario_id,
      replication_id
    )
}


# 19. Execute the full Monte Carlo experiment ----------------

stopifnot(
  all(design_validation$passed),
  all(pilot_validation$passed),
  all(pilot_diagnostics$within_threshold),
  all(pilot_reproducibility$passed)
)

# Measure simulation execution time

mc_execution_time <- system.time({
  
  mc_simulation <- generate_mc_dataset(
    design = scenario_design,
    seed = simulation_seed
  )
  
})

print(
  mc_simulation,
  n = 10,
  width = Inf
)

print(mc_execution_time)

# Inspect dataset dimensions

dim(mc_simulation)

View(mc_simulation)


# 20. Summarize the full Monte Carlo dataset ------------------

mc_dataset_summary <- mc_simulation %>%
  summarise(
    
    total_observations = n(),
    
    total_scenarios =
      n_distinct(scenario_id),
    
    total_simulated_payments =
      sum(as.double(transfers_due)),
    
    total_unmatched =
      sum(unmatched_count),
    
    total_matched =
      sum(matched_count),
    
    stable_observations =
      sum(!is_deteriorated),
    
    deteriorated_observations =
      sum(is_deteriorated),
    
    dataset_columns =
      ncol(mc_simulation),
    
    memory_size_mb =
      as.numeric(
        object.size(mc_simulation)
      ) / 1024^2,
    
    execution_time_seconds =
      as.numeric(
        mc_execution_time["elapsed"]
      )
  )

print(
  mc_dataset_summary,
  width = Inf
)

View(mc_dataset_summary)


# 21. Calculate scenario-level simulation statistics ---------

mc_scenario_summary <- mc_simulation %>%
  group_by(
    
    scenario_id,
    volume_condition,
    process_condition,
    transfers_due,
    true_probability,
    is_deteriorated
    
  ) %>%
  summarise(
    
    observations = n(),
    
    total_payments =
      sum(as.double(transfers_due)),
    
    total_unmatched =
      sum(unmatched_count),
    
    empirical_mean_count =
      mean(unmatched_count),
    
    empirical_count_sd =
      sd(unmatched_count),
    
    empirical_mean_rate =
      mean(unmatched_rate),
    
    empirical_rate_sd =
      sd(unmatched_rate),
    
    minimum_unmatched =
      min(unmatched_count),
    
    maximum_unmatched =
      max(unmatched_count),
    
    .groups = "drop"
    
  ) %>%
  mutate(
    
    theoretical_mean_count =
      transfers_due * true_probability,
    
    theoretical_count_sd = sqrt(
      transfers_due *
        true_probability *
        (1 - true_probability)
    ),
    
    theoretical_rate_sd = sqrt(
      true_probability *
        (1 - true_probability) /
        transfers_due
    ),
    
    mean_difference =
      empirical_mean_count -
      theoretical_mean_count,
    
    mean_relative_error =
      abs(mean_difference) /
      theoretical_mean_count,
    
    sd_relative_error =
      abs(
        empirical_count_sd -
          theoretical_count_sd
      ) / theoretical_count_sd,
    
    monte_carlo_se =
      theoretical_count_sd /
      sqrt(observations),
    
    mean_standardized_error =
      mean_difference / monte_carlo_se,
    
    mean_ci_lower =
      empirical_mean_count -
      1.96 * monte_carlo_se,
    
    mean_ci_upper =
      empirical_mean_count +
      1.96 * monte_carlo_se
    
  ) %>%
  arrange(scenario_id)

print(
  mc_scenario_summary,
  n = Inf,
  width = Inf
)

View(mc_scenario_summary)


# 22. Validate the full simulation dataset -------------------

mc_scenario_counts <- mc_simulation %>%
  count(
    scenario_id,
    name = "actual_replications"
  ) %>%
  left_join(
    scenario_design %>%
      select(
        scenario_id,
        replications
      ),
    by = "scenario_id"
  )

# Verify scenario metadata against the original design

mc_metadata_check <- mc_simulation %>%
  distinct(
    scenario_id,
    volume_condition,
    process_condition,
    transfers_due,
    true_probability,
    is_deteriorated
  ) %>%
  arrange(scenario_id)

expected_metadata <- scenario_design %>%
  select(
    scenario_id,
    volume_condition,
    process_condition,
    transfers_due,
    true_probability,
    is_deteriorated
  ) %>%
  arrange(scenario_id)


mc_structure_validation <- tibble(
  
  check_id = 1:15,
  
  check_name = c(
    "Correct total number of observations",
    "Exactly six experimental scenarios",
    "Correct replication count per scenario",
    "Unique global simulation identifiers",
    "Unique scenario and replication identifiers",
    "No missing values",
    "Valid integer transaction volumes",
    "Valid unmatched payment counts",
    "Valid matched payment counts",
    "Financial counts reconcile",
    "Unmatched rates calculated correctly",
    "Reconciliation rates calculated correctly",
    "Rates sum to one",
    "Scenario metadata matches experimental design",
    "Correct total represented payment volume"
  ),
  
  passed = c(
    
    nrow(mc_simulation) ==
      experiment_summary$total_simulated_days,
    
    n_distinct(mc_simulation$scenario_id) ==
      nrow(scenario_design),
    
    nrow(mc_scenario_counts) ==
      nrow(scenario_design) &&
      all(
        mc_scenario_counts$actual_replications ==
          mc_scenario_counts$replications
      ),
    
    anyDuplicated(
      mc_simulation$simulation_id
    ) == 0,
    
    anyDuplicated(
      mc_simulation[
        c("scenario_id", "replication_id")
      ]
    ) == 0,
    
    !anyNA(mc_simulation),
    
    all(
      mc_simulation$transfers_due > 0 &
        mc_simulation$transfers_due %% 1 == 0
    ),
    
    all(
      mc_simulation$unmatched_count >= 0 &
        mc_simulation$unmatched_count <=
        mc_simulation$transfers_due &
        mc_simulation$unmatched_count %% 1 == 0
    ),
    
    all(
      mc_simulation$matched_count >= 0 &
        mc_simulation$matched_count <=
        mc_simulation$transfers_due &
        mc_simulation$matched_count %% 1 == 0
    ),
    
    all(
      mc_simulation$matched_count +
        mc_simulation$unmatched_count ==
        mc_simulation$transfers_due
    ),
    
    all(
      abs(
        mc_simulation$unmatched_rate -
          mc_simulation$unmatched_count /
          mc_simulation$transfers_due
      ) < tolerance
    ),
    
    all(
      abs(
        mc_simulation$reconciliation_rate -
          mc_simulation$matched_count /
          mc_simulation$transfers_due
      ) < tolerance
    ),
    
    all(
      abs(
        mc_simulation$unmatched_rate +
          mc_simulation$reconciliation_rate - 1
      ) < tolerance
    ),
    
    identical(
      mc_metadata_check,
      expected_metadata
    ),
    
    mc_dataset_summary$total_simulated_payments ==
      experiment_summary$total_simulated_payments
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
  mc_structure_validation,
  n = Inf,
  width = Inf
)

View(mc_structure_validation)

stopifnot(
  all(mc_structure_validation$passed)
)


# 23. Evaluate full-scale statistical diagnostics ------------

mc_diagnostics <- mc_scenario_summary %>%
  transmute(
    
    scenario_id,
    
    empirical_mean_count,
    
    theoretical_mean_count,
    
    mean_standardized_error,
    
    mean_check =
      abs(mean_standardized_error) <= 4,
    
    empirical_count_sd,
    
    theoretical_count_sd,
    
    sd_relative_error,
    
    sd_check =
      sd_relative_error <= 0.02,
    
    status = if_else(
      mean_check & sd_check,
      "PASS",
      "REVIEW"
    )
  )

print(
  mc_diagnostics,
  n = Inf,
  width = Inf
)

View(mc_diagnostics)

if (any(mc_diagnostics$status == "REVIEW")) {
  
  warning(
    "One or more simulation scenarios require ",
    "statistical diagnostic review."
  )
}


# 24. Verify full-scale simulation reproducibility -----------

mc_repeat <- generate_mc_dataset(
  
  design = scenario_design,
  
  seed = simulation_seed
)

mc_reproducibility <- tibble(
  
  test_name =
    "Identical full-scale simulation using the same seed",
  
  observations_compared =
    nrow(mc_simulation),
  
  passed = identical(
    mc_simulation,
    mc_repeat
  )
  
) %>%
  mutate(
    
    status = if_else(
      passed,
      "PASS",
      "FAIL"
    )
  )

print(
  mc_reproducibility,
  width = Inf
)

stopifnot(
  all(mc_reproducibility$passed)
)

# Remove the temporary duplicate to conserve memory

rm(mc_repeat)

invisible(gc())


# 25. Prepare empirical scenario distributions ---------------

mc_empirical_distribution <- mc_simulation %>%
  count(
    scenario_id,
    unmatched_count,
    name = "frequency"
  ) %>%
  group_by(scenario_id) %>%
  mutate(
    
    empirical_probability =
      frequency / sum(frequency)
    
  ) %>%
  ungroup()


# Calculate exact theoretical binomial probabilities

mc_theoretical_distribution <- purrr::map(
  
  seq_len(nrow(scenario_design)),
  
  function(i) {
    
    scenario <- scenario_design[i, ]
    
    counts <- seq.int(
      0L,
      scenario$transfers_due
    )
    
    tibble(
      
      scenario_id =
        scenario$scenario_id,
      
      unmatched_count = counts,
      
      theoretical_probability = dbinom(
        
        counts,
        
        size =
          scenario$transfers_due,
        
        prob =
          scenario$true_probability
      )
    )
  }
  
) %>%
  bind_rows()


# 26. Prepare scenario labels and chart data -----------------

mc_chart_labels <- scenario_design %>%
  transmute(
    
    scenario_id,
    
    scenario_label = paste0(
      
      scenario_id, " | ",
      comma(transfers_due),
      " payments\n",
      
      process_condition, " | p = ",
      percent(
        true_probability,
        accuracy = 1
      )
    ),
    
    theoretical_mean =
      expected_unmatched
  )


# Combine theoretical and empirical distributions

mc_distribution_data <- mc_theoretical_distribution %>%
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
    
    mc_chart_labels,
    
    by = "scenario_id"
    
  ) %>%
  group_by(scenario_id) %>%
  filter(
    
    theoretical_probability >= 0.000001 |
      frequency > 0
    
  ) %>%
  ungroup()


# 27. Create the six-panel distribution chart ----------------

plot_mc_distributions <- ggplot(
  
  mc_distribution_data,
  
  aes(x = unmatched_count)
  
) +
  
  geom_col(
    
    aes(
      y = empirical_probability,
      fill = "Empirical simulation"
    ),
    
    width = 0.85,
    
    alpha = 0.8
    
  ) +
  
  geom_line(
    
    aes(
      y = theoretical_probability,
      color = "Theoretical binomial"
    ),
    
    linewidth = 0.9
    
  ) +
  
  geom_vline(
    
    data = mc_chart_labels,
    
    aes(
      xintercept = theoretical_mean
    ),
    
    color = color_orange,
    
    linetype = "dashed",
    
    linewidth = 0.7
    
  ) +
  
  facet_wrap(
    
    ~ scenario_label,
    
    ncol = 2,
    
    scales = "free_x"
    
  ) +
  
  scale_fill_manual(
    
    values = c(
      "Empirical simulation" = color_blue
    )
    
  ) +
  
  scale_color_manual(
    
    values = c(
      "Theoretical binomial" = color_teal
    )
    
  ) +
  
  scale_y_continuous(
    labels = label_percent(accuracy = 0.1),
    breaks = seq(0, 0.125, by = 0.025)
  ) +
  
  labs(
    
    title =
      "RECON | Monte Carlo Experimental Distributions",
    
    subtitle = paste0(
      
      comma(nrow(mc_simulation)),
      " simulated daily observations | ",
      
      comma(replications_per_scenario),
      " replications per scenario"
      
    ),
    
    x = "Unmatched payments",
    
    y = "Probability",
    
    caption = paste(
      
      "Source: Synthetic binomial Monte Carlo simulation.",
      
      "Orange dashed lines: theoretical expected counts.",
      
      "Horizontal axes vary by scenario; probability axes are shared.",
      
      sep = "\n"
    )
    
  ) +
  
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
    
    strip.text = element_text(
      
      face = "bold",
      
      size = 11,
      
      color = color_navy
    ),
    
    strip.background = element_rect(
      
      fill = "#F1F5F9",
      
      color = NA
    ),
    
    axis.title = element_text(
      
      face = "bold",
      
      color = color_navy
    ),
    
    panel.grid.minor =
      element_blank(),
    
    panel.grid.major.x =
      element_blank(),
    
    panel.spacing =
      grid::unit(1.3, "lines"),
    
    legend.position = "bottom",
    
    legend.title = element_blank(),
    
    plot.caption = element_text(
      
      hjust = 0,
      
      color = "#64748B"
    ),
    
    plot.background = element_rect(
      
      fill = "white",
      
      color = NA
    ),
    
    plot.margin =
      margin(20, 25, 20, 25)
  )

print(plot_mc_distributions)


# 28. Export the full-scale distribution visualization -------

ggsave(
  
  filename =
    "outputs/figures/10_monte_carlo_distributions.png",
  
  plot = plot_mc_distributions,
  
  width = 15,
  
  height = 12,
  
  dpi = 300,
  
  bg = "white"
)

ggsave(
  
  filename =
    "outputs/figures/10_monte_carlo_distributions.pdf",
  
  plot = plot_mc_distributions,
  
  width = 15,
  
  height = 12,
  
  bg = "white"
)


# 29. Verify exports and summarize the experiment ------------

mc_distribution_exports <- c(
  
  "outputs/figures/10_monte_carlo_distributions.png",
  
  "outputs/figures/10_monte_carlo_distributions.pdf"
)

stopifnot(
  
  all(mc_structure_validation$passed),
  
  all(mc_reproducibility$passed),
  
  all(file.exists(mc_distribution_exports)),
  
  all(file.info(mc_distribution_exports)$size > 0)
)

mc_diagnostic_passes <-
  sum(mc_diagnostics$mean_check) +
  sum(mc_diagnostics$sd_check)

mc_overall_status <- if (
  all(mc_diagnostics$status == "PASS")
) {
  "SUCCESS"
} else {
  "REVIEW REQUIRED"
}


message(
  "\n",
  "====================================================\n",
  "RECON | FULL-SCALE MONTE CARLO SIMULATION\n",
  "====================================================\n",
  
  "Experimental scenarios: ",
  n_distinct(mc_simulation$scenario_id), "\n",
  
  "Replications per scenario: ",
  comma(replications_per_scenario), "\n",
  
  "Total simulated observations: ",
  comma(nrow(mc_simulation)), "\n",
  
  "Total represented payments: ",
  comma(
    mc_dataset_summary$total_simulated_payments
  ), "\n",
  
  "Stable observations: ",
  comma(
    mc_dataset_summary$stable_observations
  ), "\n",
  
  "Deteriorated observations: ",
  comma(
    mc_dataset_summary$deteriorated_observations
  ), "\n",
  
  "Structural validation: ",
  sum(mc_structure_validation$passed),
  "/",
  nrow(mc_structure_validation), "\n",
  
  "Statistical diagnostics: ",
  mc_diagnostic_passes,
  "/",
  2 * nrow(mc_diagnostics), "\n",
  
  "Reproducibility: ",
  mc_reproducibility$status, "\n",
  
  "Execution time (seconds): ",
  round(
    mc_dataset_summary$execution_time_seconds,
    3
  ), "\n",
  
  "Dataset memory (MB): ",
  round(
    mc_dataset_summary$memory_size_mb,
    2
  ), "\n",
  
  "Visualization exports: 2/2\n",
  
  "Overall status: ",
  mc_overall_status, "\n",
  
  "===================================================="
)


# 30. Define reusable statistical monitoring function --------

evaluate_monitoring <- function(
    simulation_data,
    reference_id,
    reference_rate,
    sigma_multiplier = 3
) {
  
  # Validate function inputs
  
  required_columns <- c(
    "simulation_id",
    "scenario_id",
    "transfers_due",
    "unmatched_count",
    "unmatched_rate",
    "is_deteriorated"
  )
  
  stopifnot(
    all(required_columns %in% names(simulation_data)),
    nrow(simulation_data) > 0,
    length(reference_id) == 1L,
    !is.na(reference_id),
    length(reference_rate) == 1L,
    is.finite(reference_rate),
    reference_rate > 0,
    reference_rate < 1,
    length(sigma_multiplier) == 1L,
    is.finite(sigma_multiplier),
    sigma_multiplier > 0,
    !anyNA(simulation_data[required_columns]),
    all(simulation_data$transfers_due > 0)
  )
  
  # Apply volume-adjusted monitoring rules
  
  evaluated_data <- simulation_data %>%
    mutate(
      
      reference_id = .env$reference_id,
      
      reference_rate = .env$reference_rate,
      
      sigma_multiplier = .env$sigma_multiplier,
      
      center_line = reference_rate,
      
      standard_error = sqrt(
        center_line * (1 - center_line) /
          transfers_due
      ),
      
      lcl = pmax(
        0,
        center_line -
          sigma_multiplier * standard_error
      ),
      
      ucl = pmin(
        1,
        center_line +
          sigma_multiplier * standard_error
      ),
      
      expected_unmatched =
        transfers_due * center_line,
      
      z_score =
        (unmatched_rate - center_line) /
        standard_error,
      
      signal_status = case_when(
        
        unmatched_rate > ucl ~
          "High signal",
        
        unmatched_rate < lcl ~
          "Low signal",
        
        TRUE ~ "Within limits"
      ),
      
      high_signal =
        signal_status == "High signal",
      
      low_signal =
        signal_status == "Low signal",
      
      is_signal =
        signal_status != "Within limits",
      
      # Primary deterioration-detection outcome
      
      classification = case_when(
        
        is_deteriorated & high_signal ~ "TP",
        
        !is_deteriorated & high_signal ~ "FP",
        
        is_deteriorated & !high_signal ~ "FN",
        
        !is_deteriorated & !high_signal ~ "TN"
      ),
      
      correct_classification =
        classification %in% c("TP", "TN")
      
    ) %>%
    relocate(
      reference_id,
      reference_rate,
      .after = simulation_id
    )
  
  return(evaluated_data)
}


# 31. Apply both reference baseline methods ------------------

stopifnot(
  all(mc_structure_validation$passed),
  all(mc_diagnostics$status == "PASS"),
  all(mc_reproducibility$passed)
)

mc_evaluation_time <- system.time({
  
  mc_evaluation <- purrr::map(
    
    seq_len(nrow(reference_design)),
    
    function(i) {
      
      reference <- reference_design[i, ]
      
      evaluate_monitoring(
        
        simulation_data = mc_simulation,
        
        reference_id =
          reference$reference_id,
        
        reference_rate =
          reference$reference_rate,
        
        sigma_multiplier =
          mc_sigma_multiplier
      )
    }
    
  ) %>%
    bind_rows() %>%
    mutate(
      evaluation_id = row_number()
    ) %>%
    relocate(evaluation_id)
})

print(
  mc_evaluation,
  n = 10,
  width = Inf
)

print(mc_evaluation_time)

dim(mc_evaluation)

# Inspect a small sample rather than opening all 600,000 rows

View(
  mc_evaluation %>%
    slice_head(n = 1000)
)


# 32. Summarize the monitoring evaluation dataset ------------

mc_evaluation_summary <- mc_evaluation %>%
  summarise(
    
    total_evaluations = n(),
    
    unique_simulations =
      n_distinct(simulation_id),
    
    reference_methods =
      n_distinct(reference_id),
    
    experimental_scenarios =
      n_distinct(scenario_id),
    
    stable_evaluations =
      sum(!is_deteriorated),
    
    deteriorated_evaluations =
      sum(is_deteriorated),
    
    high_signals =
      sum(high_signal),
    
    low_signals =
      sum(low_signal),
    
    total_signals =
      sum(is_signal),
    
    dataset_columns =
      ncol(mc_evaluation),
    
    memory_size_mb =
      as.numeric(
        object.size(mc_evaluation)
      ) / 1024^2,
    
    execution_time_seconds =
      as.numeric(
        mc_evaluation_time["elapsed"]
      )
  )

print(
  mc_evaluation_summary,
  width = Inf
)

View(mc_evaluation_summary)


# 33. Calculate scenario-level classification counts ---------

mc_confusion_counts <- mc_evaluation %>%
  group_by(
    
    reference_id,
    reference_rate,
    scenario_id,
    volume_condition,
    process_condition,
    transfers_due,
    true_probability,
    is_deteriorated
    
  ) %>%
  summarise(
    
    observations = n(),
    
    true_positives =
      sum(classification == "TP"),
    
    false_positives =
      sum(classification == "FP"),
    
    false_negatives =
      sum(classification == "FN"),
    
    true_negatives =
      sum(classification == "TN"),
    
    high_signals =
      sum(high_signal),
    
    low_signals =
      sum(low_signal),
    
    total_signals =
      sum(is_signal),
    
    within_limits =
      sum(!is_signal),
    
    .groups = "drop"
    
  ) %>%
  arrange(
    reference_id,
    scenario_id
  )

print(
  mc_confusion_counts,
  n = Inf,
  width = Inf
)

View(mc_confusion_counts)


# 34. Calculate overall confusion matrices -------------------

mc_confusion_overall <- mc_evaluation %>%
  group_by(
    reference_id,
    reference_rate
  ) %>%
  summarise(
    
    observations = n(),
    
    true_positives =
      sum(classification == "TP"),
    
    false_positives =
      sum(classification == "FP"),
    
    false_negatives =
      sum(classification == "FN"),
    
    true_negatives =
      sum(classification == "TN"),
    
    high_signals =
      sum(high_signal),
    
    low_signals =
      sum(low_signal),
    
    .groups = "drop"
  )

print(
  mc_confusion_overall,
  width = Inf
)

View(mc_confusion_overall)


# 35. Calculate exact theoretical signal probabilities -------

mc_theoretical_benchmark <- tidyr::crossing(
  
  scenario_design %>%
    select(
      scenario_id,
      transfers_due,
      true_probability,
      is_deteriorated
    ),
  
  reference_design %>%
    select(
      reference_id,
      reference_rate
    )
  
) %>%
  mutate(
    
    standard_error = sqrt(
      reference_rate * (1 - reference_rate) /
        transfers_due
    ),
    
    lcl = pmax(
      0,
      reference_rate -
        mc_sigma_multiplier * standard_error
    ),
    
    ucl = pmin(
      1,
      reference_rate +
        mc_sigma_multiplier * standard_error
    ),
    
    # Strict upper and lower limit violations
    
    upper_alert_count =
      floor(transfers_due * ucl) + 1,
    
    lower_alert_count =
      ceiling(transfers_due * lcl) - 1,
    
    # Exact binomial upper-tail probability
    
    theoretical_high_signal_rate = pbinom(
      
      upper_alert_count - 1,
      
      size = transfers_due,
      
      prob = true_probability,
      
      lower.tail = FALSE
    ),
    
    # Exact binomial lower-tail probability
    
    theoretical_low_signal_rate = pbinom(
      
      lower_alert_count,
      
      size = transfers_due,
      
      prob = true_probability
    ),
    
    theoretical_two_sided_rate =
      theoretical_high_signal_rate +
      theoretical_low_signal_rate
    
  ) %>%
  arrange(
    reference_id,
    scenario_id
  )

print(
  mc_theoretical_benchmark,
  n = Inf,
  width = Inf
)

View(mc_theoretical_benchmark)


# 36. Compare observed and theoretical signal probabilities ---

mc_signal_comparison <- mc_confusion_counts %>%
  mutate(
    
    empirical_high_signal_rate =
      high_signals / observations,
    
    empirical_low_signal_rate =
      low_signals / observations,
    
    empirical_two_sided_rate =
      total_signals / observations
    
  ) %>%
  left_join(
    
    mc_theoretical_benchmark %>%
      select(
        reference_id,
        scenario_id,
        upper_alert_count,
        lower_alert_count,
        theoretical_high_signal_rate,
        theoretical_low_signal_rate,
        theoretical_two_sided_rate
      ),
    
    by = c(
      "reference_id",
      "scenario_id"
    )
    
  ) %>%
  mutate(
    
    high_signal_difference =
      empirical_high_signal_rate -
      theoretical_high_signal_rate,
    
    low_signal_difference =
      empirical_low_signal_rate -
      theoretical_low_signal_rate,
    
    two_sided_difference =
      empirical_two_sided_rate -
      theoretical_two_sided_rate,
    
    high_signal_mcse = sqrt(
      
      theoretical_high_signal_rate *
        (1 - theoretical_high_signal_rate) /
        observations
    ),
    
    high_signal_error_pp =
      high_signal_difference * 100
    
  )

print(
  mc_signal_comparison %>%
    select(
      reference_id,
      scenario_id,
      observations,
      empirical_high_signal_rate,
      theoretical_high_signal_rate,
      high_signal_error_pp
    ),
  
  n = Inf,
  width = Inf
)

View(mc_signal_comparison)


# 37. Validate the monitoring evaluation structure ------------

# Check that each simulated observation was evaluated
# exactly once by each reference method.

mc_pairing_check <- mc_evaluation %>%
  group_by(simulation_id) %>%
  summarise(
    
    evaluations = n(),
    
    reference_methods =
      n_distinct(reference_id),
    
    distinct_counts =
      n_distinct(unmatched_count),
    
    distinct_volumes =
      n_distinct(transfers_due),
    
    distinct_truth_labels =
      n_distinct(is_deteriorated),
    
    .groups = "drop"
  )


# Verify scenario-reference sample sizes

mc_evaluation_counts <- mc_evaluation %>%
  count(
    reference_id,
    scenario_id,
    name = "evaluations"
  )


# Preliminary validation checks

mc_monitoring_validation <- tibble(
  
  check_id = 1:15,
  
  check_name = c(
    
    "Correct total evaluation count",
    "Correct number of unique simulations",
    "Exactly two reference methods",
    "All twelve scenario-reference combinations",
    "Correct sample size per combination",
    "Unique evaluation identifiers",
    "Unique simulation-reference pairs",
    "Each simulation evaluated by both methods",
    "Paired outcomes and ground truth preserved",
    "Valid control limits",
    "All observations classified",
    "Signal indicators are consistent",
    "Z-score and signal classifications agree",
    "Confusion matrix counts reconcile",
    "Theoretical benchmark probabilities are valid"
  ),
  
  passed = c(
    
    nrow(mc_evaluation) ==
      nrow(mc_simulation) *
      nrow(reference_design),
    
    n_distinct(mc_evaluation$simulation_id) ==
      nrow(mc_simulation),
    
    n_distinct(mc_evaluation$reference_id) == 2L,
    
    nrow(mc_evaluation_counts) == 12L,
    
    all(
      mc_evaluation_counts$evaluations ==
        replications_per_scenario
    ),
    
    anyDuplicated(
      mc_evaluation$evaluation_id
    ) == 0,
    
    anyDuplicated(
      mc_evaluation[
        c("simulation_id", "reference_id")
      ]
    ) == 0,
    
    all(
      mc_pairing_check$evaluations == 2L &
        mc_pairing_check$reference_methods == 2L
    ),
    
    all(
      mc_pairing_check$distinct_counts == 1L &
        mc_pairing_check$distinct_volumes == 1L &
        mc_pairing_check$distinct_truth_labels == 1L
    ),
    
    all(
      mc_evaluation$lcl >= 0 &
        mc_evaluation$ucl <= 1 &
        mc_evaluation$lcl <=
        mc_evaluation$center_line &
        mc_evaluation$ucl >=
        mc_evaluation$center_line
    ),
    
    all(
      mc_evaluation$classification %in%
        c("TP", "FP", "FN", "TN")
    ),
    
    all(
      mc_evaluation$is_signal ==
        (
          mc_evaluation$high_signal |
            mc_evaluation$low_signal
        )
    ) &&
      !any(
        mc_evaluation$high_signal &
          mc_evaluation$low_signal
      ),
    
    all(
      mc_evaluation$is_signal ==
        (
          abs(mc_evaluation$z_score) >
            mc_evaluation$sigma_multiplier
        )
    ),
    
    all(
      mc_confusion_counts$true_positives +
        mc_confusion_counts$false_positives +
        mc_confusion_counts$false_negatives +
        mc_confusion_counts$true_negatives ==
        mc_confusion_counts$observations
    ),
    
    all(
      between(
        mc_theoretical_benchmark$
          theoretical_high_signal_rate,
        0,
        1
      )
    ) &&
      all(
        between(
          mc_theoretical_benchmark$
            theoretical_low_signal_rate,
          0,
          1
        )
      ) &&
      all(
        between(
          mc_theoretical_benchmark$
            theoretical_two_sided_rate,
          0,
          1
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
  mc_monitoring_validation,
  n = Inf,
  width = Inf
)

View(mc_monitoring_validation)

stopifnot(
  all(mc_monitoring_validation$passed)
)


# 38. Final monitoring evaluation summary --------------------

message(
  "\n",
  "====================================================\n",
  "RECON | MONTE CARLO MONITORING EVALUATION\n",
  "====================================================\n",
  
  "Unique simulated observations: ",
  comma(
    mc_evaluation_summary$unique_simulations
  ), "\n",
  
  "Reference methods: ",
  mc_evaluation_summary$reference_methods,
  "\n",
  
  "Total monitoring evaluations: ",
  comma(nrow(mc_evaluation)), "\n",
  
  "Stable evaluations: ",
  comma(
    mc_evaluation_summary$stable_evaluations
  ), "\n",
  
  "Deteriorated evaluations: ",
  comma(
    mc_evaluation_summary$deteriorated_evaluations
  ), "\n",
  
  "Scenario-reference combinations: ",
  nrow(mc_confusion_counts), "\n",
  
  "High signals: ",
  comma(mc_evaluation_summary$high_signals),
  "\n",
  
  "Low signals: ",
  comma(mc_evaluation_summary$low_signals),
  "\n",
  
  "Exact binomial benchmarks: ",
  nrow(mc_theoretical_benchmark), "\n",
  
  "Monitoring validation: ",
  sum(mc_monitoring_validation$passed),
  "/",
  nrow(mc_monitoring_validation), "\n",
  
  "Execution time (seconds): ",
  round(
    mc_evaluation_summary$execution_time_seconds,
    3
  ), "\n",
  
  "Dataset memory (MB): ",
  round(
    mc_evaluation_summary$memory_size_mb,
    2
  ), "\n",
  
  "Overall status: SUCCESS\n",
  
  "====================================================\n",
  "Monitoring evaluations ready for statistical validation.\n",
  "===================================================="
)


# 39. Define statistical validation parameters ---------------

validation_family_alpha <- 0.01

signal_types <- c(
  "High signal",
  "Low signal",
  "Two-sided signal"
)

number_of_probability_checks <-
  nrow(mc_signal_comparison) *
  length(signal_types)

individual_alpha <-
  validation_family_alpha /
  number_of_probability_checks

acceptance_confidence <-
  1 - individual_alpha

print(
  tibble(
    family_alpha = validation_family_alpha,
    probability_checks = number_of_probability_checks,
    individual_alpha = individual_alpha,
    acceptance_confidence = acceptance_confidence
  ),
  width = Inf
)


# 40. Construct the probability validation dataset -----------

mc_probability_validation <- bind_rows(
  
  mc_signal_comparison %>%
    transmute(
      reference_id,
      scenario_id,
      transfers_due,
      true_probability,
      observations,
      
      signal_type = "High signal",
      
      observed_count = high_signals,
      
      theoretical_probability =
        theoretical_high_signal_rate
    ),
  
  mc_signal_comparison %>%
    transmute(
      reference_id,
      scenario_id,
      transfers_due,
      true_probability,
      observations,
      
      signal_type = "Low signal",
      
      observed_count = low_signals,
      
      theoretical_probability =
        theoretical_low_signal_rate
    ),
  
  mc_signal_comparison %>%
    transmute(
      reference_id,
      scenario_id,
      transfers_due,
      true_probability,
      observations,
      
      signal_type = "Two-sided signal",
      
      observed_count = total_signals,
      
      theoretical_probability =
        theoretical_two_sided_rate
    )
  
) %>%
  mutate(
    
    empirical_probability =
      observed_count / observations,
    
    expected_count =
      observations * theoretical_probability,
    
    expected_non_alert_count =
      observations * (1 - theoretical_probability),
    
    theoretical_count_sd = sqrt(
      observations *
        theoretical_probability *
        (1 - theoretical_probability)
    ),
    
    monte_carlo_se = sqrt(
      theoretical_probability *
        (1 - theoretical_probability) /
        observations
    ),
    
    probability_difference =
      empirical_probability -
      theoretical_probability,
    
    difference_pp =
      probability_difference * 100,
    
    # Exact lower acceptance boundary
    
    acceptance_lower_count = qbinom(
      individual_alpha / 2,
      size = observations,
      prob = theoretical_probability
    ),
    
    # Exact upper acceptance boundary
    
    acceptance_upper_count = qbinom(
      1 - individual_alpha / 2,
      size = observations,
      prob = theoretical_probability
    ),
    
    acceptance_lower_rate =
      acceptance_lower_count / observations,
    
    acceptance_upper_rate =
      acceptance_upper_count / observations,
    
    within_acceptance_range =
      observed_count >= acceptance_lower_count &
      observed_count <= acceptance_upper_count,
    
    status = if_else(
      within_acceptance_range,
      "PASS",
      "REVIEW"
    )
    
  ) %>%
  arrange(
    reference_id,
    scenario_id,
    signal_type
  )

print(
  mc_probability_validation %>%
    select(
      reference_id,
      scenario_id,
      signal_type,
      observed_count,
      expected_count,
      acceptance_lower_count,
      acceptance_upper_count,
      status
    ),
  n = Inf,
  width = Inf
)

View(mc_probability_validation)


# 41. Evaluate rare-event diagnostics ------------------------

mc_rare_event_diagnostics <- mc_probability_validation %>%
  mutate(
    
    rare_event = expected_count < 5,
    
    near_certain_event =
      expected_non_alert_count < 5,
    
    diagnostic_type = case_when(
      
      theoretical_probability == 0 ~
        "Zero theoretical probability",
      
      theoretical_probability == 1 ~
        "Unit theoretical probability",
      
      rare_event ~
        "Rare alert event",
      
      near_certain_event ~
        "Near-certain alert event",
      
      TRUE ~
        "Regular probability"
    ),
    
    probability_zero_alerts = dbinom(
      0,
      size = observations,
      prob = theoretical_probability
    ),
    
    probability_all_alerts = dbinom(
      observations,
      size = observations,
      prob = theoretical_probability
    ),
    
    standardized_probability_error =
      
      probability_difference /
      if_else(
        monte_carlo_se > 0,
        monte_carlo_se,
        NA_real_
      ),
    
    interpretation = case_when(
      
      observed_count == 0 &
        within_acceptance_range ~
        
        "Zero observed alerts consistent with theory",
      
      observed_count == observations &
        within_acceptance_range ~
        
        "All observations alerted; consistent with theory",
      
      !within_acceptance_range ~
        
        "Observed count outside acceptance range",
      
      TRUE ~
        
        "Observed count consistent with theory"
    )
    
  ) %>%
  select(
    reference_id,
    scenario_id,
    signal_type,
    observations,
    observed_count,
    expected_count,
    theoretical_probability,
    empirical_probability,
    probability_zero_alerts,
    probability_all_alerts,
    standardized_probability_error,
    diagnostic_type,
    interpretation,
    status
  )

print(
  mc_rare_event_diagnostics,
  n = Inf,
  width = Inf
)

View(mc_rare_event_diagnostics)


# Extract rare or near-certain cases

mc_rare_event_cases <- mc_rare_event_diagnostics %>%
  filter(
    diagnostic_type != "Regular probability"
  )

print(
  mc_rare_event_cases,
  n = Inf,
  width = Inf
)

View(mc_rare_event_cases)


# 42. Construct paired reference-method evaluations ----------

mc_paired_evaluation <- mc_evaluation %>%
  select(
    simulation_id,
    scenario_id,
    is_deteriorated,
    reference_id,
    high_signal,
    low_signal,
    lcl,
    ucl
  ) %>%
  pivot_wider(
    
    names_from = reference_id,
    
    values_from = c(
      high_signal,
      low_signal,
      lcl,
      ucl
    ),
    
    names_sep = "_"
    
  ) %>%
  mutate(
    
    high_alert_agreement =
      high_signal_Estimated ==
      high_signal_Known,
    
    low_alert_agreement =
      low_signal_Estimated ==
      low_signal_Known,
    
    high_alert_relationship = case_when(
      
      high_signal_Estimated &
        high_signal_Known ~
        "Both methods",
      
      high_signal_Estimated &
        !high_signal_Known ~
        "Estimated only",
      
      !high_signal_Estimated &
        high_signal_Known ~
        "Known only",
      
      TRUE ~
        "Neither method"
    ),
    
    low_alert_relationship = case_when(
      
      low_signal_Estimated &
        low_signal_Known ~
        "Both methods",
      
      low_signal_Estimated &
        !low_signal_Known ~
        "Estimated only",
      
      !low_signal_Estimated &
        low_signal_Known ~
        "Known only",
      
      TRUE ~
        "Neither method"
    )
  )

print(
  mc_paired_evaluation,
  n = 5,
  width = Inf
)


# 43. Summarize paired monitoring outcomes -------------------

mc_paired_summary <- mc_paired_evaluation %>%
  group_by(
    scenario_id,
    is_deteriorated
  ) %>%
  summarise(
    
    observations = n(),
    
    both_high_alert =
      sum(
        high_signal_Estimated &
          high_signal_Known
      ),
    
    estimated_only_high =
      sum(
        high_signal_Estimated &
          !high_signal_Known
      ),
    
    known_only_high =
      sum(
        !high_signal_Estimated &
          high_signal_Known
      ),
    
    neither_high_alert =
      sum(
        !high_signal_Estimated &
          !high_signal_Known
      ),
    
    both_low_alert =
      sum(
        low_signal_Estimated &
          low_signal_Known
      ),
    
    estimated_only_low =
      sum(
        low_signal_Estimated &
          !low_signal_Known
      ),
    
    known_only_low =
      sum(
        !low_signal_Estimated &
          low_signal_Known
      ),
    
    high_alert_agreement_rate =
      mean(high_alert_agreement),
    
    low_alert_agreement_rate =
      mean(low_alert_agreement),
    
    .groups = "drop"
  )

print(
  mc_paired_summary,
  n = Inf,
  width = Inf
)

View(mc_paired_summary)


# 44. Summarize paired outcomes by ground truth --------------

mc_paired_impact <- mc_paired_evaluation %>%
  group_by(is_deteriorated) %>%
  summarise(
    
    observations = n(),
    
    estimated_high_alerts =
      sum(high_signal_Estimated),
    
    known_high_alerts =
      sum(high_signal_Known),
    
    additional_known_alerts =
      sum(
        !high_signal_Estimated &
          high_signal_Known
      ),
    
    estimated_only_alerts =
      sum(
        high_signal_Estimated &
          !high_signal_Known
      ),
    
    agreement_rate =
      mean(high_alert_agreement),
    
    .groups = "drop"
    
  ) %>%
  mutate(
    
    process_condition = if_else(
      is_deteriorated,
      "Deteriorated",
      "Stable"
    ),
    
    business_impact = if_else(
      is_deteriorated,
      "Additional correct detections",
      "Additional false alarms"
    )
    
  ) %>%
  relocate(
    process_condition,
    business_impact
  )

print(
  mc_paired_impact,
  width = Inf
)

View(mc_paired_impact)


# 45. Visualize empirical versus theoretical probabilities ---

plot_mc_probability_agreement <- ggplot(
  
  mc_probability_validation %>%
    filter(signal_type == "High signal"),
  
  aes(
    x = theoretical_probability,
    y = empirical_probability,
    color = reference_id
  )
  
) +
  
  geom_abline(
    intercept = 0,
    slope = 1,
    color = "#94A3B8",
    linetype = "dashed",
    linewidth = 0.9
  ) +
  
  geom_point(
    size = 3.5,
    alpha = 0.85
  ) +
  
  facet_wrap(
    ~ reference_id,
    ncol = 2
  ) +
  
  scale_color_manual(
    values = c(
      "Estimated" = color_blue,
      "Known" = color_teal
    ),
    guide = "none"
  ) +
  
  scale_x_continuous(
    labels = label_percent(accuracy = 1),
    breaks = seq(0, 1, by = 0.25)
  ) +
  
  scale_y_continuous(
    labels = label_percent(accuracy = 1),
    breaks = seq(0, 1, by = 0.25)
  ) +
  
  coord_equal(
    xlim = c(0, 1),
    ylim = c(0, 1)
  ) +
  
  labs(
    
    title =
      "RECON | Monte Carlo Probability Agreement",
    
    subtitle =
      "Empirical high-alert rates versus exact binomial probabilities",
    
    x = "Theoretical alert probability",
    
    y = "Empirical alert probability",
    
    caption = paste(
      "Source: Synthetic Monte Carlo experiment.",
      "Dashed diagonal: perfect theoretical agreement.",
      "Each point represents one experimental scenario.",
      sep = "\n"
    )
  ) +
  
  theme_minimal(base_size = 12) +
  
  theme(
    
    plot.title = element_text(
      size = 20,
      face = "bold",
      color = color_navy
    ),
    
    plot.subtitle = element_text(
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
      fill = "#F1F5F9",
      color = NA
    ),
    
    panel.grid.minor = element_blank(),
    
    panel.spacing = grid::unit(
      1.5,
      "lines"
    ),
    
    plot.caption = element_text(
      hjust = 0,
      color = "#64748B"
    ),
    
    plot.background = element_rect(
      fill = "white",
      color = NA
    ),
    
    plot.margin = margin(
      20, 25, 20, 25
    )
  )

print(plot_mc_probability_agreement)


ggsave(
  filename =
    "outputs/figures/11_mc_probability_agreement.png",
  
  plot = plot_mc_probability_agreement,
  
  width = 13,
  height = 7,
  dpi = 300,
  bg = "white"
)


# 46. Visualize exact binomial acceptance ranges -------------

mc_acceptance_chart_data <-
  mc_probability_validation %>%
  mutate(
    
    scenario_id = factor(
      scenario_id,
      levels = rev(
        scenario_design$scenario_id
      )
    ),
    
    signal_type = factor(
      signal_type,
      levels = c(
        "High signal",
        "Low signal",
        "Two-sided signal"
      )
    ),
    
    lower_difference_pp =
      (
        acceptance_lower_rate -
          theoretical_probability
      ) * 100,
    
    upper_difference_pp =
      (
        acceptance_upper_rate -
          theoretical_probability
      ) * 100
  )


plot_mc_acceptance <- ggplot(
  
  mc_acceptance_chart_data,
  
  aes(y = scenario_id)
  
) +
  
  geom_vline(
    xintercept = 0,
    color = color_teal,
    linetype = "dashed",
    linewidth = 0.8
  ) +
  
  geom_segment(
    
    aes(
      x = lower_difference_pp,
      xend = upper_difference_pp,
      yend = scenario_id
    ),
    
    color = "#94A3B8",
    linewidth = 1.5
  ) +
  
  geom_point(
    
    aes(
      x = difference_pp,
      color = status
    ),
    
    size = 3
  ) +
  
  facet_grid(
    reference_id ~ signal_type,
    scales = "free_x"
  ) +
  
  scale_color_manual(
    values = c(
      "PASS" = color_blue,
      "REVIEW" = "#DC2626"
    )
  ) +
  
  labs(
    
    title =
      "RECON | Exact Binomial Validation",
    
    subtitle = paste0(
      number_of_probability_checks,
      " probability diagnostics | ",
      "Bonferroni-adjusted acceptance ranges"
    ),
    
    x =
      "Empirical minus theoretical probability (pp)",
    
    y = "Experimental scenario",
    
    caption = paste(
      "Gray segments: exact binomial acceptance ranges.",
      "Points: observed probability deviations.",
      "Teal dashed line: zero deviation.",
      sep = "\n"
    )
  ) +
  
  theme_minimal(base_size = 12) +
  
  theme(
    
    plot.title = element_text(
      size = 20,
      face = "bold",
      color = color_navy
    ),
    
    plot.subtitle = element_text(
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
      fill = "#F1F5F9",
      color = NA
    ),
    
    panel.grid.minor = element_blank(),
    
    panel.spacing = grid::unit(
      1.3,
      "lines"
    ),
    
    legend.position = "bottom",
    
    legend.title = element_blank(),
    
    plot.caption = element_text(
      hjust = 0,
      color = "#64748B"
    ),
    
    plot.background = element_rect(
      fill = "white",
      color = NA
    ),
    
    plot.margin = margin(
      20, 25, 20, 25
    )
  )

print(plot_mc_acceptance)


ggsave(
  filename =
    "outputs/figures/12_mc_exact_validation.png",
  
  plot = plot_mc_acceptance,
  
  width = 15,
  height = 9,
  dpi = 300,
  bg = "white"
)

ggsave(
  filename =
    "outputs/figures/12_mc_exact_validation.pdf",
  
  plot = plot_mc_acceptance,
  
  width = 15,
  height = 9,
  bg = "white"
)


# 47. Validate the statistical validation pipeline -----------

mc_final_validation <- tibble(
  
  check_id = 1:12,
  
  check_name = c(
    
    "Correct number of probability diagnostics",
    
    "Unique scenario-reference-signal combinations",
    
    "Observed alert counts are valid",
    
    "Theoretical probabilities are valid",
    
    "Acceptance boundaries are correctly ordered",
    
    "Expected alert counts are correct",
    
    "All simulations paired successfully",
    
    "No missing paired monitoring values",
    
    "Estimated control limits are ordered correctly",
    
    "No estimated-only high alerts",
    
    "No known-only low alerts",
    
    "Paired high-alert counts reconcile"
  ),
  
  passed = c(
    
    nrow(mc_probability_validation) ==
      number_of_probability_checks,
    
    anyDuplicated(
      mc_probability_validation[
        c(
          "scenario_id",
          "reference_id",
          "signal_type"
        )
      ]
    ) == 0,
    
    all(
      mc_probability_validation$observed_count >= 0 &
        mc_probability_validation$observed_count <=
        mc_probability_validation$observations
    ),
    
    all(
      between(
        mc_probability_validation$
          theoretical_probability,
        0,
        1
      )
    ),
    
    all(
      mc_probability_validation$
        acceptance_lower_count >= 0 &
        
        mc_probability_validation$
        acceptance_upper_count <=
        mc_probability_validation$observations &
        
        mc_probability_validation$
        acceptance_lower_count <=
        mc_probability_validation$
        acceptance_upper_count
    ),
    
    all(
      abs(
        mc_probability_validation$expected_count -
          
          mc_probability_validation$observations *
          mc_probability_validation$
          theoretical_probability
        
      ) < tolerance
    ),
    
    nrow(mc_paired_evaluation) ==
      nrow(mc_simulation),
    
    !anyNA(mc_paired_evaluation),
    
    all(
      mc_paired_evaluation$ucl_Estimated >=
        mc_paired_evaluation$ucl_Known &
        
        mc_paired_evaluation$lcl_Estimated >=
        mc_paired_evaluation$lcl_Known
    ),
    
    !any(
      mc_paired_evaluation$high_signal_Estimated &
        !mc_paired_evaluation$high_signal_Known
    ),
    
    !any(
      mc_paired_evaluation$low_signal_Known &
        !mc_paired_evaluation$low_signal_Estimated
    ),
    
    all(
      mc_paired_summary$both_high_alert +
        mc_paired_summary$estimated_only_high +
        mc_paired_summary$known_only_high +
        mc_paired_summary$neither_high_alert ==
        mc_paired_summary$observations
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
  mc_final_validation,
  n = Inf,
  width = Inf
)

View(mc_final_validation)

stopifnot(
  all(mc_final_validation$passed)
)


# 48. Consolidate Monte Carlo validation results -------------

mc_quality_summary <- tibble(
  
  test_category = c(
    "Experimental design",
    "Pilot structural validation",
    "Pilot statistical diagnostics",
    "Pilot reproducibility",
    "Full-scale structural validation",
    "Full-scale statistical diagnostics",
    "Full-scale reproducibility",
    "Monitoring implementation validation",
    "Exact binomial probability diagnostics",
    "Final deterministic validation"
  ),
  
  test_type = c(
    "Deterministic",
    "Deterministic",
    "Statistical diagnostic",
    "Deterministic",
    "Deterministic",
    "Statistical diagnostic",
    "Deterministic",
    "Deterministic",
    "Statistical diagnostic",
    "Deterministic"
  ),
  
  total_checks = c(
    nrow(design_validation),
    nrow(pilot_validation),
    nrow(pilot_diagnostics),
    nrow(pilot_reproducibility),
    nrow(mc_structure_validation),
    2 * nrow(mc_diagnostics),
    nrow(mc_reproducibility),
    nrow(mc_monitoring_validation),
    nrow(mc_probability_validation),
    nrow(mc_final_validation)
  ),
  
  passed_checks = c(
    sum(design_validation$passed),
    sum(pilot_validation$passed),
    sum(pilot_diagnostics$within_threshold),
    sum(pilot_reproducibility$passed),
    sum(mc_structure_validation$passed),
    sum(mc_diagnostics$mean_check) +
      sum(mc_diagnostics$sd_check),
    sum(mc_reproducibility$passed),
    sum(mc_monitoring_validation$passed),
    sum(
      mc_probability_validation$
        within_acceptance_range
    ),
    sum(mc_final_validation$passed)
  )
  
) %>%
  mutate(
    
    nonpassing_checks =
      total_checks - passed_checks,
    
    pass_rate =
      passed_checks / total_checks,
    
    status = case_when(
      
      nonpassing_checks == 0 ~ "PASS",
      
      test_type == "Statistical diagnostic" ~
        "REVIEW",
      
      TRUE ~ "FAIL"
    )
  )

print(
  mc_quality_summary,
  n = Inf,
  width = Inf
)

View(mc_quality_summary)


# Separate statistical review from implementation failure

stopifnot(
  !any(mc_quality_summary$status == "FAIL")
)

mc_validation_status <- if (
  all(mc_quality_summary$status == "PASS")
) {
  "SUCCESS"
} else {
  "STATISTICAL REVIEW REQUIRED"
}


# 49. Verify visualization exports ---------------------------

mc_validation_figure_paths <- c(
  
  "outputs/figures/11_mc_probability_agreement.png",
  
  "outputs/figures/12_mc_exact_validation.png",
  
  "outputs/figures/12_mc_exact_validation.pdf"
)

stopifnot(
  
  all(file.exists(mc_validation_figure_paths)),
  
  all(
    file.info(
      mc_validation_figure_paths
    )$size > 0
  )
)


# 50. Final Monte Carlo validation summary -------------------

message(
  "\n",
  "====================================================\n",
  "RECON | MONTE CARLO STATISTICAL VALIDATION\n",
  "====================================================\n",
  
  "Unique simulated observations: ",
  comma(nrow(mc_simulation)), "\n",
  
  "Monitoring evaluations: ",
  comma(nrow(mc_evaluation)), "\n",
  
  "Exact probability diagnostics: ",
  sum(
    mc_probability_validation$
      within_acceptance_range
  ),
  "/",
  nrow(mc_probability_validation), "\n",
  
  "Rare or near-certain cases: ",
  nrow(mc_rare_event_cases), "\n",
  
  "Paired observations: ",
  comma(nrow(mc_paired_evaluation)), "\n",
  
  "Estimated-only high alerts: ",
  sum(mc_paired_summary$estimated_only_high),
  "\n",
  
  "Known-only high alerts: ",
  comma(
    sum(mc_paired_summary$known_only_high)
  ), "\n",
  
  "Final deterministic checks: ",
  sum(mc_final_validation$passed),
  "/",
  nrow(mc_final_validation), "\n",
  
  "Cumulative Monte Carlo checks: ",
  sum(mc_quality_summary$passed_checks),
  "/",
  sum(mc_quality_summary$total_checks), "\n",
  
  "New visualization exports: 3/3\n",
  
  "Overall status: ",
  mc_validation_status, "\n",
  
  "===================================================="
)
