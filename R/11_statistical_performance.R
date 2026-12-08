
# ============================================================
# PROJECT: Payment Reconciliation Monitoring Using SPC
# SCRIPT: 11_statistical_performance.R
# PURPOSE: Evaluate statistical monitoring performance
# DATA SOURCE: Validated Monte Carlo experimental datasets
# ============================================================


# 1. Load required libraries ---------------------------------

library(tidyverse)
library(scales)
library(patchwork)


# 2. Define project visualization settings -------------------

color_navy <- "#142D4E"
color_blue <- "#3478B8"
color_teal <- "#0D9488"
color_orange <- "#D97706"
color_red <- "#DC2626"
color_background <- "#F1F5F9"

performance_tolerance <- 1e-10


# 3. Verify the Monte Carlo export manifest ------------------

mc_export_manifest <- read_csv(
  
  "outputs/tables/monte_carlo/mc_export_manifest.csv",
  
  show_col_types = FALSE
)

stopifnot(
  
  nrow(mc_export_manifest) == 42L,
  
  all(file.exists(mc_export_manifest$file_path)),
  
  all(mc_export_manifest$exported)
)


# Recalculate checksums to verify file integrity

performance_integrity <- mc_export_manifest %>%
  transmute(
    
    file_path,
    
    original_checksum = md5_checksum,
    
    current_checksum = unname(
      tools::md5sum(file_path)
    ),
    
    passed =
      original_checksum == current_checksum,
    
    status = if_else(
      passed,
      "PASS",
      "FAIL"
    )
  )

stopifnot(
  all(performance_integrity$passed)
)

print(
  performance_integrity,
  n = Inf,
  width = Inf
)


# 4. Load validated experimental datasets --------------------

mc_simulation <- readRDS(
  "data/processed/monte_carlo/mc_simulation.rds"
)

mc_evaluation <- readRDS(
  "data/processed/monte_carlo/mc_evaluation.rds"
)

mc_paired_evaluation <- readRDS(
  "data/processed/monte_carlo/mc_paired_evaluation.rds"
)


# Load aggregated analytical reports

mc_table_directory <- "outputs/tables/monte_carlo"

load_mc_table <- function(table_name) {
  
  read_csv(
    
    file.path(
      mc_table_directory,
      paste0(table_name, ".csv")
    ),
    
    show_col_types = FALSE
  )
}

scenario_design <- load_mc_table(
  "scenario_design"
)

reference_design <- load_mc_table(
  "reference_design"
)

mc_confusion_counts <- load_mc_table(
  "mc_confusion_counts"
)

mc_confusion_overall <- load_mc_table(
  "mc_confusion_overall"
)

mc_theoretical_benchmark <- load_mc_table(
  "mc_theoretical_benchmark"
)

mc_probability_validation <- load_mc_table(
  "mc_probability_validation"
)

mc_paired_summary <- load_mc_table(
  "mc_paired_summary"
)

mc_quality_summary <- load_mc_table(
  "mc_quality_summary"
)

project_quality_master <- read_csv(
  
  "outputs/tables/project_quality_master.csv",
  
  show_col_types = FALSE
)


# 5. Validate imported experimental objects -----------------

stopifnot(
  
  nrow(mc_simulation) == 300000L,
  
  nrow(mc_evaluation) == 600000L,
  
  nrow(mc_paired_evaluation) == 300000L,
  
  nrow(scenario_design) == 6L,
  
  nrow(reference_design) == 2L,
  
  nrow(mc_confusion_counts) == 12L,
  
  nrow(mc_confusion_overall) == 2L,
  
  all(mc_quality_summary$status == "PASS"),
  
  all(project_quality_master$status == "PASS")
)


# 6. Define safe division function ---------------------------

safe_divide <- function(numerator, denominator) {
  
  result <- numerator / denominator
  
  result[
    !is.finite(result)
  ] <- NA_real_
  
  result
}


# 7. Define reusable performance metric function ------------

calculate_performance <- function(confusion_data) {
  
  required_columns <- c(
    
    "true_positives",
    
    "false_positives",
    
    "false_negatives",
    
    "true_negatives"
  )
  
  stopifnot(
    
    all(
      required_columns %in%
        names(confusion_data)
    ),
    
    !anyNA(
      confusion_data[required_columns]
    ),
    
    all(
      as.matrix(
        confusion_data[required_columns]
      ) >= 0
    )
  )
  
  
  confusion_data %>%
    mutate(
      
      # Convert counts to double precision
      
      across(
        all_of(required_columns),
        as.double
      ),
      
      actual_positives =
        true_positives + false_negatives,
      
      actual_negatives =
        true_negatives + false_positives,
      
      predicted_positives =
        true_positives + false_positives,
      
      predicted_negatives =
        true_negatives + false_negatives,
      
      total_classifications =
        actual_positives + actual_negatives,
      
      
      # Detection performance
      
      sensitivity = safe_divide(
        true_positives,
        actual_positives
      ),
      
      specificity = safe_divide(
        true_negatives,
        actual_negatives
      ),
      
      false_positive_rate = safe_divide(
        false_positives,
        actual_negatives
      ),
      
      false_negative_rate = safe_divide(
        false_negatives,
        actual_positives
      ),
      
      
      # Predictive performance
      
      precision = safe_divide(
        true_positives,
        predicted_positives
      ),
      
      negative_predictive_value = safe_divide(
        true_negatives,
        predicted_negatives
      ),
      
      
      # Overall classification performance
      
      accuracy = safe_divide(
        
        true_positives + true_negatives,
        
        total_classifications
      ),
      
      balanced_accuracy =
        (sensitivity + specificity) / 2,
      
      f1_score = safe_divide(
        
        2 * true_positives,
        
        2 * true_positives +
          false_positives +
          false_negatives
      ),
      
      
      # Matthews correlation coefficient
      
      mcc = safe_divide(
        
        true_positives * true_negatives -
          false_positives * false_negatives,
        
        sqrt(
          
          predicted_positives *
            
            actual_positives *
            
            actual_negatives *
            
            predicted_negatives
        )
      ),
      
      
      # Additional analytical indicators
      
      prevalence = safe_divide(
        actual_positives,
        total_classifications
      ),
      
      high_alert_rate = safe_divide(
        predicted_positives,
        total_classifications
      ),
      
      error_rate = safe_divide(
        
        false_positives + false_negatives,
        
        total_classifications
      )
    )
}


# 8. Calculate scenario-level performance --------------------

performance_by_scenario <- mc_confusion_counts %>%
  
  calculate_performance() %>%
  
  left_join(
    
    mc_theoretical_benchmark %>%
      select(
        
        reference_id,
        
        scenario_id,
        
        theoretical_high_signal_rate
      ),
    
    by = c(
      "reference_id",
      "scenario_id"
    )
  ) %>%
  
  mutate(
    
    primary_metric = if_else(
      
      is_deteriorated,
      
      "Detection rate",
      
      "False-positive rate"
    ),
    
    primary_metric_value = if_else(
      
      is_deteriorated,
      
      sensitivity,
      
      false_positive_rate
    ),
    
    theoretical_primary_metric =
      theoretical_high_signal_rate,
    
    empirical_theoretical_difference_pp =
      
      (
        primary_metric_value -
          theoretical_primary_metric
      ) * 100
    
  ) %>%
  
  arrange(
    reference_id,
    scenario_id
  )

print(
  
  performance_by_scenario %>%
    select(
      
      reference_id,
      
      scenario_id,
      
      transfers_due,
      
      true_probability,
      
      primary_metric,
      
      primary_metric_value,
      
      theoretical_primary_metric
    ),
  
  n = Inf,
  
  width = Inf
)

View(performance_by_scenario)


# 9. Calculate performance by transaction volume -------------

performance_by_volume <- mc_confusion_counts %>%
  
  group_by(
    
    reference_id,
    
    reference_rate,
    
    transfers_due,
    
    volume_condition
  ) %>%
  
  summarise(
    
    observations = sum(observations),
    
    true_positives = sum(true_positives),
    
    false_positives = sum(false_positives),
    
    false_negatives = sum(false_negatives),
    
    true_negatives = sum(true_negatives),
    
    high_signals = sum(high_signals),
    
    low_signals = sum(low_signals),
    
    total_signals = sum(total_signals),
    
    .groups = "drop"
    
  ) %>%
  
  calculate_performance() %>%
  
  arrange(
    reference_id,
    transfers_due
  )

print(
  
  performance_by_volume %>%
    select(
      
      reference_id,
      
      transfers_due,
      
      sensitivity,
      
      specificity,
      
      false_positive_rate,
      
      accuracy,
      
      balanced_accuracy,
      
      f1_score,
      
      mcc
    ),
  
  n = Inf,
  
  width = Inf
)

View(performance_by_volume)


# 10. Calculate overall monitoring performance ---------------

performance_overall <- mc_confusion_overall %>%
  
  calculate_performance() %>%
  
  arrange(reference_id)

print(
  
  performance_overall %>%
    select(
      
      reference_id,
      
      sensitivity,
      
      specificity,
      
      false_positive_rate,
      
      false_negative_rate,
      
      precision,
      
      negative_predictive_value,
      
      accuracy,
      
      balanced_accuracy,
      
      f1_score,
      
      mcc
    ),
  
  width = Inf
)

View(performance_overall)


# 11. Compare overall reference-method performance -----------

performance_metric_names <- c(
  
  "sensitivity",
  
  "specificity",
  
  "false_positive_rate",
  
  "false_negative_rate",
  
  "precision",
  
  "negative_predictive_value",
  
  "accuracy",
  
  "balanced_accuracy",
  
  "f1_score",
  
  "mcc"
)


performance_reference_comparison <-
  performance_overall %>%
  
  select(
    
    reference_id,
    
    all_of(performance_metric_names)
  ) %>%
  
  pivot_longer(
    
    cols = all_of(performance_metric_names),
    
    names_to = "metric",
    
    values_to = "value"
  ) %>%
  
  pivot_wider(
    
    names_from = reference_id,
    
    values_from = value
  ) %>%
  
  mutate(
    
    difference =
      Known - Estimated,
    
    difference_pp = if_else(
      
      metric == "mcc",
      
      NA_real_,
      
      difference * 100
    ),
    
    preferred_direction = case_when(
      
      metric %in% c(
        "false_positive_rate",
        "false_negative_rate"
      ) ~ "Lower",
      
      TRUE ~ "Higher"
    ),
    
    better_performing_reference = case_when(
      
      abs(difference) <
        performance_tolerance ~ "Equal",
      
      preferred_direction == "Higher" &
        difference > 0 ~ "Known",
      
      preferred_direction == "Lower" &
        difference < 0 ~ "Known",
      
      TRUE ~ "Estimated"
    )
  )

print(
  
  performance_reference_comparison,
  
  n = Inf,
  
  width = Inf
)

View(performance_reference_comparison)


# 12. Define performance metric test cases --------------------

performance_test_cases <- tibble(
  
  test_case = c(
    
    "Perfect classification",
    
    "Perfect inverse classification",
    
    "Balanced random classification",
    
    "No positive predictions",
    
    "Stable observations only",
    
    "Deteriorated observations only"
  ),
  
  true_positives = c(
    100, 0, 50, 0, 0, 80
  ),
  
  false_positives = c(
    0, 100, 50, 0, 5, 0
  ),
  
  false_negatives = c(
    0, 100, 50, 100, 0, 20
  ),
  
  true_negatives = c(
    100, 0, 50, 100, 95, 0
  )
)

performance_test_results <-
  calculate_performance(
    performance_test_cases
  )


# 13. Validate known metric properties -----------------------

perfect_case <- performance_test_results %>%
  filter(test_case == "Perfect classification")

inverse_case <- performance_test_results %>%
  filter(test_case == "Perfect inverse classification")

random_case <- performance_test_results %>%
  filter(test_case == "Balanced random classification")

no_positive_case <- performance_test_results %>%
  filter(test_case == "No positive predictions")

stable_case <- performance_test_results %>%
  filter(test_case == "Stable observations only")

deteriorated_case <- performance_test_results %>%
  filter(test_case == "Deteriorated observations only")


performance_function_tests <- tibble(
  
  check_id = 1:10,
  
  check_name = c(
    
    "Perfect classification accuracy equals one",
    
    "Perfect classification MCC equals one",
    
    "Inverse classification MCC equals minus one",
    
    "Inverse classification accuracy equals zero",
    
    "Balanced random classification MCC equals zero",
    
    "Balanced random accuracy equals 0.5",
    
    "Precision undefined without positive predictions",
    
    "Sensitivity undefined for stable-only observations",
    
    "Specificity undefined for deteriorated-only observations",
    
    "Deteriorated-only sensitivity calculated correctly"
  ),
  
  passed = c(
    
    near(perfect_case$accuracy, 1),
    
    near(perfect_case$mcc, 1),
    
    near(inverse_case$mcc, -1),
    
    near(inverse_case$accuracy, 0),
    
    near(random_case$mcc, 0),
    
    near(random_case$accuracy, 0.5),
    
    is.na(no_positive_case$precision),
    
    is.na(stable_case$sensitivity),
    
    is.na(deteriorated_case$specificity),
    
    near(deteriorated_case$sensitivity, 0.8)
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
  
  performance_function_tests,
  
  n = Inf,
  
  width = Inf
)

View(performance_function_tests)

stopifnot(
  all(performance_function_tests$passed)
)


# 14. Validate statistical performance results ---------------

bounded_metric_names <- setdiff(
  
  performance_metric_names,
  
  "mcc"
)


all_performance_tables <- bind_rows(
  
  performance_by_scenario %>%
    select(all_of(performance_metric_names)),
  
  performance_by_volume %>%
    select(all_of(performance_metric_names)),
  
  performance_overall %>%
    select(all_of(performance_metric_names))
)


performance_validation <- tibble(
  
  check_id = 1:15,
  
  check_name = c(
    
    "Correct scenario-level row count",
    
    "Correct volume-level row count",
    
    "Correct overall row count",
    
    "Unique scenario-reference combinations",
    
    "All probability metrics between zero and one",
    
    "MCC values between minus one and one",
    
    "Sensitivity and false-negative rate reconcile",
    
    "Specificity and false-positive rate reconcile",
    
    "Accuracy and error rate reconcile",
    
    "Correct stable-scenario undefined sensitivity",
    
    "Correct deteriorated-scenario undefined specificity",
    
    "Scenario totals match monitoring evaluations",
    
    "Volume totals match monitoring evaluations",
    
    "Overall totals match monitoring evaluations",
    
    "Empirical high-alert rates match original evaluations"
  ),
  
  passed = c(
    
    nrow(performance_by_scenario) == 12L,
    
    nrow(performance_by_volume) == 4L,
    
    nrow(performance_overall) == 2L,
    
    anyDuplicated(
      
      performance_by_scenario[
        c("reference_id", "scenario_id")
      ]
      
    ) == 0,
    
    all(
      
      purrr::map_lgl(
        
        all_performance_tables[
          bounded_metric_names
        ],
        
        function(x) {
          
          all(
            is.na(x) |
              (x >= 0 & x <= 1)
          )
        }
      )
    ),
    
    all(
      
      is.na(all_performance_tables$mcc) |
        
        abs(all_performance_tables$mcc) <=
        1 + performance_tolerance
    ),
    
    all(
      
      abs(
        
        performance_overall$sensitivity +
          
          performance_overall$false_negative_rate - 1
        
      ) < performance_tolerance
    ),
    
    all(
      
      abs(
        
        performance_overall$specificity +
          
          performance_overall$false_positive_rate - 1
        
      ) < performance_tolerance
    ),
    
    all(
      
      abs(
        
        performance_overall$accuracy +
          
          performance_overall$error_rate - 1
        
      ) < performance_tolerance
    ),
    
    all(
      
      is.na(
        
        performance_by_scenario$sensitivity[
          !performance_by_scenario$is_deteriorated
        ]
      )
    ),
    
    all(
      
      is.na(
        
        performance_by_scenario$specificity[
          performance_by_scenario$is_deteriorated
        ]
      )
    ),
    
    sum(
      performance_by_scenario$total_classifications
    ) == nrow(mc_evaluation),
    
    sum(
      performance_by_volume$total_classifications
    ) == nrow(mc_evaluation),
    
    sum(
      performance_overall$total_classifications
    ) == nrow(mc_evaluation),
    
    all(
      
      abs(
        
        performance_by_scenario$high_alert_rate -
          
          performance_by_scenario$high_signals /
          performance_by_scenario$observations
        
      ) < performance_tolerance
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
  
  performance_validation,
  
  n = Inf,
  
  width = Inf
)

View(performance_validation)

stopifnot(
  all(performance_validation$passed)
)


# 15. Prepare performance visualization data -----------------

performance_chart_data <- performance_overall %>%
  
  select(
    
    reference_id,
    
    sensitivity,
    
    specificity,
    
    precision,
    
    accuracy,
    
    balanced_accuracy,
    
    f1_score
  ) %>%
  
  pivot_longer(
    
    cols = -reference_id,
    
    names_to = "metric",
    
    values_to = "value"
  ) %>%
  
  mutate(
    
    metric = recode(
      
      metric,
      
      sensitivity = "Detection rate",
      
      specificity = "Specificity",
      
      precision = "Precision",
      
      accuracy = "Accuracy",
      
      balanced_accuracy = "Balanced accuracy",
      
      f1_score = "F1-score"
    ),
    
    metric = factor(
      
      metric,
      
      levels = rev(c(
        
        "Detection rate",
        
        "Specificity",
        
        "Precision",
        
        "Accuracy",
        
        "Balanced accuracy",
        
        "F1-score"
      ))
    )
  )


# 16. Create overall performance comparison chart -----------

plot_performance_overall <- ggplot(
  
  performance_chart_data,
  
  aes(
    
    x = value,
    
    y = metric,
    
    fill = reference_id
  )
  
) +
  
  geom_col(
    
    position = position_dodge(width = 0.8),
    
    width = 0.7
  ) +
  
  geom_text(
    
    aes(
      label = percent(
        value,
        accuracy = 0.01
      )
    ),
    
    position = position_dodge(width = 0.8),
    
    hjust = -0.12,
    
    size = 3.6,
    
    color = color_navy
  ) +
  
  scale_fill_manual(
    
    values = c(
      
      "Estimated" = color_blue,
      
      "Known" = color_teal
    ),
    
    labels = c(
      
      "Estimated" = "Estimated baseline",
      
      "Known" = "Known baseline"
    )
  ) +
  
  scale_x_continuous(
    
    labels = label_percent(accuracy = 1),
    
    breaks = seq(0, 1, by = 0.25),
    
    limits = c(0, 1.12)
  ) +
  
  labs(
    
    title =
      "RECON | Overall Monitoring Performance",
    
    subtitle =
      "Estimated versus known reference baseline",
    
    x = "Classification performance",
    
    y = NULL,
    
    fill = NULL,
    
    caption = paste(
      
      "Source: Validated synthetic Monte Carlo experiment.",
      
      "300,000 paired observations evaluated per reference method.",
      
      "Pooled metrics depend on the experimental class mixture.",
      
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
      color = "#64748B"
    ),
    
    axis.title = element_text(
      
      face = "bold",
      
      color = color_navy
    ),
    
    axis.text.y = element_text(
      
      face = "bold",
      
      color = color_navy
    ),
    
    panel.grid.minor = element_blank(),
    
    panel.grid.major.y = element_blank(),
    
    legend.position = "bottom",
    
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

print(plot_performance_overall)


# 17. Export the performance visualization ------------------

dir.create(
  
  "outputs/figures",
  
  recursive = TRUE,
  
  showWarnings = FALSE
)

ggsave(
  
  filename =
    "outputs/figures/13_overall_performance.png",
  
  plot = plot_performance_overall,
  
  width = 14,
  
  height = 8,
  
  dpi = 300,
  
  bg = "white"
)

ggsave(
  
  filename =
    "outputs/figures/13_overall_performance.pdf",
  
  plot = plot_performance_overall,
  
  width = 14,
  
  height = 8,
  
  bg = "white"
)


# 18. Verify performance visualization exports ---------------

performance_figure_paths <- c(
  
  "outputs/figures/13_overall_performance.png",
  
  "outputs/figures/13_overall_performance.pdf"
)

stopifnot(
  
  all(file.exists(performance_figure_paths)),
  
  all(
    file.info(performance_figure_paths)$size > 0
  )
)


# 19. Final performance evaluation summary -------------------

message(
  
  "\n",
  "====================================================\n",
  "RECON | STATISTICAL PERFORMANCE EVALUATION\n",
  "====================================================\n",
  
  "Source file integrity checks: ",
  
  sum(performance_integrity$passed),
  "/",
  nrow(performance_integrity), "\n",
  
  "Unique simulated observations: ",
  
  comma(nrow(mc_simulation)), "\n",
  
  "Monitoring evaluations: ",
  
  comma(nrow(mc_evaluation)), "\n",
  
  "Scenario-level results: ",
  
  nrow(performance_by_scenario), "\n",
  
  "Volume-level results: ",
  
  nrow(performance_by_volume), "\n",
  
  "Overall reference methods: ",
  
  nrow(performance_overall), "\n",
  
  "Core performance metrics: ",
  
  length(performance_metric_names), "\n",
  
  "Performance function tests: ",
  
  sum(performance_function_tests$passed),
  "/",
  nrow(performance_function_tests), "\n",
  
  "Performance validation: ",
  
  sum(performance_validation$passed),
  "/",
  nrow(performance_validation), "\n",
  
  "Visualization exports: 2/2\n",
  
  "Overall status: SUCCESS\n",
  
  "====================================================\n",
  "Performance metrics ready for uncertainty analysis.\n",
  "===================================================="
)


# 20. Define uncertainty analysis parameters -----------------

confidence_level <- 0.95

confidence_alpha <- 1 - confidence_level

confidence_z <- qnorm(
  1 - confidence_alpha / 2
)

rare_event_threshold <- 5


# 21. Define Wilson score confidence intervals --------------

wilson_interval <- function(
    successes,
    trials,
    conf_level = 0.95
) {
  
  stopifnot(
    length(successes) == length(trials),
    all(is.finite(successes)),
    all(is.finite(trials)),
    all(trials > 0),
    all(successes >= 0),
    all(successes <= trials),
    all(successes %% 1 == 0),
    all(trials %% 1 == 0),
    conf_level > 0,
    conf_level < 1
  )
  
  z <- qnorm(
    1 - (1 - conf_level) / 2
  )
  
  estimate <- successes / trials
  
  denominator <- 1 + z^2 / trials
  
  center <- (
    estimate + z^2 / (2 * trials)
  ) / denominator
  
  margin <- (
    
    z * sqrt(
      
      estimate * (1 - estimate) / trials +
        
        z^2 / (4 * trials^2)
    )
    
  ) / denominator
  
  tibble(
    
    estimate = estimate,
    
    lower = pmax(
      0,
      center - margin
    ),
    
    upper = pmin(
      1,
      center + margin
    )
  )
}


# 22. Define exact binomial confidence intervals -------------

exact_binomial_interval <- function(
    successes,
    trials,
    conf_level = 0.95
) {
  
  stopifnot(
    length(successes) == length(trials),
    all(is.finite(successes)),
    all(is.finite(trials)),
    all(trials > 0),
    all(successes >= 0),
    all(successes <= trials),
    all(successes %% 1 == 0),
    all(trials %% 1 == 0),
    conf_level > 0,
    conf_level < 1
  )
  
  purrr::map2_dfr(
    
    successes,
    
    trials,
    
    function(x, n) {
      
      result <- binom.test(
        
        x = x,
        
        n = n,
        
        conf.level = conf_level
      )
      
      tibble(
        
        estimate = x / n,
        
        lower = unname(
          result$conf.int[1]
        ),
        
        upper = unname(
          result$conf.int[2]
        )
      )
    }
  )
}


# 23. Prepare scenario-level uncertainty data ----------------

scenario_uncertainty_base <-
  performance_by_scenario %>%
  
  transmute(
    
    reference_id,
    
    reference_rate,
    
    scenario_id,
    
    volume_condition,
    
    process_condition,
    
    transfers_due,
    
    true_probability,
    
    is_deteriorated,
    
    metric = primary_metric,
    
    successes = high_signals,
    
    trials = observations,
    
    theoretical_probability =
      theoretical_primary_metric
  )


# 24. Calculate Wilson and exact intervals -------------------

scenario_wilson <- wilson_interval(
  
  successes =
    scenario_uncertainty_base$successes,
  
  trials =
    scenario_uncertainty_base$trials,
  
  conf_level =
    confidence_level
  
) %>%
  
  rename(
    
    wilson_estimate = estimate,
    
    wilson_lower = lower,
    
    wilson_upper = upper
  )


scenario_exact <- exact_binomial_interval(
  
  successes =
    scenario_uncertainty_base$successes,
  
  trials =
    scenario_uncertainty_base$trials,
  
  conf_level =
    confidence_level
  
) %>%
  
  rename(
    
    exact_estimate = estimate,
    
    exact_lower = lower,
    
    exact_upper = upper
  )


# 25. Combine scenario uncertainty results ------------------

scenario_uncertainty <- bind_cols(
  
  scenario_uncertainty_base,
  
  scenario_wilson,
  
  scenario_exact
  
) %>%
  
  mutate(
    
    estimate =
      successes / trials,
    
    monte_carlo_se = sqrt(
      
      estimate * (1 - estimate) /
        trials
    ),
    
    expected_events =
      trials * theoretical_probability,
    
    expected_non_events =
      trials * (1 - theoretical_probability),
    
    rare_or_extreme =
      
      successes < rare_event_threshold |
      
      trials - successes <
      rare_event_threshold |
      
      expected_events <
      rare_event_threshold |
      
      expected_non_events <
      rare_event_threshold,
    
    selected_method = if_else(
      
      rare_or_extreme,
      
      "Clopper-Pearson exact",
      
      "Wilson score"
    ),
    
    ci_lower = if_else(
      
      rare_or_extreme,
      
      exact_lower,
      
      wilson_lower
    ),
    
    ci_upper = if_else(
      
      rare_or_extreme,
      
      exact_upper,
      
      wilson_upper
    ),
    
    interval_width =
      ci_upper - ci_lower,
    
    interval_width_pp =
      interval_width * 100,
    
    theoretical_inside_ci =
      
      theoretical_probability >= ci_lower &
      
      theoretical_probability <= ci_upper,
    
    confidence_level =
      .env$confidence_level
    
  ) %>%
  
  arrange(
    reference_id,
    scenario_id
  )


print(
  
  scenario_uncertainty %>%
    
    select(
      
      reference_id,
      
      scenario_id,
      
      metric,
      
      successes,
      
      trials,
      
      estimate,
      
      ci_lower,
      
      ci_upper,
      
      selected_method
    ),
  
  n = Inf,
  
  width = Inf
)

View(scenario_uncertainty)


# 26. Analyze rare and extreme performance outcomes ----------

performance_rare_cases <-
  scenario_uncertainty %>%
  
  filter(rare_or_extreme) %>%
  
  mutate(
    
    observed_zero_events =
      successes == 0,
    
    observed_all_events =
      successes == trials,
    
    interpretation = case_when(
      
      observed_zero_events ~
        
        "Zero observed events; probability may be positive",
      
      observed_all_events ~
        
        "Perfect observed detection; probability may be below one",
      
      TRUE ~
        
        "Rare outcome; exact interval preferred"
    )
  ) %>%
  
  select(
    
    reference_id,
    
    scenario_id,
    
    metric,
    
    successes,
    
    trials,
    
    estimate,
    
    theoretical_probability,
    
    exact_lower,
    
    exact_upper,
    
    interpretation
  )

print(
  
  performance_rare_cases,
  
  n = Inf,
  
  width = Inf
)

View(performance_rare_cases)


# 27. Calculate stratified pooled uncertainty ----------------

pooled_uncertainty <- scenario_uncertainty %>%
  
  group_by(
    reference_id,
    metric
  ) %>%
  
  mutate(
    
    scenario_weight =
      trials / sum(trials),
    
    scenario_variance =
      
      estimate * (1 - estimate) /
      trials
  ) %>%
  
  summarise(
    
    scenarios = n(),
    
    total_trials =
      sum(trials),
    
    total_successes =
      sum(successes),
    
    estimate =
      sum(scenario_weight * estimate),
    
    theoretical_probability = sum(
      
      scenario_weight *
        theoretical_probability
    ),
    
    monte_carlo_variance = sum(
      
      scenario_weight^2 *
        scenario_variance
    ),
    
    .groups = "drop"
    
  ) %>%
  
  mutate(
    
    monte_carlo_se =
      sqrt(monte_carlo_variance),
    
    ci_lower = pmax(
      
      0,
      
      estimate -
        confidence_z * monte_carlo_se
    ),
    
    ci_upper = pmin(
      
      1,
      
      estimate +
        confidence_z * monte_carlo_se
    ),
    
    interval_width_pp =
      (ci_upper - ci_lower) * 100,
    
    confidence_level =
      .env$confidence_level,
    
    interval_method =
      "Stratified normal approximation"
  )


print(
  
  pooled_uncertainty,
  
  n = Inf,
  
  width = Inf
)

View(pooled_uncertainty)


# 28. Calculate paired observation differences ---------------

paired_difference_data <-
  mc_paired_evaluation %>%
  
  transmute(
    
    simulation_id,
    
    scenario_id,
    
    is_deteriorated,
    
    estimated_alert =
      as.integer(high_signal_Estimated),
    
    known_alert =
      as.integer(high_signal_Known),
    
    paired_difference =
      known_alert - estimated_alert
  )


# 29. Calculate scenario-level paired uncertainty ------------

paired_scenario_uncertainty <-
  paired_difference_data %>%
  
  group_by(
    
    scenario_id,
    
    is_deteriorated
  ) %>%
  
  summarise(
    
    observations = n(),
    
    estimated_alert_rate =
      mean(estimated_alert),
    
    known_alert_rate =
      mean(known_alert),
    
    known_only =
      sum(paired_difference == 1),
    
    estimated_only =
      sum(paired_difference == -1),
    
    difference =
      mean(paired_difference),
    
    paired_variance =
      var(paired_difference),
    
    .groups = "drop"
    
  ) %>%
  
  mutate(
    
    monte_carlo_se = sqrt(
      
      paired_variance /
        observations
    ),
    
    ci_lower = pmax(
      
      -1,
      
      difference -
        confidence_z * monte_carlo_se
    ),
    
    ci_upper = pmin(
      
      1,
      
      difference +
        confidence_z * monte_carlo_se
    ),
    
    difference_pp =
      difference * 100,
    
    ci_lower_pp =
      ci_lower * 100,
    
    ci_upper_pp =
      ci_upper * 100,
    
    metric = if_else(
      
      is_deteriorated,
      
      "Detection rate difference",
      
      "False-positive rate difference"
    ),
    
    interval_method = if_else(
      
      known_only + estimated_only == 0,
      
      "Zero observed discordance",
      
      "Paired normal approximation"
    )
  )


# For our nested high-alert rules, discordance can only
# occur in the direction of the known baseline.

stopifnot(
  
  all(
    paired_scenario_uncertainty$estimated_only == 0
  )
)


# Use exact intervals for scenario-level discordance.

paired_exact <- exact_binomial_interval(
  
  successes =
    paired_scenario_uncertainty$known_only,
  
  trials =
    paired_scenario_uncertainty$observations,
  
  conf_level =
    confidence_level
  
) %>%
  
  rename(
    
    exact_difference = estimate,
    
    exact_lower = lower,
    
    exact_upper = upper
  )


paired_scenario_uncertainty <- bind_cols(
  
  paired_scenario_uncertainty,
  
  paired_exact
  
) %>%
  
  mutate(
    
    ci_lower = exact_lower,
    
    ci_upper = exact_upper,
    
    ci_lower_pp = ci_lower * 100,
    
    ci_upper_pp = ci_upper * 100,
    
    interval_method =
      "Exact interval for nested alert discordance"
  )


print(
  
  paired_scenario_uncertainty,
  
  n = Inf,
  
  width = Inf
)

View(paired_scenario_uncertainty)


# 30. Calculate stratified paired differences ----------------

paired_pooled_uncertainty <-
  paired_scenario_uncertainty %>%
  
  group_by(metric) %>%
  
  mutate(
    
    scenario_weight =
      observations / sum(observations)
  ) %>%
  
  summarise(
    
    scenarios = n(),
    
    observations =
      sum(observations),
    
    additional_known_alerts =
      sum(known_only),
    
    additional_estimated_alerts =
      sum(estimated_only),
    
    difference =
      sum(scenario_weight * difference),
    
    monte_carlo_variance = sum(
      
      scenario_weight^2 *
        
        paired_variance /
        
        observations
    ),
    
    .groups = "drop"
    
  ) %>%
  
  mutate(
    
    monte_carlo_se =
      sqrt(monte_carlo_variance),
    
    ci_lower = pmax(
      
      -1,
      
      difference -
        confidence_z * monte_carlo_se
    ),
    
    ci_upper = pmin(
      
      1,
      
      difference +
        confidence_z * monte_carlo_se
    ),
    
    difference_pp =
      difference * 100,
    
    ci_lower_pp =
      ci_lower * 100,
    
    ci_upper_pp =
      ci_upper * 100,
    
    confidence_level =
      .env$confidence_level,
    
    interval_method =
      "Stratified paired normal approximation"
  )


print(
  
  paired_pooled_uncertainty,
  
  n = Inf,
  
  width = Inf
)

View(paired_pooled_uncertainty)


# 31. Prepare uncertainty-aware business findings ------------

uncertainty_business_summary <-
  paired_pooled_uncertainty %>%
  
  transmute(
    
    metric,
    
    observations,
    
    additional_known_alerts,
    
    difference_pp,
    
    ci_lower_pp,
    
    ci_upper_pp,
    
    interpretation = case_when(
      
      metric == "Detection rate difference" ~
        
        "Additional detection sensitivity",
      
      TRUE ~
        
        "Additional upper-tail false alarms"
    )
  )


print(
  
  uncertainty_business_summary,
  
  width = Inf
)

View(uncertainty_business_summary)


# 32. Prepare scenario confidence interval chart data --------

uncertainty_chart_data <-
  scenario_uncertainty %>%
  
  mutate(
    
    scenario_label = paste0(
      
      scenario_id,
      
      " | ",
      
      comma(transfers_due),
      
      " payments | ",
      
      percent(
        true_probability,
        accuracy = 1
      )
    ),
    
    scenario_label = factor(
      
      scenario_label,
      
      levels = rev(
        unique(scenario_label)
      )
    ),
    
    metric = factor(
      
      metric,
      
      levels = c(
        
        "False-positive rate",
        
        "Detection rate"
      )
    )
  )


# 33. Create scenario confidence interval forest plot --------

plot_scenario_uncertainty <- ggplot(
  
  uncertainty_chart_data,
  
  aes(
    
    x = estimate,
    
    y = scenario_label,
    
    color = reference_id
  )
  
) +
  
  geom_errorbar(
    
    aes(
      
      xmin = ci_lower,
      
      xmax = ci_upper
    ),
    
    orientation = "y",
    
    width = 0.18,
    
    position = position_dodge(
      width = 0.55
    ),
    
    linewidth = 0.9
  ) +
  
  geom_point(
    
    position = position_dodge(
      width = 0.55
    ),
    
    size = 3
  ) +
  
  facet_wrap(
    
    ~ metric,
    
    ncol = 1,
    
    scales = "free"
  ) +
  
  scale_color_manual(
    
    values = c(
      
      "Estimated" = color_blue,
      
      "Known" = color_teal
    ),
    
    labels = c(
      
      "Estimated" = "Estimated baseline",
      
      "Known" = "Known baseline"
    )
  ) +
  
  scale_x_continuous(
    
    labels = label_percent(
      accuracy = 0.01
    ),
    
    expand = expansion(
      mult = c(0.05, 0.08)
    )
  ) +
  
  labs(
    
    title =
      "RECON | Scenario-Level Performance Uncertainty",
    
    subtitle =
      "Empirical estimates with 95% confidence intervals",
    
    x = "Monitoring probability",
    
    y = NULL,
    
    color = NULL,
    
    caption = paste(
      
      "Source: Validated synthetic Monte Carlo experiment.",
      
      "50,000 observations per scenario and reference method.",
      
      "Wilson intervals; exact intervals for rare or extreme outcomes.",
      
      "Horizontal scales differ between panels.",
      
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
      color = "#64748B"
    ),
    
    strip.text = element_text(
      
      face = "bold",
      
      size = 12,
      
      color = color_navy
    ),
    
    strip.background = element_rect(
      
      fill = color_background,
      
      color = NA
    ),
    
    axis.title = element_text(
      
      face = "bold",
      
      color = color_navy
    ),
    
    panel.grid.minor = element_blank(),
    
    panel.grid.major.y = element_blank(),
    
    panel.spacing = grid::unit(
      1.5,
      "lines"
    ),
    
    legend.position = "bottom",
    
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

print(plot_scenario_uncertainty)


ggsave(
  
  filename =
    "outputs/figures/14_scenario_uncertainty.png",
  
  plot = plot_scenario_uncertainty,
  
  width = 14,
  
  height = 9,
  
  dpi = 300,
  
  bg = "white"
)


ggsave(
  
  filename =
    "outputs/figures/14_scenario_uncertainty.pdf",
  
  plot = plot_scenario_uncertainty,
  
  width = 14,
  
  height = 9,
  
  bg = "white"
)


# 34. Visualize paired reference-method differences -----------

plot_paired_uncertainty <- ggplot(
  
  paired_scenario_uncertainty,
  
  aes(
    
    x = difference_pp,
    
    y = factor(
      scenario_id,
      levels = rev(
        scenario_design$scenario_id
      )
    )
  )
  
) +
  
  geom_vline(
    
    xintercept = 0,
    
    linetype = "dashed",
    
    color = "#94A3B8"
  ) +
  
  geom_errorbar(
    
    aes(
      
      xmin = ci_lower_pp,
      
      xmax = ci_upper_pp
    ),
    
    orientation = "y",
    
    width = 0.18,
    
    color = color_blue,
    
    linewidth = 1
  ) +
  
  geom_point(
    
    color = color_teal,
    
    size = 3.5
  ) +
  
  facet_wrap(
    
    ~ metric,
    
    ncol = 1,
    
    scales = "free"
  ) +
  
  labs(
    
    title =
      "RECON | Paired Reference-Method Comparison",
    
    subtitle =
      "Known minus estimated baseline | Exact 95% intervals",
    
    x = "Additional alert probability (percentage points)",
    
    y = "Experimental scenario",
    
    caption = paste(
      
      "Source: Validated paired Monte Carlo observations.",
      
      "Positive differences indicate more high alerts using the known baseline.",
      
      "Additional alerts are beneficial in deteriorated scenarios but false alarms in stable scenarios.",
      
      "Horizontal scales differ between panels.",
      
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
      color = "#64748B"
    ),
    
    strip.text = element_text(
      
      face = "bold",
      
      color = color_navy
    ),
    
    strip.background = element_rect(
      
      fill = color_background,
      
      color = NA
    ),
    
    axis.title = element_text(
      
      face = "bold",
      
      color = color_navy
    ),
    
    panel.grid.minor = element_blank(),
    
    panel.grid.major.y = element_blank(),
    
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


print(plot_paired_uncertainty)


ggsave(
  
  filename =
    "outputs/figures/15_paired_uncertainty.png",
  
  plot = plot_paired_uncertainty,
  
  width = 14,
  
  height = 9,
  
  dpi = 300,
  
  bg = "white"
)


ggsave(
  
  filename =
    "outputs/figures/15_paired_uncertainty.pdf",
  
  plot = plot_paired_uncertainty,
  
  width = 14,
  
  height = 9,
  
  bg = "white"
)


# 35. Test confidence interval functions ---------------------

ci_test_wilson <- wilson_interval(
  
  successes = c(0, 50, 100),
  
  trials = rep(100, 3)
)


ci_test_exact <- exact_binomial_interval(
  
  successes = c(0, 50, 100),
  
  trials = rep(100, 3)
)


uncertainty_function_tests <- tibble(
  
  check_id = 1:10,
  
  check_name = c(
    
    "Wilson zero-event lower bound equals zero",
    
    "Wilson zero-event upper bound is positive",
    
    "Wilson all-event upper bound equals one",
    
    "Wilson all-event lower bound is below one",
    
    "Wilson interval is symmetric at probability 0.5",
    
    "Exact zero-event lower bound equals zero",
    
    "Exact all-event upper bound equals one",
    
    "Exact zero-event upper bound matches formula",
    
    "Exact all-event lower bound matches formula",
    
    "All test intervals contain observed estimates"
  ),
  
  passed = c(
    
    near(ci_test_wilson$lower[1], 0),
    
    ci_test_wilson$upper[1] > 0,
    
    near(ci_test_wilson$upper[3], 1),
    
    ci_test_wilson$lower[3] < 1,
    
    near(
      
      ci_test_wilson$lower[2] +
        
        ci_test_wilson$upper[2],
      
      1
    ),
    
    near(ci_test_exact$lower[1], 0),
    
    near(ci_test_exact$upper[3], 1),
    
    near(
      
      ci_test_exact$upper[1],
      
      1 - (confidence_alpha / 2)^(1 / 100)
    ),
    
    near(
      
      ci_test_exact$lower[3],
      
      (confidence_alpha / 2)^(1 / 100)
    ),
    
    all(
      
      ci_test_wilson$estimate >=
        ci_test_wilson$lower -
        performance_tolerance &
        
        ci_test_wilson$estimate <=
        ci_test_wilson$upper +
        performance_tolerance
      
    ) &&
      
      all(
        
        ci_test_exact$estimate >=
          ci_test_exact$lower -
          performance_tolerance &
          
          ci_test_exact$estimate <=
          ci_test_exact$upper +
          performance_tolerance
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
  
  uncertainty_function_tests,
  
  n = Inf,
  
  width = Inf
)

stopifnot(
  all(uncertainty_function_tests$passed)
)


# 36. Validate uncertainty analysis results ------------------

uncertainty_validation <- tibble(
  
  check_id = 1:15,
  
  check_name = c(
    
    "Correct scenario uncertainty row count",
    
    "Correct pooled uncertainty row count",
    
    "Correct paired scenario row count",
    
    "Correct paired pooled row count",
    
    "Scenario confidence limits are valid",
    
    "Scenario intervals contain observed estimates",
    
    "Pooled confidence limits are valid",
    
    "Pooled intervals contain observed estimates",
    
    "All rare or extreme cases use exact intervals",
    
    "All interval widths are nonnegative",
    
    "Scenario estimates match original performance",
    
    "Paired differences match marginal alert rates",
    
    "Paired differences reconcile with discordant counts",
    
    "Paired scenario intervals contain estimates",
    
    "Pooled paired differences match overall results"
  ),
  
  passed = c(
    
    nrow(scenario_uncertainty) == 12L,
    
    nrow(pooled_uncertainty) == 4L,
    
    nrow(paired_scenario_uncertainty) == 6L,
    
    nrow(paired_pooled_uncertainty) == 2L,
    
    all(
      
      scenario_uncertainty$ci_lower >= 0 &
        
        scenario_uncertainty$ci_upper <= 1 &
        
        scenario_uncertainty$ci_lower <=
        scenario_uncertainty$ci_upper
    ),
    
    all(
      
      scenario_uncertainty$estimate >=
        
        scenario_uncertainty$ci_lower -
        performance_tolerance &
        
        scenario_uncertainty$estimate <=
        
        scenario_uncertainty$ci_upper +
        performance_tolerance
    ),
    
    all(
      
      pooled_uncertainty$ci_lower >= 0 &
        
        pooled_uncertainty$ci_upper <= 1 &
        
        pooled_uncertainty$ci_lower <=
        pooled_uncertainty$ci_upper
    ),
    
    all(
      
      pooled_uncertainty$estimate >=
        
        pooled_uncertainty$ci_lower -
        performance_tolerance &
        
        pooled_uncertainty$estimate <=
        
        pooled_uncertainty$ci_upper +
        performance_tolerance
    ),
    
    all(
      
      scenario_uncertainty$selected_method[
        scenario_uncertainty$rare_or_extreme
      ] == "Clopper-Pearson exact"
    ),
    
    all(
      
      scenario_uncertainty$interval_width >= 0
    ),
    
    all(
      
      abs(
        
        scenario_uncertainty$estimate -
          
          performance_by_scenario$
          primary_metric_value
        
      ) < performance_tolerance
    ),
    
    all(
      
      abs(
        
        paired_scenario_uncertainty$difference -
          
          (
            paired_scenario_uncertainty$
              known_alert_rate -
              
              paired_scenario_uncertainty$
              estimated_alert_rate
          )
        
      ) < performance_tolerance
    ),
    
    all(
      
      abs(
        
        paired_scenario_uncertainty$difference -
          
          (
            paired_scenario_uncertainty$known_only -
              
              paired_scenario_uncertainty$estimated_only
          ) /
          
          paired_scenario_uncertainty$observations
        
      ) < performance_tolerance
    ),
    
    all(
      
      paired_scenario_uncertainty$difference >=
        
        paired_scenario_uncertainty$ci_lower -
        performance_tolerance &
        
        paired_scenario_uncertainty$difference <=
        
        paired_scenario_uncertainty$ci_upper +
        performance_tolerance
    ),
    
    near(
      
      paired_pooled_uncertainty$difference[
        paired_pooled_uncertainty$metric ==
          "Detection rate difference"
      ],
      
      performance_reference_comparison$difference[
        performance_reference_comparison$metric ==
          "sensitivity"
      ]
      
    ) &&
      
      near(
        
        paired_pooled_uncertainty$difference[
          paired_pooled_uncertainty$metric ==
            "False-positive rate difference"
        ],
        
        performance_reference_comparison$difference[
          performance_reference_comparison$metric ==
            "false_positive_rate"
        ]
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
  
  uncertainty_validation,
  
  n = Inf,
  
  width = Inf
)

View(uncertainty_validation)

stopifnot(
  all(uncertainty_validation$passed)
)


# 37. Verify uncertainty visualization exports ---------------

uncertainty_figure_paths <- c(
  
  "outputs/figures/14_scenario_uncertainty.png",
  
  "outputs/figures/14_scenario_uncertainty.pdf",
  
  "outputs/figures/15_paired_uncertainty.png",
  
  "outputs/figures/15_paired_uncertainty.pdf"
)


stopifnot(
  
  all(file.exists(uncertainty_figure_paths)),
  
  all(
    file.info(uncertainty_figure_paths)$size > 0
  )
)


# 38. Final uncertainty analysis summary ---------------------

message(
  
  "\n",
  "====================================================\n",
  "RECON | MONTE CARLO UNCERTAINTY ANALYSIS\n",
  "====================================================\n",
  
  "Confidence level: ",
  percent(confidence_level), "\n",
  
  "Scenario-level intervals: ",
  nrow(scenario_uncertainty), "\n",
  
  "Wilson intervals selected: ",
  sum(
    scenario_uncertainty$selected_method ==
      "Wilson score"
  ), "\n",
  
  "Exact intervals selected: ",
  sum(
    scenario_uncertainty$selected_method ==
      "Clopper-Pearson exact"
  ), "\n",
  
  "Pooled uncertainty estimates: ",
  nrow(pooled_uncertainty), "\n",
  
  "Paired scenario comparisons: ",
  nrow(paired_scenario_uncertainty), "\n",
  
  "Paired pooled comparisons: ",
  nrow(paired_pooled_uncertainty), "\n",
  
  "Confidence interval function tests: ",
  sum(uncertainty_function_tests$passed),
  "/",
  nrow(uncertainty_function_tests), "\n",
  
  "Uncertainty validation: ",
  sum(uncertainty_validation$passed),
  "/",
  nrow(uncertainty_validation), "\n",
  
  "Visualization exports: ",
  sum(file.exists(uncertainty_figure_paths)),
  "/",
  length(uncertainty_figure_paths), "\n",
  
  "Overall status: SUCCESS\n",
  
  "====================================================\n",
  "Ready for transaction-volume sensitivity analysis.\n",
  "===================================================="
)

