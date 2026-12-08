# Run from the repository root. Keep generated files separate from the snapshot.
source_dir <- normalizePath("R", mustWork = TRUE)
target <- file.path(getwd(), "build")
if (dir.exists(target) && length(list.files(target, all.files = TRUE, no.. = TRUE))) {
  stop("For a fresh run, move the previous build directory aside first.")
}
dir.create(target, showWarnings = FALSE)
if (!file.copy(source_dir, target, recursive = TRUE)) stop("Could not copy the R sources.")
setwd(target)
for (path in c("outputs/figures", "outputs/tables", "data/raw", "data/processed",
               "documentation", "reports", "powerbi")) {
  dir.create(path, recursive = TRUE, showWarnings = FALSE)
}
# The original scripts include interactive RStudio previews.
View <- function(...) invisible(NULL)
for (script in sort(list.files("R", pattern = "\\.R$", full.names = TRUE))) {
  message("Running ", script)
  source(script)
  if (startsWith(basename(script), "11_")) {
    # Stage 17 reads these stage-11 objects from disk. Restore the original
    # project's recovery-manifest handoff without importing archived results.
    groups <- list(
      performance = c("performance_by_scenario", "performance_by_volume",
                      "performance_overall", "performance_reference_comparison"),
      uncertainty = c("scenario_uncertainty", "pooled_uncertainty",
                      "paired_scenario_uncertainty", "paired_pooled_uncertainty"),
      quality_recovery = c("performance_function_tests", "performance_validation",
                           "uncertainty_validation")
    )
    for (group in names(groups)) {
      folder <- file.path("outputs", "tables", group)
      dir.create(folder, recursive = TRUE, showWarnings = FALSE)
      for (object in groups[[group]]) {
        readr::write_csv(get(object), file.path(folder, paste0(object, ".csv")))
      }
    }
  }
}
