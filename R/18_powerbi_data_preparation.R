
# ============================================================
# PROJECT: RECON | Payment Reconciliation Intelligence
# SCRIPT: 18_powerbi_data_preparation.R
# PURPOSE: Prepare and validate Power BI reporting data
# DATA SOURCE: Validated final analytical package
# ============================================================


# 1. Load required libraries ---------------------------------

library(tidyverse)
library(openxlsx)
library(readxl)


# 2. Define project paths ------------------------------------

source_path <- file.path(
  "data",
  "processed",
  "final",
  "recon_final_analytical_package.rds"
)

powerbi_directory <- "powerbi"
workbook_directory <- "powerbi/data/workbook"
audit_directory <- "outputs/tables/powerbi"

workbook_path <- file.path(
  workbook_directory,
  "RECON_PowerBI_Data.xlsx"
)

audit_workbook_path <- file.path(
  workbook_directory,
  "RECON_PowerBI_Documentation.xlsx"
)

directories <- c(
  workbook_directory,
  audit_directory
)

for (directory in directories) {
  dir.create(
    directory,
    recursive = TRUE,
    showWarnings = FALSE
  )
}

stopifnot(file.exists(source_path))


# 3. Load the validated analytical package --------------------

source_checksum <- unname(
  tools::md5sum(source_path)
)

analytical_package <- readRDS(source_path)

required_components <- c(
  "project",
  "datasets",
  "table_dictionary",
  "field_dictionary",
  "relationship_blueprint",
  "relationship_validation",
  "analytical_validation",
  "roundtrip_validation"
)

stopifnot(
  is.list(analytical_package),
  all(required_components %in% names(analytical_package))
)

reporting_tables <- analytical_package$datasets

stopifnot(
  length(reporting_tables) == 38L,
  !is.null(names(reporting_tables)),
  !anyDuplicated(names(reporting_tables)),
  all(vapply(
    reporting_tables,
    is.data.frame,
    logical(1)
  ))
)


# 4. Define project design system ----------------------------

color_navy <- "#142D4E"
color_blue <- "#3478B8"
color_teal <- "#0D9488"
color_orange <- "#D97706"
color_red <- "#DC2626"
color_background <- "#F1F5F9"


# 5. Validate Excel compatibility ----------------------------

supported_column <- function(x) {
  
  if (inherits(x, "Date")) {
    return(TRUE)
  }
  
  if (inherits(x, "POSIXt")) {
    return(FALSE)
  }
  
  is.character(x) ||
    is.factor(x) ||
    is.logical(x) ||
    is.integer(x) ||
    is.double(x)
}

compatibility_results <- imap_dfr(
  
  reporting_tables,
  
  function(data, table_name) {
    
    tibble(
      table_name = table_name,
      rows = nrow(data),
      columns = ncol(data),
      
      valid_dimensions =
        nrow(data) > 0L &&
        nrow(data) <= 1048575L &&
        ncol(data) > 0L &&
        ncol(data) <= 16384L,
      
      unique_columns =
        !anyDuplicated(tolower(names(data))),
      
      valid_column_names =
        all(nzchar(names(data))),
      
      supported_types =
        all(vapply(
          data,
          supported_column,
          logical(1)
        )),
      
      finite_numeric_values =
        all(vapply(
          data,
          function(x) {
            if (is.numeric(x)) {
              return(!any(is.infinite(x) | is.nan(x)))
            }
            TRUE
          },
          logical(1)
        )),
      
      valid_text_length =
        all(vapply(
          data,
          function(x) {
            if (is.character(x) || is.factor(x)) {
              return(
                all(
                  nchar(as.character(x)) <= 32767,
                  na.rm = TRUE
                )
              )
            }
            TRUE
          },
          logical(1)
        ))
    )
  }
) %>%
  mutate(
    passed =
      valid_dimensions &
      unique_columns &
      valid_column_names &
      supported_types &
      finite_numeric_values &
      valid_text_length,
    
    status = if_else(
      passed,
      "PASS",
      "FAIL"
    )
  )

print(
  compatibility_results,
  n = Inf,
  width = Inf
)

stopifnot(all(compatibility_results$passed))


# 6. Generate valid Excel worksheet names ---------------------

make_sheet_names <- function(x) {
  
  clean_names <- gsub(
    "[^A-Za-z0-9_]",
    "_",
    x
  )
  
  clean_names <- substr(
    clean_names,
    1L,
    31L
  )
  
  result <- character(length(clean_names))
  
  for (i in seq_along(clean_names)) {
    
    candidate <- clean_names[i]
    suffix <- 1L
    
    while (
      tolower(candidate) %in%
      tolower(result[seq_len(i - 1L)])
    ) {
      
      suffix_text <- paste0("_", suffix)
      
      candidate <- paste0(
        substr(
          clean_names[i],
          1L,
          31L - nchar(suffix_text)
        ),
        suffix_text
      )
      
      suffix <- suffix + 1L
    }
    
    result[i] <- candidate
  }
  
  result
}


# 7. Generate Excel structured table names --------------------

make_excel_table_names <- function(x) {
  
  result <- paste0(
    "tbl_",
    gsub(
      "[^A-Za-z0-9_]",
      "_",
      x
    )
  )
  
  make.unique(
    result,
    sep = "_"
  )
}

table_mapping <- tibble(
  
  analytical_table = names(reporting_tables),
  
  worksheet_name = make_sheet_names(
    names(reporting_tables)
  ),
  
  excel_table_name = make_excel_table_names(
    names(reporting_tables)
  ),
  
  rows = map_int(
    reporting_tables,
    nrow
  ),
  
  columns = map_int(
    reporting_tables,
    ncol
  )
)

stopifnot(
  nrow(table_mapping) == 38L,
  
  all(
    nchar(table_mapping$worksheet_name) <= 31L
  ),
  
  !anyDuplicated(
    tolower(table_mapping$worksheet_name)
  ),
  
  !anyDuplicated(
    tolower(table_mapping$excel_table_name)
  )
)


# 8. Prepare Excel-compatible datasets ------------------------

prepare_excel_data <- function(data) {
  
  data <- as.data.frame(data)
  
  for (column in names(data)) {
    
    if (is.factor(data[[column]])) {
      
      data[[column]] <- as.character(
        data[[column]]
      )
    }
  }
  
  data
}

excel_datasets <- map(
  reporting_tables,
  prepare_excel_data
)


# 9. Create column type mapping -------------------------------

get_excel_type <- function(x) {
  
  if (inherits(x, "Date")) {
    return("date")
  }
  
  if (is.logical(x)) {
    return("logical")
  }
  
  if (is.numeric(x)) {
    return("numeric")
  }
  
  "text"
}

get_powerbi_type <- function(x) {
  
  if (inherits(x, "Date")) {
    return("Date")
  }
  
  if (is.logical(x)) {
    return("True/False")
  }
  
  if (is.integer(x)) {
    return("Whole number")
  }
  
  if (is.double(x)) {
    return("Decimal number")
  }
  
  "Text"
}

column_type_mapping <- imap_dfr(
  
  excel_datasets,
  
  function(data, table_name) {
    
    tibble(
      analytical_table = table_name,
      column_name = names(data),
      
      source_r_class = map_chr(
        reporting_tables[[table_name]],
        ~ paste(class(.x), collapse = ", ")
      ),
      
      excel_read_type = map_chr(
        data,
        get_excel_type
      ),
      
      recommended_powerbi_type = map_chr(
        data,
        get_powerbi_type
      ),
      
      missing_values = map_int(
        data,
        ~ sum(is.na(.x))
      )
    )
  }
)


# 10. Define workbook formatting -----------------------------

header_style <- createStyle(
  fontName = "Calibri",
  fontSize = 11,
  fontColour = "#FFFFFF",
  fgFill = color_navy,
  textDecoration = "bold",
  halign = "left",
  valign = "center"
)

date_style <- createStyle(
  numFmt = "yyyy-mm-dd"
)

integer_style <- createStyle(
  numFmt = "#,##0"
)

decimal_style <- createStyle(
  numFmt = "General"
)


# 11. Create workbook ----------------------------------------

recon_workbook <- createWorkbook(
  creator = "Nouha Boukhris",
  title = "RECON | Power BI Analytical Data",
  subject = "Payment Reconciliation Intelligence"
)


# 12. Write all structured analytical tables -----------------

for (i in seq_len(nrow(table_mapping))) {
  
  table_name <- table_mapping$analytical_table[i]
  
  sheet_name <- table_mapping$worksheet_name[i]
  
  excel_table_name <- table_mapping$excel_table_name[i]
  
  data <- excel_datasets[[table_name]]
  
  addWorksheet(
    recon_workbook,
    sheetName = sheet_name,
    gridLines = FALSE,
    tabColour = color_blue
  )
  
  writeDataTable(
    wb = recon_workbook,
    sheet = sheet_name,
    x = data,
    startRow = 1,
    startCol = 1,
    tableName = excel_table_name,
    tableStyle = "TableStyleMedium2",
    withFilter = TRUE,
    keepNA = FALSE
  )
  
  addStyle(
    recon_workbook,
    sheet = sheet_name,
    style = header_style,
    rows = 1,
    cols = seq_len(ncol(data)),
    gridExpand = TRUE,
    stack = TRUE
  )
  
  freezePane(
    recon_workbook,
    sheet = sheet_name,
    firstRow = TRUE
  )
  
  setRowHeights(
    recon_workbook,
    sheet = sheet_name,
    rows = 1,
    heights = 25
  )
  
  column_widths <- pmin(
    42,
    pmax(
      15,
      nchar(names(data)) + 4
    )
  )
  
  setColWidths(
    recon_workbook,
    sheet = sheet_name,
    cols = seq_len(ncol(data)),
    widths = column_widths
  )
  
  date_columns <- which(
    vapply(
      data,
      inherits,
      logical(1),
      what = "Date"
    )
  )
  
  integer_columns <- which(
    vapply(
      data,
      is.integer,
      logical(1)
    )
  )
  
  decimal_columns <- which(
    vapply(
      data,
      function(x) {
        is.double(x) &&
          !inherits(x, "Date")
      },
      logical(1)
    )
  )
  
  data_rows <- seq.int(
    2L,
    nrow(data) + 1L
  )
  
  if (length(date_columns) > 0L) {
    
    addStyle(
      recon_workbook,
      sheet = sheet_name,
      style = date_style,
      rows = data_rows,
      cols = date_columns,
      gridExpand = TRUE,
      stack = TRUE
    )
  }
  
  if (length(integer_columns) > 0L) {
    
    addStyle(
      recon_workbook,
      sheet = sheet_name,
      style = integer_style,
      rows = data_rows,
      cols = integer_columns,
      gridExpand = TRUE,
      stack = TRUE
    )
  }
  
  if (length(decimal_columns) > 0L) {
    
    addStyle(
      recon_workbook,
      sheet = sheet_name,
      style = decimal_style,
      rows = data_rows,
      cols = decimal_columns,
      gridExpand = TRUE,
      stack = TRUE
    )
  }
}


# 13. Export the analytical workbook -------------------------

saveWorkbook(
  recon_workbook,
  file = workbook_path,
  overwrite = TRUE
)

stopifnot(
  file.exists(workbook_path),
  file.info(workbook_path)$size > 0
)


# 14. Validate worksheet and table structure ------------------

exported_sheets <- excel_sheets(workbook_path)

worksheet_validation <- tibble(
  
  test_name = c(
    "Workbook exists",
    "Workbook is not empty",
    "Correct worksheet count",
    "Worksheet names preserved",
    "Worksheet names are unique"
  ),
  
  passed = c(
    file.exists(workbook_path),
    
    file.info(workbook_path)$size > 0,
    
    length(exported_sheets) ==
      nrow(table_mapping),
    
    identical(
      exported_sheets,
      table_mapping$worksheet_name
    ),
    
    !anyDuplicated(
      tolower(exported_sheets)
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

stopifnot(all(worksheet_validation$passed))

restored_workbook <- loadWorkbook(
  workbook_path
)

structured_table_validation <- map_dfr(
  
  seq_len(nrow(table_mapping)),
  
  function(i) {
    
    actual_tables <- getTables(
      restored_workbook,
      sheet = table_mapping$worksheet_name[i]
    )
    
    tibble(
      
      analytical_table =
        table_mapping$analytical_table[i],
      
      expected_table =
        table_mapping$excel_table_name[i],
      
      actual_table_count =
        length(actual_tables),
      
      passed =
        length(actual_tables) == 1L &&
        table_mapping$excel_table_name[i] %in%
        actual_tables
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

stopifnot(
  all(structured_table_validation$passed)
)


# 15. Define analytical comparison function ------------------

compare_excel_column <- function(original, restored) {
  
  if (length(original) != length(restored)) {
    return(FALSE)
  }
  
  if (is.character(original)) {
    
    # Excel blank cells cannot reliably distinguish
    # an empty string from a missing text value.
    
    original[!is.na(original) & original == ""] <-
      NA_character_
    
    restored[!is.na(restored) & restored == ""] <-
      NA_character_
  }
  
  if (!identical(
    is.na(original),
    is.na(restored)
  )) {
    return(FALSE)
  }
  
  valid <- !is.na(original)
  
  if (inherits(original, "Date")) {
    
    return(
      identical(
        as.Date(original[valid]),
        as.Date(restored[valid], tz = "UTC")
      )
    )
  }
  
  if (is.logical(original)) {
    
    return(
      identical(
        original[valid],
        restored[valid]
      )
    )
  }
  
  if (is.integer(original)) {
    
    return(
      all(
        original[valid] == restored[valid]
      )
    )
  }
  
  if (is.numeric(original)) {
    
    # Excel uses finite-precision numeric storage.
    # Compare nonzero values using relative tolerance.
    
    a <- original[valid]
    b <- restored[valid]
    
    zero_match <- all(
      (a == 0) == (b == 0)
    )
    
    nonzero <- a != 0
    
    numeric_match <- all(
      abs(a[nonzero] - b[nonzero]) <=
        1e-12 * abs(a[nonzero])
    )
    
    return(zero_match && numeric_match)
  }
  
  identical(
    as.character(original[valid]),
    as.character(restored[valid])
  )
}


# 16. Import and validate every exported worksheet -----------

restored_datasets <- vector(
  mode = "list",
  length = nrow(table_mapping)
)

names(restored_datasets) <-
  table_mapping$analytical_table

roundtrip_results <- vector(
  mode = "list",
  length = nrow(table_mapping)
)

column_validation_results <- vector(
  mode = "list",
  length = nrow(table_mapping)
)

for (i in seq_len(nrow(table_mapping))) {
  
  table_name <- table_mapping$analytical_table[i]
  
  sheet_name <- table_mapping$worksheet_name[i]
  
  original <- excel_datasets[[table_name]]
  
  expected_types <- map_chr(
    original,
    get_excel_type
  )
  
  restored <- read_excel(
    path = workbook_path,
    sheet = sheet_name,
    range = cell_limits(
      c(1L, 1L),
      c(nrow(original) + 1L, ncol(original))
    ),
    col_types = unname(expected_types),
    trim_ws = FALSE,
    .name_repair = "minimal"
  )
  
  restored_datasets[[table_name]] <- restored
  
  dimensions_match <- identical(
    dim(original),
    dim(restored)
  )
  
  names_match <- identical(
    names(original),
    names(restored)
  )
  
  column_checks <- map2_lgl(
    original,
    restored,
    compare_excel_column
  )
  
  column_validation_results[[i]] <- tibble(
    
    analytical_table = table_name,
    
    column_name = names(original),
    
    expected_excel_type =
      unname(expected_types),
    
    restored_excel_type =
      unname(map_chr(
        restored,
        function(x) {
          if (inherits(x, "POSIXt")) {
            return("date")
          }
          get_excel_type(x)
        }
      )),
    
    values_match = unname(column_checks)
    
  ) %>%
    mutate(
      types_match =
        expected_excel_type ==
        restored_excel_type,
      
      passed =
        types_match &
        values_match,
      
      status = if_else(
        passed,
        "PASS",
        "FAIL"
      )
    )
  
  roundtrip_results[[i]] <- tibble(
    
    analytical_table = table_name,
    
    worksheet_name = sheet_name,
    
    original_rows = nrow(original),
    
    restored_rows = nrow(restored),
    
    original_columns = ncol(original),
    
    restored_columns = ncol(restored),
    
    dimensions_match = dimensions_match,
    
    column_names_match = names_match,
    
    column_types_match = all(
      column_validation_results[[i]]$types_match
    ),
    
    analytical_values_match =
      all(column_checks)
  )
}

excel_roundtrip_validation <- bind_rows(
  roundtrip_results
) %>%
  mutate(
    passed =
      dimensions_match &
      column_names_match &
      column_types_match &
      analytical_values_match,
    
    status = if_else(
      passed,
      "PASS",
      "FAIL"
    )
  )

excel_column_validation <- bind_rows(
  column_validation_results
)

print(
  excel_roundtrip_validation,
  n = Inf,
  width = Inf
)

write_csv(
  excel_roundtrip_validation,
  file.path(
    audit_directory,
    "excel_roundtrip_validation.csv"
  )
)

write_csv(
  excel_column_validation,
  file.path(
    audit_directory,
    "excel_column_validation.csv"
  )
)

stopifnot(
  all(excel_roundtrip_validation$passed),
  all(excel_column_validation$passed)
)


# 17. Define semantic model relationship blueprint ------------

powerbi_relationships <- tribble(
  
  ~dimension_table, ~dimension_key,
  ~fact_table, ~fact_key,
  
  "scenario_design", "scenario_id",
  "performance_by_scenario", "scenario_id",
  
  "scenario_design", "scenario_id",
  "scenario_uncertainty", "scenario_id",
  
  "scenario_design", "scenario_id",
  "paired_scenario_uncertainty", "scenario_id",
  
  "reference_design", "reference_id",
  "performance_by_scenario", "reference_id",
  
  "reference_design", "reference_id",
  "performance_by_volume", "reference_id",
  
  "reference_design", "reference_id",
  "performance_overall", "reference_id",
  
  "reference_design", "reference_id",
  "scenario_uncertainty", "reference_id"
  
) %>%
  mutate(
    
    cardinality = "One-to-many",
    
    cross_filter_direction = "Single",
    
    relationship_status = "Proposed"
  )


# 18. Validate relationship keys ------------------------------

validate_relationship <- function(
    dimension_table,
    dimension_key,
    fact_table,
    fact_key
) {
  
  dimension_data <-
    restored_datasets[[dimension_table]]
  
  fact_data <-
    restored_datasets[[fact_table]]
  
  stopifnot(
    !is.null(dimension_data),
    !is.null(fact_data),
    dimension_key %in% names(dimension_data),
    fact_key %in% names(fact_data)
  )
  
  primary_key <- dimension_data[[dimension_key]]
  
  foreign_key <- fact_data[[fact_key]]
  
  tibble(
    
    dimension_table = dimension_table,
    
    dimension_key = dimension_key,
    
    fact_table = fact_table,
    
    fact_key = fact_key,
    
    dimension_rows = length(primary_key),
    
    fact_rows = length(foreign_key),
    
    unique_primary_key =
      !anyDuplicated(primary_key),
    
    primary_key_complete =
      !anyNA(primary_key),
    
    foreign_key_complete =
      !anyNA(foreign_key),
    
    matching_key_types =
      identical(
        class(primary_key),
        class(foreign_key)
      ),
    
    orphan_keys =
      sum(!foreign_key %in% primary_key)
  )
}

powerbi_relationship_validation <- pmap_dfr(
  
  powerbi_relationships %>%
    select(
      dimension_table,
      dimension_key,
      fact_table,
      fact_key
    ),
  
  validate_relationship
  
) %>%
  mutate(
    
    passed =
      unique_primary_key &
      primary_key_complete &
      foreign_key_complete &
      matching_key_types &
      orphan_keys == 0L,
    
    status = if_else(
      passed,
      "PASS",
      "FAIL"
    )
  )

stopifnot(
  nrow(powerbi_relationship_validation) == 7L,
  
  all(powerbi_relationship_validation$passed)
)


# 19. Validate critical analytical values ---------------------

executive_data <- restored_datasets$executive_kpis

stopifnot(
  !is.null(executive_data),
  all(
    c("metric_id", "value") %in%
      names(executive_data)
  )
)

get_executive_value <- function(metric_id) {
  
  result <- executive_data %>%
    filter(.data$metric_id == .env$metric_id) %>%
    pull(value)
  
  stopifnot(length(result) == 1L)
  
  result
}

expected_kpis <- tribble(
  
  ~metric_id, ~expected_value,
  
  "case_days", 50,
  "case_payments", 26500,
  "case_unmatched", 881,
  "simulated_days", 300000,
  "monitoring_evaluations", 600000,
  "recommended_sigma", 2.9,
  "optimal_scenarios", 32
)

powerbi_analytical_validation <- expected_kpis %>%
  mutate(
    
    actual_value = map_dbl(
      metric_id,
      get_executive_value
    ),
    
    passed = near(
      actual_value,
      expected_value
    ),
    
    status = if_else(
      passed,
      "PASS",
      "FAIL"
    )
  )

stopifnot(
  all(powerbi_analytical_validation$passed)
)


# 20. Verify source integrity --------------------------------

source_integrity_validation <- tibble(
  
  source_file = source_path,
  
  original_checksum = source_checksum,
  
  current_checksum = unname(
    tools::md5sum(source_path)
  ),
  
  passed =
    original_checksum == current_checksum
  
) %>%
  mutate(
    status = if_else(
      passed,
      "PASS",
      "FAIL"
    )
  )

stopifnot(
  all(source_integrity_validation$passed)
)


# 21. Build quality assurance summary -------------------------

make_quality_row <- function(
    category,
    results
) {
  
  tibble(
    
    test_category = category,
    
    total_checks = length(results),
    
    passed_checks = sum(results),
    
    failed_checks = sum(!results),
    
    pass_rate = mean(results),
    
    status = if_else(
      all(results),
      "PASS",
      "FAIL"
    )
  )
}

powerbi_quality_summary <- bind_rows(
  
  make_quality_row(
    "Excel compatibility",
    compatibility_results$passed
  ),
  
  make_quality_row(
    "Workbook structure",
    worksheet_validation$passed
  ),
  
  make_quality_row(
    "Structured Excel tables",
    structured_table_validation$passed
  ),
  
  make_quality_row(
    "Dataset round-trip validation",
    excel_roundtrip_validation$passed
  ),
  
  make_quality_row(
    "Column-level validation",
    excel_column_validation$passed
  ),
  
  make_quality_row(
    "Relationship key validation",
    powerbi_relationship_validation$passed
  ),
  
  make_quality_row(
    "Critical analytical consistency",
    powerbi_analytical_validation$passed
  ),
  
  make_quality_row(
    "Source integrity",
    source_integrity_validation$passed
  )
)

stopifnot(
  all(powerbi_quality_summary$status == "PASS")
)


# 22. Prepare documentation tables ---------------------------

documentation_tables <- list(
  
  Table_Mapping = table_mapping,
  
  Column_Types = column_type_mapping,
  
  Table_Dictionary =
    analytical_package$table_dictionary,
  
  Field_Dictionary =
    analytical_package$field_dictionary,
  
  Relationships = powerbi_relationships,
  
  Relationship_Validation =
    powerbi_relationship_validation,
  
  Quality_Summary =
    powerbi_quality_summary,
  
  Dataset_Validation =
    excel_roundtrip_validation,
  
  Column_Validation =
    excel_column_validation,
  
  Compatibility =
    compatibility_results,
  
  Structured_Tables =
    structured_table_validation,
  
  Analytical_Validation =
    powerbi_analytical_validation,
  
  Source_Integrity =
    source_integrity_validation
)


# 23. Create separate documentation workbook -----------------

documentation_workbook <- createWorkbook(
  
  creator = "Nouha Boukhris",
  
  title = "RECON | Power BI Documentation"
)

for (sheet_name in names(documentation_tables)) {
  
  data <- as.data.frame(
    documentation_tables[[sheet_name]]
  )
  
  addWorksheet(
    documentation_workbook,
    sheetName = sheet_name,
    gridLines = FALSE,
    tabColour = color_teal
  )
  
  writeDataTable(
    
    documentation_workbook,
    
    sheet = sheet_name,
    
    x = data,
    
    tableName = paste0(
      "doc_",
      sheet_name
    ),
    
    tableStyle = "TableStyleMedium2",
    
    withFilter = TRUE
  )
  
  freezePane(
    documentation_workbook,
    sheet = sheet_name,
    firstRow = TRUE
  )
  
  setColWidths(
    
    documentation_workbook,
    
    sheet = sheet_name,
    
    cols = seq_len(ncol(data)),
    
    widths = pmin(
      45,
      pmax(
        18,
        nchar(names(data)) + 4
      )
    )
  )
}

saveWorkbook(
  
  documentation_workbook,
  
  file = audit_workbook_path,
  
  overwrite = TRUE
)

stopifnot(
  
  file.exists(audit_workbook_path),
  
  identical(
    excel_sheets(audit_workbook_path),
    names(documentation_tables)
  )
)


# 24. Export preparation and audit tables ---------------------

audit_exports <- list(
  
  powerbi_table_mapping =
    table_mapping,
  
  powerbi_column_type_mapping =
    column_type_mapping,
  
  powerbi_excel_compatibility =
    compatibility_results,
  
  powerbi_worksheet_validation =
    worksheet_validation,
  
  powerbi_structured_table_validation =
    structured_table_validation,
  
  excel_roundtrip_validation =
    excel_roundtrip_validation,
  
  excel_column_validation =
    excel_column_validation,
  
  powerbi_relationships =
    powerbi_relationships,
  
  powerbi_relationship_validation =
    powerbi_relationship_validation,
  
  powerbi_analytical_validation =
    powerbi_analytical_validation,
  
  powerbi_source_integrity =
    source_integrity_validation,
  
  powerbi_quality_summary =
    powerbi_quality_summary
)

iwalk(
  
  audit_exports,
  
  function(data, file_name) {
    
    write_csv(
      
      data,
      
      file.path(
        audit_directory,
        paste0(file_name, ".csv")
      )
    )
  }
)


# 25. Create export manifest ---------------------------------

expected_exports <- c(
  
  workbook_path,
  
  audit_workbook_path,
  
  file.path(
    audit_directory,
    paste0(
      names(audit_exports),
      ".csv"
    )
  )
)

powerbi_export_manifest <- tibble(
  
  file_path = expected_exports,
  
  exists = file.exists(expected_exports),
  
  size_bytes = file.info(
    expected_exports
  )$size,
  
  md5_checksum = unname(
    tools::md5sum(expected_exports)
  )
  
) %>%
  mutate(
    
    size_mb = size_bytes / 1024^2,
    
    exported =
      exists &
      !is.na(size_bytes) &
      size_bytes > 0 &
      !is.na(md5_checksum),
    
    status = if_else(
      exported,
      "SUCCESS",
      "FAILED"
    )
  )

stopifnot(
  all(powerbi_export_manifest$exported)
)

write_csv(
  
  powerbi_export_manifest,
  
  file.path(
    audit_directory,
    "powerbi_export_manifest.csv"
  )
)


# 26. Create preparation summary -----------------------------

powerbi_preparation_summary <- tibble(
  
  analytical_tables =
    length(reporting_tables),
  
  structured_excel_tables =
    sum(structured_table_validation$passed),
  
  total_rows =
    sum(table_mapping$rows),
  
  total_fields =
    sum(table_mapping$columns),
  
  validated_relationships =
    sum(powerbi_relationship_validation$passed),
  
  total_quality_checks =
    sum(powerbi_quality_summary$total_checks),
  
  passed_quality_checks =
    sum(powerbi_quality_summary$passed_checks),
  
  failed_quality_checks =
    sum(powerbi_quality_summary$failed_checks),
  
  primary_exports =
    nrow(powerbi_export_manifest),
  
  successful_exports =
    sum(powerbi_export_manifest$exported),
  
  workbook_size_mb =
    file.info(workbook_path)$size / 1024^2,
  
  overall_status = "SUCCESS"
)

write_csv(
  
  powerbi_preparation_summary,
  
  file.path(
    audit_directory,
    "powerbi_preparation_summary.csv"
  )
)


# 27. Print detailed validation results ----------------------

print(
  powerbi_quality_summary,
  n = Inf,
  width = Inf
)

print(
  powerbi_relationship_validation,
  n = Inf,
  width = Inf
)

print(
  powerbi_export_manifest,
  n = Inf,
  width = Inf
)


# 28. Print final execution summary --------------------------

cat(
  
  "\n",
  "====================================================\n",
  "RECON | POWER BI DATA PREPARATION\n",
  "====================================================\n",
  
  "Source analytical datasets: ",
  length(reporting_tables), "\n",
  
  "Excel worksheets: ",
  length(exported_sheets), "\n",
  
  "Structured Excel tables: ",
  sum(structured_table_validation$passed),
  "/", nrow(table_mapping), "\n",
  
  "Analytical fields: ",
  sum(table_mapping$columns), "\n",
  
  "Total exported table rows: ",
  format(
    sum(table_mapping$rows),
    big.mark = ","
  ), "\n",
  
  "Dataset round-trip validation: ",
  sum(excel_roundtrip_validation$passed),
  "/", nrow(excel_roundtrip_validation), "\n",
  
  "Column-level validation: ",
  sum(excel_column_validation$passed),
  "/", nrow(excel_column_validation), "\n",
  
  "Relationship key validation: ",
  sum(powerbi_relationship_validation$passed),
  "/", nrow(powerbi_relationship_validation), "\n",
  
  "Critical analytical checks: ",
  sum(powerbi_analytical_validation$passed),
  "/", nrow(powerbi_analytical_validation), "\n",
  
  "Source integrity: PASS\n",
  
  "Total quality checks: ",
  sum(powerbi_quality_summary$passed_checks),
  "/", sum(powerbi_quality_summary$total_checks),
  "\n",
  
  "Primary exports: ",
  sum(powerbi_export_manifest$exported),
  "/", nrow(powerbi_export_manifest), "\n",
  
  "Workbook size (MB): ",
  round(
    file.info(workbook_path)$size / 1024^2,
    3
  ), "\n",
  
  "Overall status: SUCCESS\n",
  
  "====================================================\n",
  
  "Analytical workbook:\n",
  workbook_path, "\n\n",
  
  "Documentation workbook:\n",
  audit_workbook_path, "\n",
  
  "====================================================\n",
  
  "Data preparation completed successfully.\n",
  "Ready for Power BI Service import.\n",
  
  "====================================================\n",
  
  sep = ""
)


# 29. Enforce final validation gate ---------------------------

stopifnot(
  
  length(reporting_tables) == 38L,
  
  all(compatibility_results$passed),
  
  all(worksheet_validation$passed),
  
  all(structured_table_validation$passed),
  
  all(excel_roundtrip_validation$passed),
  
  all(excel_column_validation$passed),
  
  all(powerbi_relationship_validation$passed),
  
  all(powerbi_analytical_validation$passed),
  
  all(source_integrity_validation$passed),
  
  all(powerbi_export_manifest$exported),
  
  all(powerbi_quality_summary$status == "PASS")
)


# 30. Open key results ---------------------------------------

if (interactive()) {
  
  View(table_mapping)
  
  View(powerbi_relationship_validation)
  
  View(powerbi_quality_summary)
  
  View(powerbi_preparation_summary)
}
