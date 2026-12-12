library(dplyr)
library(survey)


# Validate inputs before running survey summaries
validate_factor_inputs <- function(clean_data, factors) {
  if (!is.data.frame(clean_data) || nrow(clean_data) == 0) {
    stop("clean_data must be a non-empty data frame")
  }
  if (!is.character(factors) || length(factors) == 0) {
    stop("factors must be a non-empty character vector")
  }
  if (!all(c("delay", "adjusted_weight", "STRATA", "PSU", factors) %in% names(clean_data))) {
    stop("Required columns missing from clean_data")
  }
  
}


# Compute weighted delay rate, SE, and counts for one single factor
summarize_single_factor <- function(clean_data, factor_col) {
  # Filter rows that aren't complete. Only valid data
  valid_data <- clean_data %>%
    filter(
      !is.na(.data[[factor_col]]),
      !is.na(delay),
      !is.na(adjusted_weight),
      adjusted_weight > 0,
      !is.na(STRATA),
      !is.na(PSU)
    )
  if (nrow(valid_data) == 0) {
    return(NULL)
  }
  
  # Account for survey design
  design <- svydesign(
    ids = ~PSU,
    strata = ~STRATA,
    weights = ~adjusted_weight,
    nest = TRUE,
    data = valid_data
  )
  
  # Summarize each level in the factor down to a row
  column_category <- as.character(valid_data[[factor_col]])
  levels_vec <- unique(column_category)
  rows <- list()
  
  for (level in levels_vec) {
    in_group <- column_category == level
    sub_design <- subset(design, in_group)
    m <- svymean(~delay, design = sub_design, na.rm = TRUE)
    
    rows[[as.character(level)]] <- data.frame(
      factor = factor_col,
      level = as.character(level),
      n_unweighted = as.numeric(sum(in_group)),
      n_weighted = as.numeric(sum(weights(sub_design))),
      delay_rate = as.numeric(m),
      se = as.numeric(SE(m)),
      stringsAsFactors = FALSE
    )
  }
  bind_rows(rows)
  
}


# Main... Evaluate delay rates by their weights across a vector of factors
analyze_factors <- function(clean_data, factors = c("food_security", "poverty_group", "health_status", "chronic_count")) {
  validate_factor_inputs(clean_data, factors)
  
  summary_table <- data.frame()
  for (col_name in factors) {
    summary_table <- bind_rows(summary_table, summarize_single_factor(clean_data, col_name))
  }
  
  return(summary_table)
}