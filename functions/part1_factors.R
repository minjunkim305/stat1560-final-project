library(dplyr)
library(survey)


#' Validate factor summary inputs
#'
#' @description Checks that the given data frame, factor names, and required
#' survey/outcome columns are present. Ensures validity before running summaries.
#' @param clean_data data.frame output of clean_nhis_data()
#' @param factors character vector of factors to summarize
#' @return NULL / error if an input is invalid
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


#' Summarize a single factor
#'
#' @description Filters to construct survey rows and account for survey design.
#' Computes unweighted counts, weighted counts, weighted delay rate, and SE 
#' for one factor.
#' @param clean_data data.frame output of clean_nhis_data()
#' @param factor_col character name of a factor
#' @return data.frame with one row per level, or NULL if no valid rows exist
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
# insured_only = TRUE drops uninsured adults first, so Part 1 describes the
# same people that Parts 2 and 3 model
analyze_factors <- function(clean_data,
                            factors = c("insurance_type", "food_security",
                                        "poverty_group", "health_status",
                                        "chronic_count", "age_group", "sex"),
                            insured_only = TRUE) {
  validate_factor_inputs(clean_data, factors)

  if (insured_only) {
    clean_data <- clean_data %>%
      filter(insurance_type != "Uninsured") %>%
      mutate(insurance_type = droplevels(insurance_type))
  }

  summary_table <- data.frame()
  for (col_name in factors) {
    summary_table <- bind_rows(summary_table, summarize_single_factor(clean_data, col_name))
  }

  return(summary_table)
}


#' Weighted delay rate for every combination of two factors
#'
#' @description Crosses two factor (like poverty group by insurance type) to
#' show limitations of a one-factor table (near-poor adults on private plans).
#' 
#' @param clean_data data.frame output of clean_nhis_data()
#' @param row_factor character first factor, default poverty_group
#' @param col_factor character second factor, default insurance_type
#' @param insured_only logical drop uninsured adults first, default TRUE
#' 
#' @return data.frame one row per combination: both levels, unweighted n,
#' weighted delay rate and its SE
delay_by_two_factors <- function(clean_data, row_factor = "poverty_group",
                                 col_factor = "insurance_type",
                                 insured_only = TRUE) {
  validate_factor_inputs(clean_data, c(row_factor, col_factor))

  if (insured_only) {
    clean_data <- clean_data %>%
      filter(insurance_type != "Uninsured") %>%
      mutate(insurance_type = droplevels(insurance_type))
  }

  valid_data <- clean_data %>%
    filter(
      !is.na(.data[[row_factor]]),
      !is.na(.data[[col_factor]]),
      !is.na(delay),
      !is.na(adjusted_weight),
      adjusted_weight > 0
    )

  design <- svydesign(
    ids = ~PSU,
    strata = ~STRATA,
    weights = ~adjusted_weight,
    nest = TRUE,
    data = valid_data
  )

  # using svyby to compute weighted mean of delay within each combination
  by_formula <- as.formula(paste("~", row_factor, "+", col_factor))
  rates <- svyby(~delay, by_formula, design, svymean, na.rm = TRUE)

  counts <- valid_data %>%
    count(.data[[row_factor]], .data[[col_factor]], name = "n_unweighted")

  rates %>%
    as.data.frame() %>%
    rename(delay_rate = delay) %>%
    left_join(counts, by = c(row_factor, col_factor)) %>%
    select(all_of(c(row_factor, col_factor)), n_unweighted, delay_rate, se)
}