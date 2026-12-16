library(dplyr)
library(survey)

#' Validate targeting inputs
#'
#' @description Checks that the dataset and budget assumptions are valid.
#' @param1 scored_data data.frame Scored test dataset
#' @param2 budget_prop numeric Proportion of adults selected
#' @param3 dropout_rate numeric Proportion of selected adults who drop out
#' @return NULL if inputs are valid
validate_targeting_inputs <- function(scored_data, budget_prop,
                                      dropout_rate = 0) {
  
  # checking if scored_data is a data frame and that its not empty
  if (!is.data.frame(scored_data) || nrow(scored_data) == 0) {
    stop("scored_data must be a non-empty data frame")
  }

  # checking that the budget proportion is between 0 and 1
  if (budget_prop <= 0 || budget_prop > 1) {
    stop("budget_prop must be between 0 and 1, excluding 0")
  }
  
  # checking that the dropout rate is between 0 and 1
  if (dropout_rate < 0 || dropout_rate > 1) {
    stop("dropout_rate must be between 0 and 1")
  }
  
  # checking to make sures that they are delayed cases in the dataset
  if (sum(scored_data$delay) == 0) {
    stop("No delayed-care cases in the dataset")
  }
}


#' Calculates the gains curve 
#'
#' @description Calculates the cumulative proportion of delayed-care
#' cases reached by targeting the highest-risk adults.
#' @param scored_data data.frame Scored test dataset
#' @param risk_col character Name of risk score column
#' @return data.frame Population and delayed-care case proportions
calculate_gains <- function(scored_data, risk_col) {
  
  gains <- scored_data %>%
    
    mutate(
      risk = .data[[risk_col]],
      weighted_delay = delay * adjusted_weight
    ) %>%
    
    # grouping adults with the same risk scores
    group_by(risk) %>%
    summarize(
      group_weight = sum(adjusted_weight),
      group_cases = sum(weighted_delay),
      .groups = "drop"
    ) %>%
    
    # arranging groups from highest to lowest risk
    arrange(desc(risk)) %>%
    
    # calculating the cumulative population and delayed-care proportions
    mutate(
      population_prop = cumsum(group_weight) / sum(group_weight),
      cases_reached = cumsum(group_cases) / sum(group_cases)
    ) %>%
    
    select(population_prop, cases_reached)
  
  # adding the origin as the starting point of the gains curve
  gains <- bind_rows(
    data.frame(population_prop = 0, cases_reached = 0),
    gains
  )
  
  return(gains)
}


#' Budget targeting intervention
#'
#' @description Compares gains curves and delayed-care reach
#' under a limited budget.
#' @param1 scored_data data.frame Scored test dataset from Part 2
#' @param2 budget_prop numeric Proportion of adults selected, def=0.1
#' @param3 dropout_rate numeric Assumed dropout rate, def=0
#' @return list Gains curve data and budget targeting results
budget_targeting <- function(scored_data, budget_prop = 0.1,
                             dropout_rate = 0) {
  
  validate_targeting_inputs(scored_data, budget_prop, dropout_rate)
  
  risk_columns <- c("risk_insurance", "risk_strain", "risk_both")
  model_names <- c("Insurance", "Financial strain", "Combined")
  
  gains_curves <- data.frame()
  budget_results <- data.frame()
  
  # repeat the analysis for each of the three models
  for (i in 1:3) {
    
    gains <- calculate_gains(scored_data, risk_columns[i])
    
    gains <- gains %>%
      mutate(model = model_names[i])
    
    # after each run, the data gains-curve for the next model will be 
    # attached below the existing one
    gains_curves <- bind_rows(gains_curves, gains)
    
    # determining the proportion of cases that are reached at the budget
    # plots the population_prop against cases_reached, and finds matching 
    # y-coordinate for the x-coordinate (the budget proportion)
    reach <- approx(
      x = gains$population_prop,
      y = gains$cases_reached,
      xout = budget_prop
    )$y
    
    # identify the risk score and rank each risk group
    groups <- scored_data %>%
      mutate(risk = .data[[risk_columns[i]]]) %>%
      group_by(risk) %>%
      summarize(
        group_weight = sum(adjusted_weight),
        .groups = "drop"
      ) %>%
      arrange(desc(risk)) %>%
      mutate(
        cumulative_weight = cumsum(group_weight),
        previous_weight = cumulative_weight - group_weight,
        budget_weight = budget_prop * sum(group_weight),
        
        # determines the proportion selected within each risk group
        
        # selected if the number of ppl in the risk group is less than
        # number of ppl budget can allocate
        
        # not selected if the number of ppl added between the risk groups 
        # exceeds the number of ppl budget can allocate 
        
        # if only a certain number of ppl from a risk group can be added, then 
        # the proportion of people that can be selected is added  
        selected = case_when(
          cumulative_weight <= budget_weight ~ 1,
          previous_weight >= budget_weight ~ 0,
          TRUE ~ (budget_weight - previous_weight) / group_weight
        )
      )
    
    # add selection probabilities to the original test dataset
    evaluation_data <- scored_data %>%
      mutate(risk = .data[[risk_columns[i]]]) %>%
      left_join(
        select(groups, risk, selected),
        by = "risk"
      ) %>%
      mutate(reached = delay * selected)
    
    # incorporating the survey design components
    design <- svydesign(
      ids = ~PSU,
      strata = ~STRATA,
      weights = ~adjusted_weight,
      nest = TRUE,
      data = evaluation_data
    )
    
    # estimating the uncertainty in the proportion of cases reached
    estimate <- svyratio(~reached, ~delay, design)
    reach_se <- as.numeric(SE(estimate))
    
    # store budget targeting results
    budget_results <- bind_rows(
      budget_results,
      data.frame(
        model = model_names[i],
        population_selected = budget_prop,
        cases_reached = reach,
        reach_se = reach_se,
        expected_cases_receiving_assistance = reach * (1 - dropout_rate),
        expected_receipt_se = reach_se * (1 - dropout_rate)
      )
    )
  }
  
  # adding random selection to the gains curves
  gains_curves <- bind_rows(
    gains_curves,
    data.frame(
      population_prop = c(0, 1),
      cases_reached = c(0, 1),
      model = "Random"
    )
  )
  
  # adding random selection to the budget results
  budget_results <- bind_rows(
    budget_results,
    data.frame(
      model = "Random",
      population_selected = budget_prop,
      cases_reached = budget_prop,
      reach_se = NA_real_,
      expected_cases_receiving_assistance = budget_prop * (1 - dropout_rate),
      expected_receipt_se = NA_real_
    )
  )
  
# returning the results as list
  return(list(
    gains_curves = gains_curves,
    budget_results = budget_results
  ))
}