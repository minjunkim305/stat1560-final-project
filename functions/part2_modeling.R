library(dplyr)
library(survey)

# Define columns that every model needs
model_columns <- c("delay", "insurance_type", "food_security",
                   "poverty_group", "adjusted_weight", "STRATA", "PSU")

# The three predictor sets we compare: insurance type alone, financial strain
# alone, and both together
model_formulas <- list(
  insurance = delay ~ insurance_type,
  strain    = delay ~ food_security + poverty_group,
  both      = delay ~ insurance_type + food_security + poverty_group
)

#' Using a function to test train_prop
#'
#' @description Used by validate_model_inputs() and split_data() so the
#' check is only written once
#' @param train_prop numeric share of rows that go to training
#' @return NULL/ error if train_prop is not a number between 0 and 1
check_train_prop <- function(train_prop) {
  if (!is.numeric(train_prop) || length(train_prop) != 1 ||
      is.na(train_prop) || train_prop <= 0 || train_prop >= 1) {
    stop("train_prop must be a single number between 0 and 1")
  }
}

#' Validate pt 2 inputs
#'
#' @param clean_data data.frame (output of clean_nhis_data())
#' @param train_prop numeric share of rows that go to training
#' @return NULL, or an error if either input is bad
validate_model_inputs <- function(clean_data, train_prop) {
  if (!is.data.frame(clean_data) || nrow(clean_data) == 0) {
    stop("clean_data must not be an empty data frame")
  }
  check_train_prop(train_prop)
}

#' Prepare model data
#'
#' @description Keeps insured adults with every model variable present, so
#' all three models are fit and scored on the same people. Drops the
#' uninsured level after filtering.
#' @param clean_data data.frame output of clean_nhis_data()
#' @return data.frame insured adults with no missing model columns
prep_model_data <- function(clean_data) {
  missing_cols <- setdiff(model_columns, names(clean_data))
  if (length(missing_cols) > 0) {
    stop("Required columns missing from clean_data: ",
         paste(missing_cols, collapse = ", ")) # accessibility addition
  }

  model_data <- clean_data %>%
    filter(insurance_type != "Uninsured") %>%
    filter(if_all(all_of(model_columns), ~ !is.na(.x))) %>%
    mutate(insurance_type = droplevels(insurance_type))

  # sanity check here before going in deeper
  if (nrow(model_data) == 0) {
    stop("No insured adults with complete model variables")
  } 
  model_data # return model data
}

#' Train/test split
#'
#' @description Randomly split by row. 1560 seed makes the split the same every
#' run, so results can be reproduced (but feel free to change as necessary).
#' @param data data.frame rows to split
#' @param train_prop numeric portion of rows towards training, default=0.7
#' @param seed numeric random seed, default=1560
#' @return list train and test data frames (no shared rows)
split_data <- function(data, train_prop = 0.7, seed = 1560) {
  check_train_prop(train_prop)

  set.seed(seed)
  train_rows <- sample(nrow(data), size = round(train_prop * nrow(data)))

  list(train = data[train_rows, ], test = data[-train_rows, ])
}

#' NHIS survey design
#'
#' @description Survey design w PSUs, strata and adjusted weights. nest = TRUE
#' because PSU numbers repeat across strata.
#' @param data data.frame needs PSU, STRATA and adjusted_weight
#' @return survey.design object
make_design <- function(data) {
  svydesign(
    ids = ~PSU,
    strata = ~STRATA,
    weights = ~adjusted_weight,
    nest = TRUE,
    data = data
  )
}

#' Fit a delay model
#'
#' @description Survey-weighted logistic regression. Quasi-binomial gives the
#' same estimates as binomial but avoids warnings about non-integer weights.
#' @param design survey.design from make_design()
#' @param formula one of the model_formulas
#' @return svyglm fitted model
fit_delay_model <- function(design, formula) {
  svyglm(formula, design = design, family = quasibinomial())
}

#' Predict risk
#'
#' @param model svyglm from fit_delay_model()
#' @param newdata data.frame rows to score
#' @return numeric predicted probability of delaying care (0-1), one per row
predict_risk <- function(model, newdata) {
  as.numeric(predict(model, newdata = newdata, type = "response"))
}

#' Odds ratio table
#'
#' @param model svyglm from fit_delay_model()
#' @return data.frame term, odds_ratio, and 95% CI (lower, upper)
odds_ratio_table <- function(model) {
  ci <- confint(model)
  data.frame(
    term = names(coef(model)),
    odds_ratio = exp(coef(model)),
    lower = exp(ci[, 1]),
    upper = exp(ci[, 2]),
    row.names = NULL
  )
}

#' Prediction model (Part 2)
#'
#' @description Splits the insured adults into train and test, fits the
#' insurance, strain and combined models on train, and scores the test set.
#' The scored test set is the input for Part 3.
#' @param clean_data data.frame output of clean_nhis_data()
#' @param train_prop numeric portion of rows towards training, default=0.7
#' @param seed numeric random seed, default=1560
#' @return list models, odds_ratios, scored_test (test rows plus
#' risk_insurance, risk_strain, risk_both), n_train, n_test
prediction_model <- function(clean_data, train_prop = 0.7, seed = 1560) {
  validate_model_inputs(clean_data, train_prop)

  model_data <- prep_model_data(clean_data)
  splits <- split_data(model_data, train_prop, seed)
  train_design <- make_design(splits$train)

  models <- lapply(model_formulas, fit_delay_model, design = train_design)

  scored_test <- splits$test
  for (name in names(models)) {
    scored_test[[paste0("risk_", name)]] <- predict_risk(models[[name]],
                                                         scored_test)
  }

  list(
    models = models,
    odds_ratios = lapply(models, odds_ratio_table),
    scored_test = scored_test,
    n_train = nrow(splits$train),
    n_test = nrow(splits$test)
  )
}
