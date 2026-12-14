library(dplyr)
library(survey)

# Columns that every model needs
model_columns <- c("delay", "insurance_type", "food_security",
                   "poverty_group", "adjusted_weight", "STRATA", "PSU")

# The three predictor sets we compare: insurance type alone, financial strain
# alone, and both together
model_formulas <- list(
  insurance = delay ~ insurance_type,
  strain    = delay ~ food_security + poverty_group,
  both      = delay ~ insurance_type + food_security + poverty_group
)

# Check the train/test split proportion. Shared by validate_model_inputs()
# and split_data() so the rule lives in one place.
check_train_prop <- function(train_prop) {
  if (!is.numeric(train_prop) || length(train_prop) != 1 ||
      is.na(train_prop) || train_prop <= 0 || train_prop >= 1) {
    stop("train_prop must be a single number between 0 and 1")
  }
}

# Validate inputs for prediction modeling
validate_model_inputs <- function(clean_data, train_prop) {
  if (!is.data.frame(clean_data) || nrow(clean_data) == 0) {
    stop("clean_data must be a non-empty data frame")
  }
  check_train_prop(train_prop)
}

# Keep insured adults with every model variable present, so all three models
# are fit and scored on the same people
prep_model_data <- function(clean_data) {
  missing_cols <- setdiff(model_columns, names(clean_data))
  if (length(missing_cols) > 0) {
    stop("Required columns missing from clean_data: ",
         paste(missing_cols, collapse = ", "))
  }

  model_data <- clean_data %>%
    filter(insurance_type != "Uninsured") %>%
    filter(if_all(all_of(model_columns), ~ !is.na(.x))) %>%
    mutate(insurance_type = droplevels(insurance_type))

  # Fail here with a clear message instead of deep inside sample()/svydesign()
  if (nrow(model_data) == 0) {
    stop("No insured adults with complete model variables")
  }
  model_data
}

# Random train/test split. The seed makes the split the same every run, so
# results can be reproduced.
split_data <- function(data, train_prop = 0.7, seed = 1560) {
  check_train_prop(train_prop)

  set.seed(seed)
  train_rows <- sample(nrow(data), size = round(train_prop * nrow(data)))

  list(train = data[train_rows, ], test = data[-train_rows, ])
}

# NHIS survey design w PSUs
make_design <- function(data) {
  svydesign(
    ids = ~PSU,
    strata = ~STRATA,
    weights = ~adjusted_weight,
    nest = TRUE,
    data = data
  )
}

# Survey-weighted logistic regression. Quasi-binomial gives the same estimates
# as binomial but avoids warnings about non-integer weights.
fit_delay_model <- function(design, formula) {
  svyglm(formula, design = design, family = quasibinomial())
}

# Risk score = predicted probability of delaying care (0 to 1) for each row
predict_risk <- function(model, newdata) {
  as.numeric(predict(model, newdata = newdata, type = "response"))
}

# Odds ratios with 95% confidence intervals to read a fitted model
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

# Fit models by train, split, and score 
# The scored test set has one risk column per model 
# (risk_insurance, risk_strain, risk_both) and is the input
# for Part 3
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
