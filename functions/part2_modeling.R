library(dplyr)
library(survey)

# Columns that every model needs
model_columns <- c("delay", "insurance_type", "food_security",
                   "poverty_group", "adjusted_weight", "STRATA", "PSU")

# Validate inputs for prediction modeling
validate_model_inputs <- function(clean_data, train_prop) {
  if (!is.data.frame(clean_data) || nrow(clean_data) == 0) {
    stop("clean_data must be a non-empty data frame")
  }
  if (!is.numeric(train_prop) || length(train_prop) != 1 ||
      train_prop <= 0 || train_prop >= 1) {
    stop("train_prop must be a single number between 0 and 1")
  }
}

# Keep insured adults with every model variable present, so all three models
# are fit and scored on the same people
prep_model_data <- function(clean_data) {
  missing_cols <- setdiff(model_columns, names(clean_data))
  if (length(missing_cols) > 0) {
    stop("Required columns missing from clean_data: ",
         paste(missing_cols, collapse = ", "))
  }

  clean_data %>%
    filter(insurance_type != "Uninsured") %>%
    filter(if_all(all_of(model_columns), ~ !is.na(.x))) %>%
    mutate(insurance_type = droplevels(insurance_type))
}

# Random train/test split. The seed makes the split the same every run, so
# results can be reproduced.
split_data <- function(data, train_prop = 0.7, seed = 1560) {
  if (!is.numeric(train_prop) || length(train_prop) != 1 ||
      train_prop <= 0 || train_prop >= 1) {
    stop("train_prop must be a single number between 0 and 1")
  }

  set.seed(seed)
  train_rows <- sample(nrow(data), size = round(train_prop * nrow(data)))

  list(train = data[train_rows, ], test = data[-train_rows, ])
}

# Fit models by train, split, and score
prediction_model <- function(clean_data, train_prop = 0.7) {
  validate_model_inputs(clean_data, train_prop)
  
  # TODO
  # TODO  # TODO  # TODO
  # TODO
  
}