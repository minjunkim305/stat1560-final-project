library(survey)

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

# Fit models by train, split, and score
prediction_model <- function(clean_data, train_prop = 0.7) {
  validate_model_inputs(clean_data, train_prop)
  
  # TODO
  # TODO  # TODO  # TODO
  # TODO
  
}