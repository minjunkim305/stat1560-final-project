library(testthat)
library(dplyr)
library(survey)

options(survey.lonely.psu = "adjust")

# --- Part 1 Tests ---

source("../part1_factors.R")

# Create a simple toy dataset with known rows, weights, NAs, and levels
make_part1_toy_data <- function() {
  data.frame(
    delay = c(1, 0, 1, 0, 1, 0, NA),
    insurance_type = factor(
      c("Private", "Private", "Medicaid", "Medicaid", "Uninsured", "Private", "Private"),
      levels = c("Private", "Medicaid", "Other insured", "Uninsured")
    ),
    food_security = factor(
      c("Food secure", "Food secure", "Low food security", "Low food security",
        "Food secure", NA, "Food secure"),
      levels = c("Food secure", "Low food security", "Very low food security")
    ),
    poverty_group = factor(
      c("4.0+", "4.0+", "1.0-1.99", "1.0-1.99", "1.0-1.99", "4.0+", "4.0+"),
      levels = c("4.0+", "2.0-3.99", "1.0-1.99", "Below 1.0")
    ),
    adjusted_weight = c(10, 30, 20, 20, 50, 15, 25),
    STRATA = c(1, 1, 2, 2, 1, 2, 1),
    PSU = c(1, 2, 1, 2, 1, 2, 2)
  )
}

test_that("validate_factor_inputs catches bad data and missing columns", {
  toy <- make_part1_toy_data()
  
  expect_error(validate_factor_inputs(data.frame(), "sex"), "non-empty data frame")
  expect_error(validate_factor_inputs(list(a = 1), "sex"), "non-empty data frame")
  expect_error(validate_factor_inputs(toy, character(0)), "non-empty character vector")
  expect_error(validate_factor_inputs(toy, 123), "non-empty character vector")
  expect_error(validate_factor_inputs(toy, "missing_col"), "Required columns missing")
})

test_that("summarize_single_factor drops rows with NA factor / delay", {
  toy <- make_part1_toy_data()
  result <- summarize_single_factor(toy, "food_security")
  
  # Rows 6 and 7 have NAs, so total counted rows should be 5 instead of 7
  expect_equal(sum(result$n_unweighted), 5)
})

test_that("summarize_single_factor computes weighted delay rate for level", {
  toy <- make_part1_toy_data()
  result <- summarize_single_factor(toy, "food_security")
  low_row <- result[result$level == "Low food security", ]
  
  expect_equal(low_row$n_unweighted, 2)
  expect_equal(low_row$n_weighted, 40)
  expect_equal(low_row$delay_rate, 0.5)
})

test_that("summarize_single_factor returns NULL when all rows for a factor are NA", {
  toy <- make_part1_toy_data()
  toy$food_security[] <- NA
  
  expect_null(summarize_single_factor(toy, "food_security"))
})

test_that("summarize_single_factor ignores invalid weights (zero/negativE)", {
  toy <- make_part1_toy_data()
  toy$adjusted_weight[1] <- 0
  toy$adjusted_weight[2] <- -5
  
  res <- summarize_single_factor(toy, "insurance_type")
  priv_row <- res[res$level == "Private", ]
  
  # Only row 6 (w=15, delay=0) remains valid for Private level
  expect_equal(priv_row$n_unweighted, 1)
  expect_equal(priv_row$n_weighted, 15)
  expect_equal(priv_row$delay_rate, 0)
})

test_that("analyze_factors filters Uninsured only when insured_only = TRUE", {
  toy <- make_part1_toy_data()
  
  insured_result <- analyze_factors(toy, factors = "insurance_type", insured_only = TRUE)
  all_result <- analyze_factors(toy, factors = "insurance_type", insured_only = FALSE)
  
  expect_false("Uninsured" %in% insured_result$level)
  expect_true("Uninsured" %in% all_result$level)
  expect_equal(insured_result$factor, rep("insurance_type", nrow(insured_result)))
})

test_that("analyze_factors summarizes multiple requested factors", {
  toy <- make_part1_toy_data()
  output <- analyze_factors(toy, factors = c("food_security", "poverty_group"), insured_only = TRUE)
  
  expect_true(all(c("food_security", "poverty_group") %in% output$factor))
  expect_true(all(c("factor", "level", "n_unweighted", "n_weighted", "delay_rate", "se") %in% names(output)))
})

test_that("delay_by_two_factors returns expected cells and good weighted rates", {
  toy <- make_part1_toy_data()
  result <- delay_by_two_factors(
    toy,
    row_factor = "poverty_group",
    col_factor = "insurance_type",
    insured_only = TRUE
  )
  
  # Insured rows with non-NA delay (1, 2, 3, 4, 6)
  # row 1: 4.0+ & Private, delay=1, w=10
  # row 2: 4.0+ & Private, delay=0, w=30
  # row 3: 1.0-1.99 & Medicaid, delay=1, w=20
  # row 4: 1.0-1.99 & Medicaid, delay=0, w=20
  # row 6: 4.0+ & Private, delay=0, w=15
  cell_priv_4plus <- result[result$poverty_group == "4.0+" 
                         & result$insurance_type == "Private", ]
  cell_med_low <- result[result$poverty_group == "1.0-1.99" 
                      & result$insurance_type == "Medicaid", ]
  
  expect_equal(cell_priv_4plus$n_unweighted, 3)
  expect_equal(cell_priv_4plus$delay_rate, 10 / (10 + 30 + 15))
  
  expect_equal(cell_med_low$n_unweighted, 2)
  expect_equal(cell_med_low$delay_rate, 0.5)
  expect_false("Uninsured" %in% result$insurance_type)
})

# --- Part 2 Tests ---

source("../part2_modeling.R")

# Small fake dataset shaped like the output of clean_nhis_data()
make_toy_data <- function(n = 400) {
  set.seed(1)
  data.frame(
    delay = rbinom(n, 1, 0.2),
    insurance_type = factor(sample(
      c("Private", "Medicaid", "Other insured", "Uninsured"), n, TRUE)),
    food_security = factor(sample(
      c("Food secure", "Low food security", "Very low food security"), n, TRUE)),
    poverty_group = factor(sample(
      c("4.0+", "2.0-3.99", "1.0-1.99", "Below 1.0"), n, TRUE)),
    adjusted_weight = runif(n, 500, 3000),
    STRATA = rep(1:10, length.out = n),
    PSU = rep(1:2, each = 10, length.out = n)
  )
}

test_that("prep_model_data keeps only insured adults with complete data", {
  toy <- make_toy_data()
  toy$food_security[1] <- NA
  prepped <- prep_model_data(toy)

  expect_false("Uninsured" %in% prepped$insurance_type)
  expect_false(anyNA(prepped[, model_columns]))
})

test_that("split_data makes a 70/30 split with no overlap", {
  toy <- make_toy_data(n = 100)
  toy$id <- 1:100
  splits <- split_data(toy)

  expect_equal(c(nrow(splits$train), nrow(splits$test)), c(70, 30))
  expect_length(intersect(splits$train$id, splits$test$id), 0)
})

test_that("predict_risk gives one score per row between 0 and 1", {
  toy <- make_toy_data()
  model <- fit_delay_model(make_design(toy), delay ~ poverty_group)
  risk <- predict_risk(model, toy)

  expect_length(risk, nrow(toy))
  expect_true(all(risk >= 0 & risk <= 1))
})

test_that("split_data gives the same split for the same seed", {
  toy <- make_toy_data(n = 100)
  toy$id <- 1:100

  expect_equal(split_data(toy, seed = 7)$train$id,
               split_data(toy, seed = 7)$train$id)
  expect_false(identical(split_data(toy, seed = 7)$train$id,
                         split_data(toy, seed = 8)$train$id))
})

# Known answer: with insurance type as the only predictor, the model's risk
# for each insurance group should equal that group's weighted delay rate
test_that("insurance-only model gives each group its weighted delay rate", {
  toy <- prep_model_data(make_toy_data())
  model <- fit_delay_model(make_design(toy), delay ~ insurance_type)
  toy$risk <- predict_risk(model, toy)

  for (group in levels(toy$insurance_type)) {
    rows <- toy[toy$insurance_type == group, ]
    expect_equal(unique(round(rows$risk, 10)),
                 round(weighted.mean(rows$delay, rows$adjusted_weight), 10))
  }
})

test_that("odds ratios are exp(coef) and sit inside their 95% CI", {
  toy <- prep_model_data(make_toy_data())
  model <- fit_delay_model(make_design(toy), delay ~ food_security)
  or_table <- odds_ratio_table(model)

  expect_equal(or_table$odds_ratio, unname(exp(coef(model))))
  expect_true(all(or_table$lower <= or_table$odds_ratio &
                    or_table$odds_ratio <= or_table$upper))
})

test_that("bad inputs stop with an error", {
  toy <- make_toy_data()

  expect_error(prep_model_data(toy[, names(toy) != "PSU"]), "PSU")
  for (bad_prop in list(0, 1, 2, NA_real_, "0.7")) {
    expect_error(prediction_model(toy, train_prop = bad_prop), "train_prop")
  }
  toy$insurance_type[] <- "Uninsured"
  expect_error(prep_model_data(toy), "No insured adults")
})

test_that("prediction_model returns three models and scored test data", {
  result <- prediction_model(make_toy_data(n = 600))

  expect_named(result$models, c("insurance", "strain", "both"))
  expect_true(all(c("risk_insurance", "risk_strain", "risk_both") %in%
                    names(result$scored_test)))
})

# --- Part 3 Tests ---

# Part 3 tests

source("../part3_targeting.R")

# a small fake dataset that resembles the scored test dataset from Part 2
make_targeting_data <- function() {
  data.frame(
    delay = c(1, 1, 0, 0), adjusted_weight = c(100, 100, 100, 100),
    risk_insurance = c(0.2, 0.1, 0.2, 0.1), risk_strain = c(0.4, 0.3, 0.2, 0.1),
    risk_both = c(0.5, 0.4, 0.2, 0.1), STRATA = c(1, 1, 1, 1), PSU = c(1, 2, 1, 2)
  )
}


# check that the invalid budgets and dropout rates are rejected
test_that("validate_targeting_inputs rejects invalid inputs", {
  toy <- make_targeting_data()
  
  expect_error(validate_targeting_inputs(toy, 0))
  expect_error(validate_targeting_inputs(toy, 1.5))
  expect_error(validate_targeting_inputs(toy, 0.1, -0.1))
  expect_error(validate_targeting_inputs(toy, 0.1, 1.5))
})


# check that datasets without delayed-care cases are rejected
test_that("validate_targeting_inputs rejects data with no cases", {
  toy <- make_targeting_data()
  toy$delay <- 0
  
  expect_error(validate_targeting_inputs(toy, 0.1))
})


# check that the gains curve starts at zero and ends at one
test_that("calculate_gains has correct starting and ending points", {
  toy <- make_targeting_data()
  gains <- calculate_gains(toy, "risk_strain")
  
  expect_equal(first(gains$population_prop), 0)
  expect_equal(first(gains$cases_reached), 0)
  
  expect_equal(last(gains$population_prop), 1)
  expect_equal(last(gains$cases_reached), 1)
})


# check that the cumulative proportions are calculated correctly
test_that("calculate_gains calculates correct proportions", {
  toy <- make_targeting_data()
  gains <- calculate_gains(toy, "risk_strain")
  
  expect_equal(
    gains$population_prop,
    c(0, 0.25, 0.50, 0.75, 1)
  )
  expect_equal(
    gains$cases_reached,
    c(0, 0.50, 1, 1, 1)
  )
})


# Check that all three models and random selection are included
test_that("budget_targeting returns all four strategies", {
  toy <- make_targeting_data()
  result <- budget_targeting(toy, budget_prop = 0.1)
  
  expect_equal(nrow(result$budget_results), 4)
  expect_equal(
    result$budget_results$model,
    c("Insurance", "Financial strain", "Combined", "Random")
  )
})


# check that targeting correctly handles groups with tied risk scores
test_that("budget_targeting correctly handles tied risk scores", {
  toy <- make_targeting_data()
  result <- budget_targeting(toy, budget_prop = 0.25)
  insurance <- result$budget_results %>%
    filter(model == "Insurance")
  
  expect_equal(insurance$cases_reached, 0.25)
})


# Check that dropout correctly reduces expected assistance
test_that("budget_targeting correctly accounts for dropout", {
  toy <- make_targeting_data()
  result <- budget_targeting(
    toy,
    budget_prop = 0.25,
    dropout_rate = 0.1
  )
  results <- result$budget_results
  
  expect_equal(
    results$expected_cases_receiving_assistance,
    results$cases_reached * 0.9
  )
})


# check that selecting everyone reaches all delayed-care cases
test_that("a full budget reaches all delayed-care cases", {
  toy <- make_targeting_data()
  result <- budget_targeting(toy, budget_prop = 1)
  expect_equal(
    result$budget_results$cases_reached,
    rep(1, 4)
  )
})