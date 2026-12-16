library(testthat)

# Part 2 tests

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
