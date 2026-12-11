library(testthat)

# Part 2 tests

source("../part2_modeling.R")

# Small fake dataset shaped like the output of clean_nhis_data()
make_toy_data <- function(n = 400, seed = 1) {
  set.seed(seed)
  data.frame(
    delay = rbinom(n, 1, 0.2),
    insurance_type = factor(
      sample(c("Private", "Medicaid", "Other insured", "Uninsured"), n,
             replace = TRUE),
      levels = c("Private", "Medicaid", "Other insured", "Uninsured")),
    food_security = factor(
      sample(c("Food secure", "Low food security", "Very low food security"),
             n, replace = TRUE),
      levels = c("Food secure", "Low food security", "Very low food security")),
    poverty_group = factor(
      sample(c("4.0+", "2.0-3.99", "1.0-1.99", "Below 1.0"), n, replace = TRUE),
      levels = c("4.0+", "2.0-3.99", "1.0-1.99", "Below 1.0")),
    adjusted_weight = runif(n, 500, 3000),
    STRATA = rep(1:10, length.out = n),
    PSU = rep(1:2, each = 10, length.out = n)
  )
}

test_that("prep_model_data keeps only insured adults", {
  prepped <- prep_model_data(make_toy_data())

  expect_false("Uninsured" %in% prepped$insurance_type)
  expect_false("Uninsured" %in% levels(prepped$insurance_type))
})

test_that("prep_model_data drops rows with a missing model variable", {
  toy <- make_toy_data()
  toy$food_security[toy$insurance_type == "Private"][1] <- NA
  toy$delay[toy$insurance_type == "Medicaid"][1] <- NA

  before <- nrow(prep_model_data(make_toy_data()))
  after <- nrow(prep_model_data(toy))

  expect_equal(after, before - 2)
  expect_false(anyNA(prep_model_data(toy)[, model_columns]))
})

test_that("prep_model_data gives a clear error when a column is missing", {
  toy <- make_toy_data()
  toy$poverty_group <- NULL

  expect_error(prep_model_data(toy), "poverty_group")
})

test_that("split_data splits 70/30 with no one in both sets", {
  toy <- make_toy_data(n = 100)
  toy$id <- 1:100
  splits <- split_data(toy, train_prop = 0.7)

  expect_equal(nrow(splits$train), 70)
  expect_equal(nrow(splits$test), 30)
  expect_length(intersect(splits$train$id, splits$test$id), 0)
  expect_setequal(c(splits$train$id, splits$test$id), 1:100)
})

test_that("split_data gives the same split with the same seed", {
  toy <- make_toy_data(n = 100)
  toy$id <- 1:100

  expect_identical(split_data(toy, seed = 5), split_data(toy, seed = 5))
  expect_false(identical(split_data(toy, seed = 5)$train$id,
                         split_data(toy, seed = 6)$train$id))
})

test_that("split_data gives a clear error for a bad train_prop", {
  toy <- make_toy_data(n = 100)

  expect_error(split_data(toy, train_prop = 1.5), "between 0 and 1")
  expect_error(split_data(toy, train_prop = 0), "between 0 and 1")
})
