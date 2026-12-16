library(testthat)
library(dplyr)
library(survey)
library(ggplot2)

options(survey.lonely.psu = "adjust")

# Load pipeline modules
source("../data_processing.R")
source("../part1_factors.R")
source("../part2_modeling.R")
source("../part3_targeting.R")
source("../visuals.R")


# Creating fake raw NHIS dataset based on real dataset patterns
make_mock_raw_nhis <- function(n = 120) {
  set.seed(1560)
  df <- data.frame(
    NHISPID = seq_len(n),
    YEAR = sample(2021:2025, n, replace = TRUE),
    AGE = sample(18:85, n, replace = TRUE),
    SEX = factor(sample(c("Male", "Female"), n, replace = TRUE)),
    DELAYCOST = factor(sample(c("No", "Yes"), n, replace = TRUE, prob = c(0.9, 0.1))),
    HINOTCOVE = factor(sample(c("No", "Yes"), n, replace = TRUE, prob = c(0.9, 0.1))),
    HIMCAID = factor(sample(c("No", "Yes"), n, replace = TRUE, prob = c(0.9, 0.1))),
    HIPRIVATE = factor(sample(c("No", "Yes"), n, replace = TRUE, prob = c(0.5, 0.5))),
    FSSTAT = factor(sample(
      c("Food secure (raw score 0-2)",
        "Low food security (raw score 3-5)",
        "Very low food security (raw score 6-10)"),
      n, replace = TRUE, prob = c(0.9, 0.05, 0.05)
    )),
    POVERTY = factor(sample(
      c("Under 0.50", "0.50 to 0.74", "0.75 to 0.99",
        "1.00 to 1.24", "1.25 to 1.49", "1.50 to 1.74", "1.75 to 1.99",
        "2.00 to 2.49", "2.50 to 2.99", "3.00 to 3.49", "3.50 to 3.99",
        "4.00 to 4.49", "4.50 to 4.99", "5.00 and over"),
      n, replace = TRUE
    )),
    HEALTH = factor(sample(
      c("Excellent", "Very Good", "Good", "Fair", "Poor"),
      n, replace = TRUE
    )),
    HYPERTENEV = factor(sample(c("No", "Yes"), n, replace = TRUE)),
    CHOLHIGHEV = factor(sample(c("No", "Yes"), n, replace = TRUE)),
    DIABETICEV = factor(sample(c("No", "Yes"), n, replace = TRUE)),
    DEPRESSEV = factor(sample(c("No", "Yes"), n, replace = TRUE)),
    ANXIETYEV = factor(sample(c("No", "Yes"), n, replace = TRUE)),
    SAMPWEIGHT = runif(n, 265, 25000),
    STRATA = factor(rep(100:109, length.out = n)),
    PSU = factor(rep(1:2, each = 10, length.out = n))
  )
  # Sneak final edge cases to verify filters and functional behavior
  df$YEAR[1] <- 2025            # Should be dropped (only 2021:2024 kept)
  df$AGE[2] <- NA_integer_      # Should be dropped (AGE >= 18 filters out NA)
  
  df
}


test_that("full pipeline runs end-to-end from raw data to plots", {
  raw <- make_mock_raw_nhis(n = 100)
  
  # 0. Data processing (drops 2025 and NA age; scales weights by 1/4)
  clean <- clean_nhis_data(raw)
  keep_index <- which(raw$YEAR %in% 2021:2024 & !is.na(raw$AGE) & raw$AGE >= 18)
  expect_equal(nrow(clean), length(keep_index))
  expect_equal(clean$adjusted_weight, raw$SAMPWEIGHT[keep_index] / 4)
  
  # 1. Part 1: Descriptive factor summaries (handles NAs kept in clean_data)
  factor_summary <- analyze_factors(clean)
  two_way <- delay_by_two_factors(clean)
  expect_true(all(c("factor", "level", "delay_rate", "se") %in% names(factor_summary)))
  expect_true(all(c("poverty_group", "insurance_type", "delay_rate") %in% names(two_way)))
  
  # 2. Part 2: Modeling and test scoring
  model_out <- prediction_model(clean)
  scored_test <- model_out$scored_test
  expect_true(all(c("risk_insurance", "risk_strain", "risk_both") %in% names(scored_test)))
  expect_true(all(scored_test$risk_both >= 0 & scored_test$risk_both <= 1))
  
  # 3. Part 3: Gains curves & budget targeting
  targeting_out <- budget_targeting(scored_test, budget_prop = 0.10, dropout_rate = 0)
  expect_named(targeting_out, c("gains_curves", "budget_results"))
  
  # 4. Visuals produce ggplot objects
  expect_s3_class(plot_delay_rates(factor_summary), "ggplot")
  expect_s3_class(plot_gains(targeting_out$gains_curves, budget_prop = 0.10), "ggplot")
  expect_s3_class(plot_two_factor_heatmap(two_way), "ggplot")
  expect_s3_class(plot_odds_ratios(model_out$odds_ratios), "ggplot")
  expect_s3_class(plot_budget_results(targeting_out$budget_results), "ggplot")
})