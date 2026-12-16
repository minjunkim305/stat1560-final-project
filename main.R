library(testthat)
library(dplyr)
library(survey)
library(ggplot2)

options(survey.lonely.psu = "adjust")

# Load pipeline modules
source("../functions/data_processing.R")
source("../functions/part1_factors.R")
source("../functions/part2_modeling.R")
source("../functions/part3_targeting.R")
source("../functions/visuals.R")

# Config Settings/Variables
dropout_rate <- 0


# 0. Ensure single-PSU strata after splitting don't break estimations
# Stop svyglm if can't. "adjust" centers that stratum on the overall mean
if (!requireNamespace("survey", quietly = TRUE)) {
  stop("'survey' package is required. Install with install.packages('survey')")
}
options(survey.lonely.psu = "adjust")


# 1. Data Processing
data_path <- "data/ipums_nhis.rds"
if (!file.exists(data_path)) {
  stop("ipums_nhis.rds not found at: ", data_path)
}
raw_data <- readRDS(data_path)
clean_data <- clean_nhis_data(raw_data)

# 2. Part 1: Survey-weighted descriptive factor analysis
factor_summary <- analyze_factors(clean_data)
poverty_by_insurance <- delay_by_two_factors(clean_data)
print(poverty_by_insurance)

# 3. Part 2: Train/test split & weighted logistic prediction models
model_output <- prediction_model(clean_data)
scored_test_data <- model_output$scored_test

# 4. Part 3: Gains curves & limited-budget targeting
targeting_output <- budget_targeting(
  scored_data = scored_test_data,
  budget_prop = 0.10,
  dropout_rate = dropout_rate
)


# 5. Visuals
delay_plot <- plot_delay_rates(factor_summary)
gains_plot <- plot_gains(targeting_output$gains_curves, budget_prop = 0.10)
heatmap_plot <- plot_two_factor_heatmap(poverty_by_insurance)
print(delay_plot)
print(gains_plot)
print(heatmap_plot)