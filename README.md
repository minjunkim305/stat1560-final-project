# STAT 1560 Final Project: The Demographics and Predictors of Delayed Care

Minjun Kim, Eddie Lin, Srijith Rangan

## Research Question + Purpose

Health insurance is often intended to make healthcare more accessible, but
currently many insured adults in the US continue to delay medical care because of cost.
By observing this phenomenon, this project investigates whether financial strain 
is a better predictor of delayed care than insurance type and whether this 
information can be used to more effectively distribute limited financial 
assistance.


## Layout
| Path | Contents |
|---|---|
| `main.R` | Runs Parts 1 to 3, calls appropriate functions that make up the entire pipeline |
| `functions/data_processing.R` | Load, clean and split the NHIS data, adjust weights |
| `functions/part1_factors.R` | Weighted delay rates by factor + 2-factor table |
| `functions/part2_modeling.R` | Training/testing split with survey-weighted logistic models and risk scores |
| `functions/part3_targeting.R` | Gains curves under a limited budget |
| `functions/visuals.R` | Plots |
| `functions/tests/individual_tests.R` | Unit tests |
| `functions/tests/integrated_test.R` | Integration test of the whole pipeline |

## Data
National Health Interview Survey sample-adult records, 2021-2025, from IPUMS NHIS. This analysis, however, only uses 
2021-2024 as the food insecurity category was not asked in 2025 due to loss of USDA sponsorship after 2024. 
The data are not included in this repository. You can insert `ipums_nhis.rds` in a `data/` folder at the repository root!

## Running the Analysis

Set your working directory to the root of the project repository.

To run the main analysis:

```r
source("main.R")
```

The individual components of the project can also be run separately,
as demonstrated below here:

## Demo

Firstly, make sure to load the functions and clean/process the original NHIS dataset:

```r
source("functions/data_processing.R")
source("functions/part1_factors.R")
source("functions/part2_modeling.R")
source("functions/part3_targeting.R")
source("functions/visuals.R")

raw_data <- readRDS("data/ipums_nhis.rds")
clean_data <- clean_nhis_data(raw_data)
```
### Part 1: Factors Associated with Delayed Care

```r
factor_results <- analyze_factors(clean_data)

head(factor_results)

plot_delay_rates(factor_results)
```

This returns weighted delayed-care rates, standard errors, and
unweighted observation counts for the selected factors.

### Part 2: Predictive Modeling

```r
model_results <- prediction_model(
  clean_data,
  train_prop = 0.7
)

model_results$odds_ratios

head(model_results$scored_test)

plot_odds_ratios(model_results$odds_ratios)
```

This fits the three survey-weighted logistic regression models using 70%
of the eligible data and generates predicted risk scores for the
remaining 30% (this is the test data).

### Part 3: Budget Targeting

```r
targeting_results <- budget_targeting(
  model_results$scored_test,
  budget_prop = 0.1,
  dropout_rate = 0.1
)

targeting_results$budget_results

plot_gains(
  targeting_results$gains_curves,
  budget_prop = 0.1
)

plot_budget_results(targeting_results$budget_results)
```

The example shown above here evaluates how many delayed-care cases each model reaches when
financial assistance can be offered to 10% of the eligible population,
assuming that 10% of selected individuals do not ultimately receive
assistance (this is the dropout rate).

The gains curves compare the targeting strategies across different budget
levels, while the budget results summarizes performance at the specified
budget.

Both `budget_prop` and `dropout_rate` can both be changed to different to values to explore
different scenarios!!

