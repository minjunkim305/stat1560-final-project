# STAT 1560 Final Project: The Demographics and Predictors of Delayed Care

Minjun Kim, Eddie Lin, Srijith Rangan

## Research Question + Purpose

Health insurance is often intended to make healthcare more accessible, but
currently many insured adults in the US continue to delay medical care because of cost.
By observing this phenomenon, this project investigates whether financial strain 
is a better predictor of delayed care than insurance type and whether this 
information can be used to more effectively distribute limited financial 
assistance.

## Repo Structure

```text
stat1560-final-project/
├── README.md                 <- start here!
├── .gitignore                <- keeps data off GitHub
├── main.R                    <- runs the whole pipeline
├── data/                     <- put ipums_nhis.rds here (not uploaded)
├── results/                  <- results will save here
└── functions/
    ├── data_processing.R     <- clean_nhis_data()
    ├── part1_factors.R       <- analyze_factors(), delay_by_two_factors()
    ├── part2_modeling.R      <- prediction_model() and its helpers
    ├── part3_targeting.R     <- budget_targeting(), calculate_gains()
    ├── visuals.R             <- plotting functions
    └── tests/
        ├── individual_tests.R   <- unit tests (Part 2 functions)
        └── pipeline_tests.R    <- whole pipeline test
```
## Required Packages
Make sure to have these before trying to run anything!

install.packages(c("dplyr", "survey", "ggplot2", "testthat"))

## Data
National Health Interview Survey sample-adult records, 2021-2025, from IPUMS NHIS. This analysis, however, only uses 
2021-2024 as the food insecurity category was not asked in 2025 due to loss of USDA sponsorship after 2024. 
The data are not included in this repository. You can insert `ipums_nhis.rds` in a `data/` folder at the repository root!

| Variable | Used for |
|---|---|
| `DELAYCOST` | Outcome: delayed care because of cost (Yes/No) |
| `HINOTCOVE`, `HIMCAID`, `HIPRIVATE` | Insurance type (Private, Medicaid, Other insured, Uninsured) |
| `FSSTAT` | Food security (3 total groups) |
| `POVERTY` | Income-to-poverty ratio. Given as bins, grouped into Below 1.0, 1.0-1.99, 2.0-3.99, 4.0+ |
| `AGE`, `SEX`, `HEALTH` | Age group, sex, self rated health |
| `HYPERTENEV`, `CHOLHIGHEV`, `DIABETICEV`, `DEPRESSEV`, `ANXIETYEV` | Number of chronic conditions (0-5) |
| `SAMPWEIGHT`, `STRATA`, `PSU` | Survey design data |

`clean_nhis_data()` keeps adults from 2021-2024, recodes these
variables, divides the weights by 4 (which is four pooled years), and then finally removes rows with a
missing or zero weight or missing design information.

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
options(survey.lonely.psu = "adjust")   <- main.R usually sets this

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

## Run Tests

Navigate to the project's main folder and use:

```r
testthat::test_file("functions/tests/individual_tests.R")
testthat::test_file("functions/tests/pipeline_tests.R")
```
This ensures the code is working properly and uses fake data. 

- **For Part 1:** bad inputs and missing columns stop with an error; rows with a
  missing factor, missing delay, or a zero/negative weight are dropped; the
  weighted delay rate matches a hand calculation; uninsured adults are removed
  only when `insured_only = TRUE`; the two-factor table has the right cells and rates
- **For Part 2:** only insured adults with complete data are modeled; the split is
  70/30 with no overlap and the same seed gives the same split; risk scores are
  between 0 and 1; **known answer tests:** an insurance-only model gives each group
  exactly its weighted delay rate; odds ratios equal exp(coefficient) and sit
  inside their confidence interval; bad inputs stop with an error
- **For Part 3:** invalid budgets, dropout rates, and data with no delayers are
  rejected; gains curves start at 0 and end at 1 with correct proportions;
  tied risk scores are split correctly; dropout lowers expected assistance;
  a 100% budget reaches every delayer

## Modeling Decisions and Assumptions

- **Insured adults only.** The question focuses on those who delay care even
  though they have coverage. Uninsured adults are removed before Parts 1-3.
- **Survey design applied at al ltimes.** All rates, models and standard errors use the
  weights, strata and PSUs. 
- **Train/test split.** The fitting of models was done 70% of random adults at a set seed
  then judged on the other 30%. Results aren't based on the same people the models learned from.
- **How to deal with Part 3 ties?** Many adults share the same risk score. If the budget runs
  out partway through a tied group, that group is selected in proportion, so
  no one is favored by row order.

## Output

`main.R` prints the poverty × insurance table, shows the plots, and saves
these files to `results/`:

| File | Contents |
|---|---|
| `delay_by_factor.csv` | Part 1: weighted delay rate, SE, and counts for each level of each factor |
| `poverty_by_insurance.csv` | Part 1: delay rate for each poverty group × insurance type |
| `odds_ratios.csv` | Part 2: odds ratios with 95% CIs for all three models |
| `budget_results.csv` | Part 3: share of delayers reached by each strategy at a 10% budget |
| `delay_rates.png` | Delay rates by food security |
| `heatmap.png` | Poverty × insurance heatmap |
| `odds_ratios.png` | Odds ratios from models |
| `gains_curves.png` | Gains curves for each strategy |
| `budget_results.png` | Share of delayers reached at the 10% budget |

## Results

- **Food security tracks delayed care closely.** When looking at insured adults, 4.7%
  of food secure adults delayed care because of cost. However, 16.2%
  with low and 25.7% with very low food security chose to delay.
- **Insurance type alone is hard to predict with, and there exists confounding variables.**
  Medicaid's odds ratio vs. private insurance is 0.98 on its own. After
  adjusting for financial strain it is 0.47 (95% CI 0.40-0.55). This means
  Medicaid enrollees generally face less cost-related delay than private enrollees
  in similar financial situations.
- **Near-poor adults on private plans delay the most:** Results show that 11.2% at 1.0-1.99×
  povert delay versus the 6.0% for Medicaid at that same income.
- **Targeting Results (Part 3):** If we offered help to 10% of insured adults (test set, n = 32,669)
  it would reach:

| Ranking | Share of delayers reached (S. Error)|
|---|---|
| Random | 10.0% |
| Insurance type | 10.4% (0.2) |
| Financial strain | 27.0% (1.1) |
| Combined | 28.1% (1.2) |

Ranking by financial strain reaches almost three times as many people who
delay care as random selection. Adding insurance type on top helps only a
little. These are associations, not causal effects.

## Contributions
All members contributed equally to designs, coding, tests, discussion, and reviews. 
Eddie focused on part 1, Minjun on Part 2, Srijith on Part 3. 
