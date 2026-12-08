# STAT 1560 Final Project: The Demographics and Predictors of Delayed Care

Minjun Kim, Eddie Lin, Srijith Rangan

Which insured adults are most likely to delay care because of cost, and does financial strain
predict delay better than insurance status does? If a limited budget could assist some of them,
does targeting by that predictor avert more delay?

## Layout
| Path | Contents |
|---|---|
| `run_analysis.R` | Runs Parts 1 to 3 |
| `functions/data_processing.R` | Load, clean and split the data |
| `functions/part1_factors.R` | Weighted delay rates by factor |
| `functions/part2_modeling.R` | Survey-weighted logistic models and risk scores |
| `functions/part3_targeting.R` | Gains curves under a limited budget |
| `functions/visuals.R` | Plots |
| `functions/tests/individual_tests.R` | Unit tests |
| `functions/tests/integrated_test.R` | Integration tests |

## Data
National Health Interview Survey sample-adult records, 2021-2025, from IPUMS NHIS. The data are
not included in this repository. You can insert `ipums_nhis.rds` in a `data/` folder at the repository root!
