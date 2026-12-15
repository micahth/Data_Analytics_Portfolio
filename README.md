# Data Analytics Portfolio

Micah Holmquist: data analysis with **SQL, Python, R, Stata and Tableau**.

## Featured projects

| Project | What it shows | Tools |
|---|---|---|
| [ICE arrests and detention, 2023–2026](https://github.com/micahth/ice-data) | Reproducible pipeline over 650,000+ records: cleaning, trend analysis, regression with uncertainty, forecasting with backtests, automated tests | Python, pandas, statsmodels, GitHub Actions |
| [Medicare claims cost and utilization](https://github.com/micahth/claims-cost-utilization) | Health-plan metrics (PMPM, high-cost members, 30-day readmissions, chronic-condition cost) with a Tableau dashboard | DuckDB SQL, Python, Tableau |
| [Bank account application fraud](https://github.com/micahth/bank-account-fraud) | 1M-row benchmark on the BAF dataset: LightGBM vs. random forest vs. logistic regression, recall at 5% FPR with bootstrap CIs, cost-based thresholds and an age-fairness check | Python, scikit-learn, LightGBM |

## More projects in this repository

| Project | Question | Tools |
|---|---|---|
| [Online retail SQL analysis](Retail%20Sales%20Data%20Presentation/README.md) | What do cleaned orders show about monthly sales, repeat customers and products? | DuckDB SQL, Python |
| [Renaissance Zones](Renaissance%20Zones%2C%20Economic%20Variables%2C%20and%20Property%20Crime%20in%20the%20Counties%20of%20Michigan/README.md) | Are Michigan tax-incentive zones linked to employment and income, and those to property crime? (2017 thesis, reproduced in Python) | Stata, Python |
| [NFL win-loss](Win-Loss%20Percentage%20in%20the%20NFL%20Understanding%20Variables%20Within%20the%20NFL/README.md) | Which team statistics are associated with win percentage? (group class project) | R |

Each project README gives the question, answer, data source and instructions to reproduce the results.

## Running the R projects

1. Install R (4.x) and the packages listed in each project README.
2. Set the working directory to the project folder (the scripts use relative paths).
3. `source()` the script. Outputs go to an `outputs/` folder, which is git-ignored.

## Data and licensing

The MIT license in this repository covers the **code**. Datasets are third-party or course-supplied and keep their own terms; each project README lists its source.
